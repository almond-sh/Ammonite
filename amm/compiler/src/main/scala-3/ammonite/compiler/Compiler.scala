package ammonite.compiler

import java.net.URL
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.io.{ByteArrayInputStream, OutputStream}

import ammonite.compiler.iface.{
  Compiler => ICompiler,
  CompilerBuilder => ICompilerBuilder,
  CompilerLifecycleManager => ICompilerLifecycleManager,
  Preprocessor => IPreprocessor,
  _
}
import ammonite.compiler.internal.{CompilerHelper, CompilerInternals}
import ammonite.util.{ImportData, Imports, PositionOffsetConversion, Printer}
import ammonite.util.Util.newLine

import dotty.tools.dotc
import dotc.{CompilationUnit, Compiler => DottyCompiler, Run, ScalacCommand}
import dotc.ast.{tpd, untpd}
import dotc.ast.Positioned
import dotc.config.CompilerCommand
import dotc.core.Contexts._
import dotc.core.{Flags, MacroClassLoader, Mode}
import dotc.core.Comments.{ContextDoc, ContextDocstrings}
import dotc.core.Phases.{Phase, unfusedPhases}
import dotc.core.Symbols.{defn, Symbol}
import dotc.fromtasty.TastyFileUtil
import dotc.interactive.{Completion, Interactive}
import dotc.report
import dotc.reporting
import dotc.semanticdb
import dotc.transform.{PostTyper, Staging}
import dotc.util.{Property, SourceFile, SourcePosition}
import dotc.util.Spans.Span
import dotty.tools.io.{
  AbstractFile,
  File,
  VirtualDirectory,
  PlainFile
}

class Compiler(
  dynamicClassPath: AbstractFile,
  initialClassPath: Seq[URL],
  classPath: Seq[URL],
  macroClassLoader: ClassLoader,
  whiteList: Set[Seq[String]],
  dependencyCompleteOpt: => Option[String => (Int, Seq[String])] = None,
  contextInit: FreshContext => Unit = _ => (),
  settings: Seq[String] = Nil,
  reporter: Option[ICompilerBuilder.Message => Unit] = None
) extends ICompiler:
  self =>

  import Compiler.{enumerateVdFiles, files}

  /**
   * A new in-memory directory for the compiler to write class files to.
   *
   * We use a new one for each compilation, as `VirtualDirectory` can't be emptied since 3.10.0
   * (its constructor is `private[io]` since then too, but that's only enforced by the compiler,
   * and the one we compile against doesn't).
   */
  private def newOutputDir(): VirtualDirectory = new VirtualDirectory("(memory)")

  private def initCtx: Context =
    val base: ContextBase =
      new ContextBase:
        override protected def newPlatform(using Context) =
          CompilerInternals.platformMaker.platform(
            initialClassPath,
            self.classPath,
            dynamicClassPath,
            whiteList
          )
    base.initialCtx

  private def sourcesRequired = false

  private lazy val MacroClassLoaderKey =
    val cls = macroClassLoader.loadClass("dotty.tools.dotc.core.MacroClassLoader$")
    val fld = cls.getDeclaredField("MacroClassLoaderKey")
    fld.setAccessible(true)
    fld.get(null).asInstanceOf[Property.Key[ClassLoader]]

  // Originally adapted from
  // https://github.com/lampepfl/dotty/blob/3.0.0-M3/
  //   compiler/src/dotty/tools/dotc/Driver.scala/#L67-L81
  private def setup(args: Array[String], rootCtx: Context): (List[String], Context) =
    given ictx: FreshContext = rootCtx.fresh
    val summary = ScalacCommand.distill(args, ictx.settings)(ictx.settingsState)(using ictx)
    ictx.setSettings(summary.sstate)
    ictx.setProperty(MacroClassLoaderKey, macroClassLoader)
    Positioned.init

    if !CompilerInternals.commentSettings.dropComments then
      ictx.setProperty(ContextDoc, new ContextDocstrings)
    val fileNamesOpt = ScalacCommand.checkUsage(
      summary,
      sourcesRequired
    )(using ictx.settings)(using ictx.settingsState)
    val fileNames = fileNamesOpt.getOrElse {
      throw new Exception("Error initializing compiler")
    }
    contextInit(ictx)
    (fileNames, ictx)

  // Originally adapted from
  // https://github.com/lampepfl/dotty/blob/3.0.0-M3/
  //   compiler/src/dotty/tools/repl/ReplDriver.scala/#L67-L73
  /** Create a fresh and initialized context with IDE mode enabled */
  lazy val initialCtx =
    val rootCtx = initCtx.fresh.addMode(Mode.ReadPositions | Mode.Interactive)
    CompilerInternals.commentSettings.cookComments(rootCtx)
    // FIXME Disabled for the tests to pass
    rootCtx.setSetting(rootCtx.settings.color, "never")
    // FIXME We lose possible custom openStream implementations on the URLs of initialClassPath and
    // classPath
    val initialClassPath0 = initialClassPath
      // .filter(!_.toURI.toASCIIString.contains("fansi_2.13"))
      // .filter(!_.toURI.toASCIIString.contains("pprint_2.13"))
    rootCtx.setSetting(rootCtx.settings.outputDir, newOutputDir())

    val (_, ictx) = setup(settings.toArray, rootCtx)
    ictx.base.initialize()(using ictx)
    ictx

  private var userCodeNestingLevel = -1
  // where the user code starts in the code we compile
  private var userCodeOffset = 0

  // Originally adapted from
  // https://github.com/lampepfl/dotty/blob/3.0.0-M3/
  //   compiler/src/dotty/tools/repl/ReplCompiler.scala/#L34-L39
  val compiler =
    new DottyCompiler:
      override protected def frontendPhases: List[List[Phase]] =
        CompilerHelper.frontEndPhases ++
        List(
          List(semanticdb.AmmoniteSemanticDB.extractSemanticInfo),
          List(new AmmonitePhase(userCodeNestingLevel, userCodeNestingLevel == 2, userCodeOffset)),
          List(new PostTyper)
        )
      override protected def transformPhases: List[List[Phase]] =
        CaptureCheckingWrappers.around(super.transformPhases)

  // Originally adapted from
  // https://github.com/lampepfl/dotty/blob/3.0.0-M3/
  //   compiler/src/dotty/tools/repl/Rendering.scala/#L97-L103
  /** Formats errors using the `messageRenderer` */
  private def formatError(dia: reporting.Diagnostic)(implicit ctx: Context): reporting.Diagnostic =
    CompilerInternals.messageRenderer.rendered(dia)

  def compile(
    src: Array[Byte],
    printer: Printer,
    importsLen: Int,
    userCodeNestingLevel: Int,
    fileName: String,
    suffixLen: Int
  ): Option[ICompiler.Output] =
    // println(s"Compiling\n${new String(src, StandardCharsets.UTF_8)}\n")

    self.userCodeNestingLevel = userCodeNestingLevel
    self.userCodeOffset = importsLen

    // Where the user code lies in src, between the code Ammonite generates around it
    val userCodeEnd = new String(src, "UTF-8").length - suffixLen
    /*
     * Whether a diagnostic is Scala 3.9's E230 warning ("The identifier ... should not contain
     * `$`") about the code Ammonite generates around the user code, like `package $sess` or
     * `object $routes`. Users can't do anything about those, so we don't show them. E230 on
     * user code, and any other diagnostic, are still reported.
     *
     * E230 is IllegalIdentifierID, matched by number as it doesn't exist in Scala 3.3 (whose
     * error numbers stop below 230), and error numbers are never reassigned.
     */
    def isE230GeneratedCodeWarning(diag: reporting.Diagnostic): Boolean =
      diag.msg.errorId.errorNumber == 230 &&
        (diag.pos.point < importsLen || diag.pos.point > userCodeEnd)
    /*
     * Whether a diagnostic is about the code Ammonite generates after the user code: the
     * printers of the values of the command, the `$main` method, the `$routes` of scripts, ...
     * Like the deprecation warning on `class Stream` the printer of `List(1).iterator.toStream`
     * gets, from the type of the value it prints. Warnings there are either duplicates of the
     * ones on the user code, or about things users can't change.
     *
     * The code before the user code isn't all generated: it has the language imports of the
     * command, whose warnings we keep (see isCarriedOverImportWarning for those of the
     * previous commands).
     */
    def isAfterUserCodeWarning(diag: reporting.Diagnostic): Boolean =
      diag.pos.point > userCodeEnd
    // The language imports of the previous cells, that the preprocessor puts in each new one
    val carriedOverSections = PositionOffsetConversion.sections(
      new String(src, "UTF-8"),
      Compiler.carriedOverSectionStart,
      Compiler.carriedOverSectionEnd
    )
    /*
     * Whether a diagnostic is a warning about the language imports of the previous cells, like
     * the deprecation warning of `import scala.language.experimental.namedTuples` since Scala
     * 3.8. It was reported in the cell the import was typed in, there's no need to report it
     * again in every later one.
     */
    def isCarriedOverImportWarning(diag: reporting.Diagnostic): Boolean =
      carriedOverSections.exists { case (start, end) =>
        start <= diag.pos.point && diag.pos.point < end
      }
    def isGeneratedCodeWarning(diag: reporting.Diagnostic, sourceFile: SourceFile): Boolean =
      diag.level == dotc.interfaces.Diagnostic.WARNING &&
        diag.pos.exists &&
        diag.pos.source == sourceFile &&
        (isE230GeneratedCodeWarning(diag) || isAfterUserCodeWarning(diag) ||
          isCarriedOverImportWarning(diag))
    // set below, before compiling anything
    var sourceFile0: SourceFile = null

    val reporter0 = reporter match {
      case None =>
        Compiler.newStoreReporter()
      case Some(rep) =>
        val simpleReporter = new dotc.interfaces.SimpleReporter {
          def report(diag: dotc.interfaces.Diagnostic) = diag match {
            case d: reporting.Diagnostic if isGeneratedCodeWarning(d, sourceFile0) =>
            case _ => report0(diag)
          }
          private def report0(diag: dotc.interfaces.Diagnostic) = {
            val severity = diag.level match {
              case dotc.interfaces.Diagnostic.ERROR => "ERROR"
              case dotc.interfaces.Diagnostic.WARNING => "WARNING"
              case dotc.interfaces.Diagnostic.INFO => "INFO"
              case _ => "INFO" // should not happen
            }
            val pos = Some(diag.position).filter(_.isPresent).map(_.get)
            val start = pos.fold(0)(_.start)
            val end = pos.fold(new String(src, "UTF-8").length)(_.end)
            val msg =
              ICompilerBuilder.Message(severity, start, end, Compiler.withUserPaths(diag.message))
            rep(msg)
          }
        }
        reporting.Reporter.fromSimpleReporter(simpleReporter)
    }
    val outputDir = newOutputDir()
    val run = new Run(
      compiler,
      initialCtx.fresh
        .setReporter(reporter0)
        .setSetting(initialCtx.settings.outputDir, outputDir)
    )

    val semanticDbEnabled = run.runContext.settings.Xsemanticdb.value(using run.runContext)
    // The source the compiler gets, and the one users see in messages
    val (sourceFile, userSourceFile) =
      if (semanticDbEnabled) {
        // semanticdb needs the sources to be written on disk, so we assume they're there already
        // (each compilation has its own file then)
        val sourceFile =
          CompilerInternals.sourceFileMaker.inSourceRoot(fileName)(using run.runContext)
        (sourceFile, sourceFile)
      } else
        (
          CompilerInternals.sourceFileMaker.virtual(Compiler.compilationPath(fileName), src),
          CompilerInternals.sourceFileMaker.virtual(fileName, src)
        )
    sourceFile0 = sourceFile

    implicit val ctx: Context = run.runContext.withSource(sourceFile)

    val unit = CompilerInternals.compilationUnitMaker.notSuspendable(ctx.source)
    ctx
      .run
      .compileUnits(unit :: Nil)

    val result =
      if (ctx.reporter.hasErrors) Left(reporter.fold(ctx.reporter.removeBufferedMessages)(_ => Nil))
      else Right((reporter.fold(ctx.reporter.removeBufferedMessages)(_ => Nil), unit))

    def formatDiagnostics(diagnostics: List[reporting.Diagnostic]): List[String] = {
      // The user code, and the code generated after it, as users see it in error messages:
      // without the code generated in it, like the `val res2 = ` the preprocessor puts before
      // expressions, which it delimits with /*<amm>*/ and /*</amm>*/
      val codeFromUserCode = new String(src, "UTF-8").drop(importsLen)
      val generatedSections =
        PositionOffsetConversion.sections(codeFromUserCode, "/*<amm>*/", "/*</amm>*/").toVector
      val scContent = {
        val b = new java.lang.StringBuilder
        var idx = 0
        for ((start, end) <- generatedSections) {
          b.append(codeFromUserCode, idx, start)
          idx = end
        }
        b.append(codeFromUserCode, idx, codeFromUserCode.length)
        b.toString
      }
      val scFile =
        CompilerInternals.sourceFileMaker.withContent(userSourceFile, scContent.toCharArray)
      // Offsets in the generated sections are moved to the code that follows them, so that
      // errors about a whole `val res2 = expr` start at `expr`
      def scalaOffsetToScOffset(scalaOffset: Int): Option[Int] =
        if (scalaOffset < importsLen) None
        else {
          val offset = scalaOffset - importsLen
          var removed = 0
          var res = -1
          val it = generatedSections.iterator
          while (res < 0 && it.hasNext) {
            val (start, end) = it.next()
            if (offset < start) res = offset - removed
            else if (offset < end) res = start - removed
            else removed += end - start
          }
          if (res < 0) res = offset - removed
          Some(res).filter(_ <= scContent.length)
        }
      def scalaSpanToScSpan(scalaSpan: Span): Option[Span] =
        for {
          scStart <- scalaOffsetToScOffset(scalaSpan.start)
          scEnd <- scalaOffsetToScOffset(scalaSpan.end)
          scPoint <- scalaOffsetToScOffset(scalaSpan.point)
        } yield Span(scStart, scEnd, scPoint)
      // Positions in sourceFile, and the positions they were inlined at, are moved to the
      // user code if they're in it, and to userSourceFile else
      def scalaSourcePosToScSourcePos(sourcePos: SourcePosition): SourcePosition =
        if (sourcePos == null || !sourcePos.exists) sourcePos
        else {
          val outer = scalaSourcePosToScSourcePos(sourcePos.outer)
          if (sourcePos.source == sourceFile)
            scalaSpanToScSpan(sourcePos.span) match {
              case Some(scSpan) => SourcePosition(scFile, scSpan, outer)
              case None => SourcePosition(userSourceFile, sourcePos.span, outer)
            }
          else if (outer eq sourcePos.outer) sourcePos
          else sourcePos.copy(outer = outer)
        }
      def scalaDiagnosticToScDiagnostic(diag: reporting.Diagnostic): reporting.Diagnostic = {
        val scPos = scalaSourcePosToScSourcePos(diag.pos)
        if (scPos eq diag.pos) diag
        else new reporting.Diagnostic(diag.msg, scPos, diag.level)
      }

      diagnostics
        .filter(d => !isGeneratedCodeWarning(d, sourceFile))
        .map(scalaDiagnosticToScDiagnostic)
        .map(formatError)
        .map(d => Compiler.withUserPaths(d.msg.toString))
    }

    result match {
      case Left(errors) =>
        for (err <- formatDiagnostics(errors))
          printer.error(err)
        None
      case Right((warnings, unit)) =>
        for (warn <- formatDiagnostics(warnings))
          printer.warning(warn)
        val newImports = unfusedPhases.collectFirst {
          case p: AmmonitePhase => p.importData
        }.getOrElse(Seq.empty[ImportData])
        val usedEarlierDefinitions = unfusedPhases.collectFirst {
          case p: AmmonitePhase => p.usedEarlierDefinitions
        }.getOrElse(Seq.empty[String])
        val fileCount = enumerateVdFiles(outputDir).length
        val classes = files(outputDir).toArray
        // outputDir is None here, dynamicClassPath should already correspond to an on-disk directory
        Compiler.addToClasspath(classes, dynamicClassPath, None)
        val lineShift = PositionOffsetConversion.offsetToPos(new String(src)).apply(importsLen).line
        // also gives the class files the name of the user source file
        val mappings = Map(sourceFile.file.name -> (userSourceFile.file.name, -lineShift))
        val postProcessedClasses = classes.toVector.map {
          case (path, byteCode) if path.endsWith(".class") =>
            val updatedByteCodeOpt = AsmPositionUpdater.postProcess(
              mappings,
              new ByteArrayInputStream(byteCode)
            )
            (path, updatedByteCodeOpt.getOrElse(byteCode))
          case other =>
            other
        }
        val output = ICompiler.Output(
          postProcessedClasses,
          Imports(newImports),
          Some(usedEarlierDefinitions)
        )
        Some(output)
    }

  def objCompiler = compiler

  def preprocessor(fileName: String, markGeneratedSections: Boolean): IPreprocessor =
    new Preprocessor(
      initialCtx.fresh.withSource(SourceFile.virtual(fileName, "")),
      markGeneratedSections: Boolean
    )

  // Originally adapted from
  // https://github.com/lampepfl/dotty/blob/3.0.0-M3/
  //   compiler/src/dotty/tools/repl/ReplCompiler.scala/#L224-L286
  def tryTypeCheck(
    src: Array[Byte],
    fileName: String
  ) =
    val sourceFile = SourceFile.virtual(fileName, new String(src, StandardCharsets.UTF_8))

    val reporter0 = Compiler.newStoreReporter()
    val run = new Run(
      compiler,
      initialCtx.fresh
        .addMode(Mode.ReadPositions | Mode.Interactive)
        .setReporter(reporter0)
        .setSetting(initialCtx.settings.YstopAfter, List("typer"))
    )
    implicit val ctx: Context = run.runContext.withSource(sourceFile)

    val unit = CompilerInternals.compilationUnitMaker.notSuspendable(ctx.source)
    ctx
      .run
      .compileUnits(unit :: Nil, ctx)

    (unit.tpdTree, ctx)

  def complete(
    offset: Int,
    previousImports: String,
    snippet: String
  ): (Int, Seq[String], Seq[String]) = {
    val res = completeOnce(offset, previousImports, snippet)
    // Like in Scala 2, complete `import $ivy.`foo` as if its backtick was closed, so that it
    // parses as an import
    val isPartialIvyImport = res._2.isEmpty &&
      snippet.split("\\s+|`").startsWith(Seq("import", "$ivy.")) &&
      snippet.count(_ == '`') == 1
    if (isPartialIvyImport) completeOnce(offset, previousImports, snippet + "`")
    else res
  }

  private def completeOnce(
    offset: Int,
    previousImports: String,
    snippet: String
  ): (Int, Seq[String], Seq[String]) = {

    val prefix = previousImports + newLine +
      "object AutocompleteWrapper{ val expr: _root_.scala.Unit = {" + newLine
    val suffix = newLine + "()}}"
    val allCode = prefix + snippet + suffix
    val index = offset + prefix.length


    // Originally based on
    // https://github.com/lampepfl/dotty/blob/3.0.0-M1/
    //   compiler/src/dotty/tools/repl/ReplDriver.scala/#L179-L191

    val (tree, ctx0) = tryTypeCheck(allCode.getBytes("UTF-8"), "<completions>")
    val ctx = ctx0.fresh
    val file = SourceFile.virtual("<completions>", allCode, maybeIncomplete = true)
    val unit = CompilationUnit(file)(using ctx)
    unit.tpdTree = {
      given Context = ctx
      import tpd._
      tree match {
        case PackageDef(_, p) =>
          p.collectFirst {
            case TypeDef(_, tmpl: Template) =>
              tmpl.body
                .collectFirst { case dd: ValDef if dd.name.show == "expr" => dd }
                .getOrElse(???)
          }.getOrElse(???)
        case _ => ???
      }
    }
    val ctx1 = ctx.fresh.setCompilationUnit(unit)
    val srcPos = SourcePosition(file, Span(index))
    val (start, completions) = CompilerInternals.completionMaker.completions(
      srcPos,
      dependencyCompleteOpt = dependencyCompleteOpt,
      enableDeep = false
    )(using ctx1)

    val blacklistedPackages = Set("shaded")

    def deepCompletion(name: String): List[String] = {
      given Context = ctx1
      def rec(t: Symbol): Seq[Symbol] = {
        if (blacklistedPackages(t.name.toString))
          Nil
        else {
          val children =
            if (t.is(Flags.Package) || t.is(Flags.PackageVal) || t.is(Flags.PackageClass))
              t.denot.info.allMembers.map(_.symbol).filter(_ != t).flatMap(rec)
            else Nil

          t +: children.toSeq
        }
      }

      val found = for {
        member <- defn.RootClass.denot.info.allMembers.map(_.symbol).toList
        sym <- rec(member)
        // module classes come with their module values, no need to list them twice
        if !sym.is(Flags.ModuleClass)
        // Scala 2 comment: sketchy name munging because I don't know how to do this properly
        // Note lack of back-quoting support.
        strippedName = sym.name.toString.stripPrefix("package$").stripSuffix("$")
        if strippedName.startsWith(name)
        // inner and anonymous classes of Java class files
        if !strippedName.contains('$')
        (pref, _) = sym.fullName.toString.splitAt(sym.fullName.toString.lastIndexOf('.') + 1)
        out = pref + strippedName
        if out != ""
      } yield out.replace(".package$.", ".")
      found.distinct
    }

    def blacklisted(s: Symbol) = {
      given Context = ctx1
      val blacklist = Set(
        "scala.Predef.any2stringadd.+",
        "scala.Any.##",
        "java.lang.Object.##",
        "scala.<byname>",
        "scala.<empty>",
        "scala.<repeated>",
        "scala.<repeated...>",
        "scala.Predef.StringFormat.formatted",
        "scala.Predef.Ensuring.ensuring",
        "scala.Predef.ArrowAssoc.->",
        "scala.Predef.ArrowAssoc.→",
        "java.lang.Object.synchronized",
        "java.lang.Object.ne",
        "java.lang.Object.eq",
        "java.lang.Object.wait",
        "java.lang.Object.notifyAll",
        "java.lang.Object.notify",
        "java.lang.Object.clone",
        "java.lang.Object.finalize"
      )

      blacklist(s.fullName.toString) ||
      s.isOneOf(Flags.GivenOrImplicit) ||
      // Cache objects, which you should probably never need to
      // access directly, and apart from that have annoyingly long names
      "cache[a-f0-9]{32}".r.findPrefixMatchOf(s.name.decode.toString).isDefined ||
      // s.isDeprecated ||
      s.name.decode.toString == "<init>" ||
      s.name.decode.toString.contains('$')
    }

    val filteredCompletions = completions.filter { c =>
      c.symbols.isEmpty || c.symbols.exists(!blacklisted(_))
    }
    // Like in Scala 2, when an identifier matches nothing in scope, look for it in all
    // the packages and package objects we can see (`fromN` -> `scala.concurrent.duration.fromNow`)
    val deepIdentOpt =
      if (filteredCompletions.nonEmpty) None
      else {
        given Context = ctx1
        Interactive.pathTo(unit.tpdTree, srcPos.span) match {
          case (id: tpd.Ident) :: _ if id.span.exists =>
            Some((id.span.start, id.name.decode.toString))
          case _ => None
        }
      }
    deepIdentOpt match {
      case Some((identStart, name)) =>
        val deep = deepCompletion(name)
        // Like Scala 2, add an empty completion when there are several candidates, so that
        // their common prefix doesn't get inserted right away
        val names = if (deep.length <= 1) deep else deep :+ ""
        (identStart - prefix.length, names, Nil)
      case None =>
        shallowCompletions(start, prefix, ctx1, filteredCompletions)
    }
  }

  private def shallowCompletions(
    start: Int,
    prefix: String,
    ctx1: Context,
    filteredCompletions: List[Completion]
  ): (Int, Seq[String], Seq[String]) = {
    val signatures = {
      given Context = ctx1
      for {
        c <- filteredCompletions
        s <- c.symbols
        isMethod = s.denot.is(Flags.Method)
        if isMethod
      } yield s"def ${s.name}${s.denot.info.widenTermRefExpr.show}"
    }
    (start - prefix.length, filteredCompletions.map(_.label.replace(".package$.", ".")), signatures)
  }

object Compiler:

  /**
   * Comments delimiting the language imports of the previous cells that the preprocessor puts
   * at the top level of each cell, whose warnings we don't report
   */
  val carriedOverSectionStart = "/*<amm-carried-over>*/"
  val carriedOverSectionEnd = "/*</amm-carried-over>*/"

  private val compilationCount = new java.util.concurrent.atomic.AtomicInteger

  /**
   * The path of the source the compiler gets for code users see at `path`.
   *
   * It has a directory of its own, so that each compilation has its own path, but keeps the
   * name of the file. The blocks of a script are compiled one after the other under its path,
   * and when the compiler enters a package, it unlinks its classes that an earlier compilation
   * of the same path defined (`PackageClassDenotation#unlinkFromFile`), like the wrappers of
   * the earlier blocks. That left the later blocks with stale symbols, like in what they inline
   * from the earlier blocks, and macros got `scala.Any` trees as arguments.
   *
   * 3.4.2 to 3.9.x didn't unlink anything, as they take the files of classes from their
   * compilation units, to which we gave no info, but earlier and later versions do.
   */
  def compilationPath(path: String): String = {
    val nameStart =
      math.max(path.lastIndexOf('/'), path.lastIndexOf(java.io.File.separatorChar)) + 1
    val separator = if (nameStart == 0) '/' else path.charAt(nameStart - 1)
    val dir = compilationDirPrefix + compilationCount.incrementAndGet() + "$"
    path.substring(0, nameStart) + dir + separator + path.substring(nameStart)
  }
  private def compilationDirPrefix = "$amm-compilation-"
  private val compilationDir =
    (java.util.regex.Pattern.quote(compilationDirPrefix) + """\d+\$[/\\]""").r

  /**
   * Removes the directories [[compilationPath]] adds from a message, in case the compiler
   * mentions a path we didn't change back to the user one
   */
  def withUserPaths(message: String): String =
    if (message.contains(compilationDirPrefix)) compilationDir.replaceAllIn(message, "")
    else message

  /** Create empty outer store reporter */
  def newStoreReporter(): reporting.StoreReporter =
    new reporting.StoreReporter(null)
    with reporting.UniqueMessagePositions with reporting.HideNonSensicalMessages

  private def enumerateVdFiles(d: VirtualDirectory): Iterator[AbstractFile] =
    val (subs, files) = d.iterator.partition(_.isDirectory)
    files ++ subs.map(_.asInstanceOf[VirtualDirectory]).flatMap(enumerateVdFiles)

  private def files(d: VirtualDirectory): Iterator[(String, Array[Byte])] =
    for (x <- enumerateVdFiles(d) if x.name.endsWith(".class") || x.name.endsWith(".tasty")) yield {
      val segments = x.path.split("/").toList.tail
      (x.path.stripPrefix("(memory)/"), x.toByteArray)
    }

  private def writeDeep(
    d: AbstractFile,
    path: List[String]
  ): OutputStream = path match {
    case head :: Nil => d.fileNamed(path.head).output
    case head :: rest =>
      writeDeep(
        d.subdirectoryNamed(head), //.asInstanceOf[VirtualDirectory],
        rest
      )
    // We should never write to an empty path, and one of the above cases
    // should catch this and return before getting here
    case Nil => ???
  }

  /**
   * The output directory at `path`, which must exist, as an `AbstractFile`.
   *
   * `AbstractFile.getDirectory` takes the version of the JARs it might open since 3.10.0, which
   * we don't need for directories, so we create the `PlainFile` it would create ourselves.
   */
  def directory(path: Path): AbstractFile =
    new PlainFile(dotty.tools.io.Directory(path))

  def addToClasspath(classFiles: Traversable[(String, Array[Byte])],
                     dynamicClasspath: AbstractFile,
                     outputDir: Option[Path]): Unit = {

    for((name, bytes) <- classFiles){
      val elems = name.split('/').toList
      val output = writeDeep(dynamicClasspath, elems)
      output.write(bytes)
      output.close()

      for (dir <- outputDir)
        CompilerUtil.writeOver(dir, elems, bytes)
    }

  }

