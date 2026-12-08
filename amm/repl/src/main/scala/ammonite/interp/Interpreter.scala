package ammonite.interp

import java.io.{File, OutputStream, PrintStream}
import java.util.regex.Pattern

import ammonite.compiler.iface.{
  CodeWrapper,
  Compiler,
  CompilerBuilder,
  CompilerLifecycleManager,
  Parser,
  Preprocessor
}
import ammonite.interp.api.{InterpAPI, InterpLoad, LoadJar, ScalaVersion}

import scala.collection.mutable
import ammonite.runtime._

import annotation.tailrec
import ammonite.runtime.tools.IvyThing
import ammonite.util.Util._
import ammonite.util.{Frame => _, _}
import coursierapi.{Dependency, Fetch, Repository}
import ammonite.directives.{
  DiagnosticSeverity,
  DirectiveCompletion,
  Position => DirectivePosition,
  UsingDirective,
  UsingDirectiveDiagnostic,
  UsingDirectivesParser
}

/**
 * A convenient bundle of all the functionality necessary
 * to interpret Scala code. Doesn't attempt to provide any
 * real encapsulation for now.
 */
class Interpreter(
    val compilerBuilder: CompilerBuilder,
    // by-name, so that fastparse isn't loaded when we don't need it
    parser: () => Parser,
    getFrame: () => Frame,
    val createFrame: () => Frame,
    replCodeWrapper: CodeWrapper,
    val scriptCodeWrapper: CodeWrapper,
    parameters: Interpreter.Parameters = Interpreter.Parameters()
) extends ImportHook.InterpreterInterface { interp =>

  import parameters._

  def headFrame = getFrame()
  val repositories = Ref(ammonite.runtime.tools.IvyThing.defaultRepositories)
  val resolutionHooks = mutable.Buffer.empty[Fetch => Fetch]

  val mainThread = Thread.currentThread()

  def evalClassloader = headFrame.classloader
  def pluginClassloader = headFrame.pluginClassloader
  def handleImports(i: Imports) = headFrame.addImports(i)
  def frameImports = headFrame.imports
  def frameUsedEarlierDefinitions = headFrame.usedEarlierDefinitions

  def scalaVersion = compilerBuilder.scalaVersion
  override def scriptReaders: Seq[(String, ScriptReader)] = parameters.scriptReaders

  override def checkScalacOptions(
      options: Seq[String]
  ): Either[String, (Seq[String], Seq[String])] =
    compilerManager.checkScalacOptions(options)

  def dependencyComplete: String => (Int, Seq[String]) =
    IvyThing.completer(repositories(), verbose = verboseOutput, scalaVersion = scalaVersion)

  private val addedScalacOptions = mutable.Buffer.empty[String]

  /**
   * The options users pass to the compiler: the ones we were given at start-up (with the
   * `--scalac-option` command line option, for example), and the ones added at runtime
   * with `interp.addScalacOptions`
   */
  def userScalacOptions: Seq[String] =
    extraScalacOptions ++ addedScalacOptions

  /**
   * The options we pass to the compiler, other than class path related and SemanticDB ones
   */
  def scalacOptions: Seq[String] =
    (if (warnings) Seq("-deprecation", "-feature") else Seq("-nowarn")) ++ userScalacOptions

  /** Adds options to pass to the compilers of the next commands or script blocks */
  def addScalacOptions(options: Seq[String]): Unit = {
    addedScalacOptions ++= options
    compilerManager.addScalacOptions(options)
  }

  /**
   * The last part of the cache tags of the compiled code: what the compiled code depends on,
   * besides its source and class path. When users pass no options to the compiler, this
   * is the same as before we accepted these, so that the existing caches stay valid.
   */
  private def compilerSettingsTag: String =
    if (userScalacOptions.isEmpty) classPathWhitelist.hashCode().toString
    else (classPathWhitelist, userScalacOptions).hashCode().toString

  private def isScala2 = scalaVersion.startsWith("2.")

  /** The compiler options generating SemanticDB files, if we were asked to */
  def semanticDbOptions: Seq[String] =
    semanticDbOptions(withTargetRoot = true)

  /**
   * The compiler options generating SemanticDB files, as BSP clients should see them
   *
   * The compiler writes SemanticDB files in a temporary directory, but these end up in the
   * class directories, where BSP clients look for them by default.
   */
  def bspSemanticDbOptions: Seq[String] =
    semanticDbOptions(withTargetRoot = false)

  private def semanticDbOptions(withTargetRoot: Boolean): Seq[String] =
    frameOutputs.filter(_.semanticDbs).toSeq.flatMap { outputs =>
      val sourceRoot = outputs.directory.toString
      val targetRoot = outputs.semanticDbTargetDirectory.toString
      if (isScala2)
        Seq(
          "-Yrangepos",
          "-P:semanticdb:failures:warning",
          "-P:semanticdb:synthetics:on",
          s"-P:semanticdb:sourceroot:$sourceRoot"
        ) ++
          (if (withTargetRoot) Seq(s"-P:semanticdb:targetroot:$targetRoot") else Nil)
      else
        Seq("-Xsemanticdb", "-sourceroot", sourceRoot) ++
          (if (withTargetRoot) Seq("-semanticdb-target", targetRoot) else Nil)
    }

  val compilerManager = compilerBuilder.newManager(
    headFrame,
    Some(dependencyComplete),
    classPathWhitelist,
    Option(initialClassLoader).getOrElse(headFrame.classloader),
    scalacOptions ++ semanticDbOptions
  )

  val eval = Evaluator(headFrame)

  private var scriptImportCallback: Imports => Unit = handleImports

  val watchedValues = mutable.Buffer.empty[(Watchable, Long)]

  // We keep an *in-memory* cache of scripts, in additional to the global
  // filesystem cache shared between processes. This is because the global
  // cache is keyed on (script, env), but you can load the same script multiple
  // times in the same process (e.g. via a diamond dependency graph) and each
  // time it will have a different `env. Despite this, we want to ensure we
  // do not compile/load/run the same script more than once in the same
  // process, so we cache it based on the source of the code and return the
  // same result every time it gets run in the same process
  val alreadyLoadedFiles = mutable.Map.empty[CodeSource, ScriptOutput.Metadata]
  // imports brought by the using directives of the scripts in alreadyLoadedFiles
  private val alreadyLoadedFilesDirectiveImports = mutable.Map.empty[CodeSource, Imports]
  // the scripts of alreadyLoadedFiles whose exports wrapper was loaded
  // (see Interpreter.exportsWrapperName)
  private val loadedExportsWrappers = mutable.Set.empty[CodeSource]

  val beforeExitHooks = mutable.Buffer.empty[Any => Any]

  // added to from user code, and read from the thread handling interruptions
  private val postInterruptHooks0 = new mutable.ListBuffer[(String, () => Unit)]

  /** See [[InterpAPI.addPostInterruptHook]] */
  def addPostInterruptHook(name: String, hook: () => Unit): Boolean =
    postInterruptHooks0.synchronized {
      !postInterruptHooks0.exists(_._1 == name) && {
        postInterruptHooks0.append((name, hook))
        true
      }
    }

  /** See [[InterpAPI.removePostInterruptHook]] */
  def removePostInterruptHook(name: String): Boolean =
    postInterruptHooks0.synchronized {
      val idx = postInterruptHooks0.indexWhere(_._1 == name)
      idx >= 0 && {
        postInterruptHooks0.remove(idx)
        true
      }
    }

  /** See [[InterpAPI.postInterruptHooks]] */
  def postInterruptHooks(): Seq[(String, () => Unit)] =
    postInterruptHooks0.synchronized(postInterruptHooks0.toList)

  /**
   * Runs the post-interrupt hooks (see [[addPostInterruptHook]])
   *
   * Exceptions thrown by hooks are passed to `onError` rather than thrown, so that a
   * failing hook doesn't prevent the others from running. By default, they're printed
   * as errors.
   */
  def runPostInterruptHooks(onError: Throwable => Unit = reportPostInterruptHookError): Unit =
    for ((_, hook) <- postInterruptHooks())
      try hook()
      catch {
        case scala.util.control.NonFatal(e) =>
          onError(e)
      }

  // added to from user code, and read from the thread running REPL commands
  private val executeHooks0 = new mutable.ListBuffer[(String, String => Option[String])]

  /** See [[InterpAPI.addExecuteHook]] */
  def addExecuteHook(name: String, hook: String => Option[String]): Boolean =
    executeHooks0.synchronized {
      !executeHooks0.exists(_._1 == name) && {
        executeHooks0.append((name, hook))
        true
      }
    }

  /** See [[InterpAPI.removeExecuteHook]] */
  def removeExecuteHook(name: String): Boolean =
    executeHooks0.synchronized {
      val idx = executeHooks0.indexWhere(_._1 == name)
      idx >= 0 && {
        executeHooks0.remove(idx)
        true
      }
    }

  /** See [[InterpAPI.executeHooks]] */
  def executeHooks(): Seq[(String, String => Option[String])] =
    executeHooks0.synchronized(executeHooks0.toList)

  /**
   * Runs the execute hooks on the code of a REPL command (see [[addExecuteHook]])
   *
   * @return
   *   the code to compile and run, or `None` if a hook ran the command itself. Fails if a hook
   *   throws, or if a cell magic command is left once all the hooks ran, as no hook handled it.
   */
  def runExecuteHooks(code: String): Res[Option[String]] = {
    @tailrec
    def helper(code: String, hooks: List[String => Option[String]]): Option[String] =
      hooks match {
        case Nil => Some(code)
        case hook :: rest =>
          hook(code) match {
            case None => None
            case Some(code0) => helper(code0, rest)
          }
      }
    for {
      _ <- Catching {
        case Ex(e: ThreadDeath) => Evaluator.interrupted(e)
        case e => Res.Exception(e, "")
      }
      codeOpt <- Res.Success(helper(code, executeHooks().map(_._2).toList))
      _ <- codeOpt.flatMap(CellMagics.name) match {
        case Some(name) => Res.Failure(s"Unknown cell magic: %%$name")
        case None => Res.Success(())
      }
    } yield codeOpt
  }

  /**
   * Processes a REPL command: runs the execute hooks on it, then compiles and runs the code
   * they leave of it, if any
   *
   * @param stmts
   *   the statements of `code`, used if the hooks leave it unchanged
   */
  def processCommand(
      code: String,
      stmts: Seq[String],
      currentLine: Int,
      silent: Boolean = false,
      incrementLine: () => Unit
  ): Res[Evaluated] =
    runExecuteHooks(code).flatMap {
      case None =>
        Res.Success(Evaluated(Nil, Imports()))
      case Some(code0) if code0.startsWith("package ") =>
        processRawSource(code0, s"source-$currentLine.scala").map { _ =>
          incrementLine()
          Evaluated(Nil, Imports())
        }
      case Some(code0) =>
        val stmtsRes =
          if (code0 == code) Res.Success(stmts)
          else
            parser().split(code0, ignoreIncomplete = false) match {
              case None => Res.Failure("Incomplete code returned by an execute hook")
              case Some(Left(err)) => Res.Failure(err)
              case Some(Right(stmts0)) => Res.Success(stmts0)
            }
        stmtsRes.flatMap { stmts0 =>
          processLine(code0, stmts0, currentLine, silent, incrementLine)
        }
    }

  private def reportPostInterruptHookError(e: Throwable): Unit =
    printer.error(
      "Caught exception while running post-interrupt hook: " +
        ammonite.repl.Repl.showException(
          e,
          fansi.Attrs.Empty,
          fansi.Attrs.Empty,
          fansi.Attrs.Empty
        )
    )

  def compilationCount = compilerManager.compilationCount

  private val dependencyLoader = new DependencyLoader(
    printer,
    storage,
    alreadyLoadedDependencies,
    verboseOutput
  )

  // Unlike the Scala 3 one, the Scala 2 compiler relies on a plugin to generate SemanticDB
  // files, that is published for each Scala version (check frameOutputs first: getting the
  // Scala version initializes some compiler classes, that cached scripts shouldn't load)
  if (frameOutputs.exists(_.semanticDbs) && isScala2) {
    val dep = Dependency.of(
      "org.scalameta",
      s"semanticdb-scalac_$scalaVersion",
      "latest.release"
    )
    loadIvy(dep) match {
      case Left(err) =>
        throw new Exception(s"Error fetching the SemanticDB compiler plugin: $err")
      case Right(files) =>
        headFrame.addPluginClasspath(files.map(_.toURI.toURL))
    }
  }

  // Use a var and callbacks instead of a fold, because when running
  // `processModule0` user code may end up calling `processModule` which depends
  // on `predefImports`, and we should be able to provide the "current" imports
  // to it even if it's half built
  var predefImports = Imports()

  // Needs to be run after the Interpreter has been instantiated, as some of the
  // ReplAPIs available in the predef need access to the Interpreter object
  def initializePredef(
      basePredefs: Seq[PredefInfo],
      customPredefs: Seq[PredefInfo],
      // Allows you to set up additional "bridges" between the REPL
      // world and the outside world, by passing in the full name
      // of the `APIHolder` object that will hold the bridge and
      // the object that will be placed there. Needs to be passed
      // in as a callback rather than run manually later as these
      // bridges need to be in place *before* the predef starts
      // running, so you can use them predef to e.g. configure
      // the REPL before it starts
      extraBridges: Seq[(String, String, AnyRef)],
      baseImports: Imports = Interpreter.predefImports
  ): Option[(Res.Failing, Seq[(Watchable, Long)])] = {

    headFrame.classloader.specialLocalClasses ++= Seq(
      "ammonite.interp.api.InterpBridge",
      "ammonite.interp.api.InterpBridge$"
    )

    headFrame.classloader.specialLocalClasses ++= extraBridges
      .map(_._1)
      .flatMap(c => Seq(c, c + "$"))

    val bridgeImports = PredefInitialization.initBridges(
      ("ammonite.interp.api.InterpBridge", "interp", interpApi) +: extraBridges,
      evalClassloader
    )
    predefImports = predefImports ++ bridgeImports ++ baseImports

    PredefInitialization.apply(
      interpApi,
      storage,
      basePredefs,
      customPredefs,
      // AutoImport is false, because we do not want the predef imports to get
      // bundled into the main `eval.imports`: instead we pass `predefImports`
      // manually throughout, and keep `eval.imports` as a relatively-clean
      // listing which only contains the imports for code a user entered.
      processModuleWithDirectiveImports(_, _, autoImport = false, "", _),
      imports => predefImports = predefImports ++ imports,
      watch
    ) match {
      case Res.Success(_) => None
      case Res.Skip => None
      case r @ Res.Exception(t, s) => Some((r, watchedValues.toSeq))
      case r @ Res.Failure(s) => Some((r, watchedValues.toSeq))
      case r @ Res.Exit(_) => Some((r, watchedValues.toSeq))
    }
  }

  // The ReplAPI requires some special post-Interpreter-initialization
  // code to run, so let it pass it in a callback and we'll run it here
  def watch(p: os.Path) = watchedValues.append(
    (Watchable.Path(p), Watchable.pathSignature(p))
  )
  def watchValue[T](v: => T) =
    watchedValues.append((new Watchable { def poll() = v.hashCode.toLong }, v.hashCode().toLong))

  def resolveSingleImportHook(
      source: CodeSource,
      tree: ImportTree,
      wrapperPath: Seq[Name]
  ) = synchronized {
    val hookOpt = importHooks.find { case (k, v) => tree.strippedPrefix.startsWith(k) }
    for {
      (hookPrefix, hook) <- Res(hookOpt, s"Import Hook ${tree.prefix} could not be resolved")
      hooked <- Res(
        hook.handle(
          source,
          tree.copy(prefix = tree.prefix.drop(hookPrefix.length)),
          this,
          wrapperPath
        )
      )
      hookResults <- handleHookResults(hooked)
    } yield hookResults
  }

  /** Acts on what import or directive hooks returned: loads scripts, updates the class path… */
  private def handleHookResults(hooked: Seq[ImportHook.Result]): Res[Seq[Imports]] =
    synchronized {
      Res.map(hooked) {
        case res: ImportHook.Result.Source =>
          for {
            processed <- processModuleWithDirectiveImports(
              res.code,
              res.codeSource,
              autoImport = false,
              extraCode = "",
              hardcoded = false
            )
            exportsWrapper <-
              if (res.exec) Res.Success(None)
              else loadExportsWrapper(res.codeSource, processed._1)
          } yield {
            val (metadata, directiveImports) = processed
            val updatedImports = earlierVersionsImports(res.codeSource, metadata)
            // For $file imports, we do not propagate any imports from the imported scripted
            // to the enclosing session. Instead, the imported script wrapper object is
            // brought into scope and you're meant to use the methods defined on that.
            //
            // Only $exec imports merge the scope of the imported script into your enclosing
            // scope, but those are comparatively rare.
            if (!res.exec) {
              val hookImports = exportsWrapper match {
                case None => res.hookImports
                case Some(wrapperName) =>
                  // the script wrapper is that of its first block, use the wrapper of all
                  // its blocks instead
                  val firstBlockPath = res.codeSource.fullName ++ scriptCodeWrapper.wrapperPath
                  val path = (res.codeSource.pkgName :+ wrapperName) ++
                    scriptCodeWrapper.wrapperPath
                  Imports(res.hookImports.value.map { data =>
                    if (data.prefix :+ data.fromName == firstBlockPath)
                      data.copy(fromName = path.last, prefix = path.init)
                    else
                      data
                  })
              }
              updatedImports ++ hookImports
            } else
              updatedImports ++
                directiveImports ++
                metadata.blockInfo.lastOption.fold(Imports())(_.finalImports) ++
                res.hookImports
          }
        case res: ImportHook.Result.ClassPath =>
          if (res.plugin) headFrame.addPluginClasspath(res.files.map(_.toNIO.toUri.toURL))
          else headFrame.addClasspath(res.files.map(_.toNIO.toUri.toURL))

          Res.Success(Imports())

        case ImportHook.Result.Repo(repo) =>
          addRepository(repo)
          Res.Success(Imports())

        case ImportHook.Result.ScalacOptions(options) =>
          addScalacOptions(options)
          Res.Success(Imports())

        case ImportHook.Result.Warning(message) =>
          printer.warning(message)
          Res.Success(Imports())
      }
    }

  /**
   * The prefix of the definitions of a wrapper of a script
   */
  private def scriptWrapperPrefix(source: CodeSource, wrapperName: Name): Seq[Name] =
    Seq(Name("_root_")) ++ source.pkgName ++ Seq(wrapperName) ++ scriptCodeWrapper.wrapperPath

  /**
   * What a script defines, by name and import type, along with the index of the block
   * with the latest definition of each (like what the REPL would see if the blocks were
   * run one after the other in it)
   */
  private def scriptDefinitions(
      source: CodeSource,
      metadata: ScriptOutput.Metadata
  ): Map[(Name, ImportData.ImportType), Int] = {
    val definitions = for {
      (blockMetadata, idx0) <- metadata.blockInfo.zipWithIndex
      idx = idx0 + 1
      prefix = scriptWrapperPrefix(source, Interpreter.indexWrapperName(source.wrapperName, idx))
      data <- blockMetadata.finalImports.value
      if data.prefix == prefix && data.fromName == data.toName
    } yield (data.fromName, data.importType) -> idx
    // later blocks take precedence
    definitions.toMap
  }

  /**
   * Loads the wrapper exposing all the blocks of a script, if it has several of them
   *
   * The wrapper of a script is that of its first block. Users of a script made of
   * several blocks (separated by `@` lines) use another wrapper, that exposes what all the
   * blocks define, with the definitions of later blocks taking precedence.
   *
   * @return the name of the exports wrapper, if the script has several blocks
   */
  private def loadExportsWrapper(
      source: CodeSource,
      metadata: ScriptOutput.Metadata
  ): Res[Option[Name]] =
    if (metadata.blockInfo.length <= 1) Res.Success(None)
    else {
      val wrapperName = Interpreter.exportsWrapperName(source.wrapperName)
      if (loadedExportsWrappers.contains(source)) Res.Success(Some(wrapperName))
      else {
        // Export clauses select both the term and the type with a given name. Things are
        // exported from the latest block defining either.
        val latestBlocks = scriptDefinitions(source, metadata)
          .toVector
          // default arguments come with the methods they belong to
          .filter(!_._1._1.raw.contains("$default$"))
          .groupBy(_._1._1)
          .map { case (name, values) => name -> values.map(_._2).max }
        val stmts = latestBlocks
          .toVector
          .groupBy(_._2)
          .toVector
          .sortBy(_._1)
          .map {
            case (idx, names) =>
              val prefix = Util.encodeScalaSourcePath(
                scriptWrapperPrefix(source, Interpreter.indexWrapperName(source.wrapperName, idx))
              )
              val selectors = names.map(_._1).sortBy(_.raw).map(_.backticked).mkString(", ")
              // see ammonite.compiler.ScriptExports for Scala 2
              (if (isScala2) "import " else "export ") + s"$prefix.{$selectors}"
          }
        val allStmts =
          if (isScala2) stmts :+ s"private[this] val ${CodeWrapper.exportsMarker} = ()"
          else stmts
        for {
          processed <- compilerManager.preprocess(source.fileName).transform(
            allStmts.map(_ + newLine),
            "",
            "",
            source,
            wrapperName,
            Imports(),
            _ => "_root_.scala.Iterator[String]()",
            extraCode = "",
            skipEmpty = false,
            markScript = false,
            codeWrapper = scriptCodeWrapper
          )
          _ <- processSingleBlock(processed, source, wrapperName)
        } yield {
          loadedExportsWrappers += source
          Some(wrapperName)
        }
      }
    }

  /**
   * The current imports of things defined by earlier versions of a script, updated to point
   * at the same things in its latest version
   *
   * Ammonite loads a script once, but users of the interpreter can load a script again under
   * another wrapper name, like after it changed (see [[ImportHook.Result.Source]]). Things
   * imported from the earlier version of the script (with `import script._`, say) should
   * then come from the new one. Things that the new version doesn't define any more are left
   * as is.
   *
   * @param codeSource the source of the script that just got loaded
   * @param metadata the metadata of that script
   */
  private def earlierVersionsImports(
      codeSource: CodeSource,
      metadata: ScriptOutput.Metadata
  ): Imports = {
    // the prefixes of the definitions of the wrappers of a script
    def prefixes(source: CodeSource, blockCount: Int): Seq[Seq[Name]] = {
      val blockPrefixes = (1 to blockCount).map { idx =>
        scriptWrapperPrefix(source, Interpreter.indexWrapperName(source.wrapperName, idx))
      }
      val exportsPrefix =
        if (blockCount > 1)
          Seq(scriptWrapperPrefix(source, Interpreter.exportsWrapperName(source.wrapperName)))
        else
          Nil
      blockPrefixes ++ exportsPrefix
    }
    def withRoot(prefix: Seq[Name]): Seq[Name] =
      if (prefix.headOption.contains(Name("_root_"))) prefix else Name("_root_") +: prefix

    val earlierPrefixes = codeSource.path.toSeq.flatMap { path =>
      alreadyLoadedFiles.toSeq.collect {
        case (source, earlierMetadata) if source.path.contains(path) && source != codeSource =>
          prefixes(source, earlierMetadata.blockInfo.length)
      }.flatten
    }.toSet

    if (earlierPrefixes.isEmpty) Imports()
    else {
      // where things are imported from in the new version of the script, by name and
      // import type
      val newDefinitions = {
        val blockCount = metadata.blockInfo.length
        scriptDefinitions(codeSource, metadata).map {
          case (key, idx) =>
            val wrapperName =
              if (blockCount > 1) Interpreter.exportsWrapperName(codeSource.wrapperName)
              else Interpreter.indexWrapperName(codeSource.wrapperName, idx)
            key -> scriptWrapperPrefix(codeSource, wrapperName)
        }
      }
      Imports(
        frameImports.value.flatMap { data =>
          if (earlierPrefixes.contains(withRoot(data.prefix)))
            newDefinitions.get((data.fromName, data.importType))
              .map(newPrefix => data.copy(prefix = newPrefix))
          else
            None
        }
      )
    }
  }

  /**
   * Position of something in `source`, as users would like to see it in messages (with a
   * path relative to the working directory, if `source` is in it)
   */
  private def directivePosition(source: CodeSource, position: DirectivePosition): String = {
    val path = source.path.map(os.Path(_)) match {
      case Some(p) if p.startsWith(wd) => p.relativeTo(wd).toString
      case _ => source.printablePath
    }
    s"$path:${position.line + 1}:${position.column + 1}"
  }

  private def unrecognizedDirective(source: CodeSource, directive: UsingDirective): String =
    s"${directivePosition(source, directive.keyPosition)}: " +
      s"unrecognized directive '//> using ${directive.key}'"

  /**
   * Runs the hook of a using directive
   *
   * Fails if no hook handles its key.
   *
   * @return the imports the directive brings in scope (like the wrapper object of the
   *         scripts of `//> using script`)
   */
  def resolveUsingDirective(
      source: CodeSource,
      directive: UsingDirective,
      wrapperPath: Seq[Name],
      hooks: Map[String, DirectiveHook] = directiveHooks
  ): Res[Imports] = synchronized {
    DirectiveHook.find(hooks, directive.key) match {
      case None =>
        Res.Failure(unrecognizedDirective(source, directive))
      case Some(hook) =>
        for {
          hooked <- Res(
            hook.handle(source, directive, this, wrapperPath)
              .left.map(err => s"${directivePosition(source, directive.keyPosition)}: $err")
              .map(_.map {
                case ImportHook.Result.Warning(message) =>
                  ImportHook.Result.Warning(
                    s"${directivePosition(source, directive.keyPosition)}: $message"
                  )
                case other => other
              })
          )
          imports <- handleHookResults(hooked)
        } yield imports.foldLeft(Imports())(_ ++ _)
    }
  }

  /**
   * Parses the using directives at the beginning of `code` (`//> using …`), and runs their
   * hooks
   *
   * Does nothing if there are no directive hooks (see [[Interpreter.Parameters.directiveHooks]]).
   * Fails, without running any hook, if some directives have no hook.
   *
   * @return the imports the directives bring in scope
   */
  def resolveUsingDirectives(
      code: String,
      source: CodeSource,
      wrapperPath: Seq[Name]
  ): Res[Imports] = synchronized {
    if (directiveHooks.isEmpty || !code.contains("//>")) Res.Success(Imports())
    else {
      val parsed = UsingDirectivesParser.parse(code)
      val (errors, warnings) = parsed.diagnostics.partition(_.severity == DiagnosticSeverity.Error)
      def message(diag: UsingDirectiveDiagnostic) =
        s"${directivePosition(source, diag.position)}: ${diag.message}"
      for (warning <- warnings)
        printer.warning(message(warning))
      val unrecognized = parsed.directives
        .filter(directive => DirectiveHook.find(directiveHooks, directive.key).isEmpty)
        .map(unrecognizedDirective(source, _))
      if (errors.nonEmpty || unrecognized.nonEmpty)
        Res.Failure((errors.map(message) ++ unrecognized).mkString(newLine))
      else
        Res.fold(Imports(), parsed.directives) { (acc, directive) =>
          resolveUsingDirective(source, directive, wrapperPath).map(acc ++ _)
        }
    }
  }

  /**
   * Completes the key or value of a using directive (like `//> using dep org.type`), if the
   * cursor is in one
   *
   * @param hooks the directive hooks whose keys and values are completed (the ones of this
   *              interpreter by default)
   * @return the index in `code` the completions start from, and the completions, or
   *         `None` if `pos` isn't in a directive (so that code completion applies there)
   */
  def completeUsingDirective(
      code: String,
      pos: Int,
      hooks: Map[String, DirectiveHook] = directiveHooks
  ): Option[(Int, Seq[String])] =
    if (hooks.isEmpty) None
    else
      DirectiveCompletion.find(code, pos).map {
        case DirectiveCompletion.Key(start, prefix) =>
          val keys = hooks.keys.filter(k => !DirectiveHook.isPrefix(k) && k.startsWith(prefix))
          (start, keys.toVector.sorted)
        case DirectiveCompletion.Value(key, start, prefix) =>
          DirectiveHook.find(hooks, key) match {
            case None => (pos, Nil)
            case Some(hook) =>
              val (from, completions) =
                try hook.complete(this, wd, prefix)
                catch { case scala.util.control.NonFatal(_) => (0, Nil) }
              // like the module names or versions of dependencies, the names of the
              // scripts in a directory…
              (start + from, completions)
          }
      }

  def resolveImportHooks(
      importTrees: Seq[ImportTree],
      hookedStmts: Seq[String],
      source: CodeSource,
      wrapperPath: Seq[Name]
  ): Res[ImportHookInfo] = synchronized {

    for (hookImports <- Res.map(importTrees)(resolveSingleImportHook(source, _, wrapperPath)))
      yield ImportHookInfo(
        Imports(hookImports.flatten.flatMap(_.value)),
        hookedStmts,
        importTrees
      )
  }

  def processLine(
      code: String,
      stmts: Seq[String],
      currentLine: Int,
      silent: Boolean = false,
      incrementLine: () => Unit
  ): Res[Evaluated] = {
    // Compiling and loading the line's classes happens with the lock held, but running the
    // line doesn't, so that lines can be run concurrently from several threads (like the cells
    // of the subshells of Jupyter kernels), and that the code running lines can compile things
    // in the meantime. The imports of a line are only added to the frame once it ran, so lines
    // compiled while another one runs don't see its definitions.
    val prepared = synchronized {
      prepareProcessLine(code, stmts, currentLine, silent, incrementLine)
    }
    prepared.flatMap(_())
  }

  private def prepareProcessLine(
      code: String,
      stmts: Seq[String],
      currentLine: Int,
      silent: Boolean,
      incrementLine: () => Unit
  ): Res[() => Res[Evaluated]] = {

    val wrapperName = Name(wrapperNamePrefix + currentLine)

    val codeSource = CodeSource(
      wrapperName,
      Seq(),
      parameters.pkgName,
      Some((wd / "(console)").toNIO)
    )
    val (hookStmts, importTrees) = parser().parseImportHooks(codeSource, stmts)

    // The statements may not include what precedes the first of them (comments, like using
    // directives, blank lines…) - the Scala 3 parser drops it. Put blank space in its place, for
    // the positions in error messages and stack traces to be those of the code that was typed.
    val leadingSpaces = {
      val firstIdx = stmts.headOption.map(code.indexOf(_)).filter(_ > 0).getOrElse(0)
      val leading = code.substring(0, firstIdx)
      val lineStart = leading.lastIndexOf('\n') + 1
      System.lineSeparator() * leading.count(_ == '\n') + " " * (leading.length - lineStart)
    }

    for {
      _ <- Catching { case ex => Res.Exception(ex, "") }
      directiveImports <- resolveUsingDirectives(code, codeSource, replCodeWrapper.wrapperPath)
      ImportHookInfo(hookImports0, hookStmts, _) <- resolveImportHooks(
        importTrees,
        hookStmts,
        codeSource,
        replCodeWrapper.wrapperPath
      )
      hookImports = directiveImports ++ hookImports0

      processedOpt <- compilerManager.preprocess("(console)").transform(
        hookStmts,
        currentLine.toString,
        leadingSpaces,
        codeSource,
        wrapperName,
        predefImports ++ frameImports ++ hookImports,
        prints => s"ammonite.repl.ReplBridge.value.Internal.combinePrints($prints)",
        extraCode = "",
        skipEmpty = true,
        markScript = false,
        codeWrapper = replCodeWrapper
      ) match {
        // nothing to compile, but directives that bring things in scope (like the
        // wrapper objects of the scripts of '//> using script')
        case Res.Skip if directiveImports.value.nonEmpty => Res.Success(None)
        case other => other.map(Some(_))
      }
      run <- processedOpt match {
        case None =>
          Res.Success(() => Res.Success(Evaluated(Nil, Imports())))
        case Some(processed) =>
          prepareEvaluateLine(
            processed,
            wrapperName.encoded + ".sc",
            wrapperName,
            silent,
            incrementLine
          ).map(run => () => run().map(_._1))
      }
    } yield () => run().map(out => out.copy(imports = out.imports ++ hookImports))
  }

  def evaluateLine(
      processed: Preprocessor.Output,
      fileName: String,
      indexedWrapperName: Name,
      silent: Boolean = false,
      incrementLine: () => Unit
  ): Res[(Evaluated, Tag)] = {
    // like processLine, running the line without the lock held
    val prepared = synchronized {
      prepareEvaluateLine(processed, fileName, indexedWrapperName, silent, incrementLine)
    }
    prepared.flatMap(_())
  }

  /**
   * Compiles a line and loads its classes
   *
   * @return a function running the line, that should be called without the lock held
   */
  private def prepareEvaluateLine(
      processed: Preprocessor.Output,
      fileName: String,
      indexedWrapperName: Name,
      silent: Boolean,
      incrementLine: () => Unit
  ): Res[() => Res[(Evaluated, Tag)]] = {
    for {
      _ <- Catching { case e: ThreadDeath => Evaluator.interrupted(e) }
      output <- Res(
        compileClass(
          processed,
          fileName,
          os.sub / (parameters.pkgName :+ indexedWrapperName).map(_.encoded),
          // the silent lines are only used to warm up the compiler, users don't care about those
          keepOutputs = !silent
        ),
        "Compilation Failed"
      )
      _ = incrementLine()
      _ = {
        if (!silent) {
          val classNames = output.classFiles.collect {
            case (name, _) if name.endsWith(".class") =>
              name.stripSuffix(".class").replace('/', '.')
          }
          parameters.beforeRun(indexedWrapperName.raw, classNames)
        }
      }
      cls <- eval.loadClass(
        (parameters.pkgName :+ indexedWrapperName).map(_.backticked).mkString("."),
        output.classFiles
      )
    } yield {
      val tag = Tag("", "", compilerSettingsTag)
      val contextClassLoader = evalClassloader
      () =>
        eval.runLine(
          cls,
          output.imports,
          output.usedEarlierDefinitions.getOrElse(Nil),
          printer,
          indexedWrapperName,
          replCodeWrapper.wrapperPath,
          parameters.pkgName,
          silent,
          contextClassLoader
        ).map((_, tag))
    }
  }

  /**
   * Compiles code, writing it on disk along with the compiler output, in the directories of
   * the current frame, if we were asked to
   *
   * @param path where the code should be written, relative to the source directories of
   *             the current frame, and without extension
   * @param keepOutputs whether the code and the compiler output should be kept on disk
   */
  private def compileClass(
      processed: Preprocessor.Output,
      fileName: String,
      path: os.SubPath,
      keepOutputs: Boolean = true
  ): Option[Compiler.Output] =
    frameOutputs match {
      case None =>
        compilerManager.compileClass(processed, printer, fileName)
      case Some(outputs) =>
        val pending = outputs.prepare(headFrame, path, processed)
        val res = compilerManager.compileClass(
          processed,
          printer,
          // When generating SemanticDBs, the compiler reads sources from disk
          if (outputs.semanticDbs) outputs.compilerFileName(pending) else fileName
        )
        res match {
          case Some(output) if keepOutputs => outputs.commit(pending, output.classFiles)
          case _ => outputs.discard(pending)
        }
        res
    }

  def processRawSource(
      code: String,
      fileName: String
  ): Res[Seq[(String, Array[Byte])]] = synchronized {
    for {
      _ <- Catching { case e: ThreadDeath => Evaluator.interrupted(e) }
      output <- Res(
        compileClass(
          Preprocessor.Output(code, 0, 0),
          fileName,
          os.sub / fileName.stripSuffix(".scala")
        ),
        "Compilation Failed"
      )
      _ = {
        for ((name, bytes) <- output.classFiles.sortBy(_._1) if name.endsWith(".class"))
          headFrame.classloader.addClassFile(name.stripSuffix(".class").replace('/', '.'), bytes)
      }
    } yield output.classFiles
  }

  def processSingleBlock(
      processed: Preprocessor.Output,
      codeSource0: CodeSource,
      indexedWrapperName: Name
  ) = synchronized {

    val codeSource = codeSource0.copy(wrapperName = indexedWrapperName)
    val fullyQualifiedName = codeSource.jvmPathPrefix

    val tag = Tag(
      Interpreter.cacheTag(processed.code.getBytes),
      Interpreter.cacheTag(evalClassloader.classpathHash(codeSource0.path)),
      compilerSettingsTag
    )

    for {
      _ <- Catching { case e: Throwable => e.printStackTrace(); throw e }
      output <- Res(
        compileClass(
          processed,
          codeSource.printablePath,
          os.sub / codeSource.fullName.map(_.encoded)
        ),
        "Compilation Failed"
      )
      cls <- eval.loadClass(fullyQualifiedName, output.classFiles)

      res <- eval.processScriptBlock(
        cls,
        output.imports,
        output.usedEarlierDefinitions.getOrElse(Nil),
        codeSource.wrapperName,
        scriptCodeWrapper.wrapperPath,
        codeSource.pkgName,
        evalClassloader
      )
    } yield {
      storage.compileCacheSave(
        fullyQualifiedName,
        tag,
        Storage.CompileCache(output.classFiles, output.imports)
      )

      (res, tag)
    }
  }

  def processModule(
      code: String,
      codeSource: CodeSource,
      autoImport: Boolean,
      extraCode: String,
      hardcoded: Boolean,
      moduleCodeWrapper: CodeWrapper = scriptCodeWrapper
  ): Res[ScriptOutput.Metadata] =
    processModuleWithDirectiveImports(
      code,
      codeSource,
      autoImport,
      extraCode,
      hardcoded,
      moduleCodeWrapper
    ).map(_._1)

  /**
   * Like [[processModule]], also returning the imports brought by the using directives of
   * the module (like the wrappers of the scripts of `//> using script`)
   */
  def processModuleWithDirectiveImports(
      code: String,
      codeSource: CodeSource,
      autoImport: Boolean,
      extraCode: String,
      hardcoded: Boolean,
      moduleCodeWrapper: CodeWrapper = scriptCodeWrapper
  ): Res[(ScriptOutput.Metadata, Imports)] = synchronized {

    alreadyLoadedFiles.get(codeSource) match {
      case Some(x) =>
        Res.Success((x, alreadyLoadedFilesDirectiveImports.getOrElse(codeSource, Imports())))
      case None =>
        val tag = Tag(
          Interpreter.cacheTag(code.getBytes),
          Interpreter.cacheTag(
            if (hardcoded) Array.empty[Byte]
            else evalClassloader.classpathHash(codeSource.path)
          ),
          compilerSettingsTag
        )

        val cachedScriptData = storage.classFilesListLoad(
          os.sub / codeSource.filePathPrefix,
          tag
        )

        // Lazy, because we may not always need this if the script is already cached
        // and none of it's blocks end up needing to be re-compiled. We don't know up
        // front if any blocks will need re-compilation, because it may import $file
        // another script which gets changed, and we'd only know when we reach that block
        lazy val splittedScript = parser().splitScript(
          Interpreter.skipSheBangLine(code),
          codeSource.printablePath
        )

        for {
          // run every time, even when the script is cached, so that its dependencies
          // are loaded, and its scripts are run
          directiveImports <- resolveUsingDirectives(
            code,
            codeSource,
            scriptCodeWrapper.wrapperPath
          )
          blocks <- cachedScriptData match {
            case None => Res(splittedScript).map(_.map(_ => None))
            case Some(scriptOutput) =>
              Res.Success(
                scriptOutput.classFiles
                  .zip(scriptOutput.processed.blockInfo)
                  .map(Some(_))
              )
          }

          _ <- Catching { case ex => Res.Exception(ex, "") }

          metadata <- processAllScriptBlocks(
            blocks,
            Res(splittedScript),
            predefImports ++ directiveImports,
            codeSource,
            processSingleBlock(_, codeSource, _),
            autoImport,
            extraCode
          )
        } yield {
          storage.classFilesListSave(
            os.sub / codeSource.filePathPrefix,
            metadata.blockInfo,
            tag
          )
          alreadyLoadedFiles(codeSource) = metadata
          alreadyLoadedFilesDirectiveImports(codeSource) = directiveImports
          (metadata, directiveImports)
        }
    }
  }

  def processExec(code: String, currentLine: Int, incrementLine: () => Unit): Res[Imports] =
    synchronized {
      val finalCode = Interpreter.skipSheBangLine(code)

      if (finalCode.startsWith("package "))
        processRawSource(code, s"source-$currentLine.scala")
          .map(_ => Imports())
      else {
        val wrapperName = Name(wrapperNamePrefix + currentLine)
        val fileName = wrapperName.encoded + ".sc"
        val codeSource = CodeSource(
          wrapperName,
          Seq(),
          parameters.pkgName,
          Some((wd / "(console)").toNIO)
        )
        for {
          directiveImports <- resolveUsingDirectives(
            finalCode,
            codeSource,
            replCodeWrapper.wrapperPath
          )
          blocks <- Res(parser().splitScript(finalCode, fileName))

          metadata <- processAllScriptBlocks(
            blocks.map(_ => None),
            Res.Success(blocks),
            predefImports ++ frameImports ++ directiveImports,
            codeSource,
            (processed, indexedWrapperName) =>
              evaluateLine(processed, fileName, indexedWrapperName, false, incrementLine),
            autoImport = true,
            "",
            // The path of that code source is a made-up "(console)" file in the working
            // directory, that means nothing to users, unlike the path of actual scripts
            printCompilingMessages = false
          )
        } yield {
          directiveImports ++ metadata.blockInfo.last.finalImports
        }
      }
    }

  type BlockData = Option[(ClassFiles, ScriptOutput.BlockMetadata)]

  def processAllScriptBlocks(
      blocks: Seq[BlockData],
      splittedScript: => Res[IndexedSeq[(String, Seq[String])]],
      startingImports: Imports,
      codeSource: CodeSource,
      evaluate: (Preprocessor.Output, Name) => Res[(Evaluated, Tag)],
      autoImport: Boolean,
      extraCode: String,
      printCompilingMessages: Boolean = true
  ): Res[ScriptOutput.Metadata] = synchronized {

    // we store the old value, because we will reassign this in the loop
    val outerScriptImportCallback = scriptImportCallback

    /**
     * Iterate over the blocks of a script keeping track of imports.
     *
     * We keep track of *both* the `scriptImports` as well as the `lastImports`
     * because we want to be able to make use of any import generated in the
     * script within its blocks, but at the end we only want to expose the
     * imports generated by the last block to who-ever loaded the script
     *
     * @param blocks the compilation block of the script, separated by `@`s.
     *               Each one is a tuple containing the leading whitespace and
     *               a sequence of statements in that block
     *
     * @param scriptImports the set of imports that apply to the current
     *                      compilation block, excluding that of the last
     *                      block that was processed since that is held
     *                      separately in `lastImports` and treated
     *                      specially
     *
     * @param lastImports the imports created by the last block that was processed;
     *                    only imports created by that
     *
     * @param wrapperIndex a counter providing the index of the current block, so
     *                     e.g. if `Foo.sc` has multiple blocks they can be named
     *                     `Foo_1` `Foo_2` etc.
     *
     * @param perBlockMetadata an accumulator for the processed metadata of each block
     *                         that is fed in
     */
    @tailrec def loop(
        blocks: Seq[BlockData],
        scriptImports: Imports,
        lastImports: Imports,
        wrapperIndex: Int,
        perBlockMetadata: List[ScriptOutput.BlockMetadata]
    ): Res[ScriptOutput.Metadata] = {
      if (blocks.isEmpty) {
        // No more blocks
        // if we have imports to pass to the upper layer we do that
        if (autoImport) outerScriptImportCallback(lastImports)
        Res.Success(ScriptOutput.Metadata(perBlockMetadata))
      } else {
        // imports from scripts loaded from this script block will end up in this buffer
        var nestedScriptImports = Imports()

        scriptImportCallback = { imports =>
          nestedScriptImports = nestedScriptImports ++ imports
        }

        // pretty printing results is disabled for scripts
        val indexedWrapperName = Interpreter.indexWrapperName(codeSource.wrapperName, wrapperIndex)

        def compileRunBlock(leadingSpaces: String, hookInfo: ImportHookInfo) = {
          if (printCompilingMessages) {
            val printSuffix = if (wrapperIndex == 1) "" else " #" + wrapperIndex
            printer.info("Compiling " + codeSource.printablePath + printSuffix)
          }
          for {
            processed <- compilerManager.preprocess(codeSource.fileName).transform(
              hookInfo.stmts,
              "",
              leadingSpaces,
              codeSource,
              indexedWrapperName,
              scriptImports ++ hookInfo.imports,
              _ => "_root_.scala.Iterator[String]()",
              extraCode = extraCode,
              skipEmpty = false,
              markScript = false,
              codeWrapper = scriptCodeWrapper
            )

            (ev, tag) <- evaluate(processed, indexedWrapperName)
          } yield ScriptOutput.BlockMetadata(
            VersionedWrapperId(ev.wrapper.map(_.encoded).mkString("."), tag),
            leadingSpaces,
            hookInfo,
            ev.imports,
            Some(ev.usedEarlierDefinitions)
          )
        }

        val cachedLoaded = blocks.head.map { case (classFiles, blockMetadata) =>
          // Import hooks are resolved again, so that their dependencies are loaded, and their
          // scripts are run. If the contents of any import hook changed, the `envHash` check
          // ensures the block is re-compiled, with the freshly resolved import hooks. If they
          // can't be resolved anymore, this fails right away, without resolving them a second
          // time below.
          resolveImportHooks(
            blockMetadata.hookInfo.trees,
            blockMetadata.hookInfo.stmts,
            codeSource,
            scriptCodeWrapper.wrapperPath
          ).flatMap { hookInfo =>
            val envHash = Interpreter.cacheTag(evalClassloader.classpathHash(codeSource.path))
            // usedEarlierDefinitions is missing from caches written by older versions, and
            // is needed to run class-based blocks: re-compile in that case
            if (
              envHash != blockMetadata.id.tag.env ||
              blockMetadata.usedEarlierDefinitions.isEmpty
            ) {
              compileRunBlock(blockMetadata.leadingSpaces, hookInfo)
            } else {
              // read by class-based wrappers when they're instantiated, via InterpBridge
              headFrame.usedEarlierDefinitions = blockMetadata.usedEarlierDefinitions.get
              compilerManager.addToClasspath(classFiles)
              // no source here, we only have the byte code from the cache
              for (outputs <- frameOutputs)
                outputs.addClassFiles(headFrame, classFiles)

              val cls = eval.loadClass(blockMetadata.id.wrapperPath, classFiles)
              val evaluated =
                try cls.map(eval.evalMain(_, evalClassloader))
                catch Evaluator.userCodeExceptionHandler

              evaluated.map(_ => blockMetadata)
            }
          }
        }

        val res = cachedLoaded.getOrElse {
          for {
            allSplittedChunks <- splittedScript
            (leadingSpaces, stmts) = allSplittedChunks(wrapperIndex - 1)
            (hookStmts, importTrees) = parser().parseImportHooks(codeSource, stmts)
            hookInfo <- resolveImportHooks(
              importTrees,
              hookStmts,
              codeSource,
              scriptCodeWrapper.wrapperPath
            )
            res <- compileRunBlock(leadingSpaces, hookInfo)
          } yield res
        }

        res match {
          case Res.Success(blockMetadata) =>
            val last =
              blockMetadata.hookInfo.imports ++
                blockMetadata.finalImports ++
                nestedScriptImports

            loop(
              blocks.tail,
              scriptImports ++ last,
              last,
              wrapperIndex + 1,
              blockMetadata :: perBlockMetadata
            )

          case r: Res.Exit => r
          case r: Res.Failure => r
          case r: Res.Exception => r
          case Res.Skip =>
            loop(blocks.tail, scriptImports, lastImports, wrapperIndex + 1, perBlockMetadata)

        }
      }
    }
    // wrapperIndex starts off as 1, so that consecutive wrappers can be named
    // Wrapper, Wrapper2, Wrapper3, Wrapper4, ...
    try {

      for (res <- loop(blocks, startingImports, Imports(), wrapperIndex = 1, List()))
        // We build up `blockInfo` backwards, since it's a `List`, so reverse it
        // before giving it to the outside world
        yield ScriptOutput.Metadata(res.blockInfo.reverse)
    } finally scriptImportCallback = outerScriptImportCallback
  }

  def loadIvy(coordinates: Dependency*) = synchronized {
    dependencyLoader.load(
      coordinates,
      repositories(),
      resolutionHooks.toSeq
    )
  }

  private def addRepository(repository: Repository): Unit = synchronized {
    val current = repositories()
    repositories.update(current :+ repository)
  }

  abstract class DefaultLoadJar extends LoadJar {
    def handleClasspath(jar: java.net.URL): Unit

    def cp(jar: java.nio.file.Path): Unit = {
      handleClasspath(os.Path(jar, wd).toNIO.toUri.toURL)
    }
    def cp(jars: Seq[java.nio.file.Path]): Unit = {
      jars.map(os.Path(_, wd).toNIO.toUri.toURL).foreach(handleClasspath)
    }
    def cp(jar: java.net.URL): Unit = {
      handleClasspath(jar)
    }
    def ivy(coordinates: Dependency*): Unit = {
      loadIvy(coordinates: _*) match {
        case Left(failureMsg) =>
          throw new Exception(failureMsg)
        case Right(loaded) =>
          loaded
            .map(_.toURI.toURL)
            .foreach(handleClasspath)

      }
    }
  }

  lazy val interpApi: InterpAPI = new InterpAPI { outer =>
    val colors = parameters.colors

    def watch(p: java.nio.file.Path) = interp.watch(os.Path(p, wd))
    def watchValue[T](v: => T): T = { interp.watchValue(v); v }

    val beforeExitHooks = interp.beforeExitHooks
    def addPostInterruptHook(name: String, hook: () => Unit) =
      interp.addPostInterruptHook(name, hook)
    def removePostInterruptHook(name: String) =
      interp.removePostInterruptHook(name)
    def postInterruptHooks() =
      interp.postInterruptHooks()
    def addExecuteHook(name: String, hook: String => Option[String]) =
      interp.addExecuteHook(name, hook)
    def removeExecuteHook(name: String) =
      interp.removeExecuteHook(name)
    def executeHooks() =
      interp.executeHooks()

    def usedEarlierDefinitions = frameUsedEarlierDefinitions

    def scalacOptions = userScalacOptions
    def addScalacOptions(options: String*) = interp.addScalacOptions(options)

    val repositories = interp.repositories
    val resolutionHooks = interp.resolutionHooks

    object load extends DefaultLoadJar with InterpLoad {

      def handleClasspath(jar: java.net.URL) = headFrame.addClasspath(Seq(jar))

      def module(file0: java.nio.file.Path) = {
        val file = os.Path(file0, wd)
        interp.watch(file)
        val (pkg, wrapper) = ammonite.util.Util.pathToPackageWrapper(
          Seq(Name("dummy")),
          (file relativeTo wd).toNIO
        )
        processModule(
          normalizeNewlines(os.read(file)),
          CodeSource(
            wrapper,
            pkg,
            Seq(Name("ammonite"), Name("$file")),
            Some((wd / "Main.sc").toNIO)
          ),
          autoImport = true,
          extraCode = "",
          hardcoded = false
        ) match {
          case Res.Failure(s) => throw new CompilationError(s)
          case Res.Exception(t, s) => throw t
          case x => // println(x)
        }
      }

      object plugin extends DefaultLoadJar {
        def handleClasspath(jar: java.net.URL) = headFrame.addPluginClasspath(Seq(jar))
      }

    }

    def scalaVersion = ScalaVersion(interp.scalaVersion)

    def _compilerManager = interp.compilerManager
  }

}

object Interpreter {

  /**
   * @param wrapperNamePrefix
   *   Name to be used as a prefix for source file and classes wrapping user code, that ends in
   *   compilation errors or stack traces in particular
   * @param frameOutputs
   *   If non-empty, the sources and byte code of the code compiled in each frame get written
   *   there
   * @param directiveHooks
   *   Hooks handling the using directives (`//> using …`) of commands and scripts, by
   *   directive key, or key prefix like `spark.*` (see [[DirectiveHook.find]]). If empty,
   *   directives are left alone (they're just comments for the compiler).
   * @param scriptReaders
   *   Readers of the scripts that `import $file`, `import $exec` and `//> using script` can
   *   load, by file extension, by order of preference when extensions are omitted (see
   *   [[ScriptReader]])
   * @param beforeRun
   *   Called right before the wrapper class of a REPL command is loaded and run, from the
   *   thread running it, with the name of that wrapper class (like `cmd3`) and the full names
   *   of the classes the command was compiled to. Used by the debugger, to set breakpoints.
   */
  case class Parameters(
      printer: Printer = Printer(
        System.out,
        System.err,
        System.out,
        System.err.println,
        System.err.println,
        System.err.println
      ),
      storage: Storage = Storage.InMemory(),
      wd: os.Path = os.pwd,
      colors: Ref[Colors] = Ref(Colors.Default),
      verboseOutput: Boolean = true,
      initialClassLoader: ClassLoader = null,
      importHooks: Map[Seq[String], ImportHook] = ImportHook.defaults,
      directiveHooks: Map[String, DirectiveHook] = DirectiveHook.defaults,
      scriptReaders: Seq[(String, ScriptReader)] = ScriptReader.defaults,
      alreadyLoadedDependencies: Seq[Dependency] = Nil,
      classPathWhitelist: Set[Seq[String]] = Set.empty,
      wrapperNamePrefix: String = "cmd",
      warnings: Boolean = false,
      pkgName: Seq[Name] = Seq(Name("ammonite"), Name("$sess")),
      frameOutputs: Option[FrameOutputs] = None,
      extraScalacOptions: Seq[String] = Nil,
      beforeRun: (String, Seq[String]) => Unit = (_, _) => ()
  )

  val predefImports = Imports(
    ImportData("ammonite.interp.api.InterpBridge.value.exit"),
    ImportData("ammonite.interp.api.InterpBridge.value.scalaVersion"),
    ImportData(
      "ammonite.interp.api.IvyConstructor.{ArtifactIdExt, GroupIdExt}",
      importType = ImportData.Type
    ),
    ImportData("""ammonite.compiler.CompilerExtensions.{
      CompilerInterpAPIExtensions,
      CompilerReplAPIExtensions
    }"""),
    ImportData("mainargs.{arg, main}"),
    ImportData("ammonite.repl.ReplBridge.value.codeColorsImplicit")
  )

  val SheBang = "#!"
  val SheBangEndPattern = Pattern.compile(s"""((?m)^!#.*)$newLine""")

  /**
   * This gives our cache tags for compile caching. The cache tags are a hash
   * of classpath, previous commands (in-same-script), and the block-code.
   * Previous commands are hashed in the wrapper names, which are contained
   * in imports, so we don't need to pass them explicitly.
   */
  def cacheTag(classpathHash: Array[Byte]): String = {
    val bytes = ammonite.util.Util.md5Hash(Iterator(
      classpathHash
    ))
    bytes.map("%02x".format(_)).mkString
  }

  def skipSheBangLine(code: String) = {
    val newLineLength = newLine.length

    /**
     * the skipMultipleLines function is necessary to support the parsing of
     * multiple shebang lines. The NixOs nix-shell normally uses 2+ shebang lines.
     */
    def skipMultipleLines(ind: Int = 0): Int = {
      val index = code.indexOf('\n', ind)
      if (code.substring(index + 1).startsWith(SheBang))
        skipMultipleLines(ind + index + 1)
      else index - (newLineLength - 1)
    }

    if (code.startsWith(SheBang)) {
      val matcher = SheBangEndPattern matcher code
      val shebangEnd = if (matcher.find) matcher.end else skipMultipleLines()
      val numberOfStrippedLines = newLine.r.findAllMatchIn(code.substring(0, shebangEnd)).length
      (newLine * numberOfStrippedLines) + code.substring(shebangEnd)
    } else
      code
  }

  def indexWrapperName(wrapperName: Name, wrapperIndex: Int): Name = {
    Name(wrapperName.raw + (if (wrapperIndex == 1) "" else "_" + wrapperIndex))
  }

  /**
   * Name of the wrapper exposing what all the blocks of a script define, for scripts made of
   * several blocks (see `Interpreter.loadExportsWrapper`)
   */
  def exportsWrapperName(wrapperName: Name): Name =
    Name(wrapperName.raw + "$all")

  def initPrinters(
      colors0: Colors,
      output: OutputStream,
      error: OutputStream,
      verboseOutput: Boolean
  ) = {
    val colors = Ref[Colors](colors0)
    val printStream = new PrintStream(output, true)
    val errorPrintStream = new PrintStream(error, true)

    def printlnWithColor(stream: PrintStream, color: fansi.Attrs, s: String) = {
      stream.println(color(s).render)
    }

    val printer = Printer(
      printStream,
      errorPrintStream,
      printStream,
      printlnWithColor(errorPrintStream, colors().warning(), _),
      printlnWithColor(errorPrintStream, colors().error(), _),
      s => if (verboseOutput) printlnWithColor(errorPrintStream, colors().info(), s)
    )
    (colors, printer)
  }

}
