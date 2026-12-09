package ammonite.repl

import java.io.{InputStream, InputStreamReader, OutputStream}

import ammonite.repl.api.{FrontEnd, History, ReplLoad}
import ammonite.runtime._
import ammonite.terminal.Filter
import ammonite.util.Util.{newLine, normalizeNewlines}
import ammonite.util._
import ammonite.compiler.iface.{CodeWrapper, CompilerBuilder, Parser}
import ammonite.interp.{CellMagics, Interpreter}
import ammonite.repl.bsp.{ReplBspServer, ReplBspSession}
import ammonite.repl.debugger.ReplDebugger
import coursierapi.Dependency

import scala.annotation.tailrec

class Repl(
    input: InputStream,
    output: OutputStream,
    error: OutputStream,
    storage: Storage,
    baseImports: Imports,
    basePredefs: Seq[PredefInfo],
    customPredefs: Seq[PredefInfo],
    wd: os.Path,
    welcomeBanner: Option[String],
    initialColors: Colors = Colors.Default,
    replCodeWrapper: CodeWrapper,
    scriptCodeWrapper: CodeWrapper,
    alreadyLoadedDependencies: Seq[Dependency],
    importHooks: Map[Seq[String], ImportHook],
    compilerBuilder: CompilerBuilder,
    parser: Parser,
    val initialClassLoader: ClassLoader =
      classOf[ammonite.repl.api.ReplAPI].getClassLoader,
    classPathWhitelist: Set[Seq[String]],
    warnings: Boolean,
    sessionDirectory: Option[os.Path] = None,
    semanticDbs: Boolean = false,
    bspSocket: Option[String] = None,
    scalacOptions: Seq[String] = Nil,
    debugger: Boolean = false
) { repl =>

  require(
    sessionDirectory.nonEmpty || (!semanticDbs && bspSocket.isEmpty),
    "A session directory is required to generate SemanticDB files or to start a BSP server"
  )

  val prompt = Ref("@ ")

  /**
   * Also accepts cell magic commands, like `%%python` ones, and the debugger commands, like
   * `:break 3`, if the debugger is enabled
   */
  private val frontEndParser = {
    val parser0 = new CellMagics.CellMagicParser(parser)
    if (debugger) new ReplDebugger.CommandsParser(parser0)
    else parser0
  }

  val frontEnd = Ref[FrontEnd](
    if (scala.util.Properties.isWin)
      new ammonite.repl.FrontEnds.JLineWindows(frontEndParser)
    else
      AmmoniteFrontEnd(frontEndParser, Filter.empty)
  )

  var lastException: Throwable = null

  var history = new History(Vector())

  val (colors, printer) =
    Interpreter.initPrinters(initialColors, output, error, true)

  val frames = Ref(List(ammonite.runtime.Frame.createInitial(initialClassLoader)))

  /** Where the sources and byte code of each frame get written, if we were asked to */
  val frameOutputs = sessionDirectory.orElse {
    // the debugger reads the byte code and the sources of commands from there
    if (debugger) {
      val dir = os.temp.dir(prefix = "ammonite-session", deleteOnExit = false)
      Runtime.getRuntime.addShutdownHook(new Thread("ammonite-session-cleanup") {
        override def run(): Unit = os.remove.all(dir)
      })
      Some(dir)
    } else None
  }.map { dir =>
    new FrameOutputs(
      dir,
      semanticDbs = semanticDbs,
      // BSP clients want SemanticDB files to refer to the sources we report, the .sc files
      mapSemanticDbsToSources = bspSocket.nonEmpty
    )
  }
  for (outputs <- frameOutputs; frame <- frames())
    outputs.register(frame)

  /**
   * The current line number of the REPL, used to make sure every snippet
   * evaluated can have a distinct name that doesn't collide.
   */
  var currentLine = 0

  val sess0 = new SessionApiImpl(frames)

  def imports = frames().head.imports
  def fullImports = interp.predefImports ++ imports

  def usedEarlierDefinitions = frames().head.usedEarlierDefinitions

  val interpParams = Interpreter.Parameters(
    printer = printer,
    storage = storage,
    wd = wd,
    colors = colors,
    verboseOutput = true,
    initialClassLoader = initialClassLoader,
    importHooks = importHooks,
    classPathWhitelist = classPathWhitelist,
    alreadyLoadedDependencies = alreadyLoadedDependencies,
    warnings = warnings,
    frameOutputs = frameOutputs,
    extraScalacOptions = scalacOptions,
    beforeRun = (wrapperName, classNames) =>
      for (d <- replDebugger) d.beforeRun(wrapperName, classNames)
  )
  val interp = new Interpreter(
    compilerBuilder,
    () => parser,
    getFrame = () => frames().head,
    createFrame = () => {
      val f = sess0.childFrame(frames().head)
      frames() = f :: frames()
      frameOutputs.foreach(_.register(f))
      f
    },
    replCodeWrapper = replCodeWrapper,
    scriptCodeWrapper = scriptCodeWrapper,
    parameters = interpParams
  )

  /** The debugger of the REPL, if it's enabled */
  lazy val replDebugger: Option[ReplDebugger] =
    if (debugger)
      for (outputs <- frameOutputs) yield new ReplDebugger(
        () => frames(),
        outputs,
        interpParams.pkgName.map(_.encoded),
        compilerBuilder.scalaVersion,
        ammonite.Constants.version,
        () => interp.repositories(),
        () => interp.scalacOptions,
        initialClassLoader,
        printer.outStream,
        colors,
        (prompt, history) =>
          frontEnd().readCommand(prompt, input, reader, output, colors(), history),
        () =>
          if (currentLine > 0) Some(interpParams.wrapperNamePrefix + (currentLine - 1))
          else None,
        ammonite.debugger.Logger.stderr(
          Option(System.getenv("AMMONITE_DEBUGGER_LOG_LEVEL"))
            .flatMap(s => scala.util.Try(s.trim.toInt).toOption)
            .getOrElse(2)
        )
      )
    else None

  val bridges = Seq(
    (
      "ammonite.repl.ReplBridge",
      "repl",
      new ReplApiImpl {
        def printer = repl.printer
        val colors = repl.colors
        def sess = repl.sess0
        override def debugger = replDebugger.fold(super.debugger)(_.api)
        val prompt = repl.prompt
        val frontEnd = repl.frontEnd

        def lastException = repl.lastException
        def fullHistory = storage.fullHistory()
        def history = repl.history
        def newCompiler() = interp.compilerManager.init(force = true)
        def fullImports = repl.fullImports
        def imports = repl.imports
        def usedEarlierDefinitions = repl.usedEarlierDefinitions
        def width = frontEnd().width
        def height = frontEnd().height

        object load extends ReplLoad with (String => Unit) {

          def apply(line: String) = {
            interp.processExec(line, currentLine, () => currentLine += 1) match {
              case Res.Failure(s) => throw new CompilationError(s)
              case Res.Exception(t, s) => throw t
              case _ =>
            }
          }

          def exec(file0: java.nio.file.Path): Unit = {
            val file = os.Path(file0, wd)
            interp.watch(file)
            apply(normalizeNewlines(os.read(file)))
          }
        }

        def _compilerManager = interp.compilerManager
      }
    ),
    (
      "ammonite.repl.api.FrontEndBridge",
      "frontEnd",
      new FrontEndAPIImpl {
        def parser = repl.parser
      }
    )
  )

  def initializePredef() = {
    val imports =
      if (replDebugger.isEmpty) baseImports
      else baseImports ++ Imports(ImportData("ammonite.repl.api.DebuggerAPI.breakpoint"))
    interp.initializePredef(basePredefs, customPredefs, bridges, imports)
  }

  /**
   * Starts a BSP server exposing this session, if we were asked to
   *
   * The returned server should be closed once the REPL exits.
   */
  def startBspServer(): Option[ReplBspServer] =
    for {
      socket <- bspSocket
      outputs <- frameOutputs
    } yield {
      if (Util.javaMajorVersion < 17)
        throw new Exception(
          s"The BSP server requires Java 17 or later (current Java version: ${Util.javaMajorVersion})"
        )
      val session = new ReplBspSession(
        () => sess0.liveFrames,
        outputs,
        interp.scalaVersion,
        () => interp.scalacOptions ++ interp.bspSemanticDbOptions,
        Classpath.classpath(initialClassLoader)
      )
      val server = ReplBspServer.start(socket, session, printer.error)
      printer.info(s"BSP server listening on ${server.socketPath}")
      server
    }

  def warmup() = {
    // An arbitrary input, randomized to make sure it doesn't get cached or
    // anything anywhere (though it shouldn't since it's processed as a line).
    //
    // Should exercise the main code paths that the Ammonite REPL uses, and
    // can be run asynchronously while the user is typing their first command
    // to make sure their command reaches an already-warm command when submitted.
    //
    // Otherwise, this isn't a particularly complex chunk of code and shouldn't
    // make the minimum first-compilation time significantly longer than just
    // running the user code directly. Could be made longer to better warm more
    // code paths, but then the fixed overhead gets larger so not really worth it
    val code = s"""val array = Seq.tabulate(10)(_*2).toArray.max"""
    val stmts = parser.split(code).get.toOption.get
    interp.processLine(code, stmts, 9999999, silent = true, () => () /*donothing*/ )
  }

  sess0.save()
  interp.createFrame()

  val reader = new InputStreamReader(input)

  def action() = for {
    _ <- Catching {
      case Ex(e: ThreadDeath) =>
        Thread.interrupted()
        Res.Failure("Interrupted!")

      case ex => Res.Exception(ex, "")
    }
    // workaround to wildcard imports breaking code completion, see
    // https://github.com/com-lihaoyi/Ammonite/issues/1009
    importsForCompletion = Imports(fullImports.value.filter(_.fromName.raw != "package"))
    _ <- Signaller("INT") {
      // Put a fake `ThreadDeath` error in `lastException`, because `Thread#stop`
      // raises an error with the stack trace of *this interrupt thread*, rather
      // than the stack trace of *the mainThread*
      lastException = new ThreadDeath()
      lastException.setStackTrace(Repl.truncateStackTrace(interp.mainThread.getStackTrace))
      try Repl.stopThread(interp.mainThread)
      finally interp.runPostInterruptHooks()
    }
    (code, stmts) <- frontEnd().action(
      input,
      reader,
      output,
      colors().prompt()(prompt()).render,
      colors(),
      (pos, code) =>
        // the compiler only sees directives as comments, so we complete them ourselves
        interp.completeUsingDirective(code, pos) match {
          case Some((from, completions)) => (from, completions, Nil)
          case None => interp.compilerManager.complete(pos, importsForCompletion.toString, code)
        },
      storage.fullHistory(),
      addHistory = (code) =>
        if (code != "") {
          storage.fullHistory() = storage.fullHistory() :+ code
          history = history :+ code
        }
    )
    out <- {
      if (replDebugger.nonEmpty && ReplDebugger.isCommand(code)) {
        replDebugger.foreach(_.replCommand(code))
        Res.Success(Evaluated(Nil, Imports()))
      } else
        try interp.processCommand(code, stmts, currentLine, false, () => currentLine += 1)
        finally replDebugger.foreach(_.afterRun())
    }
  } yield {
    printer.outStream.println()
    out
  }

  def run(): Any = {
    welcomeBanner
      .map(_.replace("%SCALA_VERSION%", compilerBuilder.scalaVersion))
      .foreach(printer.outStream.println)
    @tailrec def loop(): Any = {
      val actionResult = action()
      // If the code we ran was interrupted with Thread.interrupt (see Repl.stopThread),
      // and didn't check for it, the interrupt flag of the thread is still set. We clear it,
      // so that it doesn't break what runs next on this thread.
      Thread.interrupted()
      Repl.handleOutput(interp, actionResult)
      Repl.handleRes(
        actionResult,
        printer.info,
        printer.error,
        lastException = _,
        colors()
      ) match {
        case None =>
          printer.outStream.println()
          loop()
        case Some(value) => value
      }
    }
    loop()
  }

  def beforeExit(exitValue: Any): Any = {
    Function.chain(interp.beforeExitHooks)(exitValue)
  }
}

object Repl {

  /**
   * Stops a thread with `Thread.stop`, or with `Thread.interrupt` on JDKs where
   * `Thread.stop` isn't supported anymore (Java >= 20)
   */
  def stopThread(thread: Thread): Unit =
    try thread.stop()
    catch {
      case _: UnsupportedOperationException =>
        thread.interrupt()
    }

  def handleOutput(interp: Interpreter, res: Res[Evaluated]): Unit = {
    res match {
      case Res.Skip => // do nothing
      case Res.Exit(value) => interp.compilerManager.shutdownPressy()
      case Res.Success(ev) =>
        interp.handleImports(ev.imports)
        if (interp.headFrame.frozen)
          interp.createFrame()
      case _ => ()
    }
  }
  def handleRes(
      res: Res[Any],
      printInfo: String => Unit,
      printError: String => Unit,
      setLastException: Throwable => Unit,
      colors: Colors
  ): Option[Any] = {
    res match {
      case Res.Exit(value) =>
        printInfo("Bye!")
        Some(value)
      case Res.Failure(msg) =>
        printError(msg)
        None
      case Res.Exception(ex, msg) =>
        setLastException(ex)
        printError(
          Repl.showException(ex, colors.error(), fansi.Attr.Reset, colors.literal())
        )
        printError(msg)
        None
      case _ =>
        None
    }
  }
  def highlightFrame(
      f: StackTraceElement,
      error: fansi.Attrs,
      highlightError: fansi.Attrs,
      source: fansi.Attrs
  ) = {
    val src =
      if (f.isNativeMethod) source("Native Method")
      else if (f.getFileName == null) source("Unknown Source")
      else {
        val lineSuffix =
          if (f.getLineNumber == -1) fansi.Str("")
          else error(":") ++ source(f.getLineNumber.toString)

        source(f.getFileName) ++ lineSuffix
      }

    val classNameParts = f.getClassName.split('.').toSeq
    val prefix = classNameParts.init
    val clsName = classNameParts.last
    val prefixString = prefix.map(_ + '.').mkString("")
    val clsNameString = clsName // .replace("$", error("$"))
    val method =
      error(prefixString) ++ highlightError(clsNameString) ++ error(".") ++
        highlightError(f.getMethodName)

    fansi.Str(s"  ") ++ method ++ "(" ++ src ++ ")"
  }
  val cutoff = Set("$main", "evaluatorRunPrinter")
  def truncateStackTrace(x: Array[StackTraceElement]) = {
    x.takeWhile(x => !cutoff(x.getMethodName))
  }

  def showException(
      ex: Throwable,
      error: fansi.Attrs,
      highlightError: fansi.Attrs,
      source: fansi.Attrs
  ) = {

    val traces = Ex.unapplySeq(ex).get.map { exception =>
      val frames = truncateStackTrace(exception.getStackTrace)
        .map(highlightFrame(_, error, highlightError, source).toString)
      // no empty line for the exceptions that have no stack trace, like the ones that
      // execute hooks throw to report errors in non-Scala code
      error((exception.toString +: frames).mkString(newLine))
    }
    traces.mkString(newLine)
  }

  def getClassPathWhitelist(thin: Boolean): Set[Seq[String]] = {
    if (!thin) Set.empty
    else {
      os.read
        .lines(os.resource / "ammonite-api-whitelist.txt")
        .map(_.split('/').toSeq)
        .toSet
    }
  }
}
