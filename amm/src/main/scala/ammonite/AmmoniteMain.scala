package ammonite

import java.io.{InputStream, OutputStream, PrintStream}

import ammonite.compiler.DefaultCodeWrapper
import ammonite.compiler.iface.CompilerBuilder
import ammonite.interp.PredefInitialization
import ammonite.main._
import ammonite.util.Util.newLine
import ammonite.util._

import scala.concurrent.Await
import scala.concurrent.duration.Duration

object AmmoniteMain {

  /**
   * The command-line entry point, which does all the argument parsing before
   * delegating to [[Main.run]]
   */
  def main(args0: Array[String]): Unit = {
    // set proxy properties from env
    // Not in `main0`, since `main0` should be able to be run as part of the
    // test suite without mangling the global properties of the JVM process
    ProxyFromEnv.setPropProxyFromEnv()

    // The debugger needs a JDWP agent, which can only be loaded when the JVM starts
    val restartForDebugger =
      args0.contains("--debugger") &&
        Config.parser.constructEither(args0.toList).toOption.exists(_.repl.debugger.value) &&
        ammonite.util.Util.javaMajorVersion >= 11 &&
        DebuggerRestart.needed() &&
        !DebuggerRestart.alreadyRestarted()
    if (restartForDebugger)
      sys.exit(DebuggerRestart.run(args0.toSeq))

    val success = main0(args0.toList, System.in, System.out, System.err)
    if (success) sys.exit(0)
    else sys.exit(1)
  }

  /**
   * The logic of [[main]], in a form that doesn't call `sys.exit` and thus
   * can be unit tested without spinning up lots of separate, expensive
   * processes
   */
  def main0(
      args: List[String],
      stdIn: InputStream,
      stdOut: OutputStream,
      stdErr: OutputStream
  ): Boolean = {
    val printErr = new PrintStream(stdErr)
    val printOut = new PrintStream(stdOut)

    val customName = s"Ammonite REPL & Script-Runner, ${ammonite.Constants.version}"
    val customDoc = "usage: amm [ammonite-options] [script-file [script-options]]"
    Config.parser.constructEither(args, customName = customName, customDoc = customDoc) match {
      case Left(msg) =>
        printErr.println(msg)
        false
      case Right(cliConfig) =>
        if (cliConfig.core.showVersion.value) {
          printOut.println(customName)
          true
        } else {

          val runner = new MainRunner(
            cliConfig,
            printOut,
            printErr,
            stdIn,
            stdOut,
            stdErr,
            os.pwd
          )

          if (cliConfig.repl.noRemoteLogging.value) {
            val msg = "Option --no-remote-logging is deprecated (remote logging has been removed)"
            runner.printInfo(msg)
          }

          val isRepl = cliConfig.core.code.isEmpty && cliConfig.rest.value.isEmpty
          val debuggerError =
            if (!cliConfig.repl.debugger.value) None
            else if (!isRepl) Some("--debugger is only supported when running the REPL")
            else if (ammonite.util.Util.javaMajorVersion < 11)
              Some("--debugger requires Java 11 or later")
            else if (DebuggerRestart.needed())
              Some(
                "--debugger requires the JVM to run with a JDWP agent, started with " +
                  ammonite.debugger.Jdwp.javaOptions.mkString(" ")
              )
            else if (!ammonite.debugger.DebugAdapter.jdiAvailable)
              Some("--debugger requires JDI, that's not available (not running on a JDK?)")
            else None
          val sessionError = Seq(
            "--bsp-socket" -> cliConfig.repl.bspSocket.nonEmpty,
            "--semanticdb" -> cliConfig.repl.semanticDb.value
          ).collectFirst {
            case (option, true) if !isRepl =>
              s"$option is only supported when running the REPL"
            case (option, true) if cliConfig.repl.sessionDirectory.isEmpty =>
              s"$option requires --session-directory"
          }.orElse(debuggerError)

          (cliConfig.core.code, cliConfig.rest.value.toList) match {
            case _ if sessionError.nonEmpty =>
              runner.printError(sessionError.get)
              false

            case (Some(code), Nil) =>
              runner.runCode(code)

            case (Some(_), extra) =>
              runner.printError(
                "Unexpected argument(s) after --code: " + extra.mkString(" ")
              )
              false

            case (None, Nil) =>
              runner.printInfo("Loading...")
              runner.runRepl()
              true

            case (None, head :: rest) if head.startsWith("-") =>
              val failureMsg =
                "Unknown Ammonite option: " + head + Util.newLine +
                  "Use --help to list possible options"

              runner.printError(failureMsg)
              false

            case (None, head :: rest) =>
              val success = runner.runScript(os.Path(head, os.pwd), rest)
              success
          }
        }
    }
  }

}
