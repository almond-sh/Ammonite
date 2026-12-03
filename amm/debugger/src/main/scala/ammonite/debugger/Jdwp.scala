package ammonite.debugger

import java.lang.management.ManagementFactory
import java.util.Properties

import scala.jdk.CollectionConverters._
import scala.util.Try

/** The JDWP agent the JVM of a session runs with, that the debugger attaches to */
object Jdwp {

  /**
   * Whether the debugger should be enabled when not told otherwise: on Java 17 to 23
   *
   * From Java 24, the JDWP agent can only start listening on demand via `onthrow` (see
   * [[javaOptions]]), that slows down exceptions until it does, so we leave it to users to opt in.
   */
  def enabledByDefault: Boolean =
    javaMajorVersion >= 17 && javaMajorVersion < 24

  private def javaMajorVersion: Int = {
    val v = sys.props.getOrElse("java.specification.version", "1.8")
    Try(v.stripPrefix("1.").takeWhile(_.isDigit).toInt).getOrElse(8)
  }

  /**
   * JVM options running a session with a JDWP agent, that listens on a random port of the
   * loopback interface, that [[listenerAddress]] can read back
   *
   * From Java 9, the agent only starts listening when [[ensureListening]] is called, rather than
   * when the JVM starts, so that the port is only open while a debugger gets attached: once a
   * debugger is connected, the agent stops listening (any local user could connect to it, JDWP has
   * no authentication).
   *
   * Up to Java 23, this relies on `onjcmd=y`. JDK 24 removed it (its JDWP agent refuses to start
   * with it), so from Java 24, this relies on `onthrow`, that delays the initialization of the
   * agent until an exception of a given class is thrown. Until then, throwing exceptions is slower
   * (the agent checks the class of every exception thrown). `onthrow` requires `launch`, a command
   * the agent runs once initialized, that we don't need, so we pass one that does nothing.
   */
  def javaOptions: Seq[String] =
    javaOptions(javaMajorVersion, scala.util.Properties.isWin)

  /** Same as [[javaOptions]], for a JVM of the passed Java version */
  def javaOptions(javaMajorVersion: Int, isWindows: Boolean): Seq[String] =
    if (javaMajorVersion >= 24) {
      val launch = if (isWindows) "cmd.exe /c rem" else "true"
      Seq(
        "-agentlib:jdwp=transport=dt_socket,server=y,suspend=n,address=127.0.0.1:0,quiet=y," +
          s"onthrow=${classOf[StartListening].getName},launch=$launch",
        // to read the address the agent listens on
        "--add-exports=java.base/jdk.internal.vm=ALL-UNNAMED"
      )
    } else if (javaMajorVersion >= 9)
      Seq(
        "-agentlib:jdwp=transport=dt_socket,server=y,suspend=n,address=127.0.0.1:0,quiet=y,onjcmd=y",
        // to read the address the agent listens on
        "--add-exports=java.base/jdk.internal.vm=ALL-UNNAMED",
        // to start the agent, see startViaCommand
        "--add-opens=jdk.management/com.sun.management.internal=ALL-UNNAMED"
      )
    else
      Seq("-agentlib:jdwp=transport=dt_socket,server=y,suspend=n,address=127.0.0.1:0,quiet=y")

  private def jdwpArgs: List[String] =
    Try(ManagementFactory.getRuntimeMXBean.getInputArguments.asScala.toList)
      .toOption
      .toList
      .flatten
      .filter(arg => arg.startsWith("-agentlib:jdwp=") || arg.startsWith("-Xrunjdwp:"))

  /** The options of a JDWP agent argument, like `server=y` or `address=…` */
  private[debugger] def agentOptions(arg: String): List[String] = {
    val options =
      if (arg.startsWith("-agentlib:jdwp=")) arg.stripPrefix("-agentlib:jdwp=")
      else if (arg.startsWith("-Xrunjdwp:")) arg.stripPrefix("-Xrunjdwp:")
      else ""
    options.split(',').toList.filter(_.nonEmpty)
  }

  /** Whether the current JVM runs with a JDWP agent */
  def agentLoaded(): Boolean =
    jdwpArgs.nonEmpty

  /**
   * Makes the JDWP agent start listening if it doesn't yet, and returns the address it listens on
   *
   * The address is only available until a debugger connects.
   */
  def ensureListening(): Either[String, (String, Int)] = {
    def fromAgent = agentListenerAddress().flatMap(parseAddress)
    fromAgent match {
      case Some(addr) => Right(addr)
      case None if startsOnCommand =>
        startViaCommand().flatMap { _ =>
          fromAgent.toRight("JDWP agent started, but its address couldn't be read")
        }
      case None if startsOnThrow =>
        try throw new StartListening
        catch {
          case _: StartListening =>
        }
        fromAgent.toRight("JDWP agent should have started, but its address couldn't be read")
      case None =>
        commandLineAddress().flatMap(parseAddress)
          .toRight("Could not get the address of the JDWP agent")
    }
  }

  private def startsOnCommand: Boolean =
    jdwpArgs.exists(agentOptions(_).contains("onjcmd=y"))

  private def startsOnThrow: Boolean =
    jdwpArgs.exists(agentOptions(_).contains(s"onthrow=${classOf[StartListening].getName}"))

  /**
   * Runs the `VM.start_java_debugging` diagnostic command, like `jcmd <pid>
   * VM.start_java_debugging` does, for agents running with `onjcmd=y`
   *
   * That command is hidden, so the DiagnosticCommand MBean doesn't offer it, but the method of its
   * implementation running commands accepts it.
   */
  private def startViaCommand(): Either[String, Unit] =
    Try {
      val implClass = Class.forName("com.sun.management.internal.DiagnosticCommandImpl")
      val getter = implClass.getDeclaredMethod("getDiagnosticCommandMBean")
      getter.setAccessible(true)
      val impl = getter.invoke(null)
      val exec = implClass.getDeclaredMethod("executeDiagnosticCommand", classOf[String])
      exec.setAccessible(true)
      exec.invoke(impl, "VM.start_java_debugging").asInstanceOf[String]
    }.toEither.left.map(e => s"Error starting the JDWP agent: $e").flatMap { output =>
      if (output != null && output.contains("Debugging has been started")) Right(())
      else Left(s"Could not start the JDWP agent: $output")
    }

  /** The address the JDWP agent of the current JVM listens on, if it runs with one */
  def listenerAddress(): Option[(String, Int)] =
    agentListenerAddress()
      .orElse(commandLineAddress())
      .flatMap(parseAddress)

  // The agent records the address it actually listens on (with the port it picked if it was
  // asked to pick one) in the agent properties
  private def agentListenerAddress(): Option[String] = {
    val classNames = Seq("jdk.internal.vm.VMSupport", "sun.misc.VMSupport")
    classNames.iterator
      .flatMap { name =>
        Try {
          val cls = Class.forName(name)
          val props = cls.getMethod("getAgentProperties").invoke(null).asInstanceOf[Properties]
          Option(props.getProperty("sun.jdwp.listenerAddress"))
        }.toOption.flatten.iterator
      }
      .find(_.nonEmpty)
  }

  // Fallback, if the agent properties can't be read: the address passed on the command line,
  // if it has a non-zero port
  private def commandLineAddress(): Option[String] =
    jdwpArgs
      .flatMap(agentOptions)
      .collectFirst {
        case opt if opt.startsWith("address=") => opt.stripPrefix("address=")
      }
      .filter(addr => !addr.endsWith(":0") && addr != "0")

  private[debugger] def parseAddress(address0: String): Option[(String, Int)] = {
    // the agent property looks like "dt_socket:41234"
    val address = address0.stripPrefix("dt_socket:")
    val idx = address.lastIndexOf(':')
    val (host, port) =
      if (idx < 0) ("127.0.0.1", address)
      else (address.take(idx), address.drop(idx + 1))
    // the agent listens on all interfaces with these, we connect to it via the loopback one
    val host0 =
      if (host.isEmpty || host == "*" || host == "0.0.0.0") "127.0.0.1"
      else if (host == "::" || host == "[::]") "::1"
      else host
    Try(port.toInt).toOption.filter(p => p > 0 && p <= 65535).map((host0, _))
  }
}
