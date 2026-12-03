package ammonite.debugger

import java.io.{BufferedReader, File, InputStreamReader}
import java.net.Socket
import java.nio.charset.StandardCharsets
import java.nio.file.Paths

import utest._

import scala.util.Try

/** Run in a JVM started with [[Jdwp.javaOptions]] by [[JdwpTests]] */
object JdwpTestMain {
  def main(args: Array[String]): Unit = {
    println(s"loaded ${Jdwp.agentLoaded()}")
    println(s"before ${Jdwp.listenerAddress().map { case (h, p) => s"$h:$p" }.getOrElse("none")}")
    Jdwp.ensureListening() match {
      case Right((host, port)) => println(s"listening $host:$port")
      case Left(err) => println(s"error $err")
    }
    // wait for the test to connect
    System.in.read()
  }
}

object JdwpTests extends TestSuite {

  private def javaMajorVersion =
    Try(sys.props("java.specification.version").stripPrefix("1.").takeWhile(_.isDigit).toInt)
      .getOrElse(8)

  private def classPath: String = {
    // the Scala 3 library, and scala-collection-compat (that has CollectionConverters on 2.12)
    val extra: Seq[Class[_]] =
      Seq("scala.runtime.Scala3RunTime", "scala.jdk.CollectionConverters$")
        .map(name => Try(Class.forName(name)).toOption)
        .collect { case Some(c) => c }
    val classes: Seq[Class[_]] =
      Seq[Class[_]](Jdwp.getClass, JdwpTestMain.getClass, classOf[Option[_]]) ++ extra
    classes
      .map(c => Paths.get(c.getProtectionDomain.getCodeSource.getLocation.toURI).toString)
      .distinct
      .mkString(File.pathSeparator)
  }

  val tests = Tests {
    test("agentOptions") {
      assert(
        Jdwp.agentOptions("-agentlib:jdwp=onjcmd=y,address=127.0.0.1:0") ==
          List("onjcmd=y", "address=127.0.0.1:0")
      )
      assert(
        Jdwp.agentOptions("-Xrunjdwp:address=1234,server=y") == List("address=1234", "server=y")
      )
    }

    test("parseAddress") {
      assert(Jdwp.parseAddress("dt_socket:41234") == Some(("127.0.0.1", 41234)))
      assert(Jdwp.parseAddress("0.0.0.0:41234") == Some(("127.0.0.1", 41234)))
      assert(Jdwp.parseAddress("localhost:70000").isEmpty)
    }

    test("javaOptions") {
      val onjcmd = Jdwp.javaOptions(21, isWindows = false)
      assert(onjcmd.head.split(',').contains("onjcmd=y"))
      for (v <- Seq(24, 25, 26)) {
        val agent = Jdwp.javaOptions(v, isWindows = false).head.split(',').toSeq
        assert(!agent.contains("onjcmd=y"))
        assert(agent.contains("onthrow=ammonite.debugger.StartListening"))
        assert(agent.contains("launch=true"))
      }
      val windows = Jdwp.javaOptions(25, isWindows = true).head.split(',').toSeq
      assert(windows.contains("launch=cmd.exe /c rem"))
    }

    test("starts listening on demand") {
      val java = Paths.get(sys.props("java.home"), "bin", "java").toString
      val cmd = Seq(java) ++ Jdwp.javaOptions ++
        Seq("-cp", classPath, JdwpTestMain.getClass.getName.stripSuffix("$"))
      val proc = new ProcessBuilder(cmd: _*)
        .redirectError(ProcessBuilder.Redirect.INHERIT)
        .start()
      try {
        val out =
          new BufferedReader(new InputStreamReader(proc.getInputStream, StandardCharsets.UTF_8))
        val loaded = out.readLine()
        val before = out.readLine()
        val listening = out.readLine()
        assert(loaded == "loaded true")
        // the agent only listens once asked to (from Java 9)
        if (javaMajorVersion >= 9)
          assert(before == "before none")
        assert(listening.startsWith("listening "))

        val Array(host, port) = listening.stripPrefix("listening ").split(':')
        val socket = new Socket(host, port.toInt)
        try {
          val handshake = "JDWP-Handshake".getBytes(StandardCharsets.US_ASCII)
          socket.getOutputStream.write(handshake)
          socket.getOutputStream.flush()
          val reply = new Array[Byte](handshake.length)
          var read = 0
          while (read < reply.length) {
            val n = socket.getInputStream.read(reply, read, reply.length - read)
            assert(n >= 0)
            read += n
          }
          assert(new String(reply, StandardCharsets.US_ASCII) == "JDWP-Handshake")
        } finally socket.close()
      } finally {
        Try {
          proc.getOutputStream.write('\n')
          proc.getOutputStream.flush()
        }
        proc.waitFor()
      }
    }
  }
}
