package ammonite

import java.io.PrintStream

import ammonite.compiler.DefaultCodeWrapper
import ammonite.interp.Interpreter
import ammonite.main.Defaults
import ammonite.runtime.{Frame, Storage}
import ammonite.util._
import ammonite.runtime.ImportHook

import scala.language.dynamics

object TestUtils {
  def scala2_11 = ammonite.compiler.CompilerBuilder.scalaVersion.startsWith("2.11.")
  def scala2_12 = ammonite.compiler.CompilerBuilder.scalaVersion.startsWith("2.12.")
  def scala2 = ammonite.compiler.CompilerBuilder.scalaVersion.startsWith("2.")

  def createTestInterp(
      storage: Storage,
      predefImports: Imports = Imports(),
      predef: String = ""
  ) = {
    val initialClassLoader = Thread.currentThread().getContextClassLoader
    val startFrame = Frame.createInitial(initialClassLoader)
    val printStream = new PrintStream(System.out)
    val interpParams = Interpreter.Parameters(
      printer = Printer(
        printStream,
        new PrintStream(System.err),
        printStream,
        println,
        println,
        println
      ),
      storage = storage,
      wd = os.pwd,
      colors = Ref(Colors.BlackWhite),
      initialClassLoader = initialClassLoader,
      alreadyLoadedDependencies = Defaults.alreadyLoadedDependencies("amm-test-dependencies.txt"),
      importHooks = ImportHook.defaults,
      classPathWhitelist = ammonite.repl.Repl.getClassPathWhitelist(thin = true)
    )
    val interp = new Interpreter(
      ammonite.compiler.CompilerBuilder(),
      () => ammonite.compiler.Parsers,
      getFrame = () => startFrame,
      createFrame = () => throw new Exception("unsupported"),
      replCodeWrapper = DefaultCodeWrapper,
      scriptCodeWrapper = DefaultCodeWrapper,
      parameters = interpParams
    )
    // Provide a custom predef so we can verify in tests that the predef gets cached
    for {
      (error, _) <- interp.initializePredef(
        Seq(),
        Seq(PredefInfo(Name("predef"), predef, false, None)),
        Seq(),
        predefImports
      )
    } {
      val (msgOpt, causeOpt) = error match {
        case r: Res.Exception => (Some(r.msg), Some(r.t))
        case r: Res.Failure => (Some(r.msg), None)
        case _ => (None, None)
      }

      throw new Exception(
        s"Error during predef initialization${msgOpt.fold("")(": " + _)}",
        causeOpt.orNull
      )
    }

    interp
  }

  /**
   * How pprint renders a case class: `Print.Foo(a = 1, b = 2)` gives `Foo(a = 1, b = 2)`,
   * or `Foo(1, 2)` where it doesn't print field names - in Scala 2.12, and in Scala 3 for
   * case classes with a single field.
   */
  object Print extends Dynamic {
    def applyDynamicNamed(className: String)(args: (String, Any)*): String = {
      val indent = args.collectFirst { case ("indent", value: String) => value }.getOrElse("")
      val fieldArgs = args.filter(_._1 != "indent")
      val withNames = !scala2_12 && (scala2 || fieldArgs.length > 1)
      val fields = fieldArgs.map {
        case (name, value) =>
          if (withNames) s"$name = $value"
          else s"$value"
      }
      if (indent.isEmpty())
        s"$className(${fields.mkString(", ")})"
      else
        s"$className(\n${fields.map(indent + "  " + _).mkString(",\n")}\n$indent)"
    }
  }
}
