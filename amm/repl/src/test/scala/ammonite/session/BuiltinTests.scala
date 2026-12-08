package ammonite.session

import ammonite.{DualTestRepl, TestUtils}
import ammonite.util.{Evaluated, Imports, Res}
import utest._

import java.io.File

import scala.collection.JavaConverters._
import scala.collection.{immutable => imm}
object BuiltinTests extends TestSuite {

  val tests = Tests {
    println("BuiltinTests")
    val check = new DualTestRepl()
    test("basicConfig") {
      check.session("""
        @ // Set the shell prompt to be something else

        @ repl.prompt() = ">"

        @ // Change the terminal front end; the default is

        @ // Ammonite on Linux/OSX and JLineWindows on Windows

        @ repl.frontEnd() = frontEnd("unix")

        @ repl.frontEnd() = frontEnd("windows")

        @ repl.frontEnd() = frontEnd("ammonite")

        @ // Changing the colors used by Ammonite; all at once:

        @ interp.colors() = ammonite.util.Colors.BlackWhite

        @ interp.colors() = ammonite.util.Colors.Default

        @ // or one at a time:

        @ interp.colors().prompt() = fansi.Color.Red

        @ interp.colors().ident() = fansi.Color.Green

        @ interp.colors().`type`() = fansi.Color.Yellow

        @ interp.colors().literal() = fansi.Color.Magenta

        @ interp.colors().prefix() = fansi.Color.Cyan

        @ interp.colors().comment() = fansi.Color.Red

        @ interp.colors().keyword() = fansi.Bold.On

        @ interp.colors().selected() = fansi.Underlined.On

        @ interp.colors().error() = fansi.Color.Yellow
      """)
    }

    test("imports") {
      check.session("""
        @ assert(repl.imports.toString == ""); assert(repl.fullImports.toString != "")

        @ val definedValue = 123

        @ assert(repl.imports.toString.contains("definedValue"))

        @ assert(repl.fullImports.toString.contains("definedValue"))

        @ assert(!repl.imports.toString.contains("ammonite.compiler.CompilerExtensions"))

        @ assert(repl.fullImports.toString.contains("ammonite.compiler.CompilerExtensions"))
      """)
    }

    test("loadCP") {
      check.session("""
        @ val javaSrc = os.pwd/"amm"/"src"/"test"/"resources"/"loadable"/"hello"/"Hello.java"

        @ os.makeDir.all(os.pwd/"target"/"loadCP"/"hello")

        @ os.copy.over(javaSrc, os.pwd/"target"/"loadCP"/"hello"/"Hello.java")

        @ os.proc("javac", os.rel / "target"/"loadCP"/"hello"/"Hello.java").call()  //This line causes problems in windows

        @ import $cp.target.loadCP  //This line causes problems in windows

        @ hello.Hello.hello()
        res5: String = "Hello!"
      """)
    }
    test("importCp") {
      test {
        val catsCp = coursierapi.Fetch.create()
          .addDependencies(coursierapi.Dependency.of(
            "org.typelevel",
            "cats-core_" + check.scalaBinaryVersion,
            "2.9.0"
          ))
          .fetch()
          .asScala
          .map(os.Path(_, os.pwd))
        val tmpDir = os.temp.dir(prefix = "amm-builtin-tests")
        for (f <- catsCp)
          os.copy.into(f, tmpDir)
        check.session(s"""
          @ sys.props("the.tmp.dir") = "${tmpDir.toString.replace("\\", "\\\\")}"

          @ import $$cp.`$${the.tmp.dir}/*`

          @ import cats.Monoid
          import cats.Monoid
        """)
      }

      test {
        val catsCp = coursierapi.Fetch.create()
          .addDependencies(coursierapi.Dependency.of(
            "org.typelevel",
            "cats-core_" + check.scalaBinaryVersion,
            "2.9.0"
          ))
          .fetch()
          .asScala
        val cpStr = catsCp.map(_.toString).mkString(File.pathSeparator)
        check.session(s"""
          @ sys.props("the.cats.cp") = "${cpStr.replace("\\", "\\\\")}"

          @ import $$cp.`$${the.cats.cp}`

          @ import cats.Monoid
          import cats.Monoid
        """)
      }
    }
    test("settings") {
      val fruitlessTypeTestWarningMessageBlahBlahBlah =
        "fruitless type test: a value of type List[Int] cannot also be a List[Double]"

      // not sure why that one doesn't pass in 2.13
      // even disabling the noimports and imports settings instead of setting noimports to false
      // doesn't seem to reinstate imports
      // In 2.12.13, I would have expected things like
      //   interp.configureCompiler(_.settings.Wconf.tryToSet(List("any:wv", "cat=unchecked:ws")))
      // to re-instate the expected warning below, to no avail :|
      // if 2.12.19 > fails re add condition: scala.util.Properties.versionNumberString.stripPrefix("2.12.").toInt <= 19
      if (TestUtils.scala2_12) {
        check.session(s"""
        @ // Disabling default Scala imports

        @ List(1, 2, 3) + "lol"
        res0: String = "List(1, 2, 3)lol"

        @ interp.configureCompiler(_.settings.noimports.value = true)

        @ // interp.preConfigureCompiler(ctx => ctx.setSetting(ctx.settings.YnoImports, true)) // Dotty

        @ List(1, 2, 3) + "lol" // predef imports disappear
        error: not found: value List

        @ interp.configureCompiler(_.settings.noimports.value = false)

        @ List(1, 2, 3) + "lol"
        res3: String = "List(1, 2, 3)lol"

        @ // Disabling Scala language-import enforcement

        @ object X extends Dynamic
        error: extension of type scala.Dynamic needs to be enabled

        @ interp.configureCompiler(_.settings.language.tryToSet(List("dynamics")))

        @ object X extends Dynamic
        defined object X

        @ 1 + 1 // other things still work

        @ // Enabling warnings (which are disabled by default)

        @ List(1) match { case _: List[Double] => 2 }
        res7: Int = 2

        @ interp.configureCompiler(_.settings.nowarnings.value = false)

        @ List(1) match { case _: List[Double] => 2 }
        warning: $fruitlessTypeTestWarningMessageBlahBlahBlah

        @ // Note you can refer to `repl.compiler` when interactive in the REPL

        @ // But you should use `interp.configureCompiler` in your scripts/predef

        @ // because `repl.compiler` may be `null` if the script is cached.

        @ repl.compiler.settings.nowarnings.value
        res10: Boolean = false
      """)
      } else {
        val configCompiler = if (check.scala2)
          """@ interp.configureCompiler(_.settings.language.tryToSet(List("dynamics")))"""
        else if (check.scala3_5_1OrHigher)
          """@ interp.preConfigureCompiler(ctx => ctx.setSetting(ctx.settings.language, ctx.settings.language.choices.toList.flatten.asInstanceOf[List[dotty.tools.dotc.config.Settings.Setting.ChoiceWithHelp[String]]].filter(_.name == "dynamics")))"""
        else
          """@ interp.preConfigureCompiler(ctx => ctx.setSetting(ctx.settings.language, List("dynamics")))"""
        check.session(s"""
          @ object X extends Dynamic
          error: extension of type scala.Dynamic needs to be enabled

          $configCompiler

          @ object X extends Dynamic
          defined object X
        """)
      }
    }
    test("scalacOptions") {
      if (check.scala2)
        check.session("""
          @ val scalacOptions = List("-Yno-imports")

          @ repl.compiler.settings.noimports.value
          res1: Boolean = false

          @ interp.preConfigureCompiler(_.processArguments(scalacOptions, true))

          @ repl.compiler.settings.noimports.value
          res3: scala.Boolean = true
        """)
      else
        check.session("""
          @ val scalacOptions = List("-explain")

          @ repl.initialContext.settings.explain.value(using repl.initialContext)
          res1: Boolean = false

          @ interp.preConfigureCompiler(ctx => ctx.setSettings(ctx.settings.processArguments(scalacOptions, true, ctx.settingsState).sstate))

          @ repl.initialContext.settings.explain.value(using repl.initialContext)
          res3: Boolean = true
        """)
    }
    test("addScalacOptions") {
      check.session("""
        @ object X extends Dynamic
        error: extension of type scala.Dynamic needs to be enabled

        @ interp.scalacOptions.isEmpty
        res0: Boolean = true

        @ interp.addScalacOptions("-language:dynamics")

        @ object X extends Dynamic
        defined object X

        @ interp.scalacOptions
        res3: Seq[String] = List("-language:dynamics")
      """)
    }
    test("infoLogging") {
      if (check.scala2)
        check.session("""
          @ 1 + 1
          res0: Int = 2

          @ repl.compiler.settings.debug.value = true

          @ 1 + 1
          info: running phase parser on
        """)
      else
        // couldn't get XshowPhases or Ydebug to do that…
        "Disabled in Scala 3"
    }

    test("postInterruptHooks") {
      check.session("""
        @ object Hooks { @volatile var count = 0 }
        defined object Hooks

        @ interp.addPostInterruptHook("one", () => Hooks.count += 1)
        res1: Boolean = true

        @ interp.addPostInterruptHook("failing", () => sys.error("failing hook"))
        res2: Boolean = true

        @ interp.addPostInterruptHook("ten", () => Hooks.count += 10)
        res3: Boolean = true

        @ interp.addPostInterruptHook("ten", () => Hooks.count += 1000)
        res4: Boolean = false

        @ interp.addPostInterruptHook("hundred", () => Hooks.count += 100)
        res5: Boolean = true

        @ interp.removePostInterruptHook("hundred")
        res6: Boolean = true

        @ interp.removePostInterruptHook("hundred")
        res7: Boolean = false

        @ val names = interp.postInterruptHooks().map(_._1)
        names: Seq[String] = List("one", "failing", "ten")
      """)

      // what Ctrl-C does in the REPL, once it stopped the thread running user code
      for (interp <- check.interps) {
        val errors = new java.util.concurrent.ConcurrentLinkedQueue[Throwable]
        interp.runPostInterruptHooks(errors.add(_))
        // a failing hook doesn't prevent the next ones from running
        assert(errors.asScala.map(_.getMessage).toList == List("failing hook"))
      }

      check.session("""
        @ val count = Hooks.count
        count: Int = 11
      """)
    }

    test("executeHooks") {
      check.session("""
        @ object Magics { @volatile var shouted = List.empty[String] }
        defined object Magics

        @ def body(code: String) = code.linesIterator.drop(1).mkString(" ").trim
        defined function body

        @ interp.addExecuteHook(
        @   "shout",
        @   code =>
        @     if (code.startsWith("%%shout")) {
        @       Magics.shouted = Magics.shouted :+ body(code).toUpperCase
        @       None
        @     }
        @     else Some(code)
        @ )
        res2: Boolean = true

        @ interp.addExecuteHook(
        @   "double",
        @   code =>
        @     if (code.startsWith("%%double")) Some(s"val doubled = ${body(code).toInt * 2}")
        @     else Some(code)
        @ )
        res3: Boolean = true

        @ interp.addExecuteHook("double", code => Some(code))
        res4: Boolean = false

        @ interp.addExecuteHook("failing", code => if (code.startsWith("%%fail")) sys.error("failing hook") else Some(code))
        res5: Boolean = true

        @ interp.addExecuteHook("other", code => Some(code))
        res6: Boolean = true

        @ interp.removeExecuteHook("other")
        res7: Boolean = true

        @ interp.removeExecuteHook("other")
        res8: Boolean = false

        @ val names = interp.executeHooks().map(_._1)
        names: Seq[String] = List("shout", "double", "failing")
      """)

      def run(code: String) =
        for (repl <- check.repls) yield repl.run(code, repl.currentLine)._1

      // handled by a hook, nothing gets compiled
      for (res <- run("%%shout\nhello\nthere\n"))
        assert(res == Res.Success(Evaluated(Nil, Imports())))
      check.session("""
        @ val shouted = Magics.shouted
        shouted: List[String] = List("HELLO THERE")
      """)

      // rewritten into Scala code by a hook
      for (res <- run("%%double\n21\n"))
        assert(res.isInstanceOf[Res.Success[_]])
      check.session("""
        @ val quadrupled = doubled * 2
        quadrupled: Int = 84
      """)

      for (res <- run("%%fail\n"))
        res match {
          case Res.Exception(e, _) => assert(e.getMessage == "failing hook")
          case _ => assert(false)
        }

      for (res <- run("%%unknown foo\nbar\n"))
        assert(res == Res.Failure("Unknown cell magic: %%unknown"))

      // Scala code goes through the hooks unchanged
      check.session("""
        @ val n = 2
        n: Int = 2
      """)
    }

    test("saveLoad") {
      check.session(
        s"""
        @ val veryImportant = 1
        veryImportant: Int = 1

        @ repl.sess.save()

        @ val oopsDontWantThis = 2
        oopsDontWantThis: Int = 2

        @ // Let's try this new cool new library

        @ import $$ivy.`com.lihaoyi::scalatags:0.7.0 compat`

        @ veryImportant
        res4: Int = 1

        @ oopsDontWantThis
        res5: Int = 2

        @ import scalatags.Text.all._

        @ div("Hello").render
        res7: String = "<div>Hello</div>"

        @ // Oh no, maybe we don't want scalatags!

        @ repl.sess.load()

        @ veryImportant
        res9: Int = 1

        @ oopsDontWantThis
        error: ${check.notFound("oopsDontWantThis")}

        @ import scalatags.Text.all._
        error: ${check.notFound("scalatags")}
        """
      )
    }
    test("saveLoad2") {
      check.session("""
        @ val (x, y) = (1, 2)
        x: Int = 1
        y: Int = 2

        @ repl.sess.save("xy initialized")

        @ val z = x + y
        z: Int = 3

        @ repl.sess.save("first z")

        @ repl.sess.load("xy initialized")

        @ val z = x - y
        z: Int = -1

        @ repl.sess.save("second z")

        @ z
        res7: Int = -1

        @ repl.sess.load("first z")

        @ z
        res9: Int = 3

        @ repl.sess.load("second z")

        @ z
        res11: Int = -1
                    """)
    }
    test("discardLoadCommandResult") {
      test - check.session(s"""
        @ repl.sess.save("foo")

        @ val a = repl.sess.load("foo")

        @ a
        error: ${check.notFound("a")}
      """)

      test - check.session("""
        @ val n = 2
        n: Int = 2

        @ repl.sess.save("foo")

        @ val n = repl.sess.load("foo") // should not mask the previous 'n'

        @ val n0 = n
        n0: Int = 2
      """)
    }
    test("firstFrameNotFrozen") {
      check.session("""
        @ 2
        res0: Int = 2

        @ res0 // we should be able to access the result of the previous command
        res1: Int = 2
      """)
    }
  }
}
