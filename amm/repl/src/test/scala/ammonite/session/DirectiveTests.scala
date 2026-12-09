package ammonite.session

import ammonite.{DualTestRepl, TestRepl}
import ammonite.compiler.{CodeClassWrapper, DefaultCodeWrapper}
import ammonite.compiler.iface.CodeWrapper
import ammonite.directives.UsingDirective
import ammonite.runtime.{DirectiveHook, ImportHook, ScriptReader}
import ammonite.util.{Imports, Name, Res}
import ammonite.util.Util.CodeSource
import utest._

object DirectiveTests extends TestSuite {

  private val hooksDir = "amm/src/test/resources/importHooks"

  val tests = Tests {
    println("DirectiveTests")
    val check = new DualTestRepl()

    /**
     * Runs a command spanning several lines (that sessions can't hold, as they expect each
     * line but the last to be incomplete code)
     */
    def run(repl: TestRepl, code: String) = {
      val res = repl.run(code, repl.currentLine)
      res._1 match {
        case _: Res.Failing => assert({ identity(res); false })
        case _ =>
      }
      res
    }

    // commands holding only directives compile nothing, so they don't get a result number
    test("script") {
      test("basic") - check.session(s"""
        @ //> using script $hooksDir/Basic.sc

        @ Basic.basicValue
        res0: Int = 31337
      """)

      test("noExtension") - check.session(s"""
        @ //> using script $hooksDir/Basic

        @ Basic.basicValue
        res0: Int = 31337
      """)

      test("several") - check.session(s"""
        @ //> using scripts $hooksDir/Basic.sc $hooksDir/BasicTwo.sc

        @ Basic.basicValue + BasicTwo.basicValueTwo
        res0: Int = 32674
      """)

      test("sameCommand") {
        for (repl <- check.repls) {
          val (_, out, res, _, _, _) = run(
            repl,
            s"""// some comment
               |//> using script $hooksDir/Basic.sc
               |
               |Basic.basicValue + 1""".stripMargin
          )
          assert((out + res).contains("31338"))
        }
      }

      // With the class wrapper, the values referencing earlier wrappers are named after them,
      // like the script wrapper here, also brought in scope under that name
      test("importedDefinitions") {
        for (repl <- check.repls) {
          for (code <- Seq(s"//> using script $hooksDir/Basic.sc", "import Basic._")) {
            run(repl, code)
          }
          val (_, _, res, warning, _, _) = run(repl, "Basic.basicValue + basicValue")
          assert(!warning.contains("permanently hidden"))
          assert(res.contains("62674"))
        }
      }

      // The script name gives access to what all the blocks define
      test("blocks") - check.session(s"""
        @ //> using script $hooksDir/Blocks.sc

        @ Blocks.first + Blocks.second + Blocks.third
        res0: Int = 6

        @ val redefined: Int = Blocks.redefined
        redefined: Int = 2

        @ Blocks.twice() + Blocks.twice(3)
        res2: Int = 10

        @ Blocks.Nested.nestedValue
        res3: Int = 3

        @ import Blocks._

        @ List(Point(2, 1), Point(1, 2)).sorted.map(_.x)
        res5: List[Int] = List(1, 2)

        @ (Point(3, 4): Blocks.Point).y
        res6: Int = 4
      """)

      // Like interpreter users that load scripts again once they changed do (Almond does),
      // giving their wrapper a new name from the second time on
      def reloaded(blocks: Boolean): Unit = {
        val dir = os.temp.dir(prefix = "amm-directive-tests")
        val script = dir / "Reloaded.sc"
        def reloadingHook(): DirectiveHook = new DirectiveHook {
          var loads = 0
          def handle(
              source: CodeSource,
              directive: UsingDirective,
              interp: ImportHook.InterpreterInterface,
              wrapperPath: Seq[Name]
          ) =
            DirectiveHook.Scripts.handle(source, directive, interp, wrapperPath).map(_.map {
              case res: ImportHook.Result.Source if { loads += 1; loads == 1 } => res
              case res: ImportHook.Result.Source =>
                val version = loads - 1
                val wrapperName = res.codeSource.wrapperName
                val newWrapperName = Name(s"${wrapperName.raw}$$v$version")
                val wrapperIdx =
                  res.codeSource.pkgRoot.length + res.codeSource.flexiblePkgName.length
                res.copy(
                  codeSource = res.codeSource.copy(wrapperName = newWrapperName),
                  // the wrapper is in the prefix of the import with the class wrapper
                  // (`import ammonite.$sess.Reloaded.{instance => Reloaded}`), it is the
                  // imported name with the object one (`import ammonite.$sess.Reloaded`)
                  hookImports = Imports(res.hookImports.value.map { data =>
                    if (data.prefix.lift(wrapperIdx).contains(wrapperName))
                      data.copy(prefix = data.prefix.updated(wrapperIdx, newWrapperName))
                    else if (data.prefix.length == wrapperIdx && data.fromName == wrapperName)
                      data.copy(fromName = newWrapperName)
                    else data
                  })
                )
              case other => other
            })
        }
        val repls = Seq[CodeWrapper](DefaultCodeWrapper, CodeClassWrapper).map { wrapper =>
          new TestRepl {
            override def codeWrapper = wrapper
            override lazy val directiveHooks =
              DirectiveHook.defaults + ("script" -> reloadingHook())
          }
        }
        // with blocks, the definitions of the last block take precedence
        def content(code: String): String =
          if (blocks) "val reloadedValue = -1\n@\n" + code
          else code
        for (repl <- repls) {
          def runCheck(code: String): String = {
            val (_, out, res, warning, error, info) = run(repl, code)
            assert(!(out + res + warning + error + info).contains("permanently hidden"))
            out + res
          }

          os.write.over(script, content("val reloadedValue = 1\nval removedValue = 3\n"))
          runCheck(s"//> using script $script")
          runCheck("import Reloaded._")
          val first = runCheck("reloadedValue")
          assert(first.contains("= 1"))

          // reloaded on its own: things imported from the earlier version come from the new one
          os.write.over(script, content("val reloadedValue = 2\n"))
          runCheck(s"//> using script $script")
          val second = runCheck("reloadedValue")
          assert(second.contains("= 2"))
          // not in the new version any more, still around
          val removed = runCheck("removedValue")
          assert(removed.contains("= 3"))

          // reloaded and imported again in the same command
          os.write.over(script, content("val reloadedValue = 4\n"))
          val third = runCheck(
            s"""//> using script $script
               |import Reloaded._
               |reloadedValue""".stripMargin
          )
          assert(third.contains("= 4"))
          val fourth = runCheck("Reloaded.reloadedValue + reloadedValue")
          assert(fourth.contains("= 8"))
        }
      }
      test("reloaded") - reloaded(blocks = false)
      test("reloadedBlocks") - reloaded(blocks = true)

      test("notFound") - check.session(s"""
        @ //> using script $hooksDir/DoesNotExist.sc
        error: Script not found
      """)

      test("fromScript") - check.session(s"""
        @ import $$file.amm.src.test.resources.importHooks.DirectiveScript

        @ DirectiveScript.directiveScriptVal
        res1: Int = 32674
      """)

      test("indirect") - check.session(s"""
        @ //> using script $hooksDir/DirectiveIndirect.sc

        @ DirectiveIndirect.directiveIndirectVal
        res0: Int = 32675
      """)

      test("fromExec") - check.session(s"""
        @ import $$exec.amm.src.test.resources.importHooks.DirectiveScript

        @ directiveScriptVal
        res1: Int = 32674

        @ Basic.basicValue
        res2: Int = 31337
      """)

      test("fromPredef") {
        val repl = new TestRepl {
          override def predef = (
            s"//> using script ${os.pwd / os.RelPath(hooksDir)}/Basic.sc\n",
            Some(os.pwd / "predef.sc")
          )
        }
        repl.session("""
          @ Basic.basicValue
          res0: Int = 31337
        """)
      }
    }

    test("dep") {
      test("basic") - check.session(s"""
        @ import scalatags.Text.all._
        error: ${check.notFound("scalatags")}

        @ //> using dep com.lihaoyi::scalatags:0.12.0

        @ import scalatags.Text.all._

        @ div("Hello").render
        res1: String = "<div>Hello</div>"
      """)

      test("fromScript") - check.session(s"""
        @ //> using script $hooksDir/DirectiveDep.sc

        @ DirectiveDep.rendered
        res0: String = "<div>Moo</div>"
      """)

      test("malformed") - check.session("""
        @ //> using dep com.lihaoyi
        error: (console):1:11: Invalid dependencies
      """)

      test("trailingComment") - check.session(s"""
        @ //> using dep com.lihaoyi::scalatags:0.12.0 // or any other version

        @ import scalatags.Text.all._

        @ div("Hello").render
        res1: String = "<div>Hello</div>"
      """)
    }

    test("repository") - check.session("""
      @ //> using repository jitpack

      @ interp.repositories().exists(_.toString.contains("jitpack"))
      res0: Boolean = true
    """)

    test("testDep") - check.session(s"""
      @ //> using test.dep com.lihaoyi::scalatags:0.12.0
      warning: (console):1:11: there is no separate test scope, the dependencies of '//> using test.dep' are added to the main one

      @ import scalatags.Text.all._

      @ div("Hello").render
      res1: String = "<div>Hello</div>"
    """)

    // like the toolkit directives of the Scala 3 REPL and Scala CLI
    test("toolkitDependencies") {
      import DirectiveHook.Toolkit.dependencies
      def scala(v: String) =
        Some(Seq(s"org.scala-lang::toolkit:$v", s"org.scala-lang::toolkit-test:$v"))
      def typelevel(v: String) =
        Some(Seq(s"org.typelevel::toolkit:$v", s"org.typelevel::toolkit-test:$v"))
      assert(dependencies("0.9.1") == scala("0.9.1"))
      assert(dependencies("default") == scala("0.9.2"))
      assert(dependencies("latest") == scala("latest.release"))
      assert(dependencies("scala:0.9.1") == scala("0.9.1"))
      assert(dependencies("org.scala-lang:default") == scala("0.9.2"))
      assert(dependencies("typelevel:default") == typelevel("0.2.0"))
      assert(dependencies("org.typelevel:0.1.30") == typelevel("0.1.30"))
      assert(
        dependencies("com.example:1.0") ==
          Some(Seq("com.example::toolkit:1.0", "com.example::toolkit-test:1.0"))
      )
      for (malformed <- Seq("", "typelevel", "scala", ":1.0", "scala:", "a:b:c"))
        assert(dependencies(malformed).isEmpty)
    }

    test("toolkit") {
      // brings sttp (in the toolkit) and munit (in its test module), that Ammonite doesn't
      // depend on; the toolkit isn't published for Scala 2.12
      test("basic") {
        if (check.scalaBinaryVersion != "2.12")
          check.session(s"""
            @ import sttp.client4.quickRequest
            error: ${check.notFound("sttp")}

            @ //> using toolkit 0.9.2

            @ import sttp.client4.quickRequest

            @ import munit.FunSuite
          """)
      }

      test("malformed") - check.session("""
        @ //> using toolkit typelevel
        error: (console):1:11: Malformed toolkit 'typelevel'
      """)

      test("several") - check.session("""
        @ //> using toolkit 0.9.1 0.9.2
        error: (console):1:11: Expected a single toolkit after '//> using toolkit'
      """)
    }

    /** `path`, written so that it can be a using directive value on all OSes */
    def directivePath(path: os.Path): String =
      path.toString.replace("\\", "/")

    test("jar") {
      // a JAR with hello.Hello in it
      val dir = os.temp.dir(prefix = "amm-directive-tests")
      val classes = dir / "classes"
      os.makeDir.all(classes)
      val javac = javax.tools.ToolProvider.getSystemJavaCompiler
      val javaSrc =
        os.pwd / "amm" / "src" / "test" / "resources" / "loadable" / "hello" / "Hello.java"
      val exitCode = javac.run(null, null, null, "-d", classes.toString, javaSrc.toString)
      assert(exitCode == 0)
      val jar = dir / "hello.jar"
      val jos = new java.util.jar.JarOutputStream(os.write.outputStream(jar))
      try {
        jos.putNextEntry(new java.util.jar.JarEntry("hello/Hello.class"))
        jos.write(os.read.bytes(classes / "hello" / "Hello.class"))
        jos.closeEntry()
      } finally jos.close()

      test("basic") - check.session(s"""
        @ //> using jar ${directivePath(jar)}

        @ hello.Hello.hello()
        res0: String = "Hello!"
      """)

      test("classDirectory") - check.session(s"""
        @ //> using jars ${directivePath(classes)}

        @ hello.Hello.hello()
        res0: String = "Hello!"
      """)

      test("notFound") - check.session(s"""
        @ //> using jar ${directivePath(dir / "nope.jar")}
        error: (console):1:11: JAR not found:
      """)
    }

    test("resourceDir") {
      val dir = os.temp.dir(prefix = "amm-directive-tests")
      os.write(
        dir / "resources" / "amm-directive-resource.txt",
        "from a directory",
        createFolders = true
      )
      os.write(dir / "amm-directive-file-resource.txt", "from a file")
      def read(name: String) =
        s"""scala.io.Source.fromInputStream(getClass.getClassLoader.getResourceAsStream("$name")).mkString"""

      test("directory") - check.session(s"""
        @ //> using resourceDir ${directivePath(dir / "resources")}

        @ ${read("amm-directive-resource.txt")}
        res0: String = "from a directory"
      """)

      test("file") - check.session(s"""
        @ //> using resource ${directivePath(dir / "amm-directive-file-resource.txt")}

        @ ${read("amm-directive-file-resource.txt")}
        res0: String = "from a file"
      """)

      test("test") - check.session(s"""
        @ //> using test.resourceDir ${directivePath(dir / "resources")}
        warning: (console):1:11: there is no separate test scope, the resources of '//> using test.resourceDir' are added to the main one

        @ ${read("amm-directive-resource.txt")}
        res0: String = "from a directory"
      """)

      test("notFound") - check.session(s"""
        @ //> using resourceDir ${directivePath(dir / "nope")}
        error: (console):1:11: Resource not found:
      """)
    }

    test("option") - check.session("""
      @ //> using options -language:dynamics -language:reflectiveCalls

      @ interp.scalacOptions.contains("-language:reflectiveCalls")
      res0: Boolean = true
    """)

    test("invalidOption") {
      if (check.scala2)
        check.session("""
          @ //> using option -Xnot-an-option
          error: (console):1:11: bad option: '-Xnot-an-option'

          @ interp.scalacOptions.contains("-Xnot-an-option")
          res0: Boolean = false
        """)
      else
        check.session("""
          @ //> using options -Xnot-an-option -language:dynamics
          warning: (console):1:11: bad option '-Xnot-an-option' was ignored

          @ interp.scalacOptions.contains("-Xnot-an-option")
          res0: Boolean = false

          @ interp.scalacOptions.contains("-language:dynamics")
          res1: Boolean = true
        """)
    }

    test("unrecognized") {
      check.session("""
        @ //> using foo bar
        error: (console):1:11: unrecognized directive '//> using foo'
      """)
      // none of the directives of a command are run if some are unrecognized
      val repl = new TestRepl
      val res = repl.run("//> using options -language:dynamics\n//> using foo bar\n", 0)
      res._1 match {
        case Res.Failure(msg) => assert(msg.contains("(console):2:11: unrecognized directive"))
        case _ => assert({ identity(res); false })
      }
      assert(!repl.interp.scalacOptions.contains("-language:dynamics"))
    }

    test("parseError") - check.session("""
      @ //> using dep "com.lihaoyi::scalatags:0.12.0
      error: (console):1:
    """)

    test("prefix") {
      // reports the keys it handles, as warnings
      def hook(name: String): DirectiveHook = new DirectiveHook {
        def handle(
            source: ammonite.util.Util.CodeSource,
            directive: ammonite.directives.UsingDirective,
            interp: ammonite.runtime.ImportHook.InterpreterInterface,
            wrapperPath: Seq[ammonite.util.Name]
        ) = Right(Seq(ammonite.runtime.ImportHook.Result.Warning(s"$name: ${directive.key}")))
      }
      val repl = new TestRepl {
        override def directiveHooks = DirectiveHook.defaults ++ Seq(
          "foo.*" -> hook("foo-prefix"),
          "foo.bar.*" -> hook("foo-bar-prefix"),
          "foo.exact" -> hook("foo-exact")
        )
      }
      repl.session("""
        @ //> using foo.thing a
        warning: (console):1:11: foo-prefix: foo.thing

        @ //> using foo.bar.thing a
        warning: (console):1:11: foo-bar-prefix: foo.bar.thing

        @ //> using foo.exact a
        warning: (console):1:11: foo-exact: foo.exact

        @ //> using foo a
        error: (console):1:11: unrecognized directive '//> using foo'

        @ //> using foo.* a
        error: (console):1:11: unrecognized directive '//> using foo.*'
      """)
      // prefixes aren't offered as keys
      val keys = repl.interp.completeUsingDirective("//> using fo", 12).map(_._2)
      assert(keys == Some(Seq("foo.exact")))
    }

    test("scriptReaders") {
      // reads .scx files, whose lines starting with '#' are comments
      val reader: ScriptReader = new ScriptReader {
        def read(path: os.Path) =
          ScriptReader.Plain.read(path).map { code =>
            code.linesIterator.map(l => if (l.startsWith("#")) "" else l).mkString("\n")
          }
      }
      val dir = s"$hooksDir/readers"
      def repl() = new TestRepl {
        override def scriptReaders = ScriptReader.defaults :+ (".scx" -> reader)
      }

      test("directive") - repl().session(s"""
        @ //> using script $dir/Commented.scx

        @ Commented.otherCommentedValue
        res0: Int = 42
      """)

      test("directiveNoExtension") - repl().session(s"""
        @ //> using script $dir/Commented

        @ Commented.otherCommentedValue
        res0: Int = 42
      """)

      test("fileImport") - repl().session(s"""
        @ import $$file.amm.src.test.resources.importHooks.readers.Commented

        @ Commented.otherCommentedValue
        res1: Int = 42
      """)

      // without a reader for them, .scx files aren't scripts
      test("unknownExtension") - check.session(s"""
        @ //> using script $dir/Commented.scx
        error: (console):1:11: Script not found
      """)

      test("complete") {
        val code = s"//> using script $dir/Com"
        val res = repl().interp.completeUsingDirective(code, code.length)
        assert(res == Some((code.length - "Com".length, Seq("Commented.scx"))))
      }
    }

    test("malformedScriptPaths") {
      for (input <- Seq("\"\"", ".", "..", "sub/", ".sc")) {
        val res = check.interps.head.processExec(
          s"//> using script $input\n",
          0,
          () => ()
        )
        res match {
          case Res.Failure(msg) => assert(msg.contains("Malformed script path"))
          case _ => assert({ identity(input); identity(res); false })
        }
      }
    }

    test("disabled") {
      val repl = new TestRepl {
        override def directiveHooks = Map.empty
      }
      repl.session(s"""
        @ //> using script $hooksDir/Basic.sc

        @ Basic.basicValue
        error: ${repl.notFound("Basic")}
      """)
    }

    test("complete") {
      def complete(code: String) = {
        val pos = code.indexOf('|')
        assert(pos >= 0)
        val code0 = code.take(pos) + code.drop(pos + 1)
        check.interps.map(_.completeUsingDirective(code0, pos)).distinct match {
          case Seq(res) => res
          case other => throw new Exception(s"Different completions: $other")
        }
      }

      test("key") {
        val res = complete("//> using scr|")
        assert(res == Some((10, Seq("script", "scripts"))))
      }

      test("script") {
        val res = complete(s"//> using script $hooksDir/Dir|")
        val start = s"//> using script $hooksDir/".length
        val expected = Seq("DirectiveDep.sc", "DirectiveIndirect.sc", "DirectiveScript.sc")
        assert(res == Some((start, expected)))
      }

      test("scriptDirectory") {
        val res = complete("//> using script amm/src/test/res|")
        assert(res == Some(("//> using script amm/src/test/".length, Seq("resources/"))))
      }

      test("newKeys") {
        assert(complete("//> using toolk|") == Some((10, Seq("toolkit"))))
        assert(complete("//> using test.tool|") == Some((10, Seq("test.toolkit"))))
      }

      test("jar") {
        val res = complete("//> using jar amm/src/test/res|")
        assert(res == Some(("//> using jar amm/src/test/".length, Seq("resources/"))))
      }

      test("dependencyVersions") {
        val res = complete("//> using dep com.lihaoyi::scalatags:0.12|")
        val (start, completions) = res.getOrElse(sys.error("No completions"))
        assert(start == "//> using dep com.lihaoyi::scalatags:".length)
        assert(completions.contains("0.12.0"))
      }

      test("noHook") {
        assert(complete("//> using foo ba|") == Some((16, Nil)))
      }

      test("code") {
        assert(complete("val n = Lis|").isEmpty)
        assert(complete("//> using dep foo\nval n = Lis|").isEmpty)
      }
    }

    test("sortVersions") {
      val versions =
        Seq("2.0.0-M4", "2.0.0-RC1", "2.0.0", "2.10.0", "2.9.0", "2.13.0", "2.13.0-RC1", "2.9.0")
      val res = DirectiveHook.Dependencies.sortCompletions("org.typelevel::cats-core:", versions)
      val expected =
        Seq("2.13.0", "2.13.0-RC1", "2.10.0", "2.9.0", "2.0.0", "2.0.0-RC1", "2.0.0-M4")
      assert(res == expected)

      val names = Seq("cats-free", "cats-core", "cats-effect")
      assert(DirectiveHook.Dependencies.sortCompletions("org.typelevel::cats-", names) == names)
    }

    test("isVersion") {
      val versions = Seq(
        "org.typelevel:cats-core_2.13:",
        "org.typelevel:cats-core_2.13:2.1",
        "org.typelevel::cats-core:",
        "org.scala-lang:::scala-compiler:"
      )
      val notVersions =
        Seq("", "org.type", "org.typelevel:", "org.typelevel::cats-co", "org.typelevel:::")
      for (input <- versions)
        assert(DirectiveHook.Dependencies.isVersion(input))
      for (input <- notVersions)
        assert(!DirectiveHook.Dependencies.isVersion(input))
    }

    test("jlineCandidate") {
      val code = "//> using dep com.lihaoyi::scalatags:0.12"
      assert(ammonite.repl.FrontEnds.inDirective(code, code.length))
      assert(!ammonite.repl.FrontEnds.inDirective("val n = 2", 9))
      // JLine words are delimited by spaces, and completions start after the last ':'
      val candidate = ammonite.repl.FrontEnds.directiveCandidate(
        code,
        "//> using dep ".length,
        "//> using dep com.lihaoyi::scalatags:".length,
        "0.12.0"
      )
      assert(candidate == "com.lihaoyi::scalatags:0.12.0")
    }
  }
}
