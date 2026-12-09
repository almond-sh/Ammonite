package ammonite.session

import ammonite.DualTestRepl
import ammonite.TestUtils._
import utest._

import scala.collection.{immutable => imm}

object ImportTests extends TestSuite {

  val tests = Tests {
    println("ImportTests")
    val check = new DualTestRepl()

    test("basic") {
      test("hello") {
        check.session("""
          @ import math.abs
          import math.abs

          @ val abs = 123L
          abs: Long = 123L

          @ abs
          res2: Long = 123L
        """)

      }

      test("java") {
        check.session("""
          @ import Thread._
          import Thread._

          @ currentThread.isAlive
          res1: Boolean = true

          @ import java.lang.Runtime.getRuntime
          import java.lang.Runtime.getRuntime

          @ getRuntime.isInstanceOf[Boolean]
          res3: Boolean = false

          @ getRuntime.isInstanceOf[java.lang.Runtime]
          res4: Boolean = true
        """)
      }
      test("multi") {
        check.session("""
          @ import math._, Thread._
          import math._, Thread._

          @ abs(-1)
          res1: Int = 1

          @ currentThread.isAlive
          res2: Boolean = true
        """)
      }

      test("renaming") {
        check.session(s"""
          @ import math.{abs => sba}

          @ sba(-123)
          res1: Int = 123

          @ abs
          error: ${check.notFound("abs")}

          @ import math.{abs, max => xam}

          @ abs(-234)
          res3: Int = 234

          @ xam(1, 2)
          res4: Int = 2

          @ import math.{min => _, _}

          @ max(2, 3)
          res6: Int = 3

          @ min
          error: ${check.notFound("min")}
        """)
      }
    }
    test("shadowing") {
      test("sameName") {
        check.session("""
          @ val abs = 'a'
          abs: Char = 'a'

          @ abs
          res1: Char = 'a'

          @ val abs = 123L
          abs: Long = 123L

          @ abs
          res3: Long = 123L

          @ import math.abs
          import math.abs

          @ abs(-10)
          res5: Int = 10

          @ val abs = 123L
          abs: Long = 123L

          @ abs
          res7: Long = 123L

          @ import java.lang.Math._
          import java.lang.Math._

          @ abs(-4)
          res9: Int = 4
        """)
      }
      test("shadowPrefix") {
        test {
          // fixed in 2.11 and 2.12
          check.session(raw"""
            @ object importing_issue {
            @   object scala {
            @     def evilThing = ???
            @   }
            @ }

            @ import scala.concurrent.duration._

            @ Duration.Inf

            @ import importing_issue._

            @ "foo" // Make sure this still works
            res4: String = "foo"

            @ Duration.Inf // This used to fail due to a compiler bug SI-6039
          """)
        }
        // This failed kinda non-deterministically in 0.5.2 (#248); it depended
        // on what ordering the imports were generated in, which depended
        // on the ordering of the `scala.Map` they were stored in, which
        // is arbitrary. Choosing different identifiers for `foo` `bar` and
        // `baz` affected this ordering and whether or not it fail.
        // Nevertheless, here's a test case that used to fail, but now doesn't
        test - check.session("""
          @ object baz { val foo = 1 }

          @ object foo { val bar = 2 }

          @ import foo.bar

          @ import baz.foo

          @ bar
          res4: Int = 2
        """)

      }

      test("typeTermSeparation") {
        // Make sure that you can have a term and a type of the same name
        // coming from different places and they don't stomp over each other
        // (#199) and both are accessible.
        test - check.session("""
          @ val Foo = 1

          @ type Foo = Int

          @ Foo
          res2: Int = 1

          @ 2: Foo
          res3: Foo = 2
        """)

        test {
          val aliasedType =
            if (check.scala2) "Order" else "Seq"
          check.session(s"""
            @ object pkg1{ val Order = "lolz" }

            @ object pkg2{ type Order[+T] = Seq[T] }

            @ import pkg1._

            @ Order
            res3: String = "lolz"

            @ import pkg2._

            @ Seq(1): Order[Int]
            res5: $aliasedType[Int] = List(1)

            @ Seq(Order): Order[String]
            res6: $aliasedType[String] = List("lolz")
          """)
        }

        // Even though you can import the same-named type and term from different
        // places and have it work, if you import them both from the same place,
        // a single type or term of the same name will stomp over both of them.
        //
        // This is basically impossible to avoid in Scala unless we want to
        // generate forwarder objects to import from which is very difficult
        // (e.g. we would need to generate forwarder-methods for arbitrarily
        // complex method signatures) or generate ever-more-nested wrapper
        // objects for imports to make the later imports take priority (which
        // results in a quadratic number of class files)
        //
        // This is sufficiently edge-casey that I'm gonna call this a wontfix
        test - check.session("""
          @ object bar { val foo = 1; type foo = Int }

          @ object baz { val foo = 2 }

          @ import bar.foo

          @ import baz.foo

          @ foo
          res4: Int = 2

          @ 1: foo
          error: Compilation Failed
        """)
        // Prefix things properly in Scala-2.10 where the type printer is dumb
        test("paulp") {
          // Scala 3 can't import only the type or only the term of a name: importing a
          // class by name also imports the constructor proxy that lets one write `Paulp()`,
          // and importing the same name by name twice in the same scope is ambiguous, even if
          // one import only has a type and the other a term. So the imports Ammonite
          // generates for later cells, all in the same scope, can't keep the type of a name
          // from one place and its term from another, which is what this test checks.
          if (!check.scala2) "Disabled in Scala 3"
          else check.session(s"""
          @ import ammonite.testcode.paulp1._, ammonite.testcode.paulp2._

          @ new Paulp; Paulp // Paulp's example in #199
          res1_0: Paulp = paulp1.Paulp1
          res1_1: Paulp.type = paulp2.Paulp2

          @ val Paulp = 123 // Shadow the term but not the type

          @ new Paulp; Paulp // Shouldn't change
          res3_0: Paulp = paulp1.Paulp1
          res3_1: Int = 123

          @ object Paulp3{
          @   val Paulp = 1
          @   type Paulp = Array[Int]
          @ }

          @ import Paulp3._ // Actually shadow them now

          @ (new Paulp(0)).length; Paulp
          res6_0: Int = 0
          res6_1: Int = 1

          @ object Paulp4{ object Paulp{override def toString = "Paulp4"}}

          @ object Paulp5{ class Paulp{override def toString = "Paulp5"}}

          @ import Paulp4.Paulp, Paulp5.Paulp // cross import, shadow both

          @ Paulp
          res10: Paulp.type = Paulp4

          @ new Paulp
          res11: Paulp = Paulp5

          @ import ammonite.testcode.paulp1._ // individually import & shadow...

          @ new Paulp; Paulp
          res13_0: Paulp = paulp1.Paulp1
          res13_1: Paulp.type = Paulp4

          @ import ammonite.testcode.paulp2._ // one at a time...

          @ new Paulp; Paulp
          res15_0: Paulp = paulp1.Paulp1
          res15_1: Paulp.type = paulp2.Paulp2

          @ object Paulp6{ val Paulp = 1; type Paulp = Int }

          @ import Paulp6._ // This should shadow both

          @ Paulp: Paulp
          res18: Paulp = 1

          @ import Paulp4._

          @ Paulp
          res20: Paulp.type = Paulp4

          @ Paulp: Paulp // Improper shadowing! This is a known issue but hard to fix
          error: not found: type Paulp

          @ val Paulp = 12345

          @ import Paulp6.Paulp

          @ Paulp
          """)
        }
        test("objectFromClassPath") {
          // Importing an object from the class path mustn't import a type of the same
          // name too (Scala 3 used to take the class file of its static forwarders for one)
          check.session(s"""
          @ type Paulp = Int

          @ import ammonite.testcode.paulp2._

          @ (2: Paulp) + 1
          res2: Int = 3

          @ Paulp.toString
          res3: String = "paulp2.Paulp2"
        """)
        }
        test("paulpTypeRegression") {
          check.session(s"""
          @ type Paulp = Int

          @ import ammonite.testcode.paulp3.Paulp

          @ new Paulp
          res2: Paulp = paulp3.Paulp-class
        """)
        }
      }
    }
    test("rootPrefixed") {
      check.session("""
        @ import _root_.scala.util.Try
        import _root_.scala.util.Try

        @ val t = Try(2).get
        t: Int = 2

        @ Try(3).get
        res2: Int = 3
      """)
    }
    test("inBlock") {
      check.session("""
        @ {
        @   import scala.util.Try
        @   val n = Try(2).get
        @ }
        import scala.util.Try
        n: Int = 2
      """)
    }
    test("collapsing") {
      check.session("""
        @ object Foo{ val bar = 1 }

        @ import Foo.bar

        @ import Foo.{bar => _}

        @ bar
        res3: Int = 1
      """)
    }
    test("symbolicNames") {
      // Names that need backticks in the import selectors generated for later cells:
      // `*` is the wildcard in Scala 3, `<!` and `<?` start XML literals after `{` or whitespace
      check.session("""
        @ object ops { def `<!`(n: Int) = n + 1; def `<?`(n: Int) = n + 2; def *(n: Int) = n + 3; val Shape0 = 4 }

        @ import ops._

        @ 2
        res2: Int = 2

        @ `<!`(1) + `<?`(1) + *(1) + Shape0
        res3: Int = 13
      """)
    }
    test("shapelessBugMinimized") {
      check.session("""
        @ object f{ case class Foo()}

        @ import f.Foo

        @ val Foo = 1

        @ Foo
      """)
    }
    test("scala3Givens") {
      // Imports recorded for later cells must follow Scala 3 semantics:
      // `*` doesn't import givens, `given` only imports givens
      test("givenSelector") {
        if (check.scala2) "N/A"
        else check.session(s"""
          @ object A { def f = 1; given Ordering[String] = Ordering.String.reverse; val g = 2 }

          @ import A.given

          @ List("a", "c", "b").sorted
          res2: List[String] = List("c", "b", "a")

          @ g
          error: ${check.notFound("g")}

          @ f
          error: ${check.notFound("f")}
        """)
      }
      test("wildcardExcludesGivens") {
        if (check.scala2) "N/A"
        else check.session(s"""
          @ object B {
          @   given rev: Ordering[Int] = Ordering.Int.reverse
          @   def h = 3
          @   implicit val s: String = "s"
          @   extension (i: Int) def twice = i * 2
          @ }

          @ import B.*

          @ List(1, 3, 2).sorted
          res2: List[Int] = List(1, 2, 3)

          @ h
          res3: Int = 3

          @ implicitly[String]
          res4: String = "s"

          @ 2.twice
          res5: Int = 4

          @ rev
          error: ${check.notFound("rev")}
        """)
      }
      test("givenByType") {
        if (check.scala2) "N/A"
        else check.session(s"""
          @ object C {
          @   given Ordering[Int] = Ordering.Int.reverse
          @   given Ordering[String] = Ordering.String.reverse
          @   given [T](using o: Ordering[T]): Ordering[List[T]] = Ordering.Implicits.seqOrdering[List, T](using o)
          @   def k = 4
          @ }

          @ import C.{given Ordering[Int], given Ordering[List[?]]}

          @ List(1, 3, 2).sorted
          res2: List[Int] = List(3, 2, 1)

          @ List("a", "c", "b").sorted
          res3: List[String] = List("a", "b", "c")

          @ List(List(1), List(2)).sorted
          res4: List[List[Int]] = List(List(2), List(1))

          @ k
          error: ${check.notFound("k")}
        """)
      }
      test("mixed") {
        if (check.scala2) "N/A"
        else check.session(s"""
          @ object D {
          @   given rev: Ordering[Int] = Ordering.Int.reverse
          @   def f = 1
          @   def g = 2
          @ }

          @ import D.{f, given}

          @ List(1, 3, 2).sorted
          res2: List[Int] = List(3, 2, 1)

          @ f
          res3: Int = 1

          @ g
          error: ${check.notFound("g")}
        """)
      }
      test("byNameRenameMask") {
        if (check.scala2) "N/A"
        else check.session(s"""
          @ object E {
          @   given rev: Ordering[Int] = Ordering.Int.reverse
          @   def f = 1
          @   def g = 2
          @ }

          @ import E.{rev as r, f as _, *}

          @ List(1, 3, 2).sorted
          res2: List[Int] = List(3, 2, 1)

          @ r.compare(1, 2)
          res3: Int = 1

          @ g
          res4: Int = 2

          @ f
          error: ${check.notFound("f")}

          @ rev
          error: ${check.notFound("rev")}
        """)
      }
    }
    test("shapelessBugFull") {
      if (check.scala2) check.session("""
        @ import $ivy.`com.chuusai::shapeless:2.3.7`, shapeless.::

        @ implicit def :: = 1

        @ ::
      """)
    }
    test("languageImports") {
      // Language imports go at the top level of the generated code, and stay in effect in the
      // commands that follow. saferExceptions and pureFunctions are experimental in all the
      // Scala 3 versions we support, and pureFunctions can only be imported at the top level.
      test("experimental") {
        if (check.scala2) "N/A in Scala 2"
        else check.session("""
          @ import scala.language.experimental.saferExceptions
          import scala.language.experimental.saferExceptions

          @ def f(n: Int): Int throws Exception = if (n > 0) n else throw new Exception("neg")
          defined function f

          @ val n = try f(-1) catch { case _: Exception => 0 }
          n: Int = 0
        """)
      }
      test("topLevelOnly") {
        if (check.scala2) "N/A in Scala 2"
        else check.session("""
          @ import language.experimental.pureFunctions
          import language.experimental.pureFunctions

          @ val g: Int -> Int = _ + 1
          g: Int -> Int = ?

          @ g(2)
          res2: Int = 3
        """)
      }
      test("withOtherCode") {
        if (check.scala2) "N/A in Scala 2"
        else check.session("""
          @ {
          @   val k = 2
          @   import scala.language.experimental.{saferExceptions, pureFunctions}
          @   def f(n: Int): Int throws Exception = n * k
          @ }
          k: Int = 2
          import scala.language.experimental.{saferExceptions, pureFunctions}
          defined function f

          @ val g: Int -> Int = n => try f(n) catch { case _: Exception => 0 }
          g: Int -> Int = ?

          @ g(2)
          res2: Int = 4
        """)
      }
      test("mixed") {
        if (check.scala2) "N/A in Scala 2"
        else check.session("""
          @ import scala.util.Try, scala.language.experimental.saferExceptions, scala.util.Success
          import scala.util.Try, scala.language.experimental.saferExceptions, scala.util.Success

          @ def f(n: Int): Int throws Exception = n
          defined function f

          @ val n = try f(2) catch { case _: Exception => 0 }
          n: Int = 2

          @ Success(Try(n))
          res3: Success[Try[Int]] = Success(Success(2))
        """)
      }
      test("sourceVersion") {
        // only applies to the command it's in - a unit can't have more than one
        if (check.scala2) "N/A in Scala 2"
        else check.session("""
          @ import scala.language.`3.0-migration`
          import scala.language.`3.0-migration`

          @ import scala.language.`3.0`
          import scala.language.`3.0`

          @ val n = 2
          n: Int = 2
        """)
      }
      test("captureChecking") {
        // Capture checking changes the way code is parsed (`Logger^`, `() ->{l} Unit`), in the
        // commands that follow its import too
        val minorOpt = check.scalaVersion.split('.') match {
          case Array("3", minor, _*) => Some(minor.toInt)
          case _ => None
        }
        if (!minorOpt.exists(_ >= 10)) "N/A"
        else check.session("""
          @ import language.experimental.captureChecking
          import language.experimental.captureChecking

          @ class Logger extends caps.SharedCapability { def log(s: String): Int = s.length }
          defined class Logger

          @ def lazyLog(l: Logger^, s: String): () ->{l} Int = () => l.log(s)
          defined function lazyLog

          @ def withLogger[T](op: Logger^ => T): T = op(new Logger)
          defined function withLogger

          @ val n = withLogger(l => lazyLog(l, "abc")())
          n: Int = 3

          @ withLogger(l => lazyLog(l, "abc"))
          error: Capability `l` outlives its scope

          @ def f(g: Int -> Int, l: Logger^) = l.log("") + g(1)
          defined function f

          @ val m = withLogger(l => f(_ + 1, l))
          m: Int = 2
        """)
      }
      test("captureCheckingValues") {
        // Capture checking exempts the definitions of the REPL from some of its checks, which
        // would otherwise require explicit types and uses clauses everywhere, and prevent
        // cells from keeping capabilities in vals altogether
        val minorOpt = check.scalaVersion.split('.') match {
          case Array("3", minor, _*) => Some(minor.toInt)
          case _ => None
        }
        if (!minorOpt.exists(_ >= 10)) "N/A"
        else check.session("""
          @ import language.experimental.captureChecking
          import language.experimental.captureChecking

          @ class Logger extends caps.SharedCapability { def log(s: String): Int = s.length }
          defined class Logger

          @ val l = new Logger
          l: Logger = ?

          @ def f(x: Logger^): () ->{x} Int = () => x.log("abc")
          defined function f

          @ val g = f(l)
          g: () ->{l} Int = ?

          @ g()
          res5: Int = 3

          @ class Foo { def m() = l.log("ab") }
          defined class Foo

          @ new Foo().m()
          res7: Int = 2

          @ class Bar(val lg: Logger) { def m() = lg.log("a") }
          defined class Bar

          @ val b = Bar(l)
          b: Bar = ?

          @ b.m()
          res10: Int = 1

          @ def withLogger[T](op: Logger^ => T): T = op(new Logger)
          defined function withLogger

          @ val leaked = withLogger(l2 => () => l2.log("leak"))
          error: Capability `l2` outlives its scope
        """)
      }
      test("separationChecking") {
        val minorOpt = check.scalaVersion.split('.') match {
          case Array("3", minor, _*) => Some(minor.toInt)
          case _ => None
        }
        if (!minorOpt.exists(_ >= 10)) "N/A"
        else check.session("""
          @ import language.experimental.separationChecking
          import language.experimental.separationChecking

          @ class Ref(init: Int) extends caps.Mutable {
          @   private var v = init
          @   def get: Int = v
          @   update def set(x: Int): Unit = v = x
          @ }
          defined class Ref

          @ def swap(a: Ref^, b: Ref^): Unit = { val t = a.get; a.set(b.get); b.set(t) }
          defined function swap

          @ val x = Ref(1)
          x: Ref = ?

          @ val y = Ref(2)
          y: Ref = ?

          @ swap(x, y)

          @ val xy = (x.get, y.get)
          xy: (Int, Int) = (2, 1)

          @ swap(x, x)
          error: Separation failure
        """)
      }
      test("parsing") {
        // Like capture checking, other language features change the way code is parsed, but
        // the parser keeps track of them differently
        val minorOpt = check.scalaVersion.split('.') match {
          case Array("3", minor, _*) => Some(minor.toInt)
          case _ => None
        }
        if (!minorOpt.exists(_ >= 10)) "N/A"
        else check.session("""
          @ import scala.language.experimental.{modularity, multiSpreads}
          import scala.language.experimental.{modularity, multiSpreads}

          @ class C(tracked val n: Int)
          defined class C

          @ val c = C(2)
          c: C{val n: 2} = ?

          @ val m: 2 = c.n
          m: 2 = 2

          @ def sum(xs: Int*) = xs.sum
          defined function sum

          @ val a = Seq(1, 2); val b = Seq(3)
          a: Seq[Int] = List(1, 2)
          b: Seq[Int] = List(3)

          @ sum(a*, b*)
          res6: Int = 6
        """)
      }
      test("erased") {
        // Erased definitions can't be referenced by the code printing values
        val minorOpt = check.scalaVersion.split('.') match {
          case Array("3", minor, _*) => Some(minor.toInt)
          case _ => None
        }
        if (!minorOpt.exists(_ >= 10)) "N/A"
        else check.session("""
          @ import scala.language.experimental.erasedDefinitions
          import scala.language.experimental.erasedDefinitions

          @ erased val e: Int = 3
          e: Int = <erased>

          @ class Ev extends compiletime.Erased
          defined class Ev

          @ def needsEv(n: Int)(using Ev) = n
          defined function needsEv

          @ given Ev = new Ev
          given_Ev: Ev = <given>

          @ val ev = new Ev
          ev: Ev = <erased>

          @ needsEv(2)
          res6: Int = 2
        """)
      }
      test("deprecated") {
        // Scala 3.10 warns about imports of namedTuples, standard since 3.7. The warning is
        // only shown in the command the import is in, not in the ones it's carried over to.
        val minorOpt = check.scalaVersion.split('.') match {
          case Array("3", minor, _*) => Some(minor.toInt)
          case _ => None
        }
        if (!minorOpt.exists(_ >= 10)) "N/A"
        else check.session("""
          @ import scala.language.experimental.namedTuples
          warning: `experimental.namedTuples` is now standard

          @ val t = (a = 1, b = "x")
          warning:

          @ t.b
          warning:

          @ val n = 2
          n: Int = 2
        """)
      }
    }
  }
}
