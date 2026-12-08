package ammonite.session

import ammonite.DualTestRepl
import ammonite.repl.Repl
import ammonite.util.{Evaluated, Res}
import utest._

import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration.DurationInt

/**
 * Lines run concurrently from several threads, like the cells of the subshells of Jupyter
 * kernels do
 */
object ConcurrentLinesTests extends TestSuite {

  val tests = Tests {
    println("ConcurrentLinesTests")
    val check = new DualTestRepl()

    test("runWhileAnotherLineRuns") {
      check.session("""
        @ val latch = new java.util.concurrent.CountDownLatch(1)
      """)

      for (repl <- check.repls) {
        def processLine(code: String, line: Int): Res[Evaluated] = {
          val stmts = ammonite.compiler.Parsers.split(code) match {
            case Some(Right(stmts)) => stmts
            case other => sys.error(s"Error splitting '$code': $other")
          }
          val res = repl.interp.processLine(code, stmts, line, silent = false, () => ())
          Repl.handleOutput(repl.interp, res)
          res
        }

        // Waits for the line below, run from another thread. Running a line used to hold the
        // interpreter lock, which prevented the other one from being compiled and run.
        val waiting = Future {
          processLine(
            "val released = latch.await(20, java.util.concurrent.TimeUnit.SECONDS)",
            1000
          )
        }(ExecutionContext.global)

        val releaseRes = processLine("val released0 = { latch.countDown(); true }", 1001)
        assert(releaseRes.isSuccess)

        val waitingRes = Await.result(waiting, 30.seconds)
        assert(waitingRes.isSuccess)
      }

      // the waiting line didn't time out, and the definitions of both lines are in scope
      check.session("""
        @ val both = released && released0
        both: Boolean = true
      """)
    }
  }
}
