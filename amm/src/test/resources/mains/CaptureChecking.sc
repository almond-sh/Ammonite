// Capture checking, enabled in the whole script, its later blocks included
import language.experimental.captureChecking

class Logger extends caps.SharedCapability:
  def log(s: String): Unit = println(s"log: $s")

def withLogger[T](op: Logger^ => T): T = op(new Logger)
@
def lazyLog(l: Logger^, s: String): () ->{l} Unit = () => l.log(s)
@
@main def run(count: Int = 1) =
  withLogger(l => lazyLog(l, s"count=$count")())
