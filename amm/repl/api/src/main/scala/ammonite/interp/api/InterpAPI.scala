package ammonite.interp.api

import ammonite.util.{Colors, Ref}
import coursierapi.{Dependency, Fetch, Repository}

import java.nio.file.Path

import scala.collection.mutable

object InterpBridge extends APIHolder[InterpAPI]

trait InterpAPI {

  /**
   * When running a script in `--watch` mode, re-run the main script if this
   * file changes. By default, this happens for all script files, but you can
   * call this to watch arbitrary files your script may depend on
   */
  def watch(p: Path): Unit

  /**
   * A generalization of [[watch]], allows watching arbitrary values and not
   * just the contents of file paths.
   */
  def watchValue[T](v: => T): T

  /**
   * The colors that will be used to render the Ammonite REPL in the terminal,
   * or for rendering miscellaneous info messages when running scripts.
   */
  val colors: Ref[Colors]

  /**
   * Tools related to loading external scripts and code into the REPL
   */
  def load: InterpLoad

  /**
   * resolvers to use when loading jars
   */
  def repositories: Ref[List[Repository]]

  /**
   * Functions that will be chained and called on the coursier
   * Fetch object right before they are run
   */
  val resolutionHooks: mutable.Buffer[Fetch => Fetch]

  /**
   * Exit the Ammonite REPL. You can also use Ctrl-D to exit
   */
  def exit = throw AmmoniteExit(())

  /**
   * Exit the Ammonite REPL. You can also use Ctrl-D to exit
   */
  def exit(value: Any) = throw AmmoniteExit(value)

  /**
   * Functions that will be chained and called on the
   * exitValue before the repl exits
   */
  val beforeExitHooks: mutable.Buffer[Any => Any]

  /**
   * Functions that will be called right after the code being run is interrupted,
   * like when pressing Ctrl-C in the REPL
   *
   * These are called from a thread other than the one running user code, and are
   * meant to stop things that interrupting that thread doesn't stop, like jobs running
   * on a cluster that the interrupted code was waiting for. Exceptions they throw
   * are caught and reported.
   */
  val postInterruptHooks: mutable.Buffer[() => Unit]

  implicit def scalaVersion: ScalaVersion

  /**
   * Names of the earlier commands / script blocks the code being run uses.
   *
   * Like `repl.usedEarlierDefinitions`, but also available when running scripts, where
   * there's no `repl`. The class-based code wrapper relies on it to null-ify references
   * to unused earlier wrappers.
   */
  def usedEarlierDefinitions: Seq[String]

  /**
   * The options passed to the compiler on top of the ones Ammonite passes itself: the ones
   * passed with `--scalac-option` on the command line, and the ones added with
   * [[addScalacOptions]].
   */
  def scalacOptions: Seq[String]

  /**
   * Adds options to pass to the compiler, like `-explain` or `-language:dynamics`
   *
   * They apply from the next REPL command or script block on.
   */
  def addScalacOptions(options: String*): Unit

  def _compilerManager: ammonite.compiler.iface.CompilerLifecycleManager
}

trait LoadJar {

  /**
   * Load a `.jar` file or directory into your JVM classpath
   */
  def cp(jar: Path): Unit

  /**
   * Load a `.jar` from a URL into your JVM classpath
   */
  def cp(jar: java.net.URL): Unit

  /**
   * Load one or more `.jar` files or directories into your JVM classpath
   */
  def cp(jars: Seq[Path]): Unit

  /**
   * Load a library from its maven/ivy coordinates
   */
  def ivy(coordinates: Dependency*): Unit
}

trait InterpLoad extends LoadJar {

  def module(path: Path): Unit

  def plugin: LoadJar

}
