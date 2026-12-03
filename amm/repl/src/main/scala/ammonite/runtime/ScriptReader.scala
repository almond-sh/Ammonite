package ammonite.runtime

import ammonite.util.Util

import scala.util.control.NonFatal

/**
 * Reads scripts of a given kind, like the `.sc` files whose content is Scala code, to get
 * their code
 *
 * Script readers are registered by file extension (see
 * [[ammonite.interp.Interpreter.Parameters.scriptReaders]]), and are used for the scripts that
 * `import $file`, `import $exec` and `//> using script` load. This allows interpreter users to
 * accept other kinds of files as scripts, like Jupyter notebooks for Almond.
 */
trait ScriptReader {

  /**
   * The code of the script at `path`, or an error message if it can't be read
   *
   * The code is processed like the content of `.sc` files, so it can be split into several
   * blocks by lines holding only `@`, and start with using directives.
   */
  def read(path: os.Path): Either[String, String]
}

object ScriptReader {

  /** Reads files whose content is the code, like `.sc` files */
  object Plain extends ScriptReader {
    def read(path: os.Path): Either[String, String] =
      try Right(Util.normalizeNewlines(os.read(path)))
      catch {
        case NonFatal(e) => Left(s"Error reading $path: $e")
      }
  }

  /** The script reader of `.sc` files */
  val default: (String, ScriptReader) = ".sc" -> Plain

  /** The script readers Ammonite uses by default, by file extension */
  val defaults: Seq[(String, ScriptReader)] = Seq(default)

  /** The reader of a script, among readers registered by file extension */
  def find(readers: Seq[(String, ScriptReader)], path: os.Path): Option[(String, ScriptReader)] =
    readers.find { case (ext, _) => path.last.endsWith(ext) && path.last.length > ext.length }
}
