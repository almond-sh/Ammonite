package ammonite.interp

import ammonite.compiler.iface.Parser
import ammonite.util.ImportTree
import ammonite.util.Util.CodeSource

/**
 * Commands starting with a cell magic line, like `%%python`, that the REPL leaves to execute
 * hooks (see [[ammonite.interp.api.InterpAPI.addExecuteHook]])
 *
 * Like the cell magics of IPython, such commands end with a blank line. The cell magic line
 * is a line starting with `%%`, directly followed by the name of the magic, and possibly by
 * arguments.
 */
object CellMagics {

  private def firstLine(code: String): String = {
    val idx = code.indexOf('\n')
    if (idx < 0) code else code.substring(0, idx)
  }

  /** The name of the cell magic a command starts with, if it starts with one */
  def name(code: String): Option[String] = {
    val line = firstLine(code).trim
    if (line.startsWith("%%") && line.length > 2 && isNameStart(line.charAt(2)))
      Some(line.drop(2).takeWhile(c => !c.isWhitespace))
    else
      None
  }

  private def isNameStart(c: Char): Boolean =
    c.isLetter || c == '_'

  /** Whether a cell magic command is complete, that is if its last line is blank */
  def isComplete(code: String): Boolean = {
    val idx = code.lastIndexOf('\n')
    idx >= 0 && code.substring(idx + 1).trim.isEmpty
  }

  /**
   * Parser of REPL input, that also accepts cell magic commands (as single statements), so that
   * the front-ends let them through once they're complete
   */
  final class CellMagicParser(underlying: Parser) extends Parser {
    def split(
        code: String,
        ignoreIncomplete: Boolean,
        fileName: String
    ): Option[Either[String, Seq[String]]] =
      if (name(code).isEmpty) underlying.split(code, ignoreIncomplete, fileName)
      else if (ignoreIncomplete && !isComplete(code)) None
      else Some(Right(Seq(code)))
    def parseImportHooksWithIndices(
        source: CodeSource,
        stmts: Seq[(Int, String)]
    ): (Seq[String], Seq[ImportTree]) =
      underlying.parseImportHooksWithIndices(source, stmts)
    def splitScript(
        rawCode: String,
        fileName: String
    ): Either[String, IndexedSeq[(String, Seq[String])]] =
      underlying.splitScript(rawCode, fileName)
    def scriptBlocksWithStartIndices(
        rawCode: String,
        fileName: String
    ): Either[Parser.ScriptSplittingError, Seq[Parser.ScriptBlock]] =
      underlying.scriptBlocksWithStartIndices(rawCode, fileName)
    def defaultHighlight(
        buffer: Vector[Char],
        comment: fansi.Attrs,
        `type`: fansi.Attrs,
        literal: fansi.Attrs,
        keyword: fansi.Attrs,
        notImplemented: fansi.Attrs,
        reset: fansi.Attrs
    ): Vector[Char] = {
      val code = buffer.mkString
      if (name(code).isEmpty)
        underlying.defaultHighlight(
          buffer,
          comment,
          `type`,
          literal,
          keyword,
          notImplemented,
          reset
        )
      else {
        // only the cell magic line is highlighted, as we don't know the language of the rest
        val line = firstLine(code)
        (keyword(line).render + code.drop(line.length)).toVector
      }
    }
    def isObjDef(code: String): Boolean =
      underlying.isObjDef(code)
  }
}
