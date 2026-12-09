// Based on https://github.com/scala/scala3/blob/0c86ed878fb69a05e4ea5e87cfe0c527f93a3f21/directives-parser/src/main/scala/dotty/tools/directives/Lexer.scala

package ammonite.directives

import scala.collection.mutable

/**
 * Tokenizes the content of a single `//> using` directive line.
 *
 * The lexer receives the full line text (including the `//> ` prefix), the line number in the
 * original file (0-indexed), and the absolute offset of the start of the line in the file. It
 * produces a sequence of [[Token]]s with positions relative to the original file.
 *
 * Comma rule: a `,` is a [[Token.Comma]] separator only if immediately followed by whitespace or
 * end of content. A `,` embedded in a non-whitespace sequence is part of the identifier/value
 * token. This matches the behaviour of the original `using_directives` Java library.
 */
object Lexer {

  private def isWhitespace(c: Char): Boolean =
    c == ' ' || c == '\t' || c == '\r' || c == '\n' || c == '\f'

  /**
   * Tokenize a directive line into a flat [[Token]] sequence.
   *
   * @param lineText
   *   the full text of the line (e.g. `//> using dep com.lihaoyi::os-lib:0.11.4`)
   * @param lineNum
   *   0-indexed line number of this line in the original file
   * @param lineStartOffset
   *   absolute offset of the first character of `lineText` (its `//>`) in the original file
   * @param column
   *   0-indexed column of the first character of `lineText` in the original file
   * @param usingShift
   *   number of characters to add to indices from `using` onwards in `lineText`, to get indices
   *   in the original line (if `lineText` was normalized to have a single space between `//>`
   *   and `using`)
   * @return
   *   tokens produced from this line, ending with [[Token.Newline]]
   */
  def tokenize(
      lineText: String,
      lineNum: Int,
      lineStartOffset: Int,
      column: Int = 0,
      usingShift: Int = 0
  ): Seq[Token] = {
    val chars = lineText.toCharArray
    val length = chars.length
    val buf = mutable.ArrayBuffer.empty[Token]

    def pos(col: Int): Position = {
      val originalCol = if (col >= 4) col + usingShift else col
      Position(lineNum, column + originalCol, lineStartOffset + originalCol)
    }

    // Skip `//> ` (4 chars). The first character of useful content starts at col 4.
    var col = 4

    while (col < length) {
      val c = chars(col)
      if (isWhitespace(c))
        col += 1
      else if (c == '/' && col + 1 < length && chars(col + 1) == '/')
        // `//` at the start of a token: a comment, up to the end of the line, like in the
        // using_directives Java library (`//> using dep foo:bar:1.0 // a comment`)
        col = length
      else if (c == ',' && (col + 1 >= length || isWhitespace(chars(col + 1)))) {
        // Standalone comma: deprecated separator
        buf += Token.Comma(pos(col))
        col += 1
      } else if (c == '`') {
        // Backtick-quoted identifier: strip backticks, treat content as a bare Ident
        val startCol = col
        col += 1
        val sb = new StringBuilder
        var closed = false
        while (col < length && !closed) {
          if (chars(col) == '`')
            closed = true
          else
            sb += chars(col)
          col += 1
        }
        val text = sb.toString
        if (!closed)
          buf += Token.LexError("Unterminated backtick identifier", pos(startCol))
        else if (text.isEmpty)
          buf += Token.LexError("Empty backtick identifier", pos(startCol))
        else
          buf += Token.Ident(text, pos(startCol))
      } else if (c == '"') {
        // Double-quoted string literal
        val startCol = col
        col += 1
        val sb = new StringBuilder
        var closed = false
        var hadError = false
        while (col < length && !closed)
          chars(col) match {
            case '"' =>
              closed = true
              col += 1
            case '\\' if col + 1 < length =>
              col += 1
              chars(col) match {
                case 'n' => sb += '\n'
                case 't' => sb += '\t'
                case 'r' => sb += '\r'
                case 'b' => sb += '\b'
                case 'f' => sb += '\f'
                case '\\' => sb += '\\'
                case '"' => sb += '"'
                case '\'' => sb += '\''
                case 'u' =>
                  val hex = lineText.substring(col + 1, math.min(col + 5, length))
                  if (hex.length == 4 && hex.forall(Character.digit(_, 16) >= 0)) {
                    sb += Integer.parseInt(hex, 16).toChar
                    col += 4
                  } else {
                    hadError = true
                    buf += Token.LexError(
                      "Invalid unicode escape: \\" + "u" + hex.takeWhile(_ != '"'),
                      pos(startCol)
                    )
                  }
                case other =>
                  // not an escape sequence: keep the backslash, like in Windows paths
                  sb += '\\'
                  sb += other
              }
              col += 1
            case other =>
              sb += other
              col += 1
          }
        if (!closed)
          buf += Token.LexError("Unterminated string literal", pos(startCol))
        else if (!hadError)
          buf += Token.StringLit(sb.toString, pos(startCol))
        if (
          closed && col < length && !isWhitespace(chars(col)) &&
          !(chars(col) == ',' && (col + 1 >= length || isWhitespace(chars(col + 1))))
        )
          buf += Token.LexError(
            "Whitespace is required between values - a value cannot immediately follow a quote.",
            pos(col)
          )
      } else {
        // Bare identifier / value: consume until whitespace or (comma + whitespace/end)
        val startCol = col
        val sb = new StringBuilder
        var stop = false
        while (col < length && !stop) {
          val ch = chars(col)
          if (isWhitespace(ch))
            stop = true
          else if (ch == '"') {
            buf += Token.LexError(
              "Whitespace is required between values - a quote cannot immediately follow another value.",
              pos(col)
            )
            stop = true
          } else if (ch == ',' && (col + 1 >= length || isWhitespace(chars(col + 1))))
            // Comma followed by whitespace/end: stop here, don't consume the comma
            stop = true
          else {
            sb += ch
            col += 1
          }
        }
        val text = sb.toString
        if (text.nonEmpty)
          text match {
            case "using" => buf += Token.Using(pos(startCol))
            case "true" => buf += Token.BoolLit(true, pos(startCol))
            case "false" => buf += Token.BoolLit(false, pos(startCol))
            case _ =>
              // Bare tokens (including dotted keys like `test.dep`) are emitted as a single Ident.
              buf += Token.Ident(text, pos(startCol))
          }
      }
    }

    buf += Token.Newline(pos(length))
    buf.toList
  }
}
