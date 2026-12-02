// Based on https://github.com/scala/scala3/blob/0c86ed878fb69a05e4ea5e87cfe0c527f93a3f21/directives-parser/src/main/scala/dotty/tools/directives/CommentExtractor.scala

package ammonite.directives

import scala.collection.mutable

/**
 * Scans a source file and extracts its `//> using` directive lines.
 *
 * Directives must appear in a preamble at the top of the file, before the first line of code. Only
 * blank lines, a `#!` shebang header at the beginning of the file, line comments and (possibly
 * nested) block comments can precede or be interleaved with them. Directives found after code are
 * ignored, with a warning. The lines in the result always have exactly one space between `//>`
 * and `using`.
 */
object CommentExtractor {

  private val bom = 0xfeff.toChar

  private def stripLeading(s: String): String =
    s.dropWhile(Character.isWhitespace(_))

  def extract(rawContent: IndexedSeq[Char]): ExtractorResult = {
    val content =
      if (rawContent.nonEmpty && rawContent(0) == bom) rawContent.drop(1)
      else rawContent
    val length = content.length
    val bomOffset = rawContent.length - content.length
    val diagnostics = mutable.ArrayBuffer.empty[UsingDirectiveDiagnostic]
    val directives = mutable.ArrayBuffer.empty[DirectiveLine]

    var offset = 0
    var lineNum = 0
    var codeStart = -1 // -1 means not yet found

    def currentLineText(lineStartOff: Int): String = {
      var end = lineStartOff
      while (end < length && content(end) != '\n') end += 1
      content.slice(lineStartOff, end).mkString
    }

    // Skip a block comment starting at `startOff` (which points to `/` of `/*`).
    // Returns the offset just after the closing `*/`, and the updated line number.
    // Supports nested block comments to match the Scala compiler.
    def skipBlockComment(startOff: Int, startLine: Int): (Int, Int) = {
      var off = startOff + 2 // skip `/*`
      var ln = startLine
      var depth = 1
      while (off < length - 1 && depth > 0)
        if (content(off) == '/' && content(off + 1) == '*') {
          depth += 1
          off += 2
        } else if (content(off) == '*' && content(off + 1) == '/') {
          depth -= 1
          off += 2
        } else {
          if (content(off) == '\n') ln += 1
          off += 1
        }
      if (depth > 0 && off < length) {
        if (content(off) == '\n') ln += 1
        off += 1
      }
      (off, ln)
    }

    def skipLine(lineStart: Int, lineContent: String): Unit = {
      offset = lineStart + lineContent.length
      if (offset < length && content(offset) == '\n') offset += 1
      lineNum += 1
    }

    def isBlank(c: Char): Boolean =
      c == ' ' || c == '\t' || c == '\r' || c == '\f'

    // Skips blanks and comments from `startOff` up to the end of the line (or, if a block
    // comment spans several lines, up to the end of the line where it ends). `//>` lines are
    // not skipped, as they're not ordinary comments. Returns the offset where the skipping
    // stopped (at a `\n` or at the end of the content if only comments and blanks were found,
    // or at the first non-comment character), the updated line number, and whether code was
    // found.
    def skipCommentsOnLine(startOff: Int, startLine: Int): (Int, Int, Boolean) = {
      var off = startOff
      var ln = startLine
      var code = false
      var done = false
      while (!done && off < length && content(off) != '\n') {
        val c = content(off)
        if (isBlank(c))
          off += 1
        else if (c == '/' && off + 1 < length && content(off + 1) == '*') {
          val (afterComment, newLine) = skipBlockComment(off, ln)
          off = afterComment
          ln = newLine
        } else if (
          c == '/' && off + 1 < length && content(off + 1) == '/' &&
          !(off + 2 < length && content(off + 2) == '>')
        )
          while (off < length && content(off) != '\n') off += 1
        else {
          code = true
          done = true
        }
      }
      (off, ln, code)
    }

    // Returns the content of a `//> using` directive, after `//>` and the spaces that follow it,
    // if `trimmed` is one.
    def usingDirective(trimmed: String): Option[String] =
      if (trimmed.startsWith("//>")) {
        val withoutLeading = trimmed.drop(3).dropWhile { c =>
          Character.isWhitespace(c) || Character.isSpaceChar(c)
        }
        val isUsing = withoutLeading.startsWith("using") && (
          withoutLeading.length == 5 ||
            Character.isWhitespace(withoutLeading.charAt(5)) ||
            Character.isSpaceChar(withoutLeading.charAt(5))
        )
        if (isUsing) Some(withoutLeading) else None
      } else
        None

    // Shebang header: either several lines starting with `#!` (like nix-shell ones), or `#!`
    // lines up to a line starting with `!#`, like the Scala 2 script runner accepts. Skipped
    // the same way as the interpreter does.
    if (length >= 2 && content(0) == '#' && content(1) == '!') {
      // look for a `!#` line
      var off = 0
      var ln = 0
      var endFound = false
      while (!endFound && off < length) {
        val lineContent = currentLineText(off)
        if (lineContent.startsWith("!#")) endFound = true
        off += lineContent.length
        if (off < length && content(off) == '\n') off += 1
        ln += 1
      }
      if (endFound) {
        offset = off
        lineNum = ln
      } else
        while (offset < length && currentLineText(offset).startsWith("#!"))
          skipLine(offset, currentLineText(offset))
    }

    while (offset < length && codeStart < 0) {
      val lineStart = offset

      // Determine what kind of line this is (without consuming it yet)
      val lineContent = currentLineText(lineStart)
      val trimmed = stripLeading(lineContent)

      if (trimmed.isEmpty)
        // Blank line
        skipLine(lineStart, lineContent)
      else if (trimmed.startsWith("/*")) {
        // Block comment: skip the whole comment, may span multiple lines, and the blanks or
        // other comments that follow it on the same line
        val commentStartOff = lineStart + lineContent.indexOf("/*")
        val (afterComments, newLine, foundCode) = skipCommentsOnLine(commentStartOff, lineNum)
        if (foundCode)
          // Non-blank, non-comment content after `*/` on the same line -> code starts.
          // lineNum isn't advanced, as the scan of the code restarts from this line.
          codeStart = lineStart
        else {
          offset = afterComments
          lineNum = newLine
          if (offset < length && content(offset) == '\n') offset += 1
          lineNum += 1
        }
      } else if (trimmed.startsWith("//") && !trimmed.startsWith("//>"))
        // Line comment (not a directive)
        skipLine(lineStart, lineContent)
      else
        usingDirective(trimmed) match {
          case Some(withoutLeading) =>
            val directiveColumn = lineContent.indexOf("//>")
            val adjustedOffset = lineStart + directiveColumn + bomOffset
            // Normalize the result to have exactly one space, and keep track of the number
            // of characters this removed or added, so that positions point to the original
            // source.
            val shift = trimmed.length - withoutLeading.length - 4
            directives += DirectiveLine(
              "//> " + withoutLeading,
              lineNum,
              adjustedOffset,
              directiveColumn + (if (lineNum == 0) bomOffset else 0),
              shift
            )
            skipLine(lineStart, lineContent)
          case None =>
            // First code line (including `//>` lines that aren't using directives)
            codeStart = lineStart
        }
    }

    // If we never found code, codeOffset is end of file
    val codeOffset = if (codeStart >= 0) codeStart else length

    // Continue scanning the rest of the file for post-code directives
    if (codeStart >= 0) {
      offset = codeStart
      var ln = lineNum

      while (offset < length) {
        val lineStart = offset
        val (afterComments, newLine, foundCode) = skipCommentsOnLine(lineStart, ln)
        offset = afterComments
        ln = newLine
        if (foundCode) {
          val lineContent = currentLineText(lineStart)
          if (offset == lineStart + lineContent.length - stripLeading(lineContent).length)
            for (directive <- usingDirective(stripLeading(lineContent))) {
              val msg =
                s"Ignoring using directive found after Scala code: ${stripLeading(lineContent).trim}"
              val linePos = Position(ln, 0, lineStart + bomOffset)
              diagnostics += UsingDirectiveDiagnostic(msg, DiagnosticSeverity.Warning, linePos)
            }
          while (offset < length && content(offset) != '\n') offset += 1
        }
        if (offset < length && content(offset) == '\n') offset += 1
        ln += 1
      }
    }

    ExtractorResult(directives.toList, codeOffset + bomOffset, diagnostics.toList)
  }
}
