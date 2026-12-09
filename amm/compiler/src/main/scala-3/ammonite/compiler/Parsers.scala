package ammonite.compiler

import java.util.Map

import ammonite.compiler.internal.CompilerInternals
import ammonite.compiler.iface.{Compiler => _, Parser => IParser, _}
import ammonite.util.{ImportHookPlaceholder, ImportTree}
import ammonite.util.Util.CodeSource

import dotty.tools.dotc
import dotc.ast.untpd
import dotc.CompilationUnit
import dotc.core.Contexts.{ctx, Context}
import dotc.parsing.Tokens
import dotc.util.SourceFile

import scala.collection.mutable

class Parsers extends IParser {

  // FIXME Get via Compiler?
  private lazy val initCtx: Context =
    CompilerInternals.parserMaker.parsingContext()

  // From
  // https://github.com/lampepfl/dotty/blob/3.0.0-M3/
  //   compiler/src/dotty/tools/repl/ParseResult.scala/#L115-L120
  private def parseStats(using Context): List[untpd.Tree] = {
    val parser = CompilerInternals.parserMaker.parser(ctx.source)
    val stats = parser.blockStatSeq(outermost = true)
    parser.accept(Tokens.EOF)
    stats
  }

  // Adapted from
  // https://github.com/lampepfl/dotty/blob/3.0.0-M3/
  //   compiler/src/dotty/tools/repl/ParseResult.scala/#L163-L184
  /** Check if the input is incomplete.
   *
   *  This can be used in order to check if a newline can be inserted without
   *  having to evaluate the expression.
   */
  private def isComplete(sourceCode: String)(using Context): Boolean =
    val reporter = Compiler.newStoreReporter()
    val source   = SourceFile.virtual("<incomplete-handler>", sourceCode, maybeIncomplete = true)
    val unit     = CompilationUnit(source, mustExist = false)
    val localCtx = ctx.fresh
                      .setCompilationUnit(unit)
                      .setReporter(reporter)
    var needsMore = false
    reporter.withIncompleteHandler((_, _) => needsMore = true) {
      parseStats(using localCtx)
    }
    reporter.hasErrors || !needsMore

  private case class Parsed(
    reporter: dotc.reporting.StoreReporter,
    ctx: Context,
    needsMore: Boolean,
    stats: List[untpd.Tree]
  )

  /**
   * Parses `code` on its own, as the statements of a cell or of a script block.
   *
   * Some language features change the way code is parsed, like capture checking
   * (`import scala.language.experimental.captureChecking`), which makes the parser accept
   * capture sets, like in `File^` or `() ->{f} Unit`. When their imports are in `code`, the
   * parser takes them into account, but those of the previous cells or script blocks are still
   * in effect in `code`, and we don't know about them here, nor about the compiler options
   * enabling some of them. So if `code` doesn't parse, we try again with all of those features
   * enabled. That's enough to know where its statements start and end, and whether it's
   * complete. If they aren't actually enabled, the compiler reports the errors when compiling
   * `code`, at the right positions.
   */
  private def parseCode(name: String, code: String, maybeIncomplete: Boolean): Parsed = {
    def parse(languageImports: String) = {
      given Context = initCtx
      val reporter = Compiler.newStoreReporter()
      val source   = SourceFile.virtual(name, code, maybeIncomplete = maybeIncomplete)
      val unit     = CompilationUnit(source, mustExist = false)
      val unitCtx  = ctx.fresh
                        .setCompilationUnit(unit)
                        .setReporter(reporter)
      val localCtx = LanguageImports.enable(languageImports)(using unitCtx)
      var needsMore = false
      val stats = reporter.withIncompleteHandler((_, _) => needsMore = true) {
        parseStats(using localCtx)
      }
      Parsed(reporter, localCtx, needsMore, stats)
    }
    val parsed = parse("")
    if (parsed.reporter.hasErrors) {
      val withParsingFeatures = parse(LanguageImports.parsingFeatures)
      if (withParsingFeatures.reporter.hasErrors) parsed
      else withParsingFeatures
    }
    else parsed
  }

  private val BlockPat = """(?s)^\s*\{(.*)\}\s*$""".r
  private val OpenBlockPat = """^\s*\{""".r

  def split(
    code: String,
    ignoreIncomplete: Boolean = true,
    fileName: String = "(console)"
  ): Option[Either[String, Seq[String]]] =
    if (code.startsWith("package "))
      if (code.endsWith("\n\n")) Some(Right(Seq(code.stripSuffix("\n"))))
      else None
    else
      doSplit(code, ignoreIncomplete, fileName)
        .map(_.map(_.map(_._2)))

  private def doSplit(
    code: String,
    ignoreIncomplete: Boolean,
    fileName: String
  ): Option[Either[String, Seq[(Int, String)]]] = {
    val (code0, isIncompleteBlock) = code match {
      case BlockPat(wrapped) => (wrapped, false)
      case _ => (code, OpenBlockPat.findPrefixMatchOf(code).nonEmpty)
    }

    def parse(code: String) =
      parseCode("<splitter>", code, maybeIncomplete = true)
    val Parsed(reporter, localCtx, needsMore, stats) = parse(code0)
    given Context = localCtx

    // While a `{ ... }` block wrapping a multi-line command is being typed, its content is
    // parsed as a nested block, where things like `opaque type` aren't accepted, whereas they
    // are once the block is complete (and unwrapped by BlockPat). If the content parses fine
    // at the outermost level, the block is just missing its closing brace: wait for more input
    // (only when checking whether a REPL command is complete).
    lazy val stillTypingBlock =
      ignoreIncomplete && reporter.hasErrors && isIncompleteBlock && {
        val content = OpenBlockPat.replaceFirstIn(code0, " ")
        !parse(content).reporter.hasErrors
      }

    val nl = System.lineSeparator
    def errors = reporter
      .removeBufferedMessages
      .map { e =>
        val maybeMsg = scala.util.Try {
          CompilerInternals.messageRenderer.messageAndPos(e)
        }
        CompilerInternals.messageRenderer.stripColor(maybeMsg.getOrElse("???"))
      }
      .mkString(nl)

    if (reporter.hasErrors && !stillTypingBlock)
      Some(Left(s"$fileName$nl$errors"))
    else if (needsMore || reporter.hasErrors)
      None
    else {
      // The parser drops redundant braces around blocks - `{{ a }}` gives the same tree as
      // `{ a }`, whose span doesn't include the outer braces. Make the statements start at
      // their first brace, rather than leave it in the previous one.
      val startIndices = {
        val starts = stats.toArray.map(_.startPos.point)
        val prevEnds = 0 +: stats.toArray.map(_.span.end).dropRight(1)
        starts.zip(prevEnds).map {
          case (start, prevEnd) =>
            def inLineComment(braceIdx: Int) = {
              val lineStart = code0.lastIndexOf('\n', braceIdx) + 1
              code0.substring(math.max(lineStart, prevEnd), braceIdx).contains("//")
            }
            var idx = start
            var j = start - 1
            while (
              j >= prevEnd &&
              (code0(j).isWhitespace || (code0(j) == '{' && !inLineComment(j)))
            ) {
              if (code0(j) == '{') idx = j
              j -= 1
            }
            idx
        }
      }
      def startEndIndices = startIndices.iterator
        .zip(startIndices.iterator.drop(1) ++ Iterator(code0.length))
      val stmts = startEndIndices.map {
        case (start, end) =>
          code0.substring(start, end)
      }.toVector
      val statsAndStmts = stats.zip(stmts).zip(startIndices).iterator

      val stmts0 = new mutable.ListBuffer[(Int, String)]
      var current = Option.empty[(untpd.Tree, String, Int)]
      while (statsAndStmts.hasNext) {
        val next = statsAndStmts.next()
        val ((nextStat, nextStmt), nextIdx) = next
        (current, nextStat) match {
          // `import a.b, c.d` and `export a.b, c.d` are parsed as several trees
          case (Some((_: untpd.Import, stmt, idx)), _: untpd.Import)
              if stmt.startsWith("import ") && !nextStmt.startsWith("import ") =>
            current = Some((nextStat, stmt + nextStmt, idx))
          case (Some((_: untpd.Export, stmt, idx)), _: untpd.Export)
              if stmt.startsWith("export ") && !nextStmt.startsWith("export ") =>
            current = Some((nextStat, stmt + nextStmt, idx))
          case _ =>
            current.foreach { case (_, stmt, idx) => stmts0.+=((idx, stmt)) }
            current = Some((nextStat, nextStmt, nextIdx))
        }
      }
      current.foreach { case (_, stmt, idx) => stmts0.+=((idx, stmt)) }

      Some(Right(stmts0.toList))
    }
  }

  private def importExprs(i: untpd.Import): Seq[String] = {
    def exprs(t: untpd.Tree): List[String] =
      t match {
        case untpd.Ident(name) => name.decode.toString :: Nil
        case untpd.Select(qual, name) => name.decode.toString :: exprs(qual)
        case _ => Nil // ???
      }
    exprs(i.expr).reverse
  }

  def importHooks(statement: String): (String, Seq[ImportTree]) = {

    val Parsed(reporter, localCtx, needsMore, stats) =
      parseCode("<import-hooks-parser>", statement, maybeIncomplete = true)
    given Context = localCtx

    if (reporter.hasErrors || needsMore)
      (statement, Nil)
    else {
      var updatedStatement = statement
      var importTrees = Seq.newBuilder[ImportTree]
      stats.foreach {
        case i: untpd.Import =>
          val exprs = importExprs(i)
          if (exprs.headOption.exists(_.startsWith("$"))) {
            val start = i.startPos.point
            val end = {
              var initialEnd = i.endPos.point
              // kind of meh
              // In statements like 'import $file.foo.{a, b}', endPos points at 'b' rather than '}',
              // so we work around that here.
              if (updatedStatement.iterator.drop(start).take(initialEnd - start).contains('{')) {
                while (updatedStatement.length > initialEnd &&
                        updatedStatement.charAt(initialEnd).isWhitespace)
                  initialEnd = initialEnd + 1
                if (updatedStatement.length > initialEnd &&
                      updatedStatement.charAt(initialEnd) == '}')
                  initialEnd = initialEnd + 1
              }
              initialEnd
            }
            val selectors = i.selectors.map { sel =>
              val from = sel.name.decode.toString
              val to = sel.rename.decode.toString
              from -> Some(to).filter(_ != from)
            }
            val updatedImport =
              ImportHookPlaceholder(updatedStatement.substring(start, end).takeWhile(_ != '.'))
            updatedStatement = updatedStatement.patch(
              start,
              updatedImport + (" ") * (end - start - updatedImport.length),
              end - start
            )

            val prefixLen = if (updatedStatement.startsWith("import ")) "import ".length else 0
            importTrees += ImportTree(
              exprs,
              Some(selectors).filter(_.nonEmpty),
              start + prefixLen, end
            )
          }
        case _ =>
      }
      (updatedStatement, importTrees.result())
    }
  }

  def parseImportHooksWithIndices(
    source: CodeSource,
    statements: Seq[(Int, String)]
  ): (Seq[String], Seq[ImportTree]) = {

    val (updatedStatements, trees) = statements.map {
      case (startIdx, stmt) =>
        val (hookedStmts, parsedTrees) = importHooks(stmt)

        val updatedParsedTrees = parsedTrees.map { importTree =>
          importTree.copy(
            start = startIdx + importTree.start,
            end = startIdx + importTree.end
          )
        }

        (hookedStmts, updatedParsedTrees)
    }.unzip

    (updatedStatements, trees.flatten)
  }

  private val scriptSplitPattern = "(?m)^\\s*@[\\s\\n\\r]+".r

  def splitScript(
    rawCode: String,
    fileName: String
  ): Either[String, IndexedSeq[(String, Seq[String])]] =
    scriptBlocksWithStartIndices(rawCode, fileName)
      .left.map(_.getMessage)
      .map { blocks =>
        blocks
          .map { b =>
            // Like the Scala 2 parser, put the lines of the previous blocks before the code
            // of each block, so that the line numbers in error messages and stack traces
            // are those of the script, rather than the ones in the block.
            val previousLines = rawCode.iterator.take(b.startIndex).count(_ == '\n')
            val leading = System.lineSeparator() * previousLines + b.ncomment
            (leading, b.codeWithStartIndices.map(_._2))
          }
          .toVector
      }

  def scriptBlocksWithStartIndices(
    rawCode: String,
    fileName: String
  ): Either[IParser.ScriptSplittingError, Seq[IParser.ScriptBlock]] = {

    val bounds = {
      def allBounds = Iterator(0) ++ scriptSplitPattern.findAllMatchIn(rawCode).flatMap { m =>
        Iterator(m.start, m.end)
      } ++ Iterator(rawCode.length)
      allBounds
        .grouped(2)
        .map { case Seq(start, end) => (start, end) }
        .toVector
    }

    val blocks = bounds.zipWithIndex.map {
      case ((start, end), idx) =>
        val blockCode = rawCode.substring(start, end)
        doSplit(blockCode, false, fileName) match {
          case None =>
            Right(
              IParser.ScriptBlock(
                start,
                "",
                Seq((start, blockCode))
              )
            )
          case Some(Left(err)) => Left(err)
          case Some(Right(stmts)) =>
            Right(
              IParser.ScriptBlock(
                start,
                blockCode.take(stmts.headOption.fold(0)(_._1)),
                stmts.map { case (idx, stmt) => (idx + start, stmt) }
              )
            )
        }
    }

    val errors = blocks.collect { case Left(err) => err }
    if (errors.isEmpty)
      Right(blocks.collect { case Right(elem) => elem })
    else
      Left(new IParser.ScriptSplittingError(errors.mkString(System.lineSeparator)))
  }

  def defaultHighlight(buffer: Vector[Char],
                       comment: fansi.Attrs,
                       `type`: fansi.Attrs,
                       literal: fansi.Attrs,
                       keyword: fansi.Attrs,
                       notImplemented: fansi.Attrs,
                       reset: fansi.Attrs): Vector[Char] = {
    // Like in Scala 2, no specific colors for the names of definitions and for
    // annotations (that get highlighted like the rest of the code)
    val valDef = reset
    val annotation = reset
    new SyntaxHighlighting(
      reset,
      comment,
      keyword,
      valDef,
      literal,
      `type`,
      annotation,
      notImplemented
    ).highlight(buffer.mkString)(using initCtx).toVector
  }

  /**
   * Whether `code` only consists of object definitions (possibly with modifiers or
   * annotations, like `case object` or `private object`).
   *
   * Used by the class-based code wrapper, that wraps such code in a singleton rather
   * than in a class. That's needed for macros in particular, whose implementations must
   * be static.
   */
  def isObjDef(code: String): Boolean = {
    val parsed = scala.util.Try(parseCode("<obj-def-checker>", code, maybeIncomplete = false))
    parsed.toOption.exists { parsed =>
      !parsed.reporter.hasErrors &&
        parsed.stats.nonEmpty &&
        parsed.stats.forall(_.isInstanceOf[untpd.ModuleDef])
    }
  }

  def highlightIndices[T](buffer: Vector[Char],
                          ruleColors: PartialFunction[String, T],
                          endColor: T): Seq[(Int, T)] =
    // Not available in Scala 3: rule names in ruleColors are those of the Scala 2
    // fastparse grammar. Unused since ammonite-shell's path completion (its only
    // user) is gone.
    Seq((0, endColor), (999999999, endColor))
}

object Parsers extends Parsers
