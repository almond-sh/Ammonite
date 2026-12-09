package ammonite.compiler

import ammonite.compiler.internal.CompilerInternals
import ammonite.util.{ImportData, Name}

import dotty.tools.dotc
import dotc.ast.untpd
import dotc.core.Contexts.{ctx, Context}
import dotc.core.Symbols.NoSymbol
import dotc.util.SourceFile

/**
 * Language imports (`import scala.language.experimental.captureChecking`,
 * `import language.implicitConversions`, ...) in the Scala 3 REPL and scripts.
 *
 * Ammonite wraps the code of each cell / script block in an object or a class, so that the
 * language imports it contains would end up in a local scope. That is not allowed for
 * experimental ones ("Experimental feature local import may only be used under experimental
 * mode") nor for the ones affecting parsing (`captureChecking`, `pureFunctions`, source
 * versions, ...: "this language import is only allowed at the toplevel"). So [[Preprocessor]]
 * hoists the language imports of a cell to the top level of the code it generates, along with
 * those of the previous cells, which keep being in effect in the later ones, like they do in
 * dotty's REPL. [[AmmonitePhase]] records them along with the other imports of the cell.
 */
object LanguageImports {

  private val languagePrefix = Seq("scala", "language")
  private val experimentalPrefix = languagePrefix :+ "experimental"

  /** Whether `prefix` is the one of a language import, like `_root_.scala.language`. */
  def isLanguagePrefix(prefix: Seq[Name]): Boolean = {
    val raw = prefix.map(_.raw) match {
      case "_root_" +: rest => rest
      case other => other
    }
    raw == languagePrefix || raw == experimentalPrefix
  }

  /** Whether `name`, imported from `scala.language`, is a source version, like `3.0-migration`. */
  def isSourceVersion(name: String): Boolean =
    name.headOption.exists(_.isDigit) || name == "future" || name == "future-migration"

  /** Whether `data`, imported from `scala.language`, is a source version import. */
  def isSourceVersionImport(data: ImportData): Boolean =
    isLanguagePrefix(data.prefix) &&
      data.prefix.lastOption.map(_.raw).contains("language") &&
      isSourceVersion(data.fromName.raw)

  /**
   * Whether `data` is a language import that stays in effect in the cells that follow the
   * one it was made in.
   *
   * Source version imports don't: they only apply to the cell they're in, and a compilation
   * unit can't have more than one of them.
   */
  def isPersistentLanguageImport(data: ImportData): Boolean =
    isLanguagePrefix(data.prefix) && !isSourceVersionImport(data)

  /** Whether `tree` is a language import, like `import language.experimental.{a, b}`. */
  def isLanguageImport(tree: untpd.Tree)(using Context): Boolean =
    tree match {
      case i: untpd.Import => untpd.languageImport(i.expr).isDefined
      case _ => false
    }

  /**
   * Code enabling the language features that change the way code is parsed, like capture
   * checking (`T^`, `->`, `update def`, ...), `tracked` parameters, or multiple spreads in
   * calls.
   *
   * Feature names unknown to the compiler (which may be an older one) are fine here: the
   * parser doesn't check them.
   */
  val parsingFeatures: String =
    Seq(
      "import scala.language.postfixOps",
      "import scala.language.experimental.{captureChecking, erasedDefinitions, " +
        "methodBlockEndMarkers, modularity, multiSpreads, relaxedLambdaSyntax, subCases}"
    ).mkString(System.lineSeparator())

  /**
   * A context in which the language imports of `imports`, code like
   * `import scala.language.experimental.{a, b}`, are in effect, like they would be in code
   * following them.
   *
   * Some language imports change the way the code that follows them is parsed (capture
   * checking, `modularity`, source versions, ...). Code parsed on its own, like that of a
   * single statement or cell, needs those of earlier statements or cells. Dotty's parser keeps
   * track of them itself, in `ctx.compilationUnit` for some of them, and in the import
   * context of its scanner for the others. Having it parse `imports` takes care of both,
   * whatever the dotty version: the compilation unit of `ctx` gets updated, and the returned
   * context, derived from `ctx`, has the imports. Parse code with the returned context.
   */
  def enable(imports: String)(using Context): Context =
    if (imports.trim.isEmpty) ctx
    else {
      val source = SourceFile.virtual("<language-imports>", imports)
      // These imports went through the compiler already, or their errors are reported
      // when it compiles the code that has them
      val localCtx = ctx.fresh.setReporter(Compiler.newStoreReporter()).withSource(source)
      val parser = CompilerInternals.parserMaker.parser(source)(using localCtx)
      val stats = parser.blockStatSeq(outermost = true)
      // Like the parser does for the language imports it parses (see Parser.mkImport)
      stats.foldLeft(ctx) {
        case (c, imp: untpd.Import) if untpd.languageImport(imp.expr).isDefined =>
          c.importContext(imp, NoSymbol)
        case (c, _) => c
      }
    }
}
