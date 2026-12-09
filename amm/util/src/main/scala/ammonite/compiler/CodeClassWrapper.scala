package ammonite.compiler

import ammonite.compiler.iface.{CodeWrapper, CompilerBuilderFactory, Parser}
import ammonite.util._
import ammonite.util.Util.{CodeSource, newLine, normalizeNewlines}

import scala.language.postfixOps

object CodeClassWrapper extends CodeWrapper {

  // We only need the parser to tell object definitions apart, and can't depend on a concrete
  // compiler from here - see ammonite.compiler.iface.CompilerBuilderFactory
  private lazy val parser: Parser = CompilerBuilderFactory.load().parser

  /*
   * The goal of this code wrapper is that the user code:
   * - should be in a class rather than a singleton,
   * - should see the previous commands results via instances of these classes,
   *   not referencing singletons along the way.
   *
   * Only dealing with class instances at runtime, rather than singletons, behaves
   * well wrt Java serialization. Singletons don't write their fields during serialization,
   * and re-compute them when deserialized. On the other hand, class instances serialize
   * and de-serialize their fields, as expected.
   *
   * It still allows users to wrap code in singletons rather than a class if they want to:
   * user code that solely consists of a singleton, is itself wrapped in a singleton,
   * rather than a class. This is useful for macro code, or definitions that are
   * themselves processed by macros (definitions in objects are easier to process from
   * macros).
   */
  private val userCodeNestingLevel = 2
  private val q = "\""
  private val tq = "\"\"\""
  override val wrapperPath: Seq[Name] = Seq(Name("instance"))
  def apply(
      code: String,
      source: CodeSource,
      imports: Imports,
      printCode: String,
      indexedWrapperName: Name,
      extraCode: String
  ) = {
    import source.pkgName
    val isObjDef = parser.isObjDef(code)

    if (isObjDef) {
      val top = CodeWrapper.packageDirectives(pkgName) + normalizeNewlines(s"""
$imports

object ${indexedWrapperName.backticked}{
  val instance: Helper.type = Helper
  def `$$main`() = instance.$$main()

  object Helper extends _root_.java.io.Serializable {
""")

      val bottom = normalizeNewlines(s"""\ndef `$$main`() = { $printCode }
  override def toString = "${indexedWrapperName.encoded}";
  $extraCode
}}
""")

      (top, bottom, userCodeNestingLevel)
    } else {

      val (reworkedImports, reqVals) = {

        // The values referencing earlier wrappers are named after them, unless an import
        // brings something in scope under that name, like the import of a script, brought in
        // scope under the name of its wrapper. Such a value would hide that import (with a
        // "permanently hidden" warning), and its script if it's a newer one with the same
        // name (like a script that changed, loaded again with another wrapper).
        val importedNames = imports.value.map(_.toName).toSet
        def valName(name: Name): Name =
          if (importedNames.contains(name))
            Iterator.from(1)
              .map(n => Name(s"${name.raw}$$$n"))
              .find(!importedNames.contains(_))
              .get
          else
            name

        val (l, reqVals0) = imports
          .value
          .map { data =>
            val prefix = Seq(Name("_root_")) ++ source.pkgName
            if (data.prefix.startsWith(prefix) && data.prefix.endsWith(wrapperPath)) {
              val name =
                valName(data.prefix.drop(prefix.length).dropRight(wrapperPath.length).last)
              (data.copy(prefix = Seq(name)), Seq(name -> data.prefix))
            } else
              (data, Nil)
          }
          .unzip

        (Imports(l), reqVals0.flatten)
      }

      val requiredVals = reqVals
        .distinct
        .groupBy(_._1)
        .map { case (k, v) => k -> v.map(_._2) }
        .toVector
        .sortBy(_._1.raw)
        .collect {
          case (key, Seq(path)) =>
            /*
             * Via __amm_usedThings, that itself relies on the used earlier definitions
             * reported by AmmonitePlugin (Scala 2) or AmmonitePhase (Scala 3), we can know
             * whether the current command uses things from each of the previous ones, and
             * null-ify the references to those that are unused. That way, the unused
             * commands don't prevent serializing this command.
             */
            val encoded = Util.encodeScalaSourcePath(path)
            s"val ${key.backticked}: $encoded.type = " +
              s"if (__amm_usedThings == null || __amm_usedThings($tq${key.raw}$tq)) $encoded " +
              s"else null.asInstanceOf[$encoded.type]$newLine"
          case (key, values) =>
            throw new Exception(
              "Should not happen - several required values with the same name " +
                s"(name: $key, values: $values)"
            )
        }
        .mkString

      val usedThingsSet: String = {
        if (reqVals.isEmpty) ""
        else
          // InterpBridge rather than ReplBridge, as the latter isn't set when running scripts.
          // If no interpreter is around (unlikely), keep all references (null set).
          "@_root_.scala.transient private val __amm_usedThings: " +
            "_root_.scala.collection.immutable.Set[_root_.java.lang.String] = {" +
            "val api = _root_.ammonite.interp.api.InterpBridge.value; " +
            "if (api == null) null else api.usedEarlierDefinitions.toSet}"
      }

      val top = CodeWrapper.packageDirectives(pkgName) + normalizeNewlines(s"""
object ${indexedWrapperName.backticked}{
  val wrapper = new ${indexedWrapperName.backticked}
  val instance = new wrapper.Helper
  def `$$main`() = instance.$$main()
}

final class ${indexedWrapperName.backticked} extends _root_.java.io.Serializable {

$usedThingsSet

override def toString = $q${indexedWrapperName.encoded}$q

$requiredVals
$reworkedImports

final class Helper extends _root_.java.io.Serializable{\n""")

      val bottom = normalizeNewlines(s"""\ndef `$$main`() = { $printCode }

  override def toString = "${indexedWrapperName.encoded}";
  $extraCode
}}
""")

      (top, bottom, userCodeNestingLevel)
    }
  }
}
