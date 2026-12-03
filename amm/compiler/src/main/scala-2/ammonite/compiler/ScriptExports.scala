package ammonite.compiler

import ammonite.compiler.iface.CodeWrapper

import scala.reflect.internal.Flags
import scala.tools.nsc.Global
import scala.tools.nsc.transform.TypingTransformers

/**
 * Adds forwarders for imported members to the wrappers marked with
 * [[CodeWrapper.exportsMarker]], like Scala 3 export clauses do
 *
 * Scala 2 has no export clauses. The wrapper exposing all the blocks of a script (see
 * `Interpreter.exportsWrapperName`) is written with imports instead, followed by a marker.
 * Right after the typer, the imports of these wrappers are replaced by forwarders to the
 * members they import:
 * - methods, with the same signature as the members they forward to,
 * - stable members (vals, objects…), whose forwarders are stable and have their singleton
 *   types, so that paths through them are the same as paths through the members,
 * - types, as type aliases.
 * The default arguments and the setters of the imported members are forwarded too.
 */
class ScriptExports[G <: Global](val global: G) extends TypingTransformers {
  import global._

  private def isMarker(tree: Tree): Boolean =
    tree match {
      case v: ValDef => v.name.decoded.trim == CodeWrapper.exportsMarker
      case _ => false
    }

  def apply(unit: CompilationUnit): Unit =
    unit.body = new Transformer(unit).transform(unit.body)

  private class Transformer(unit: CompilationUnit) extends TypingTransformer(unit) {

    override def transform(tree: Tree): Tree =
      tree match {
        case impl: ImplDef if impl.impl.body.exists(isMarker) =>
          val cls = if (impl.symbol.isModule) impl.symbol.moduleClass else impl.symbol
          atOwner(cls) {
            val body = impl.impl.body.flatMap {
              case t if isMarker(t) =>
                cls.info.decls.unlink(t.symbol)
                Nil
              case Import(expr, selectors) =>
                forwarders(cls, expr, selectors.map(_.name))
              case t =>
                List(t)
            }
            val template = treeCopy.Template(impl.impl, impl.impl.parents, impl.impl.self, body)
            impl match {
              case c: ClassDef => treeCopy.ClassDef(c, c.mods, c.name, c.tparams, template)
              case m: ModuleDef => treeCopy.ModuleDef(m, m.mods, m.name, template)
            }
          }
        // wrappers are only nested in packages and other wrappers
        case _: PackageDef | _: ImplDef | _: Template =>
          super.transform(tree)
        case _ =>
          tree
      }

    private def forwarders(cls: Symbol, expr: Tree, names: List[Name]): List[Tree] = {
      val pre = expr.tpe
      val pos = expr.pos.focus

      def visible(sym: Symbol): Boolean =
        sym.exists && !sym.isPrivate && !sym.isProtected

      def forwardTerm(member: Symbol): Tree = {
        val stable = member.isStable
        var flags = Flags.METHOD | (member.flags & Flags.IMPLICIT)
        if (stable)
          flags |= Flags.STABLE
        val forwarder = cls.newMethod(member.name.toTermName, pos, flags)
        val info =
          if (stable) NullaryMethodType(singleType(pre, member))
          else pre.memberInfo(member).cloneInfo(forwarder)
        forwarder.setInfo(info)
        cls.info.decls.enter(forwarder)

        val target = gen.mkAttributedSelect(expr.duplicate, member)
        val targetWithTypeArgs =
          if (forwarder.typeParams.isEmpty) target
          else TypeApply(target, forwarder.typeParams.map(tparam => TypeTree(tparam.tpeHK)))
        val rhs0 = localTyper.typedPos(pos)(gen.mkForwarder(targetWithTypeArgs, forwarder.paramss))
        // the typer widens the type of the right-hand side, keep its singleton type
        val rhs = if (stable) rhs0.setType(info.resultType) else rhs0
        localTyper.typedPos(pos)(DefDef(forwarder, rhs))
      }

      def forwardType(member: Symbol): Tree = {
        val alias = cls.newAliasType(member.name.toTypeName, pos)
        val tparams = cloneSymbolsAtOwnerAndModify(
          member.typeParams,
          alias,
          _.asSeenFrom(pre, member.owner)
        )
        alias.setInfo(GenPolyType(tparams, typeRef(pre, member, tparams.map(_.tpeHK))))
        cls.info.decls.enter(alias)
        localTyper.typedPos(pos)(newTypeDef(alias, TypeTree(alias.info.resultType))())
      }

      val members = names.flatMap { name =>
        val termName = name.toTermName
        val terms = pre.member(termName).alternatives.filter(visible)
        val setters = pre.member(termName.setterName).alternatives.filter(visible)
        val defaultGetters = terms
          .flatMap { term =>
            term.paramss.flatten.zipWithIndex.collect {
              case (param, idx) if param.hasDefault =>
                pre.member(nme.defaultGetterName(term.name, idx + 1))
            }
          }
          .filter(visible)
        val types = List(pre.member(name.toTypeName)).filter(visible)

        terms ++ setters ++ defaultGetters ++ types
      }

      members.distinct.map(member =>
        if (member.isType) forwardType(member) else forwardTerm(member)
      )
    }
  }
}

object ScriptExports {
  def apply(g: Global)(unit: g.CompilationUnit): Unit =
    new ScriptExports[g.type](g).apply(unit)
}
