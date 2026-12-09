package ammonite.compiler

import dotty.tools.dotc
import dotc.config.Feature
import dotc.core.Contexts.Context
import dotc.core.DenotTransformers.DenotTransformer
import dotc.core.Denotations.SingleDenotation
import dotc.core.Flags
import dotc.core.Phases.Phase
import dotc.core.NameOps._
import dotc.core.SymDenotations.SymDenotation
import dotc.core.Symbols.{getClassIfDefined, toDenot, Symbol}
import dotc.core.Annotations.Annotation

/**
 * Has capture checking see the wrappers of the REPL cells and scripts like it sees those of
 * dotty's REPL.
 *
 * Capture checking requires explicit types for the definitions seen from other compilation
 * units that capture capabilities, uses clauses for their classes, and that the objects whose
 * fields hold capabilities extend `Capability`. It exempts the definitions of dotty's REPL,
 * whose wrappers it recognizes by their names (`rs$line$1`, ...) and package (the empty one),
 * as these definitions are only seen through the REPL. Ours (`ammonite.$sess.cmd1`,
 * `ammonite.$file.foo`, ...) aren't, so that `val logger = new Logger` in a cell failed, as
 * did keeping a capability in a top-level val, even with an explicit type.
 *
 * The checks don't apply to definitions local to their compilation unit either, which is the
 * case of everything private and of everything in a private class. So we make the wrappers
 * private during capture checking only, from a phase just before it, and make them public
 * again in a phase right after it. The fields of the wrappers also get the
 * `caps.unsafe.untrackedCaptures` annotation meanwhile, so that the capabilities they hold
 * aren't attributed to the wrapper instances, which dotty doesn't do for its REPL wrappers
 * either. These phases change the denotations of the wrappers and of their fields for the
 * phases in between, like dotty's own phases change symbols, so that the trees, the TASTy
 * files, and the byte code don't see the change.
 */
object CaptureCheckingWrappers {

  /** The names of the capture checking phases, in the Scala 3 versions we support */
  private val captureCheckingPhaseNames = Set("setupCC", "cc")

  /** `phases`, with the phases making wrappers private around those of capture checking */
  def around(phases: List[List[Phase]]): List[List[Phase]] = {
    def isCaptureChecking(group: List[Phase]) =
      group.exists(p => captureCheckingPhaseNames.contains(p.phaseName))
    val first = phases.indexWhere(isCaptureChecking)
    val last = phases.lastIndexWhere(isCaptureChecking)
    if (first < 0) phases
    else
      phases.take(first) :::
        List(List(new WrapperVisibility(makePrivate = true))) :::
        phases.slice(first, last + 1) :::
        List(List(new WrapperVisibility(makePrivate = false))) :::
        phases.drop(last + 1)
  }

  /**
   * Whether `denot` is one of our top-level wrappers, a class in a package like
   * `ammonite.$sess` (but not a package like `ammonite.$file.foo`, which can't be transformed)
   */
  private def isTopLevelWrapper(denot: SymDenotation)(using Context): Boolean =
    denot.isClass && !denot.is(Flags.Package) && {
      val owner = denot.maybeOwner
      owner.is(Flags.PackageClass) && owner.fullName.toString.startsWith("ammonite.$")
    }

  /** Whether `denot` is a class user code is put in: a top-level wrapper or its `Helper` */
  private def isWrapperClass(denot: SymDenotation)(using Context): Boolean =
    isTopLevelWrapper(denot) || (
      denot.isClass &&
        !denot.is(Flags.Package) &&
        denot.name.stripModuleClassSuffix.toString == "Helper" &&
        isTopLevelWrapper(denot.maybeOwner.denot)
    )

  private def untrackedCapturesClass(using Context): Symbol =
    getClassIfDefined("scala.caps.unsafe.untrackedCaptures")

  private final class WrapperVisibility(makePrivate: Boolean)
      extends Phase with DenotTransformer {

    def phaseName: String =
      if (makePrivate) "ammoniteWrappersPrivate" else "ammoniteWrappersPublic"

    protected def run(using Context): Unit = ()

    def transform(ref: SingleDenotation)(using Context): SingleDenotation =
      // Leave everything as is when capture checking isn't used
      if (!Feature.ccEnabledSomewhere) ref
      else ref match {
        case denot: SymDenotation
            if denot.is(Flags.Private) != makePrivate && isTopLevelWrapper(denot) =>
          val flags =
            if (makePrivate) denot.flags | Flags.Private
            else denot.flags &~ Flags.Private
          denot.copySymDenotation(initFlags = flags)
        case denot: SymDenotation
            if denot.isTerm && !denot.is(Flags.Method) && isWrapperClass(denot.maybeOwner.denot) =>
          val annotClass = untrackedCapturesClass
          if (!annotClass.exists || denot.hasAnnotation(annotClass) == makePrivate) ref
          else {
            val annotations =
              if (makePrivate)
                Annotation(annotClass.asClass, denot.symbol.span) :: denot.annotations
              else
                denot.annotations.filter(_.symbol != annotClass)
            denot.copySymDenotation(annotations = annotations)
          }
        case _ => ref
      }
  }
}
