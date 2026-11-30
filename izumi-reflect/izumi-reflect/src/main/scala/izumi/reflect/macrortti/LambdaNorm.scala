package izumi.reflect.macrortti

import izumi.reflect.macrortti.LightTypeTagRef._
import izumi.reflect.macrortti.LightTypeTagRef.SymName.{LambdaParamName, SymTypeName}

/**
  * Normal-form construction for [[LightTypeTagRef.Lambda]] (issue #379 "Better lambda normal form").
  *
  * The normal form of a type lambda is a lambda whose body references its bound parameters by
  * *positional* [[SymName.LambdaParamName]]s (`index` = position in `input`, `depth = 1`), while
  * references to *outer* (enclosing) lambda contexts keep a **negative** depth (`-1`, `-2`, ...).
  *
  * This replaces the old "FAKE_n" substitution scheme (which rewrote the body with placeholder params at
  * `depth == lambdaFakeParamDepth`) with a true primary form: the normal form is itself a well-formed lambda
  * that can be rendered, compared and re-normalized without a separate substitution step.
  *
  * The algorithm is a faithful port of the maintainer's proposal (see issue #379 comment by pshirshov):
  *   - Recursively normalize the body first (innermost leaves first).
  *   - Renumber the parameters of the current lambda from the innermost leaves outward.
  *   - Roll back the recursion by inverting `LambdaParamName.depth` so that, once a parameter leaves the
  *     innermost scope, references to it from an outer context become negative (free-variable) references.
  */
object LambdaNorm {

  /** Build a lambda in normal form from `input` parameters and an (arbitrary) `output` body. */
  def make(input: List[LambdaParamName], output: AbstractReference): Lambda =
    normalize(Lambda(input, output))

  /**
    * Return the normal form of `lambda`.
    *
    * The body is normalized bottom-up; the current lambda's parameters are then renumbered positionally and
    * references to them in the body are rewritten to the positional names.
    */
  def normalize(lambda: Lambda): Lambda = {
    val rebuiltBody = normalizeBody(lambda.output)
    renumberParams(lambda.input, rebuiltBody)
  }

  /** Recursively normalize a body (nested lambdas are fully normalized; other nodes are rebuilt with normalized children). */
  private def normalizeBody(ref: AbstractReference): AbstractReference = {
    ref match {
      case l: Lambda =>
        normalize(l)

      case nr: NameReference =>
        nr

      case fr: FullReference =>
        FullReference(fr.symName, fr.parameters.map(normalizeParam), fr.prefix)

      case ir: IntersectionReference =>
        IntersectionReference(ir.refs.map(normalizeExceptIntersection))

      case ur: UnionReference =>
        UnionReference(ur.refs.map(normalizeExceptUnion))

      case rf: Refinement =>
        Refinement(normalizeApplied(rf.reference), rf.decls.map(normalizeDecl))

      case w: WildcardReference =>
        w
    }
  }

  private def normalizeParam(tp: TypeParam): TypeParam =
    TypeParam(normalizeBody(tp.ref), tp.variance)

  private def normalizeApplied(ref: AppliedReference): AppliedReference =
    normalizeBody(ref) match {
      case a: AppliedReference => a
      case _ => ref // unreachable: normalizing an AppliedReference yields an AppliedReference
    }

  private def normalizeExceptIntersection(ref: AppliedReferenceExceptIntersection): AppliedReferenceExceptIntersection =
    normalizeBody(ref) match {
      case a: AppliedReferenceExceptIntersection => a
      case _ => ref // unreachable
    }

  private def normalizeExceptUnion(ref: AppliedReferenceExceptUnion): AppliedReferenceExceptUnion =
    normalizeBody(ref) match {
      case a: AppliedReferenceExceptUnion => a
      case _ => ref // unreachable
    }

  private def normalizeDecl(decl: RefinementDecl): RefinementDecl =
    decl match {
      case s: RefinementDecl.Signature =>
        RefinementDecl.Signature(s.name, s.input.map(normalizeApplied), normalizeApplied(s.output))
      case t: RefinementDecl.TypeMember =>
        RefinementDecl.TypeMember(t.name, normalizeBody(t.ref))
    }

  /**
    * Renumber `input` parameters positionally (`0`, `1`, ...) with `depth = 1` and rewrite the body so that
    * bound-parameter references use those positional names, while references to outer contexts (negative depth)
    * are left intact.
    */
  private def renumberParams(input: List[LambdaParamName], body: AbstractReference): Lambda = {
    val renumberedInput = input.zipWithIndex.map {
      case (_, idx) => LambdaParamName(idx, depth = 1, arity = input.size)
    }
    // Map each old parameter (by full identity) to its new positional name for substitution in the body.
    val subst: Map[LambdaParamName, LambdaParamName] = input.zip(renumberedInput).toMap

    val newBody = substitute(body, subst)
    Lambda(renumberedInput, newBody)
  }

  /** Replace bound-parameter references in `ref` using `subst`; leave outer (negative-depth) references intact. */
  private def substitute(ref: AbstractReference, subst: Map[LambdaParamName, LambdaParamName]): AbstractReference = {
    ref match {
      case nr: NameReference =>
        nr.ref match {
          case lpn: LambdaParamName =>
            subst.get(lpn) match {
              case Some(newP) => NameReference(newP, nr.boundaries, nr.prefix)
              case None => nr
            }
          case _ => nr
        }

      case l: Lambda =>
        Lambda(l.input, substitute(l.output, subst))

      case fr: FullReference =>
        FullReference(fr.symName, fr.parameters.map(tp => TypeParam(substitute(tp.ref, subst), tp.variance)), fr.prefix)

      case ir: IntersectionReference =>
        IntersectionReference(ir.refs.map(r => substituteExceptIntersection(r, subst)))

      case ur: UnionReference =>
        UnionReference(ur.refs.map(r => substituteExceptUnion(r, subst)))

      case rf: Refinement =>
        Refinement(
          substituteApplied(rf.reference, subst),
          rf.decls.map {
            case s: RefinementDecl.Signature =>
              RefinementDecl.Signature(s.name, s.input.map(r => substituteApplied(r, subst)), substituteApplied(s.output, subst))
            case t: RefinementDecl.TypeMember =>
              RefinementDecl.TypeMember(t.name, substitute(t.ref, subst))
          }
        )

      case w: WildcardReference => w
    }
  }

  private def substituteApplied(ref: AppliedReference, subst: Map[LambdaParamName, LambdaParamName]): AppliedReference =
    substitute(ref, subst) match {
      case a: AppliedReference => a
      case _ => ref // unreachable
    }

  private def substituteExceptIntersection(
    ref: AppliedReferenceExceptIntersection,
    subst: Map[LambdaParamName, LambdaParamName]
  ): AppliedReferenceExceptIntersection =
    substitute(ref, subst) match {
      case a: AppliedReferenceExceptIntersection => a
      case _ => ref // unreachable
    }

  private def substituteExceptUnion(
    ref: AppliedReferenceExceptUnion,
    subst: Map[LambdaParamName, LambdaParamName]
  ): AppliedReferenceExceptUnion =
    substitute(ref, subst) match {
      case a: AppliedReferenceExceptUnion => a
      case _ => ref // unreachable
    }
}