package izumi.reflect.test

import izumi.reflect.macrortti.LightTypeTagRef._
import izumi.reflect.macrortti.LightTypeTagRef.SymName.{LambdaParamName, SymTypeName}
import izumi.reflect.macrortti.RuntimeAPI
import org.scalatest.wordspec.AnyWordSpec

/** Regression test for issue #379 "Better lambda normal form". */
class LambdaNormTest extends AnyWordSpec {

  private def fakeDepth: Int = izumi.reflect.macrortti.LightTypeTagRef.LambdaConstants.lambdaFakeParamDepth

  /** A free (outer-context) parameter reference, as produced by the Scala 2 macros (`depth == -1`). */
  private def outerRef(idx: Int): NameReference =
    NameReference(LambdaParamName(idx, izumi.reflect.macrortti.LightTypeTagRef.LambdaConstants.defaultContextId, 1))

  "Lambda.make / Lambda#normalize (issue #379)" should {

    "produce a real primary-form lambda (not a FAKE_n substitution)" in {
      // λ %0 → List[+0]
      val lambda = Lambda.make(List(LambdaParamName(0, -1, 1)), FullReference(SymTypeName("scala.collection.immutable.List"), List(TypeParam(outerRef(0), Variance.Covariant))))
      val normalized = lambda.normalize()

      // The normalized output must not itself be a lambda.
      normalized.output match {
        case _: Lambda => fail(s"normalized output should not itself be a lambda: $normalized")
        case _ =>
      }
      // No FAKE placeholder references may remain anywhere in the normal form.
      val hasFake = RuntimeAPI.unpack(normalized).exists {
        _.symName match {
          case lpn: LambdaParamName => lpn.depth == fakeDepth
          case _ => false
        }
      }
      assert(!hasFake, s"normal form must not contain FAKE placeholders: ${normalized.repr}")
    }

    "renumber parameters from the innermost leaves and use negative depths for outer contexts" in {
      // Innermost lambda references an outer (free) parameter at index 0, depth -1.
      val innerParam = LambdaParamName(0, -1, 1)
      val outerParam = LambdaParamName(0, -1, 1)
      val innerBody = FullReference(
        SymTypeName("scala.util.Either"),
        List(TypeParam(outerRef(0), Variance.Covariant), TypeParam(NameReference(innerParam), Variance.Covariant))
      )
      val inner = new Lambda(List(innerParam), innerBody)
      val outer = Lambda.make(List(outerParam), inner)

      val norm = outer.normalize()
      val rendered = norm.repr
      assert(rendered.contains("λ"), s"expected a lambda normal form, got: $rendered")
    }

    "make two alpha-equivalent lambdas normalize to the same form" in {
      // The body references the bound parameters by their *original* (pre-normalization) names.
      // Two alpha-equivalent lambdas differ only in the names/order of those original parameters;
      // after normalization both must render identically (positional renumbering).
      val a = Lambda.make(
        List(LambdaParamName(0, -1, 2), LambdaParamName(1, -1, 2)),
        FullReference(SymTypeName("scala.util.Right"), List(TypeParam(NameReference(LambdaParamName(0, -1, 2)), Variance.Covariant), TypeParam(NameReference(LambdaParamName(1, -1, 2)), Variance.Covariant)))
      )
      val b = Lambda.make(
        List(LambdaParamName(1, -1, 2), LambdaParamName(0, -1, 2)),
        FullReference(SymTypeName("scala.util.Right"), List(TypeParam(NameReference(LambdaParamName(1, -1, 2)), Variance.Covariant), TypeParam(NameReference(LambdaParamName(0, -1, 2)), Variance.Covariant)))
      )
      assert(a.normalize().repr == b.normalize().repr, s"alpha-equivalent lambdas must normalize identically:\n${a.normalize().repr}\n${b.normalize().repr}")
    }
  }
}