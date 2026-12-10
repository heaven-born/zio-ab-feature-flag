package org.bvakulenko.zio.abff

import schema.{FeatureCaseInfo, FeatureSchemas, FeatureValuesOf}
import storage.PredicateCache

import zio.{Tag, TagK, ZIO, ZLayer}

/** Checks features of the family FF (an enum whose cases are features).
  * C is the ambient context: a context (with its own ContextKind) taken from the ZIO environment and seen by
  * the rules of every feature, next to the contexts passed to `check`. */
trait FeatureService[FF[_], C] {

  def apply[K <: FF[F], F](v: K)(using info: FeatureCaseInfo[v.type, F]
  ): FeatureOps[F]

  trait FeatureOps[F]:

    /** Runs `control` if a rule of the feature matches the gate (and the ambient context), else `treatment`.
      * The gate is a value of the feature's type (a member of a union, a subtype) or the whole tuple.
      * Inline only to derive how to read the gate; the rest is in checkImpl. */
    inline def check[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    ): ZIO[R & C, E, A] =
      checkImpl(gate, FeatureValuesOf.derived[FF, F, G])(control, treatment)

    protected def checkImpl[G <: F, R, E, A](gate: G, valuesOf: FeatureValuesOf[FF, F, G])(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    ): ZIO[R & C, E, A]

}

/** Checks features of the family FF against the rules in the PredicateCache, with the ambient context C. */
final class FeatureServiceLive[FF[_], C: Tag](
  schemas: FeatureSchemas[FF, C],
  localStorage: PredicateCache[FF]
) extends FeatureService[FF, C] {

  def apply[K <: FF[F], F] (v: K) (using info: FeatureCaseInfo[v.type, F]):FeatureOps[F] = new FeatureOps[F] {

    //TODO: add experiment info to the control and treatment ZIOs
    protected def checkImpl[G <: F, R, E, A](gate: G, valuesOf: FeatureValuesOf[FF, F, G])(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    ): ZIO[R & C, E, A] =
      ZIO.serviceWithZIO[C] { ambientContext =>
        val context = schemas.create(info.index, valuesOf.values(gate), ambientContext)
        val pass = localStorage.predicates[v.type].exists(_.test(context))
        if (pass) control else treatment
      }

  }

}

object FeatureServiceLive {
  def layer[F[_]: TagK, C: Tag]: ZLayer[FeatureSchemas[F, C] & PredicateCache[F], Nothing, FeatureService[F, C]] =
    ZLayer.fromFunction(FeatureServiceLive[F, C](_, _))
}
