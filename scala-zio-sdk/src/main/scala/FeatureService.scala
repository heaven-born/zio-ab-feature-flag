package org.bvakulenko.zio.abff

import schema.{FeatureCaseInfo, FeatureSchemas, FeatureValuesOf}
import storage.PredicateCache

import zio.{Tag, TagK, ZIO, ZLayer}

import scala.compiletime.summonFrom

/** Checks features of the family FF (an enum whose cases are features).
  * C is the ambient context: a context (with its own ContextKind) taken from the ZIO environment and seen by
  * the rules of every feature, next to the contexts passed to `check`. */
trait FeatureService[FF[_], C] {

  def apply[K <: FF[F], F](v: K)(using info: FeatureCaseInfo[v.type, F]
  ): FeatureOps[F]

  trait FeatureOps[F]:

    inline def check[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    ): ZIO[R & C, E, A] = {
      summonFrom {
        case tuple: (G <:< Tuple) =>
          checkTupleImpl(gate)(control, treatment)(
            using tuple, FeatureValuesOf.derived[FF, F, F, C]
          )
        case feature: (G <:< F) =>
          checkFeatureImpl(gate)(control, treatment)(
            using feature, FeatureValuesOf.derived[FF, F, G, C]
          )
        case _ =>
          scala.compiletime.error("Context must be either a Tuple or a subtype of F")
      }
    }

    protected def checkTupleImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using
      G <:< Tuple,
      FeatureValuesOf[FF, F, F]
                                            ): ZIO[R & C, E, A]

    protected def checkFeatureImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using
      G <:< F,
      FeatureValuesOf[FF, F, G]
                                              ): ZIO[R & C, E, A]
    
}

/** Checks features of the family FF against the rules in the PredicateCache, with the ambient context C. */
final class FeatureServiceLive[FF[_], C: Tag](
  schemas: FeatureSchemas[FF, C],
  localStorage: PredicateCache[FF]
) extends FeatureService[FF, C] {

  def apply[K <: FF[F], F] (v: K) (using info: FeatureCaseInfo[v.type, F]):FeatureOps[F] = new FeatureOps[F] {

    protected def checkTupleImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using ev: G <:< Tuple, valuesOf: FeatureValuesOf[FF, F, F]): ZIO[R & C, E, A] =
      // G <: F, so the tuple can be read as the whole case type F.
      choose(valuesOf.values(gate))(control, treatment)


    protected def checkFeatureImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using ev: G <:< F, valuesOf: FeatureValuesOf[FF, F, G]): ZIO[R & C, E, A] =
      //TODO: add experiment info to open and closed ZIOs
      choose(valuesOf.values(gate))(control, treatment) //TODO: performance improvement is needed inside values/create.

    private def choose[R, E, A](values: List[(String, Any)])(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    ): ZIO[R & C, E, A] =
      ZIO.serviceWithZIO[C] { ambientContext =>
        val context = schemas.create(info.index, values, ambientContext)
        val pass = localStorage.predicates[v.type].exists(_.test(context))
        if (pass) control else treatment
      }

  }

}

object FeatureServiceLive {
  def layer[F[_]: TagK, C: Tag]: ZLayer[FeatureSchemas[F, C] & PredicateCache[F], Nothing, FeatureService[F, C]] =
    ZLayer.fromFunction(FeatureServiceLive[F, C](_, _))
}
