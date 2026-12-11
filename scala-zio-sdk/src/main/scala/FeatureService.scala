package org.bvakulenko.zio.abff

import flag.FlagStore
import schema.{FeatureCaseInfo, FeatureSchemas, FeatureValuesOf}

import zio.{Tag, ZIO, ZLayer}

import scala.util.control.NonFatal

/** Evaluates the features of the family FF (an enum of Features).
  * C is the ambient context: a context (with its own ContextKind) taken from the ZIO environment and seen by
  * the rules of every feature, next to the contexts passed to an evaluation. */
trait FeatureService[FF[T, V] <: Feature[T, V], C] {

  def apply[K <: FF[F, V], F, V](v: K)(using info: FeatureCaseInfo[v.type, F, V]): FeatureOps[F, V]

  trait FeatureOps[F, V]:

    /** The variation the flag serves for the gate (and the ambient context); the fallback if it cannot be evaluated.
      * The gate is a value of the feature's type (a member of a union, a subtype) or the whole tuple. */
    inline def variation[G <: F](gate: G): ZIO[C, Nothing, V] =
      evaluate(gate, FeatureValuesOf.derived[F, G]).map(_.value)

    /** `variation` with the index of the variation and the reason it was served. */
    inline def variationDetail[G <: F](gate: G): ZIO[C, Nothing, EvaluationDetail[V]] =
      evaluate(gate, FeatureValuesOf.derived[F, G])

    protected def evaluate[G <: F](gate: G, valuesOf: FeatureValuesOf[F, G]): ZIO[C, Nothing, EvaluationDetail[V]]

}

/** Evaluates the features of the family FF with the flags of the FlagStore and the ambient context C. */
final class FeatureServiceLive[FF[T, V] <: Feature[T, V], C: Tag](
  schemas: FeatureSchemas[FF, C],
  flags: FlagStore[FF]
) extends FeatureService[FF, C] {

  def apply[K <: FF[F, V], F, V](v: K)(using info: FeatureCaseInfo[v.type, F, V]): FeatureOps[F, V] =
    new FeatureOps[F, V] {

      protected def evaluate[G <: F](gate: G, valuesOf: FeatureValuesOf[F, G]): ZIO[C, Nothing, EvaluationDetail[V]] =
        ZIO.serviceWith[C] { ambientContext =>
          flags.flag(info.index) match
            case None =>
              EvaluationDetail(v.fallback, None, EvaluationReason.Error(ErrorKind.FlagNotFound))
            case Some(flag) =>
              try
                val (index, reason) = flag.evaluate(schemas.create(info.index, valuesOf.values(gate), ambientContext))
                EvaluationDetail(flag.variations(index).asInstanceOf[V], Some(index), reason)
              catch
                case NonFatal(e) =>
                  EvaluationDetail(v.fallback, None, EvaluationReason.Error(ErrorKind.Exception(String.valueOf(e.getMessage))))
        }
    }

}

object FeatureServiceLive {
  def layer[F[T, V] <: Feature[T, V], C: Tag](using
    Tag[FeatureSchemas[F, C]],
    Tag[FlagStore[F]],
    Tag[FeatureService[F, C]]
  ): ZLayer[FeatureSchemas[F, C] & FlagStore[F], Nothing, FeatureService[F, C]] =
    ZLayer.fromFunction((schemas: FeatureSchemas[F, C], flags: FlagStore[F]) =>
      FeatureServiceLive[F, C](schemas, flags): FeatureService[F, C]
    )
}
