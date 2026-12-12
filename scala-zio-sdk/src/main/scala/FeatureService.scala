package org.bvakulenko.zio.abff

import analytics.Analytics
import flag.{CompiledFlag, FlagStore}
import schema.{FeatureCaseInfo, FeatureSchemas, FeatureValuesOf}

import zio.{Tag, UIO, ZIO, ZLayer}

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

/** Evaluates the features of the family FF with the flags of the FlagStore and the ambient context C.
  * An evaluation in an experiment is recorded as an exposure with Analytics (Analytics.disabled: none).
  * `hooks` run around every evaluation (EvaluationHook), in their order. */
final class FeatureServiceLive[FF[T, V] <: Feature[T, V], C: Tag](
  schemas: FeatureSchemas[FF, C],
  flags: FlagStore[FF],
  analytics: Analytics = Analytics.disabled,
  hooks: Seq[EvaluationHook] = Nil
) extends FeatureService[FF, C] {

  private val hookList = hooks.toVector

  def apply[K <: FF[F, V], F, V](v: K)(using info: FeatureCaseInfo[v.type, F, V]): FeatureOps[F, V] =
    new FeatureOps[F, V] {

      protected def evaluate[G <: F](gate: G, valuesOf: FeatureValuesOf[F, G]): ZIO[C, Nothing, EvaluationDetail[V]] =
        ZIO.serviceWithZIO[C] { ambientContext =>
          if hookList.isEmpty then served(gate, valuesOf, ambientContext)
          else
            val index = info.index
            val variationType = schemas.variationType(index)
            val context = HookContext(
              schemas.name(index),
              variationType.name,
              v.fallback,
              FeatureServiceLive.Provider,
              variationType.encode,
              () => schemas.contextValues(index, valuesOf.values(gate), ambientContext),
              schemas.keyField(index)
            )
            // Evaluated after the hooks' before
            EvaluationHook.around(hookList, context)(ZIO.suspendSucceed(served(gate, valuesOf, ambientContext)))
        }

      private def served[G <: F](gate: G, valuesOf: FeatureValuesOf[F, G], ambientContext: C): UIO[EvaluationDetail[V]] =
          flags.flag(info.index) match
            case None =>
              ZIO.succeed(EvaluationDetail(v.fallback, None, EvaluationReason.Error(ErrorKind.FlagNotFound)))
            case Some(flag) =>
              try
                lazy val context = schemas.create(info.index, valuesOf.values(gate), ambientContext)
                val (index, reason) = flag.evaluate(context)
                val detail = EvaluationDetail(flag.variations(index).asInstanceOf[V], Some(flag.keys(index)), reason)
                if !reason.experiment then ZIO.succeed(detail)
                else exposure(flag, reason, flag.keys(index), context).as(detail)
              catch
                case NonFatal(e) =>
                  ZIO.succeed(EvaluationDetail(v.fallback, None, EvaluationReason.Error(ErrorKind.Exception(String.valueOf(e.getMessage)))))

      private def exposure(flag: CompiledFlag, reason: EvaluationReason, variant: VariantKey, context: AnyRef) =
        // A rule without an id (a flag not from a server, which gives every rule one) cannot be told apart from the
        // others in the results: no exposure.
        val rule = reason match
          case EvaluationReason.RuleMatch(_, id, _) => id.map(RuleRef.Rule(_))
          case _                                    => Some(RuleRef.Fallthrough)
        (rule, flag.servedBy(reason).flatMap(_.experimentUnit(context))) match
          case (Some(rule), Some((unitKind, unitKey))) => analytics.exposure(schemas.name(info.index), rule, variant, unitKind, unitKey)
          case _                                       => ZIO.unit
    }

}

object FeatureServiceLive {

  /** The provider name hooks see (HookContext.provider): flags from this SDK's FlagStore. */
  val Provider = "abff"

  /** `hooks`: run around every evaluation (EvaluationHook). */
  def layer[F[T, V] <: Feature[T, V], C: Tag](hooks: EvaluationHook*)(using
    Tag[FeatureSchemas[F, C]],
    Tag[FlagStore[F]],
    Tag[FeatureService[F, C]]
  ): ZLayer[FeatureSchemas[F, C] & FlagStore[F], Nothing, FeatureService[F, C]] =
    ZLayer.fromFunction((schemas: FeatureSchemas[F, C], flags: FlagStore[F]) =>
      FeatureServiceLive[F, C](schemas, flags, hooks = hooks): FeatureService[F, C]
    )

  /** As `layer`, recording the exposures of experiments with Analytics. */
  def withAnalytics[F[T, V] <: Feature[T, V], C: Tag](hooks: EvaluationHook*)(using
    Tag[FeatureSchemas[F, C]],
    Tag[FlagStore[F]],
    Tag[FeatureService[F, C]]
  ): ZLayer[FeatureSchemas[F, C] & FlagStore[F] & Analytics, Nothing, FeatureService[F, C]] =
    ZLayer.fromFunction((schemas: FeatureSchemas[F, C], flags: FlagStore[F], analytics: Analytics) =>
      FeatureServiceLive[F, C](schemas, flags, analytics, hooks): FeatureService[F, C]
    )
}
