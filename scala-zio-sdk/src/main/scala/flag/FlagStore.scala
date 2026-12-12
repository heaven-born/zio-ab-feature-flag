package org.bvakulenko.zio.abff
package flag

import schema.FeatureSchemas

import zio.{Tag, ZIO, ZLayer}

/** The compiled flags of the feature family F, by case index (FeatureCaseInfo.index). */
trait FlagStore[F[_, _]]:
  def flag(featureIndex: Int): Option[CompiledFlag]
  /** Where its flags stand now (EvaluationDetail.flags). */
  def state: FlagState = FlagState.Live

final case class FlagStoreLive[F[_, _]](byIndex: Map[Int, CompiledFlag]) extends FlagStore[F]:
  def flag(featureIndex: Int): Option[CompiledFlag] = byIndex.get(featureIndex)

object FlagStoreLive:

  /** Flags as a server sends them, compiled when the layer is built. Fails with every problem of every flag;
    * a feature without a flag serves its fallback. */
  def layer[F[_, _], C](configs: List[FlagConfig], segments: List[Segment] = Nil)(using
    Tag[FeatureSchemas[F, C]],
    Tag[FlagStore[F]]
  ): ZLayer[FeatureSchemas[F, C], String, FlagStore[F]] =
    ZLayer.fromZIO {
      ZIO.serviceWithZIO[FeatureSchemas[F, C]] { schemas =>
        val compiled = configs.map(config => schemas.compileFlag(config, segments).left.map(_.map(e => s"Flag ${config.feature}: $e")))
        val errors = compiled.collect { case Left(e) => e }.flatten
        val duplicates = configs.groupBy(_.feature).collect { case (feature, flags) if flags.size > 1 => s"Several flags for $feature" }
        if errors.nonEmpty || duplicates.nonEmpty then ZIO.fail((errors ++ duplicates).mkString("\n"))
        else ZIO.succeed(FlagStoreLive[F](compiled.collect { case Right(entry) => entry }.toMap): FlagStore[F])
      }
    }
