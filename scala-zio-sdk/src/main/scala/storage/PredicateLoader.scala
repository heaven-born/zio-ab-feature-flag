package org.bvakulenko.zio.abff
package storage

import predicate.CompiledPredicate
import schema.FeatureSchemas

import zio.{Tag, TagK, ZIO, ZLayer}

/** Loads the compiled rules of every feature case, by case index. */
trait PredicateLoader[F[_]]:
  def load(): Map[Int, List[CompiledPredicate]]

/** Rules given as text by feature name (as a server stores them), compiled against the feature schemas. */
final case class RulesPredicateLoader[F[_]](byIndex: Map[Int, List[CompiledPredicate]]) extends PredicateLoader[F]:
  def load(): Map[Int, List[CompiledPredicate]] = byIndex

object RulesPredicateLoader:

  /** Compiles every rule when the layer is built; fails with all problems (unknown feature, invalid rule). */
  def layer[F[_]: TagK, C: Tag](rules: Map[String, List[String]]): ZLayer[FeatureSchemas[F, C], String, PredicateLoader[F]] =
    ZLayer.fromZIO {
      ZIO.serviceWithZIO[FeatureSchemas[F, C]] { schemas =>
        val compiled =
          for (feature, texts) <- rules.toList
          yield schemas.indexOf(feature) match
            case None => Left(s"Unknown feature '$feature'")
            case Some(index) =>
              val results = texts.map(text => schemas.compile(index, text).left.map(e => s"Feature $feature, rule '$text': $e"))
              val errors = results.collect { case Left(e) => e }
              if errors.nonEmpty then Left(errors.mkString("\n"))
              else Right(index -> results.collect { case Right(p) => p })
        val errors = compiled.collect { case Left(e) => e }
        if errors.nonEmpty then ZIO.fail(errors.mkString("\n"))
        else ZIO.succeed(RulesPredicateLoader[F](compiled.collect { case Right(entry) => entry }.toMap))
      }
    }
