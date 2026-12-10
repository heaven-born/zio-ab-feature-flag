package org.bvakulenko.zio.abff
package storage

import schema.FeatureCaseInfo
import predicate.CompiledPredicate

import zio.{TagK, ZIO, ZLayer}

/** The compiled rules of every feature case, by case index (FeatureCaseInfo.index). */
trait PredicateCache[F[_]]:
  def predicates(featureIndex: Int): List[CompiledPredicate]

object PredicateCache:
  /** The rules of the feature case K, found by its index without a lookup. */
  extension [F[_], A](cache: PredicateCache[F])
    def predicates[K <: F[A]](using info: FeatureCaseInfo[K, A]): List[CompiledPredicate] =
      cache.predicates(info.index)

/** The rules the PredicateLoader gave when the layer was built. */
final case class PredicateCacheLive[F[_]](byIndex: Map[Int, List[CompiledPredicate]]) extends PredicateCache[F]:
  def predicates(featureIndex: Int): List[CompiledPredicate] = byIndex.getOrElse(featureIndex, Nil)

object PredicateCacheLive:

  def layer[F[_]: TagK]: ZLayer[PredicateLoader[F], Nothing, PredicateCache[F]] =
    ZLayer.fromZIO(ZIO.serviceWith[PredicateLoader[F]](loader => PredicateCacheLive[F](loader.load())))
