package org.bvakulenko.zio.abff
package storage

import schema.FeatureCaseInfo
import predicate.CompiledPredicate

import zio.{Ref, TagK, ZIO, ZLayer}

/** The compiled rules of every feature case, by case index (FeatureCaseInfo.index). */
trait PredicateCache[F[_]]:
  def predicates(featureIndex: Int): List[CompiledPredicate]

object PredicateCache:
  /** The rules of the feature case K, found by its index without a lookup. */
  extension [F[_], A](cache: PredicateCache[F])
    def predicates[K <: F[A]](using info: FeatureCaseInfo[K, A]): List[CompiledPredicate] =
      cache.predicates(info.index)

case class PredicateCacheLive[F[_]](ref : Ref[Map[Int, List[CompiledPredicate]]]) extends PredicateCache [F]{
  def predicates(featureIndex: Int): List[CompiledPredicate] = {
    List()
  }
}

object PredicateCacheLive {

  def layer[F[_]:TagK]: ZLayer[PredicateLoader[F], Nothing, PredicateCache[F]] =
    ZLayer.fromZIO {
      for
        ref <- Ref.make(Map.empty[Int, List[CompiledPredicate]])
        loader <- ZIO.service[PredicateLoader[F]]
        loaded = loader.load()
        _ <- ref.set(loaded)
      yield PredicateCacheLive[F](ref)
    }
}
