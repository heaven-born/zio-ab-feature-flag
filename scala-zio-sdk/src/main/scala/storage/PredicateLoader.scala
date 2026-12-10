package org.bvakulenko.zio.abff
package storage

import predicate.CompiledPredicate

import zio.{TagK, ULayer, ZLayer}

/** Loads the compiled rules of every feature case, by case index. */
trait PredicateLoader[F[_]]:
  def load(): Map[Int, List[CompiledPredicate]]

//TODO: load rules from the server and compile them with FeatureSchemas.compile
case class PredicateLoaderLive[F[_]]() extends PredicateLoader[F]:
  def load(): Map[Int, List[CompiledPredicate]] = Map()

object PredicateLoaderLive:
  def layer[F[_]: TagK]: ULayer[PredicateLoaderLive[F]] = ZLayer.succeed(PredicateLoaderLive[F]())
