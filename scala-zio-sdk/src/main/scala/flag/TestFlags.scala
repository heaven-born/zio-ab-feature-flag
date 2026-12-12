package org.bvakulenko.zio.abff
package flag

import schema.FeatureSchemas

import zio.{Ref, Tag, UIO, URLayer, ZEnvironment, ZIO, ZLayer}

/** Flags set from code, for the tests of an app that uses the SDK: no server and no JSON. Values are typed by the
  * feature. A feature without a value serves its fallback, as without a flag.
  * {{{
  * val flags = TestFlags.layer[ShopFeatures, RequestInfo]   // provides TestFlags and the FlagStore
  *
  * test("the new checkout") {
  *   for
  *     _    <- ZIO.serviceWithZIO[TestFlags[ShopFeatures, RequestInfo]](_.set(NewCheckout, true))
  *     page <- checkoutPage(anna)
  *   yield assertTrue(page == "new")
  * }.provide(FeatureSchemas.layer[ShopFeatures, RequestInfo], flags, FeatureServiceLive.layer[ShopFeatures, RequestInfo]())
  * }}}
  * Changes apply at once, also to services already built: a test can switch a flag halfway. */
final class TestFlags[F[T, V] <: Feature[T, V], C] private (
  schemas: FeatureSchemas[F, C],
  store: LiveFlagStore[F],
  configs: Ref.Synchronized[Map[String, FlagConfig]]
):

  /** Every context gets `value`. */
  def set[T, V](feature: F[T, V], value: V)(using variationType: VariationType[V]): UIO[Unit] =
    change(feature)(_ => flag(feature, List(variationType.encode(value))))

  /** The contexts whose key attribute is one of `keys` get `value`; the others keep what they got (the fallback
    * when the feature had no value). The feature must have exactly one key attribute. */
  def set[T, V](feature: F[T, V], value: V, keys: String*)(using variationType: VariationType[V]): UIO[Unit] =
    change(feature) { current =>
      val base = current.getOrElse(flag(feature, List(variationType.encode(feature.fallback))))
      val json = variationType.encode(value)
      val variations =
        if base.variations.exists(_.value == json) then base.variations
        else base.variations :+ Variation(VariantKey(base.variations.size.toString), json)
      val key = variations.find(_.value == json).get.key
      val others = base.targets.map(t => t.copy(values = t.values.filterNot(keys.contains))).filter(_.values.nonEmpty)
      base.copy(variations = variations, targets = others :+ Target(key, keys.toList))
    }

  /** The feature serves its fallback again. */
  def clear[T, V](feature: F[T, V]): UIO[Unit] =
    configs.updateZIO(all => apply(all - feature.toString))

  /** Its variations keyed by their index: "0", "1"... */
  private def flag(feature: Feature[?, ?], values: List[zio.json.ast.Json]): FlagConfig =
    val variations = values.zipWithIndex.map((json, i) => Variation(VariantKey(i.toString), json))
    FlagConfig(FeatureName(feature.toString), on = true, variations, Nil, Serve.variation(variations.head.key), offVariation = variations.head.key)

  private def change(feature: Feature[?, ?])(f: Option[FlagConfig] => FlagConfig): UIO[Unit] =
    configs.updateZIO(all => apply(all.updated(feature.toString, f(all.get(feature.toString)))))

  /** Compiles every flag; a flag that does not fit its feature is a bug of the test, so it dies. */
  private def apply(all: Map[String, FlagConfig]): UIO[Map[String, FlagConfig]] =
    ZIO.succeed(store.update(schemas, all.values.toList)).flatMap {
      case Nil      => ZIO.succeed(all)
      case problems => ZIO.dieMessage(problems.mkString("\n"))
    }

object TestFlags:

  def layer[F[T, V] <: Feature[T, V], C](using
    Tag[FeatureSchemas[F, C]],
    Tag[TestFlags[F, C]],
    Tag[FlagStore[F]]
  ): URLayer[FeatureSchemas[F, C], TestFlags[F, C] & FlagStore[F]] =
    ZLayer.fromZIOEnvironment {
      for
        schemas <- ZIO.service[FeatureSchemas[F, C]]
        configs <- Ref.Synchronized.make(Map.empty[String, FlagConfig])
        store = LiveFlagStore[F]()
      yield ZEnvironment[TestFlags[F, C], FlagStore[F]](TestFlags(schemas, store, configs), store)
    }
