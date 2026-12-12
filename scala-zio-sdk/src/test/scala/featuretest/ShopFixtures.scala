package org.bvakulenko.zio.abff.featuretest

import scala.language.implicitConversions
import org.bvakulenko.zio.abff.FeatureName
import org.bvakulenko.zio.abff.{Feature, FeatureService, FeatureServiceLive, FlagConfig, FlagRule, Serve, VariantKey, Variation}
import org.bvakulenko.zio.abff.flag.FlagStoreLive
import org.bvakulenko.zio.abff.predicate.CompiledPredicate
import org.bvakulenko.zio.abff.schema.FeatureSchemas

import zio.{Tag, ULayer, ZLayer}
import zio.json.ast.Json

object ShopFixtures:

  // Test flags name their variations by index, as migrated flags do ("0", "1"...): `import ShopFixtures.given`
  given Conversion[Int, VariantKey] = i => VariantKey(i.toString)
  given Conversion[List[Json], List[Variation]] = values => keyed(values*)
  def keyed(values: Json*): List[Variation] = values.toList.zipWithIndex.map((v, i) => Variation(VariantKey(i.toString), v))

  val adult: Account = Account("a-1", "DE", 30)
  val teen: Account = Account("a-2", "DE", 16)
  val french: Account = Account("a-3", "FR", 40)

  val germanGuest: GuestAccount = GuestAccount("g-1", "DE", "s-1")
  val frenchGuest: GuestAccount = GuestAccount("g-2", "FR", "s-2")

  val germanShop: Merchant = Merchant("DE", 4.5)
  val frenchShop: Merchant = Merchant("FR", 3.0)

  val bigCart: Cart = Cart(250.0, 5)
  val smallCart: Cart = Cart(20.0, 1)

  val iphone: Device = Device("ios", List("wallet", "maps"))
  val android: Device = Device("android", Nil)

  val coupon: Coupon = Coupon("SPRING")

  val ann: Employee = Employee("ann", "ops")

  val eu: RequestContext = RequestContext("eu")
  val us: RequestContext = RequestContext("us")

  val requestContext: ULayer[RequestContext] = ZLayer.succeed(eu)

  /** The schemas of the shop features, with RequestContext as the ambient context. */
  val schemas: FeatureSchemas[ShopFeatures, RequestContext] = FeatureSchemas[ShopFeatures, RequestContext]

  /** Qualified field name -> type name of a feature case's context. */
  def fieldsOf(feature: ShopFeatures[?, ?]): Map[String, String] =
    schemas.schema(feature.ordinal).fields.map(f => f.qualifiedName -> f.attributeType.name.name).toMap

  /** A rule as it comes from the server, parsed, checked and compiled for a feature case. */
  def rule(feature: ShopFeatures[?, ?], text: String): Either[String, CompiledPredicate] =
    schemas.compile(feature.ordinal, text)

  /** A service over flags, compiled as FlagStoreLive does. */
  def serviceOf[F[T, V] <: Feature[T, V]](
    schemas: FeatureSchemas[F, RequestContext],
    flags: FlagConfig*
  ): FeatureService[F, RequestContext] =
    val compiled = flags.map(flag => schemas.compileFlag(flag).fold(e => throw IllegalArgumentException(e.mkString("; ")), identity))
    FeatureServiceLive[F, RequestContext](schemas, FlagStoreLive[F](compiled.toMap))

  /** A service whose Boolean flags serve true when one of the given rules of the feature matches, else false. */
  def service(rules: (ShopFeatures[?, ?], String)*): FeatureService[ShopFeatures, RequestContext] =
    val flags = rules.groupMap(_._1)(_._2).map { (feature, texts) =>
      FlagConfig(
        feature = FeatureName(feature.toString),
        on = true,
        variations = keyed(Json.Bool(false), Json.Bool(true)),
        rules = texts.toList.map(FlagRule(_, 1)),
        fallthrough = Serve.variation(0),
        offVariation = 0
      )
    }
    serviceOf(schemas, flags.toSeq*)
