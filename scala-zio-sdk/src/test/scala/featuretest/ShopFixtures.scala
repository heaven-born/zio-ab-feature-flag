package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.{FeatureService, FeatureServiceLive}
import org.bvakulenko.zio.abff.schema.FeatureSchemas
import org.bvakulenko.zio.abff.storage.PredicateCache
import org.bvakulenko.zio.abff.predicate.CompiledPredicate

import zio.{ULayer, ZLayer}

/** Predicates per feature case index, standing in for the predicate storage. */
final class StubPredicateCache[F[_]](byCase: Map[Int, List[CompiledPredicate]]) extends PredicateCache[F]:
  def predicates(featureIndex: Int): List[CompiledPredicate] =
    byCase.getOrElse(featureIndex, Nil)

object ShopFixtures:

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

  /** The schemas of the shop features, checked with RequestContext as the ambient context. */
  val schemas: FeatureSchemas[ShopFeatures, RequestContext] = FeatureSchemas[ShopFeatures, RequestContext]

  /** Qualified field name -> type name of a feature case's context. */
  def fieldsOf(feature: ShopFeatures[?]): Map[String, String] =
    schemas.schema(feature.ordinal).fields.map(f => f.qualifiedName -> f.attributeType.name).toMap

  /** A rule as it comes from the server, parsed, checked and compiled for a feature case. */
  def rule(feature: ShopFeatures[?], text: String): Either[String, CompiledPredicate] =
    schemas.compile(feature.ordinal, text)

  /** A service whose storage holds the given rules. */
  def service(rules: (ShopFeatures[?], String)*): FeatureService[ShopFeatures, RequestContext] =
    val compiled =
      rules
        .groupMap(_._1) { (feature, text) =>
          rule(feature, text).fold(error => throw IllegalArgumentException(s"Rule '$text': $error"), identity)
        }
        .map((feature, predicates) => feature.ordinal -> predicates.toList)
    FeatureServiceLive[ShopFeatures, RequestContext](schemas, StubPredicateCache[ShopFeatures](compiled))
