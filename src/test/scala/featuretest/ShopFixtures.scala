package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.{CompareOp, Expr, FeatureService, FeatureServiceLive, PredicateCache, TypedField}
import org.bvakulenko.zio.abff.asm.{CompiledPredicate, ContextSchema, ExprCompiler}
import org.bvakulenko.zio.abff.`macro`.ContextSchemas

import zio.{ULayer, ZLayer}

/** Predicates per feature case index, standing in for the predicate storage. */
final class StubPredicateCache[F[_]](byCase: Map[Int, List[CompiledPredicate]]) extends PredicateCache[F]:
  def predicates(futureCaseIndex: Int): List[CompiledPredicate] =
    byCase.getOrElse(futureCaseIndex, Nil)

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

  val requestContext: ULayer[RequestContext] = ZLayer.succeed(RequestContext("eu"))

  /** The schema the service builds the context of a feature case from. */
  def schemaOf(feature: ShopFeatures[?]): ContextSchema =
    ContextSchemas.schemaOf(summon[ContextSchemas[ShopFeatures]], feature.toString)

  def fieldsOf(feature: ShopFeatures[?]): Map[String, Class[?]] =
    schemaOf(feature).fields.map(f => f.name -> f.attributeType.runtimeClass).toMap

  /** A service whose storage holds the given rules, each compiled against its case's schema. */
  def service(rules: (ShopFeatures[?], Expr)*): FeatureService[ShopFeatures, RequestContext] =
    val compiled =
      rules
        .groupMap(_._1)((feature, expr) => ExprCompiler(schemaOf(feature)).compile(expr))
        .map((feature, predicates) => feature.ordinal -> predicates.toList)
    FeatureServiceLive[ShopFeatures, RequestContext](StubPredicateCache[ShopFeatures](compiled))

  def is(field: String, value: String): Expr = Expr.Compare(TypedField[String](field), CompareOp.Eq, value)
  def isNot(field: String, value: String): Expr = Expr.Compare(TypedField[String](field), CompareOp.NotEq, value)
  def oneOf(field: String, values: String*): Expr = Expr.In(TypedField[String](field), values.toSet)
  def intAtLeast(field: String, value: Int): Expr = Expr.Compare(TypedField[Int](field), CompareOp.Gte, value)
  def doubleAbove(field: String, value: Double): Expr = Expr.Compare(TypedField[Double](field), CompareOp.Gt, value)
  def and(left: Expr, right: Expr): Expr = Expr.And(left, right)
  def or(left: Expr, right: Expr): Expr = Expr.Or(left, right)
