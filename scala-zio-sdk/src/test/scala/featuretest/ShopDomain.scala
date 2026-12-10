package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.{Call, FeatureAttributes}
import org.bvakulenko.zio.abff.`macro`.ContextSchemas

// A test-only domain, independent of the givens and enums of the main code.
// Attributes live in the companions, so they are found through the implicit scope without imports.

final case class Account(id: String, country: String, age: Int)
object Account:
  given FeatureAttributes[Account, "account"] = FeatureAttributes[Account, "account"](
    "id"      -> Call(_.id),
    "country" -> Call(_.country),
    "age"     -> Call(_.age)
  )

/** The same entity as Account, as another part of the code sees it: kind "account" too.
  * Common attributes with Account: id, country. */
final case class GuestAccount(id: String, country: String, sessionId: String)
object GuestAccount:
  given FeatureAttributes[GuestAccount, "account"] = FeatureAttributes[GuestAccount, "account"](
    "id"        -> Call(_.id),
    "country"   -> Call(_.country),
    "sessionId" -> Call(_.sessionId)
  )

/** Another entity that also has a `country`. */
final case class Merchant(country: String, rating: Double)
object Merchant:
  given FeatureAttributes[Merchant, "merchant"] = FeatureAttributes[Merchant, "merchant"](
    "country" -> Call(_.country),
    "rating"  -> Call(_.rating)
  )

final case class Cart(total: Double, items: Int)
object Cart:
  given FeatureAttributes[Cart, "cart"] = FeatureAttributes[Cart, "cart"](
    "total" -> Call(_.total),
    "items" -> Call(_.items)
  )

final case class Device(os: String, apps: List[String])
object Device:
  given FeatureAttributes[Device, "device"] = FeatureAttributes[Device, "device"](
    "os"   -> Call(_.os),
    "apps" -> Call(_.apps)
  )

/** Has no FeatureAttributes at all. */
final case class Coupon(code: String)

/** The service context C: its attributes are part of every feature's context. */
final case class RequestContext(region: String)
object RequestContext:
  given FeatureAttributes[RequestContext, "request"] = FeatureAttributes[RequestContext, "request"](
    "region" -> Call(_.region)
  )

/** Declares the kind "request", the kind of the service context RequestContext. */
final case class ProxyRequest(region: String)
object ProxyRequest:
  given FeatureAttributes[ProxyRequest, "request"] = FeatureAttributes[ProxyRequest, "request"](
    "region" -> Call(_.region)
  )

/** One case per shape of a feature's context type. */
enum ShopFeatures[T]:
  /** A single type. */
  case Checkout extends ShopFeatures[Account]
  /** A union: one entity (one KIND) checked in places that see it as different types; only common attributes are visible. */
  case Payments extends ShopFeatures[Account | GuestAccount]
  /** A tuple: values of all types at once; attributes are qualified by KIND. */
  case Upsell extends ShopFeatures[(Account, Cart)]
  /** A tuple whose elements have an attribute of the same name. */
  case CrossBorder extends ShopFeatures[(Account, Merchant)]
  /** A tuple of three, with a List attribute. */
  case Mobile extends ShopFeatures[(Account, Device, Cart)]

object ShopFeatures:
  given ContextSchemas[ShopFeatures] = ContextSchemas.derived

/** A second feature family, to check that a service only takes its own features. */
enum OtherFeatures[T]:
  case Banner extends OtherFeatures[Account]

// Feature families that are wrong by construction. Their schemas are only derived inside
// typeCheck snippets, never at the top level.

enum SameKindFeatures[T]:
  case Pair extends SameKindFeatures[(Account, Account)]

enum MixedKindFeatures[T]:
  case AccountOrMerchant extends MixedKindFeatures[Account | Merchant]

enum MissingAttributesFeatures[T]:
  case WithCoupon extends MissingAttributesFeatures[(Account, Coupon)]

enum CouponFeatures[T]:
  case ByCoupon extends CouponFeatures[Coupon]

/** Features over a type of the service context's kind. */
enum ProxyFeatures[T]:
  case ByProxy extends ProxyFeatures[ProxyRequest]
  case WithProxy extends ProxyFeatures[(Account, ProxyRequest)]
