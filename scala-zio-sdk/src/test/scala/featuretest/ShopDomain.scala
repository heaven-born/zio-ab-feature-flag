package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.{Call, ContextKind}
import org.bvakulenko.zio.abff.schema.FeatureFamily

// A test-only domain, independent of the givens and enums of the main code.
// Attributes live in the companions, so they are found through the implicit scope without imports.

final case class Account(id: String, country: String, age: Int)
object Account:
  given ContextKind[Account, "account"] = ContextKind[Account, "account"](
    "id"      -> Call(_.id),
    "country" -> Call(_.country),
    "age"     -> Call(_.age)
  )

/** The same entity as Account, as another part of the code sees it: kind "account" too.
  * Common attributes with Account: id, country. */
final case class GuestAccount(id: String, country: String, sessionId: String)
object GuestAccount:
  given ContextKind[GuestAccount, "account"] = ContextKind[GuestAccount, "account"](
    "id"        -> Call(_.id),
    "country"   -> Call(_.country),
    "sessionId" -> Call(_.sessionId)
  )

/** Another entity that also has a `country`. */
final case class Merchant(country: String, rating: Double)
object Merchant:
  given ContextKind[Merchant, "merchant"] = ContextKind[Merchant, "merchant"](
    "country" -> Call(_.country),
    "rating"  -> Call(_.rating)
  )

final case class Cart(total: Double, items: Int)
object Cart:
  given ContextKind[Cart, "cart"] = ContextKind[Cart, "cart"](
    "total" -> Call(_.total),
    "items" -> Call(_.items)
  )

final case class Device(os: String, apps: List[String])
object Device:
  given ContextKind[Device, "device"] = ContextKind[Device, "device"](
    "os"   -> Call(_.os),
    "apps" -> Call(_.apps)
  )

/** A context declared on a trait. */
trait Person:
  def name: String
object Person:
  given ContextKind[Person, "person"] = ContextKind[Person, "person"](
    "name" -> Call(_.name)
  )

/** A subtype of Person with a ContextKind of its own: a feature over Person still reads it as a "person". */
final case class Employee(name: String, team: String) extends Person
object Employee:
  given ContextKind[Employee, "employee"] = ContextKind[Employee, "employee"](
    "name" -> Call(_.name),
    "team" -> Call(_.team)
  )

/** Two ContextKinds for one type: a type is a context of exactly one kind. */
final case class TwoKinds(id: String)
object TwoKinds:
  given asFirst: ContextKind[TwoKinds, "first"] = ContextKind[TwoKinds, "first"]("id" -> Call(_.id))
  given asSecond: ContextKind[TwoKinds, "second"] = ContextKind[TwoKinds, "second"]("id" -> Call(_.id))

/** The "account" entity in an old model, with the age kept as a string. */
final case class LegacyAccount(id: String, age: String)
object LegacyAccount:
  given ContextKind[LegacyAccount, "account"] = ContextKind[LegacyAccount, "account"](
    "id"  -> Call(_.id),
    "age" -> Call(_.age)
  )

/** The same old model, with the age converted in its Call to the type Account uses. */
final case class ConvertedAccount(id: String, age: String)
object ConvertedAccount:
  given ContextKind[ConvertedAccount, "account"] = ContextKind[ConvertedAccount, "account"](
    "id"  -> Call(_.id),
    "age" -> Call(_.age.toInt)
  )

/** Has no ContextKind at all. */
final case class Coupon(code: String)

/** The ambient context C: its attributes are part of every feature's context. */
final case class RequestContext(region: String)
object RequestContext:
  given ContextKind[RequestContext, "request"] = ContextKind[RequestContext, "request"](
    "region" -> Call(_.region)
  )

/** Declares the kind "request", the kind of the ambient context RequestContext. */
final case class ProxyRequest(region: String)
object ProxyRequest:
  given ContextKind[ProxyRequest, "request"] = ContextKind[ProxyRequest, "request"](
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
  /** A second feature over Account: several features may share a type. */
  case CheckoutV2 extends ShopFeatures[Account]
  /** A trait type: subtypes are read as the trait. */
  case Staff extends ShopFeatures[Person]

object ShopFeatures:
  given FeatureFamily[ShopFeatures] = FeatureFamily.derived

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

/** account.age is an int in one feature and a string in another. */
enum AgeConflictFeatures[T]:
  case Current extends AgeConflictFeatures[Account]
  case Legacy extends AgeConflictFeatures[(LegacyAccount, Cart)]

object AgeConflictFeatures:
  given FeatureFamily[AgeConflictFeatures] = FeatureFamily.derived

/** account.age is an int everywhere: the old model converts it. */
enum ConvertedAgeFeatures[T]:
  case Current extends ConvertedAgeFeatures[Account]
  case Converted extends ConvertedAgeFeatures[ConvertedAccount]

object ConvertedAgeFeatures:
  given FeatureFamily[ConvertedAgeFeatures] = FeatureFamily.derived

enum TwoKindsFeatures[T]:
  case ByTwoKinds extends TwoKindsFeatures[TwoKinds]

enum CouponFeatures[T]:
  case ByCoupon extends CouponFeatures[Coupon]

/** Features over a type of the ambient context's kind. */
/** Only a tuple element has the ambient context's kind. */
enum TupleProxyFeatures[T]:
  case WithProxyOnly extends TupleProxyFeatures[(Account, ProxyRequest)]

enum ProxyFeatures[T]:
  case ByProxy extends ProxyFeatures[ProxyRequest]
  case WithProxy extends ProxyFeatures[(Account, ProxyRequest)]
