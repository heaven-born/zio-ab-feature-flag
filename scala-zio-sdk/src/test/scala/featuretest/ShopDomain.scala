package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.{Attribute, ContextKind, Feature, Key}
import zio.json.{DeriveJsonCodec, JsonCodec}
import org.bvakulenko.zio.abff.schema.FeatureFamily

// A test-only domain, independent of the givens and enums of the main code.
// Attributes live in the companions, so they are found through the implicit scope without imports.

final case class Account(id: String, country: String, age: Int)
object Account:
  given ContextKind[Account, "account"] = ContextKind[Account, "account"](
    "id"      -> Key(_.id),
    "country" -> Attribute(_.country),
    "age"     -> Attribute(_.age)
  )

/** The same entity as Account, as another part of the code sees it: kind "account" too.
  * Common attributes with Account: id, country. */
final case class GuestAccount(id: String, country: String, sessionId: String)
object GuestAccount:
  given ContextKind[GuestAccount, "account"] = ContextKind[GuestAccount, "account"](
    "id"        -> Key(_.id),
    "country"   -> Attribute(_.country),
    "sessionId" -> Attribute(_.sessionId)
  )

/** Another entity that also has a `country`. */
final case class Merchant(country: String, rating: Double)
object Merchant:
  given ContextKind[Merchant, "merchant"] = ContextKind[Merchant, "merchant"](
    "country" -> Attribute(_.country),
    "rating"  -> Attribute(_.rating)
  )

final case class Cart(total: Double, items: Int)
object Cart:
  given ContextKind[Cart, "cart"] = ContextKind[Cart, "cart"](
    "total" -> Attribute(_.total),
    "items" -> Attribute(_.items)
  )

final case class Device(os: String, apps: List[String])
object Device:
  given ContextKind[Device, "device"] = ContextKind[Device, "device"](
    "os"   -> Attribute(_.os),
    "apps" -> Attribute(_.apps)
  )

/** A context declared on a trait. */
trait Person:
  def name: String
object Person:
  given ContextKind[Person, "person"] = ContextKind[Person, "person"](
    "name" -> Attribute(_.name)
  )

/** A subtype of Person with a ContextKind of its own: a feature over Person still reads it as a "person". */
final case class Employee(name: String, team: String) extends Person
object Employee:
  given ContextKind[Employee, "employee"] = ContextKind[Employee, "employee"](
    "name" -> Attribute(_.name),
    "team" -> Attribute(_.team)
  )

/** Two ContextKinds for one type: a type is a context of exactly one kind. */
final case class TwoKinds(id: String)
object TwoKinds:
  given asFirst: ContextKind[TwoKinds, "first"] = ContextKind[TwoKinds, "first"]("id" -> Attribute(_.id))
  given asSecond: ContextKind[TwoKinds, "second"] = ContextKind[TwoKinds, "second"]("id" -> Attribute(_.id))

/** The "account" entity in an old model, with the age kept as a string. */
final case class LegacyAccount(id: String, age: String)
object LegacyAccount:
  given ContextKind[LegacyAccount, "account"] = ContextKind[LegacyAccount, "account"](
    "id"  -> Attribute(_.id),
    "age" -> Attribute(_.age)
  )

/** The same old model, with the age converted in its Attribute to the type Account uses. */
final case class ConvertedAccount(id: String, age: String)
object ConvertedAccount:
  given ContextKind[ConvertedAccount, "account"] = ContextKind[ConvertedAccount, "account"](
    "id"  -> Attribute(_.id),
    "age" -> Attribute(_.age.toInt)
  )

/** The "account" entity keyed by another attribute than Account and GuestAccount. */
final case class SessionAccount(id: String, sessionId: String)
object SessionAccount:
  given ContextKind[SessionAccount, "account"] = ContextKind[SessionAccount, "account"](
    "id"        -> Attribute(_.id),
    "sessionId" -> Key(_.sessionId)
  )

/** Has no ContextKind at all. */
final case class Coupon(code: String)

/** The ambient context C: its attributes are part of every feature's context. */
final case class RequestContext(region: String)
object RequestContext:
  given ContextKind[RequestContext, "request"] = ContextKind[RequestContext, "request"](
    "region" -> Attribute(_.region)
  )

/** Declares the kind "request", the kind of the ambient context RequestContext. */
final case class ProxyRequest(region: String)
object ProxyRequest:
  given ContextKind[ProxyRequest, "request"] = ContextKind[ProxyRequest, "request"](
    "region" -> Attribute(_.region)
  )

/** One case per shape of a feature's context type. */
enum ShopFeatures[T, V](val fallback: V) extends Feature[T, V]:
  /** A single type. */
  case Checkout extends ShopFeatures[Account, Boolean](false)
  /** A union: one entity (one KIND) checked in places that see it as different types; only common attributes are visible. */
  case Payments extends ShopFeatures[Account | GuestAccount, Boolean](false)
  /** A tuple: values of all types at once; attributes are qualified by KIND. */
  case Upsell extends ShopFeatures[(Account, Cart), Boolean](false)
  /** A tuple whose elements have an attribute of the same name. */
  case CrossBorder extends ShopFeatures[(Account, Merchant), Boolean](false)
  /** A tuple of three, with a List attribute. */
  case Mobile extends ShopFeatures[(Account, Device, Cart), Boolean](false)
  /** A second feature over Account: several features may share a type. */
  case CheckoutV2 extends ShopFeatures[Account, Boolean](false)
  /** A trait type: subtypes are read as the trait. */
  case Staff extends ShopFeatures[Person, Boolean](false)

object ShopFeatures:
  given FeatureFamily[ShopFeatures] = FeatureFamily.derived

/** A second feature family, to check that a service only takes its own features. */
enum OtherFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case Banner extends OtherFeatures[Account, Boolean](false)

// Feature families that are wrong by construction. Their schemas are only derived inside
// typeCheck snippets, never at the top level.

enum SameKindFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case Pair extends SameKindFeatures[(Account, Account), Boolean](false)

enum MixedKindFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case AccountOrMerchant extends MixedKindFeatures[Account | Merchant, Boolean](false)

enum MissingAttributesFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case WithCoupon extends MissingAttributesFeatures[(Account, Coupon), Boolean](false)

/** account.age is an int in one feature and a string in another. */
enum AgeConflictFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case Current extends AgeConflictFeatures[Account, Boolean](false)
  case Legacy extends AgeConflictFeatures[(LegacyAccount, Cart), Boolean](false)

object AgeConflictFeatures:
  given FeatureFamily[AgeConflictFeatures] = FeatureFamily.derived

/** account.age is an int everywhere: the old model converts it. */
enum ConvertedAgeFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case Current extends ConvertedAgeFeatures[Account, Boolean](false)
  case Converted extends ConvertedAgeFeatures[ConvertedAccount, Boolean](false)

object ConvertedAgeFeatures:
  given FeatureFamily[ConvertedAgeFeatures] = FeatureFamily.derived

enum KeyConflictFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case AnyAccount extends KeyConflictFeatures[Account | SessionAccount, Boolean](false)

object KeyConflictFeatures:
  given FeatureFamily[KeyConflictFeatures] = FeatureFamily.derived

enum TwoKindsFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case ByTwoKinds extends TwoKindsFeatures[TwoKinds, Boolean](false)

enum CouponFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case ByCoupon extends CouponFeatures[Coupon, Boolean](false)

/** Features over a type of the ambient context's kind. */
/** Only a tuple element has the ambient context's kind. */
enum TupleProxyFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case WithProxyOnly extends TupleProxyFeatures[(Account, ProxyRequest), Boolean](false)

enum ProxyFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case ByProxy extends ProxyFeatures[ProxyRequest, Boolean](false)
  case WithProxy extends ProxyFeatures[(Account, ProxyRequest), Boolean](false)

/** A variation of JSON type: any type with a JsonCodec. */
final case class PromoBanner(title: String, discount: Int)
object PromoBanner:
  given JsonCodec[PromoBanner] = DeriveJsonCodec.gen

/** Features with variations of every type. */
enum OfferFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case Layout extends OfferFeatures[Account, String]("list")
  case MaxItems extends OfferFeatures[(Account, Cart), Int](10)
  case Discount extends OfferFeatures[Account | GuestAccount, Double](0.0)
  case Promo extends OfferFeatures[Account, PromoBanner](PromoBanner("none", 0))

object OfferFeatures:
  given FeatureFamily[OfferFeatures] = FeatureFamily.derived

/** A variation type without a VariationType. */
final case class NoCodec(value: String)

enum NoCodecFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case Plain extends NoCodecFeatures[Account, NoCodec](NoCodec("x"))
