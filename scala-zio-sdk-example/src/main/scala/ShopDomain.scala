package org.bvakulenko.zio.abff
package example

import metadata.ProjectManifest
import schema.{FeatureFamily, FeatureSchemas}

import zio.json.{DeriveJsonCodec, JsonCodec}

/** A customer: the context of kind "customer", keyed by its id (customer.id, the key attribute). */
final case class Customer(
  id: String,
  country: String,
  age: Int,
  tags: List[String] = Nil,
  since: java.time.LocalDate = java.time.LocalDate.of(2024, 1, 1)
)
object Customer:
  given ContextKind[Customer, "customer"] = ContextKind[Customer, "customer"](
    "id"      -> Key(_.id),
    "country" -> Attribute(_.country),
    "age"     -> Attribute(_.age),
    "tags"    -> Attribute(_.tags),
    "since"   -> Attribute(_.since)
  )

/** An order being placed: the context of kind "order". */
final case class Order(total: Double, items: Int)
object Order:
  given ContextKind[Order, "order"] = ContextKind[Order, "order"](
    "total" -> Attribute(_.total),
    "items" -> Attribute(_.items)
  )

/** The ambient context: taken from the ZIO environment, its attributes are seen by the rules of every feature. */
final case class RequestInfo(region: String, platform: String, appVersion: String = "2.0.0")
object RequestInfo:
  given ContextKind[RequestInfo, "request"] = ContextKind[RequestInfo, "request"](
    "region"     -> Attribute(_.region),
    "platform"   -> Attribute(_.platform),
    "appVersion" -> Attribute(_.appVersion)
  )

/** A shipping offer: a variation served as JSON (any type with a JsonCodec). */
final case class ShippingOffer(name: String, price: Double)
object ShippingOffer:
  given JsonCodec[ShippingOffer] = DeriveJsonCodec.gen

/** Where product recommendations come from: a variation served as one of a fixed list of values. The UI offers
  * exactly these, and the server refuses any other. */
enum Recommender derives VariationType:
  case Off, Popular, Personal

enum MyEnum derives VariationType:
  case On, Something

/** The features of the shop: the contexts each one is evaluated on, the type of its variations and its fallback. */
enum ShopFeatures[T, V](val fallback: V) extends Feature[T, V]:
  /** A new checkout page, by customer: on or off. */
  case NewCheckout extends ShopFeatures[Customer, Boolean](false)
  /** The layout of the catalog, by customer. */
  case CatalogLayout extends ShopFeatures[Customer, String]("list")
  /** The shipping offer, by customer and order. */
  case Shipping extends ShopFeatures[(Customer, Order), ShippingOffer](ShippingOffer("standard", 4.99))
  /** The recommendations under the catalog, by customer. */
  case Recommendations extends ShopFeatures[Customer, Recommender](Recommender.Popular)

  case NewFeature extends ShopFeatures[Customer, MyEnum](MyEnum.On)


object ShopFeatures:
  given FeatureFamily[ShopFeatures] = FeatureFamily.derived

/** The metrics of the shop: what experiments on its features are judged by. Measured on customers, so they join the
  * exposures of experiments that split customers (rollouts bucketing by customer.id). */
enum ShopMetrics[U, V](using ContextKind[U, ?], MetricValue[V]) extends Metric[U, V]:
  /** A customer completed a checkout: a conversion. */
  case CheckoutCompleted extends ShopMetrics[Customer, Unit]
  /** The total of an order, summed per customer. */
  case Revenue extends ShopMetrics[Customer, Double]
  /** A customer returned an order: should not grow (lower is better, set on the Metrics page). */
  case OrderReturned extends ShopMetrics[Customer, Unit]

object ShopMetrics:
  given MetricFamily[ShopMetrics] = MetricFamily(values.toList)

/** The shop's features, in the project "shop", for the tools: sbt featuresGenerate writes them to features/shop/,
  * featuresPublish publishes them. */
object ShopManifest extends ProjectManifest(ProjectName("shop")):
  def descriptions: List[FeatureDescription] = FeatureSchemas[ShopFeatures, RequestInfo].descriptions
