package org.bvakulenko.zio.abff
package example

import schema.FeatureFamily

/** A customer: the context of kind "customer". */
final case class Customer(id: String, country: String, age: Int)
object Customer:
  given ContextKind[Customer, "customer"] = ContextKind[Customer, "customer"](
    "id"      -> Call(_.id),
    "country" -> Call(_.country),
    "age"     -> Call(_.age)
  )

/** An order being placed: the context of kind "order". */
final case class Order(total: Double, items: Int)
object Order:
  given ContextKind[Order, "order"] = ContextKind[Order, "order"](
    "total" -> Call(_.total),
    "items" -> Call(_.items)
  )

/** The ambient context: taken from the ZIO environment, its attributes are seen by the rules of every feature. */
final case class RequestInfo(region: String, platform: String)
object RequestInfo:
  given ContextKind[RequestInfo, "request"] = ContextKind[RequestInfo, "request"](
    "region"   -> Call(_.region),
    "platform" -> Call(_.platform)
  )

/** The features of the shop: each case says which contexts its `check` takes. */
enum ShopFeatures[T]:
  /** A new checkout page, by customer. */
  case NewCheckout extends ShopFeatures[Customer]
  /** Free shipping, by customer and order. */
  case FreeShipping extends ShopFeatures[(Customer, Order)]

object ShopFeatures:
  given FeatureFamily[ShopFeatures] = FeatureFamily.derived
