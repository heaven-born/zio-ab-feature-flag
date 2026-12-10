package org.bvakulenko.zio.abff
package example

import ShopFeatures.*
import schema.FeatureSchemas
import storage.{PredicateCacheLive, RulesPredicateLoader}

import zio.{Console, ZIO, ZIOAppDefault, ZLayer}

/** Run with: sbt "zioSdkExample/run" */
object Main extends ZIOAppDefault:

  type Features = FeatureService[ShopFeatures, RequestInfo]

  /** Rules as a server would send them: text by feature name. Bare names work when unambiguous. */
  private val rules: Map[String, List[String]] = Map(
    "NewCheckout"  -> List("""age >= 18 and country = "DE"""", """platform = "ios""""),
    "FreeShipping" -> List("total > 100", """customer.country = "DE" and items >= 3 and region = "eu"""")
  )

  /** Startup: publish the feature metadata, so a server/UI can tell which rules are valid. */
  private val publishMetadata: ZIO[FeatureSchemas[ShopFeatures, RequestInfo], Nothing, Unit] =
    ZIO.serviceWithZIO[FeatureSchemas[ShopFeatures, RequestInfo]](schemas =>
      Console.printLine(s"Metadata for the server:\n${schemas.descriptionsJson}").orDie
    )

  /** A piece of business code: one feature by customer, one by customer and order. */
  private def placeOrder(customer: Customer, order: Order): ZIO[Features & RequestInfo, Nothing, String] =
    ZIO.serviceWithZIO[Features] { features =>
      for
        page <- features(NewCheckout).check(customer)(
                  control = ZIO.succeed("new checkout"),
                  treatment = ZIO.succeed("old checkout")
                )
        shipping <- features(FreeShipping).check(customer, order)(
                      control = ZIO.succeed("free shipping"),
                      treatment = ZIO.succeed("shipping 4.99")
                    )
      yield s"${customer.id}: $page, $shipping"
    }

  private val program: ZIO[Features & FeatureSchemas[ShopFeatures, RequestInfo], Nothing, Unit] =
    for
      _ <- publishMetadata
      _ <- ZIO.foreachDiscard(
             List(
               (Customer("anna", "DE", 30), Order(42.0, 3), RequestInfo("eu", "web")),
               (Customer("bob", "US", 17), Order(150.0, 1), RequestInfo("us", "web")),
               (Customer("carl", "US", 40), Order(20.0, 1), RequestInfo("us", "ios"))
             )
           ) { (customer, order, request) =>
             // The ambient context comes from the environment, per request
             placeOrder(customer, order).provideSome[Features](ZLayer.succeed(request)).flatMap(Console.printLine(_).orDie)
           }
    yield ()

  def run =
    program.provide(
      FeatureSchemas.layer[ShopFeatures, RequestInfo],
      RulesPredicateLoader.layer[ShopFeatures, RequestInfo](rules),
      PredicateCacheLive.layer[ShopFeatures],
      FeatureServiceLive.layer[ShopFeatures, RequestInfo]
    )
