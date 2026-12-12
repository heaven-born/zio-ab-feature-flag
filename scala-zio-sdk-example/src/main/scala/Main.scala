package org.bvakulenko.zio.abff
package example

import ShopFeatures.*
import flag.FlagStoreLive
import schema.FeatureSchemas

import zio.{Console, ZIO, ZIOAppDefault, ZLayer}
import zio.json.DecoderOps

/** Run with: sbt "zioSdkExample/run" */
object Main extends ZIOAppDefault:

  type Features = FeatureService[ShopFeatures, RequestInfo]

  /** Flags as configured in the UI, stored by a server and sent to the SDK (JSON): variations, rules -> what they
    * serve, the fallthrough and the off variation. A rule or the fallthrough serves a variation or a percentage
    * rollout. Bare field names work when unambiguous; `region` and `platform` come from the ambient context.
    * CatalogLayout runs an experiment: web customers outside the EU are split 50/50 between "list" and "grid",
    * bucketed by their key attribute (customer.id), so each customer always sees the same layout. */
  private val flagsJson =
    """[
      |  { "feature": "NewCheckout", "on": true, "variations": [false, true],
      |    "rules": [ { "rule": "age >= 18 and country = \"DE\"", "variation": 1 },
      |               { "rule": "platform = \"ios\"", "variation": 1 } ],
      |    "fallthrough": { "variation": 0 }, "offVariation": 0 },
      |  { "feature": "CatalogLayout", "on": true, "variations": ["list", "grid", "cards"],
      |    "rules": [ { "rule": "platform = \"ios\"", "variation": 2 },
      |               { "rule": "region = \"eu\"", "variation": 1 } ],
      |    "fallthrough": { "rollout": { "experiment": true,
      |      "weights": [ { "variation": 0, "weight": 50000 }, { "variation": 1, "weight": 50000 } ] } },
      |    "offVariation": 0 },
      |  { "feature": "Shipping", "on": true,
      |    "variations": [ { "name": "standard", "price": 4.99 }, { "name": "free", "price": 0 } ],
      |    "rules": [ { "rule": "total > 100", "variation": 1 },
      |               { "rule": "customer.country = \"DE\" and items >= 3 and region = \"eu\"", "variation": 1 } ],
      |    "fallthrough": { "variation": 0 }, "offVariation": 0 }
      |]""".stripMargin

  private val flags: List[FlagConfig] =
    flagsJson.fromJson[List[FlagConfig]].fold(error => throw IllegalArgumentException(error), identity)

  /** Startup: publish the feature metadata, so a server/UI can tell which flags are valid. */
  private val publishMetadata: ZIO[FeatureSchemas[ShopFeatures, RequestInfo], Nothing, Unit] =
    ZIO.serviceWithZIO[FeatureSchemas[ShopFeatures, RequestInfo]](schemas =>
      Console.printLine(s"Metadata for the server:\n${schemas.descriptionsJson}").orDie
    )

  // ---- Business code: each feature's variation decides what the code does ----

  /** NewCheckout (Boolean): which checkout page to render. */
  private def checkoutPage(customer: Customer): ZIO[Features & RequestInfo, Nothing, String] =
    ZIO.serviceWithZIO[Features] { features =>
      features(NewCheckout).variation(customer).flatMap {
        case true  => ZIO.succeed("new one-page checkout")
        case false => ZIO.succeed("classic 3-step checkout")
      }
    }

  /** CatalogLayout (String): how to render the catalog. The flag's variations are "list", "grid" and "cards";
    * an unknown one (added on the server before the code knows it) falls back to the list. */
  private def renderCatalog(customer: Customer, products: List[String]): ZIO[Features & RequestInfo, Nothing, String] =
    ZIO.serviceWithZIO[Features] { features =>
      features(CatalogLayout).variationDetail(customer).map { layout =>
        val page = layout.value match
          case "grid"  => products.grouped(2).map(_.mkString(" | ")).mkString(" / ")
          case "cards" => products.map(p => s"[$p]").mkString(" ")
          case _       => products.mkString(", ")
        // The reason tells why this variation was served: an experiment's analytics count only inExperiment ones
        val experiment = layout.reason match
          case EvaluationReason.RuleMatch(_, _, true, _, _) | EvaluationReason.Fallthrough(true, _, _) => " [in experiment]"
          case _                                                                        => ""
        s"${layout.value} (${layout.reason})$experiment: $page"
      }
    }

  /** Shipping (JSON): the offer's price goes into the order total. */
  private def orderTotal(customer: Customer, order: Order): ZIO[Features & RequestInfo, Nothing, String] =
    ZIO.serviceWithZIO[Features] { features =>
      features(Shipping).variation(customer, order).map { offer =>
        f"${order.total}%.2f + ${offer.name} shipping ${offer.price}%.2f = ${order.total + offer.price}%.2f"
      }
    }

  private def placeOrder(customer: Customer, order: Order): ZIO[Features & RequestInfo, Nothing, String] =
    for
      checkout <- checkoutPage(customer)
      catalog  <- renderCatalog(customer, List("shoes", "hat", "bag"))
      total    <- orderTotal(customer, order)
    yield s"""${customer.id}:
             |  checkout: $checkout
             |  catalog:  $catalog
             |  total:    $total""".stripMargin

  private val program: ZIO[Features & FeatureSchemas[ShopFeatures, RequestInfo], Nothing, Unit] =
    for
      _ <- publishMetadata
      _ <- ZIO.foreachDiscard(
             List(
               (Customer("anna", "DE", 30), Order(42.0, 3), RequestInfo("eu", "web")),
               (Customer("bob", "US", 17), Order(150.0, 1), RequestInfo("us", "web")),
               (Customer("carl", "US", 40), Order(20.0, 1), RequestInfo("us", "ios")),
               (Customer("dora", "US", 25), Order(60.0, 2), RequestInfo("us", "web")),
               (Customer("emil", "CA", 35), Order(80.0, 2), RequestInfo("us", "web"))
             )
           ) { (customer, order, request) =>
             // The ambient context comes from the environment, per request
             placeOrder(customer, order).provideSome[Features](ZLayer.succeed(request)).flatMap(Console.printLine(_).orDie)
           }
    yield ()

  def run =
    program.provide(
      FeatureSchemas.layer[ShopFeatures, RequestInfo],
      FlagStoreLive.layer[ShopFeatures, RequestInfo](flags),
      FeatureServiceLive.layer[ShopFeatures, RequestInfo]()
    )
