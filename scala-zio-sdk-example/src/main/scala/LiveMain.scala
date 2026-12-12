package org.bvakulenko.zio.abff
package example

import ShopFeatures.*
import ShopMetrics.*
import analytics.{Analytics, AnalyticsConfig, Metrics}
import remote.{FlagCache, FlagsReady, RemoteConfig, RemoteFlags}
import schema.FeatureSchemas

import zio.http.{Method, Response, Routes, Server, Status, handler}
import zio.{Console, Duration, Ref, Schedule, ZIO, ZIOAppDefault, ZLayer}

import java.time.{LocalDate, LocalTime}
import java.time.temporal.ChronoUnit

/** The shop with flags from the flag server: change a flag in the UI and see the output change, live.
  *
  * Start Postgres (docker compose up -d), the server (sbt backend/run) and the UI (cd frontend && npm run dev);
  * then: sbt "zioSdkExample/runMain org.bvakulenko.zio.abff.example.LiveMain"
  * The environment comes from FLAGS_ENV (development by default): run one with FLAGS_ENV=production as well, and
  * the two follow the flags of their own environment.
  *
  * The shop's features are published on purpose, before: sbt "zioSdkExample/featuresPublish development" (they are
  * generated with featuresGenerate in features/shop/). At startup the SDK checks that the server's descriptions of
  * them fit the code, failing if not; then it streams the flags. Stop the server and the app goes on with the last
  * flags, reconnecting until the server is back.
  *
  * Evaluations in an experiment (a rollout marked Experiment in the UI) are sent as exposures, and every visit sends
  * the shop's metrics (a checkout, its revenue): the UI shows the results of the experiment for them.
  *
  * Health endpoints, on HEALTH_PORT (9090 by default; give another to a second instance):
  *  - GET /health/live: 200 while the app runs (a liveness probe);
  *  - GET /health/ready: 200 once it serves flags (from the server or the cache), else 503 (a readiness probe), as
  *    FlagsReady says. */
object LiveMain extends ZIOAppDefault:

  type Features = FeatureService[ShopFeatures, RequestInfo]

  private val baseUrl = sys.env.getOrElse("FLAGS_URL", "http://localhost:8080")

  /** The environment this instance runs in: FLAGS_ENV, development by default. */
  private val environment = EnvironmentName(sys.env.getOrElse("FLAGS_ENV", "development"))

  private val visitors = List(
    (Customer("anna", "DE", 30, List("vip"), LocalDate.of(2023, 5, 1)), Order(42.0, 3), RequestInfo("eu", "web", "2.4.0")),
    (Customer("bob", "US", 17, Nil, LocalDate.of(2025, 9, 1)), Order(150.0, 1), RequestInfo("us", "web", "2.4.0")),
    (Customer("carl", "US", 40, List("staff"), LocalDate.of(2022, 1, 10)), Order(20.0, 1), RequestInfo("us", "ios", "1.9.3")),
    (Customer("dora", "US", 25, Nil, LocalDate.of(2024, 11, 20)), Order(60.0, 2), RequestInfo("us", "web", "2.5.0-beta.1")),
    (Customer("emil", "CA", 35, List("vip"), LocalDate.of(2025, 2, 3)), Order(80.0, 2), RequestInfo("us", "web", "2.4.0"))
  )

  /** What each visitor gets: the checkout, the catalog layout (with why), the shipping offer and the recommender.
    * Each visitor then checks out: the metrics of the shop. */
  private def visit(customer: Customer, order: Order): ZIO[Features & Metrics[ShopMetrics] & RequestInfo, Nothing, String] =
    ZIO.serviceWithZIO[Features] { features =>
      for
        checkout <- features(NewCheckout).variation(customer)
        layout   <- features(CatalogLayout).variationDetail(customer)
        shipping <- features(Shipping).variation(customer, order)
        recommender <- features(Recommendations).variation(customer)
        metrics  <- ZIO.service[Metrics[ShopMetrics]]
        _        <- metrics.track(CheckoutCompleted, customer)
        _        <- metrics.track(Revenue, customer, order.total + shipping.price)
      yield f"${customer.id}%-5s checkout=${if checkout then "new" else "classic"}%-7s " +
        f"layout=${layout.value}%-6s ${layout.reason.toString}%-22s shipping=${shipping.name} ${shipping.price}%.2f recommend=$recommender"
    }

  private val snapshot: ZIO[Features & Metrics[ShopMetrics], Nothing, List[String]] =
    ZIO.foreach(visitors) { (customer, order, request) =>
      visit(customer, order).provideSome[Features & Metrics[ShopMetrics]](ZLayer.succeed(request))
    }

  private val healthPort = sys.env.get("HEALTH_PORT").flatMap(_.toIntOption).getOrElse(9090)

  /** Liveness and readiness: ready once the app serves flags, not the fallbacks. */
  private val health = Routes(
    Method.GET / "health" / "live" -> handler(Response.text("live")),
    Method.GET / "health" / "ready" -> handler(
      FlagsReady.ready.map(ready => if ready then Response.text("ready") else Response.text("no flags yet").status(Status.ServiceUnavailable))
    )
  )

  /** Evaluates every second; prints when anything changed. */
  private val program: ZIO[Features & Metrics[ShopMetrics], Nothing, Unit] =
    Ref.make(List.empty[String]).flatMap { last =>
      val tick =
        for
          lines    <- snapshot
          previous <- last.getAndSet(lines)
          _ <- ZIO.when(lines != previous)(
                 Console.printLine(s"\n--- $environment ${LocalTime.now.truncatedTo(ChronoUnit.SECONDS)} ---\n${lines.mkString("\n")}").orDie
               )
        yield ()
      tick.repeat(Schedule.spaced(Duration.fromSeconds(1))).unit
    }

  def run =
    (program <&> Server.serve(health)).provide(
      Server.defaultWithPort(healthPort),
      FeatureSchemas.layer[ShopFeatures, RequestInfo],
      RemoteFlags.layer[ShopFeatures, RequestInfo](
        RemoteConfig(baseUrl = baseUrl, project = ShopManifest.project, environment = environment)
      ),
      // Exposures of experiments and metric events, sent to the flag server (unit keys hashed)
      Analytics.http(baseUrl, AnalyticsConfig(ShopManifest.project, environment, service = "shop-live")),
      FeatureServiceLive.withAnalytics[ShopFeatures, RequestInfo](),
      Metrics.layer[ShopMetrics],
      // Where the last flags are kept for a start while the server is down: none here; a file or Redis in production.
      // Without the server nor a cache, the app does not start (RemoteConfig.withoutFlags = FailStart, the default)
      FlagCache.none
    )
