package org.bvakulenko.zio.abff
package example

import ShopFeatures.*
import ShopMetrics.*
import analytics.{Analytics, AnalyticsConfig, Metrics}
import remote.{FlagCache, RemoteConfig, RemoteFlags}
import schema.FeatureSchemas

import zio.{Console, Random, ZIO, ZIOAppDefault, ZLayer}

/** Simulated traffic for an experiment on CatalogLayout: `n` customers (TRAFFIC_CUSTOMERS, 2000 by default) visit
  * the catalog; those who see "grid" check out more often (18% against 12%) and spend a bit more. Mark the rollout of
  * CatalogLayout as an Experiment in the UI first, then run it and open the feature's experiment results:
  * sbt "zioSdkExample/runMain org.bvakulenko.zio.abff.example.TrafficMain" */
object TrafficMain extends ZIOAppDefault:

  private val baseUrl = sys.env.getOrElse("FLAGS_URL", "http://localhost:8080")
  private val environment = EnvironmentName(sys.env.getOrElse("FLAGS_ENV", "development"))
  private val customers = sys.env.get("TRAFFIC_CUSTOMERS").flatMap(_.toIntOption).getOrElse(2000)

  private def visit(i: Int) =
    for
      features <- ZIO.service[FeatureService[ShopFeatures, RequestInfo]]
      metrics  <- ZIO.service[Metrics[ShopMetrics]]
      customer = Customer(s"sim-$i", "FR", 30)
      layout   <- features(CatalogLayout).variationDetail(customer)
      grid = layout.value == "grid"
      roll     <- Random.nextDouble
      basket   <- Random.nextDoubleBetween(20, if grid then 90 else 80)
      _        <- ZIO.when(roll < (if grid then 0.18 else 0.12))(
                    metrics.track(CheckoutCompleted, customer) *> metrics.track(Revenue, customer, basket)
                  )
    yield layout.reason.experiment

  def run =
    ZIO.foreach(1 to customers)(i => visit(i).provideSome[FeatureService[ShopFeatures, RequestInfo] & Metrics[ShopMetrics]](
      ZLayer.succeed(RequestInfo("eu", "web"))
    )).flatMap { inExperiment =>
      Console.printLine(s"$customers customers visited, ${inExperiment.count(identity)} of them in an experiment; sending the events")
    }.provide(
      FeatureSchemas.layer[ShopFeatures, RequestInfo],
      RemoteFlags.layer[ShopFeatures, RequestInfo](RemoteConfig(baseUrl = baseUrl, project = ShopManifest.project, environment = environment)),
      FlagCache.none,
      Analytics.http(baseUrl, AnalyticsConfig(ShopManifest.project, environment, service = "shop-traffic", maxBatch = 1000, capacity = 50000)),
      FeatureServiceLive.withAnalytics[ShopFeatures, RequestInfo](),
      Metrics.layer[ShopMetrics]
    )
