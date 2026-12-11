package org.bvakulenko.abff.backend

import zio.http.Server
import zio.{ZIO, ZIOAppDefault, ZLayer}

/** The flag server. Postgres and ClickHouse from docker-compose.yml (docker compose up -d); then: sbt backend/run.
  * Settings from the environment: PORT (8080), DB_URL, DB_USER, DB_PASSWORD, CLICKHOUSE_URL, CLICKHOUSE_DB,
  * CLICKHOUSE_USER, CLICKHOUSE_PASSWORD. */
object Main extends ZIOAppDefault:

  private val port = sys.env.get("PORT").map(_.toInt).getOrElse(8080)

  def run =
    (ZIO.serviceWithZIO[FlagService](_.reconcileExperiments) *>
      ZIO.logInfo(s"Feature flag backend on http://localhost:$port") *> Server.serve(Api.routes))
      .provide(
        // Bodies up to 10 MB: batches of analytics events
        Server.defaultWith(_.port(port).idleTimeout(zio.Duration.Infinity).disableRequestStreaming(10 * 1024 * 1024)),
        ZLayer.succeed(DbConfig.fromEnv),
        Db.layer,
        FlagRepository.layer,
        ExperimentRepository.layer,
        FlagService.layer,
        ZLayer.succeed(ClickHouseConfig.fromEnv),
        ClickHouse.layer,
        AnalyticsService.layer
      )
