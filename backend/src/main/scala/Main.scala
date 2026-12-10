package org.bvakulenko.abff.backend

import zio.http.Server
import zio.{ZIO, ZIOAppDefault, ZLayer}

/** The flag server. Postgres from docker-compose.yml (docker compose up -d); then: sbt backend/run.
  * Settings from the environment: PORT (8080), DB_URL, DB_USER, DB_PASSWORD. */
object Main extends ZIOAppDefault:

  private val port = sys.env.get("PORT").map(_.toInt).getOrElse(8080)

  def run =
    (ZIO.logInfo(s"Feature flag backend on http://localhost:$port") *> Server.serve(Api.routes))
      .provide(
        Server.defaultWith(_.port(port).idleTimeout(zio.Duration.Infinity)),
        ZLayer.succeed(DbConfig.fromEnv),
        Db.layer,
        FlagRepository.layer,
        FlagService.layer
      )
