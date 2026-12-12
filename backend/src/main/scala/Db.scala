package org.bvakulenko.abff.backend

import com.zaxxer.hikari.{HikariConfig, HikariDataSource}
import org.flywaydb.core.Flyway
import zio.{Duration, Schedule, Task, ZIO, ZLayer}

import java.sql.Connection

final case class DbConfig(url: String, user: String, password: String) derives CanEqual

object DbConfig:
  def fromEnv: DbConfig =
    DbConfig(
      sys.env.getOrElse("DB_URL", "jdbc:postgresql://localhost:5433/abff"),
      sys.env.getOrElse("DB_USER", "abff"),
      sys.env.getOrElse("DB_PASSWORD", "abff")
    )

/** A Postgres connection pool; every call runs on the blocking pool, in its own transaction. */
final class Db(dataSource: HikariDataSource):

  def transaction[A](f: Connection => A): Task[A] =
    ZIO.attemptBlocking {
      val connection = dataSource.getConnection
      try
        connection.setAutoCommit(false)
        val result = f(connection)
        connection.commit()
        result
      catch
        case e: Throwable =>
          connection.rollback()
          throw e
      finally connection.close()
    }

object Db:

  /** Applies the migrations of db/migration (resources) that the database does not have yet.
    * A database whose tables predate Flyway (created by the backend itself) is taken as being at version 1. */
  private def migrate(dataSource: HikariDataSource): Task[Unit] =
    ZIO.attemptBlocking {
      val result = Flyway
        .configure()
        .dataSource(dataSource)
        .locations("classpath:db/migration")
        .baselineOnMigrate(true)
        .baselineVersion("1")
        .load()
        .migrate()
      result.migrationsExecuted -> Option(result.targetSchemaVersion).getOrElse(result.initialSchemaVersion)
    }.flatMap { (executed, version) =>
      ZIO.logInfo(s"Database schema at version $version ($executed migrations applied)")
    }

  /** The pool, with the schema migrated. Retries while Postgres starts. */
  val layer: ZLayer[DbConfig, Throwable, Db] =
    ZLayer.scoped {
      for
        config <- ZIO.service[DbConfig]
        pool <- ZIO.fromAutoCloseable(ZIO.attemptBlocking {
                  val hikari = HikariConfig()
                  hikari.setJdbcUrl(config.url)
                  hikari.setUsername(config.user)
                  hikari.setPassword(config.password)
                  hikari.setMaximumPoolSize(8)
                  hikari.setInitializationFailTimeout(-1)
                  HikariDataSource(hikari)
                })
        _ <- migrate(pool)
               .tapError(e => ZIO.logWarning(s"Cannot migrate the database (${e.getMessage}), retrying"))
               .retry(Schedule.spaced(Duration.fromSeconds(2)) && Schedule.recurs(30))
      yield Db(pool)
    }
