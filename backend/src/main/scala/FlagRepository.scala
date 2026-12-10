package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{FeatureDescription, FlagConfig, Segment}
import zio.json.{DecoderOps, EncoderOps}
import zio.{Task, ZLayer}

import java.sql.{Connection, PreparedStatement, ResultSet}
import scala.collection.mutable.ListBuffer

final case class StoredFeature(service: String, description: FeatureDescription, publishedAt: String, removedAt: Option[String])
final case class StoredFlag(service: String, config: FlagConfig, version: Long, updatedAt: String)

/** Environments; features (as SDKs publish them) and flags (as the UI saves them), as JSON in Postgres.
  * A feature or flag is identified by environment, service and feature name. */
final class FlagRepository(db: Db):

  def environments: Task[List[String]] =
    db.transaction(c => rows(c.prepareStatement("select name from environments order by position, name"))(_.getString(1)))

  def createEnvironment(name: String): Task[Boolean] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into environments (name, position)
          |select ?, coalesce(max(position), 0) + 1 from environments
          |on conflict (name) do nothing""".stripMargin
      )
      statement.setString(1, name)
      statement.executeUpdate() > 0
    }

  def publish(environment: String, service: String, features: List[FeatureDescription]): Task[Unit] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into features (environment, service, name, description, published_at) values (?, ?, ?, ?::jsonb, now())
          |on conflict (environment, service, name) do update
          |set description = excluded.description, published_at = now(), removed_at = null""".stripMargin
      )
      features.foreach { feature =>
        statement.setString(1, environment)
        statement.setString(2, service)
        statement.setString(3, feature.feature)
        statement.setString(4, feature.toJson)
        statement.addBatch()
      }
      statement.executeBatch()
      // The features this publication no longer has are not in the code any more
      val removed = c.prepareStatement(
        """update features set removed_at = now()
          |where environment = ? and service = ? and removed_at is null and not (name = any (?))""".stripMargin
      )
      removed.setString(1, environment)
      removed.setString(2, service)
      removed.setArray(3, c.createArrayOf("text", features.map(_.feature).toArray))
      removed.executeUpdate()
    }

  def features(environment: String): Task[List[StoredFeature]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """select service, description::text, published_at, removed_at from features
          |where environment = ? order by service, name""".stripMargin
      )
      statement.setString(1, environment)
      rows(statement) { r =>
        StoredFeature(
          r.getString(1),
          decode[FeatureDescription](r.getString(2)),
          r.getTimestamp(3).toInstant.toString,
          Option(r.getTimestamp(4)).map(_.toInstant.toString)
        )
      }
    }

  def flags(environment: String): Task[List[StoredFlag]] =
    db.transaction { c =>
      val statement = c.prepareStatement(s"$selectFlags where environment = ? order by service, feature")
      statement.setString(1, environment)
      readFlags(statement)
    }

  def flags(environment: String, service: String): Task[List[StoredFlag]] =
    db.transaction { c =>
      val statement = c.prepareStatement(s"$selectFlags where environment = ? and service = ? order by feature")
      statement.setString(1, environment)
      statement.setString(2, service)
      readFlags(statement)
    }

  /** Saves the flag of a feature of the service in the environment, as the next version. */
  def save(environment: String, service: String, config: FlagConfig): Task[Unit] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into flags (environment, service, feature, config, version, updated_at) values (?, ?, ?, ?::jsonb, 1, now())
          |on conflict (environment, service, feature) do update
          |set config = excluded.config, version = flags.version + 1, updated_at = now()""".stripMargin
      )
      statement.setString(1, environment)
      statement.setString(2, service)
      statement.setString(3, config.feature)
      statement.setString(4, config.toJson)
      statement.executeUpdate()
    }

  def deleteFlag(environment: String, service: String, feature: String): Task[Boolean] =
    db.transaction(c => delete(c, "delete from flags where environment = ? and service = ? and feature = ?", environment, service, feature))

  /** Deletes a feature (no longer in the service's code) and its flag, in one environment. */
  def deleteFeature(environment: String, service: String, name: String): Task[Boolean] =
    db.transaction { c =>
      delete(c, "delete from flags where environment = ? and service = ? and feature = ?", environment, service, name)
      delete(c, "delete from features where environment = ? and service = ? and name = ?", environment, service, name)
    }

  def segments(environment: String): Task[List[Segment]] =
    db.transaction { c =>
      val statement = c.prepareStatement("select segment::text from segments where environment = ? order by name")
      statement.setString(1, environment)
      rows(statement)(r => decode[Segment](r.getString(1)))
    }

  def saveSegment(environment: String, segment: Segment): Task[Unit] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into segments (environment, name, segment, updated_at) values (?, ?, ?::jsonb, now())
          |on conflict (environment, name) do update set segment = excluded.segment, updated_at = now()""".stripMargin
      )
      statement.setString(1, environment)
      statement.setString(2, segment.name)
      statement.setString(3, segment.toJson)
      statement.executeUpdate()
    }

  def deleteSegment(environment: String, name: String): Task[Boolean] =
    db.transaction(c => delete(c, "delete from segments where environment = ? and name = ?", environment, name))

  private val selectFlags = "select service, config::text, version, updated_at from flags"

  private def readFlags(statement: PreparedStatement): List[StoredFlag] =
    rows(statement) { r =>
      StoredFlag(r.getString(1), decode[FlagConfig](r.getString(2)), r.getLong(3), r.getTimestamp(4).toInstant.toString)
    }

  private def delete(c: Connection, sql: String, parameters: String*): Boolean =
    val statement = c.prepareStatement(sql)
    parameters.zipWithIndex.foreach((value, i) => statement.setString(i + 1, value))
    statement.executeUpdate() > 0

  private def rows[A](statement: PreparedStatement)(read: ResultSet => A): List[A] =
    val result = statement.executeQuery()
    val buffer = ListBuffer.empty[A]
    while result.next() do buffer += read(result)
    buffer.toList

  private def decode[A: zio.json.JsonDecoder](json: String): A =
    json.fromJson[A].fold(e => throw IllegalStateException(s"Corrupt JSON in the database: $e"), identity)

object FlagRepository:
  val layer: ZLayer[Db, Nothing, FlagRepository] = ZLayer.fromFunction(FlagRepository(_))
