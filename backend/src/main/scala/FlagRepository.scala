package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{FeatureDescription, FlagConfig, Segment}
import zio.json.{DecoderOps, EncoderOps}
import zio.{Task, ZLayer}

import java.sql.{Connection, PreparedStatement, ResultSet}
import scala.collection.mutable.ListBuffer

final case class StoredFeature(description: FeatureDescription, publishedAt: String, removedAt: Option[String])
final case class StoredFlag(config: FlagConfig, version: Long, updatedAt: String)

/** Projects and environments; features (as published), flags (as the UI saves them) and segments, as JSON in
  * Postgres. Features, flags and segments belong to a project and an environment. */
final class FlagRepository(db: Db):

  def environments: Task[List[String]] = names("environments")

  def createEnvironment(name: String): Task[Boolean] = create("environments", name)

  def projects: Task[List[String]] = names("projects")

  def createProject(name: String): Task[Boolean] = create("projects", name)

  /** Writes these descriptions of features of the project: they are in the code (again). Marks the project's features
    * not named in `keep`, if given, as removed from the code; the names marked. */
  def publish(project: String, environment: String, features: List[FeatureDescription], keep: Option[List[String]]): Task[List[String]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into features (project, environment, name, description, published_at) values (?, ?, ?, ?::jsonb, now())
          |on conflict (environment, project, name) do update
          |set description = excluded.description, published_at = now(), removed_at = null""".stripMargin
      )
      features.foreach { feature =>
        statement.setString(1, project)
        statement.setString(2, environment)
        statement.setString(3, feature.feature)
        statement.setString(4, feature.toJson)
        statement.addBatch()
      }
      statement.executeBatch()
      keep match
        case None => Nil
        case Some(names) =>
          val removed = c.prepareStatement(
            """update features set removed_at = now()
              |where project = ? and environment = ? and removed_at is null and not (name = any (?))
              |returning name""".stripMargin
          )
          removed.setString(1, project)
          removed.setString(2, environment)
          removed.setArray(3, c.createArrayOf("text", names.toArray))
          rows(removed)(_.getString(1))
    }

  def features(project: String, environment: String): Task[List[StoredFeature]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """select description::text, published_at, removed_at from features
          |where project = ? and environment = ? order by name""".stripMargin
      )
      statement.setString(1, project)
      statement.setString(2, environment)
      rows(statement) { r =>
        StoredFeature(
          decode[FeatureDescription](r.getString(1)),
          r.getTimestamp(2).toInstant.toString,
          Option(r.getTimestamp(3)).map(_.toInstant.toString)
        )
      }
    }

  def flags(project: String, environment: String): Task[List[StoredFlag]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        "select config::text, version, updated_at from flags where project = ? and environment = ? order by feature"
      )
      statement.setString(1, project)
      statement.setString(2, environment)
      rows(statement) { r =>
        StoredFlag(decode[FlagConfig](r.getString(1)), r.getLong(2), r.getTimestamp(3).toInstant.toString)
      }
    }

  /** Saves the flag of a feature of the project in the environment, as the next version. */
  def save(project: String, environment: String, config: FlagConfig): Task[Unit] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into flags (project, environment, feature, config, version, updated_at) values (?, ?, ?, ?::jsonb, 1, now())
          |on conflict (environment, project, feature) do update
          |set config = excluded.config, version = flags.version + 1, updated_at = now()""".stripMargin
      )
      statement.setString(1, project)
      statement.setString(2, environment)
      statement.setString(3, config.feature)
      statement.setString(4, config.toJson)
      statement.executeUpdate()
    }

  def deleteFlag(project: String, environment: String, feature: String): Task[Boolean] =
    db.transaction(c => delete(c, "delete from flags where project = ? and environment = ? and feature = ?", project, environment, feature))

  /** Deletes a feature (no longer in the code) and its flag, in one environment. */
  def deleteFeature(project: String, environment: String, name: String): Task[Boolean] =
    db.transaction { c =>
      delete(c, "delete from flags where project = ? and environment = ? and feature = ?", project, environment, name)
      delete(c, "delete from features where project = ? and environment = ? and name = ?", project, environment, name)
    }

  def segments(project: String, environment: String): Task[List[Segment]] =
    db.transaction { c =>
      val statement = c.prepareStatement("select segment::text from segments where project = ? and environment = ? order by name")
      statement.setString(1, project)
      statement.setString(2, environment)
      rows(statement)(r => decode[Segment](r.getString(1)))
    }

  def saveSegment(project: String, environment: String, segment: Segment): Task[Unit] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into segments (project, environment, name, segment, updated_at) values (?, ?, ?, ?::jsonb, now())
          |on conflict (project, environment, name) do update set segment = excluded.segment, updated_at = now()""".stripMargin
      )
      statement.setString(1, project)
      statement.setString(2, environment)
      statement.setString(3, segment.name)
      statement.setString(4, segment.toJson)
      statement.executeUpdate()
    }

  def deleteSegment(project: String, environment: String, name: String): Task[Boolean] =
    db.transaction(c => delete(c, "delete from segments where project = ? and environment = ? and name = ?", project, environment, name))

  private def names(table: String): Task[List[String]] =
    db.transaction(c => rows(c.prepareStatement(s"select name from $table order by position, name"))(_.getString(1)))

  private def create(table: String, name: String): Task[Boolean] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        s"""insert into $table (name, position)
           |select ?, coalesce(max(position), 0) + 1 from $table
           |on conflict (name) do nothing""".stripMargin
      )
      statement.setString(1, name)
      statement.executeUpdate() > 0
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
