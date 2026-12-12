package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{AttributeName, EnvironmentName, FeatureDescription, FeatureName, FieldType, FlagConfig, KindKey, KindName, ProjectName, Segment}
import zio.json.{DecoderOps, EncoderOps}
import zio.{Task, ZLayer}

import java.sql.{Connection, PreparedStatement, ResultSet}
import scala.collection.mutable.ListBuffer

final case class StoredFeature(description: FeatureDescription, publishedAt: String, removedAt: Option[String]) derives CanEqual
final case class StoredFlag(config: FlagConfig, version: Long, updatedAt: String) derives CanEqual

/** Projects and environments; features (as published), flags (as the UI saves them) and segments, as JSON in
  * Postgres. Features, flags and segments belong to a project and an environment. */
final class FlagRepository(db: Db):

  def environments: Task[List[EnvironmentName]] = names("environments").map(_.map(EnvironmentName(_)))

  def createEnvironment(name: EnvironmentName): Task[Boolean] = create("environments", name.value)

  def projects: Task[List[ProjectName]] = names("projects").map(_.map(ProjectName(_)))

  def createProject(name: ProjectName): Task[Boolean] = create("projects", name.value)

  /** Writes these descriptions of features of the project: they are in the code (again). Marks the project's features
    * not named in `keep`, if given, as removed from the code; the names marked. */
  def publish(project: ProjectName, environment: EnvironmentName, features: List[FeatureDescription], keep: Option[List[FeatureName]]): Task[List[FeatureName]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into features (project, environment, name, description, published_at) values (?, ?, ?, ?::jsonb, now())
          |on conflict (environment, project, name) do update
          |set description = excluded.description, published_at = now(), removed_at = null""".stripMargin
      )
      features.foreach { feature =>
        statement.setString(1, project.value)
        statement.setString(2, environment.value)
        statement.setString(3, feature.feature.value)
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
          removed.setString(1, project.value)
          removed.setString(2, environment.value)
          removed.setArray(3, c.createArrayOf("text", names.map(_.value).toArray))
          rows(removed)(r => FeatureName(r.getString(1)))
    }

  def features(project: ProjectName, environment: EnvironmentName): Task[List[StoredFeature]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """select description::text, published_at, removed_at from features
          |where project = ? and environment = ? order by name""".stripMargin
      )
      statement.setString(1, project.value)
      statement.setString(2, environment.value)
      rows(statement) { r =>
        StoredFeature(
          decode[FeatureDescription](r.getString(1)),
          r.getTimestamp(2).toInstant.toString,
          Option(r.getTimestamp(3)).map(_.toInstant.toString)
        )
      }
    }

  def flags(project: ProjectName, environment: EnvironmentName): Task[List[StoredFlag]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        "select config::text, version, updated_at from flags where project = ? and environment = ? order by feature"
      )
      statement.setString(1, project.value)
      statement.setString(2, environment.value)
      rows(statement) { r =>
        StoredFlag(decode[FlagConfig](r.getString(1)), r.getLong(2), r.getTimestamp(3).toInstant.toString)
      }
    }

  /** Saves the flag of a feature of the project in the environment, as the next version; then `also`, in the same
    * transaction (the experiments of the flag). */
  def save[A](project: ProjectName, environment: EnvironmentName, config: FlagConfig)(also: Connection => A): Task[A] =
    db.transaction { c =>
      writeFlag(c, project, environment, config)
      also(c)
    }

  /** Saves the flag as the next version, in the transaction of `c`. */
  def writeFlag(c: Connection, project: ProjectName, environment: EnvironmentName, config: FlagConfig): Unit =
      val statement = c.prepareStatement(
        """insert into flags (project, environment, feature, config, version, updated_at) values (?, ?, ?, ?::jsonb, 1, now())
          |on conflict (environment, project, feature) do update
          |set config = excluded.config, version = flags.version + 1, updated_at = now()""".stripMargin
      )
      statement.setString(1, project.value)
      statement.setString(2, environment.value)
      statement.setString(3, config.feature.value)
      statement.setString(4, config.toJson)
      statement.executeUpdate()

  /** Runs `f` in a transaction of its own. */
  def transaction[A](f: Connection => A): Task[A] = db.transaction(f)

  def deleteFlag(project: ProjectName, environment: EnvironmentName, feature: FeatureName): Task[Boolean] =
    db.transaction(c => delete(c, "delete from flags where project = ? and environment = ? and feature = ?", project.value, environment.value, feature.value))

  /** Deletes a feature (no longer in the code) and its flag, in one environment. */
  def deleteFeature(project: ProjectName, environment: EnvironmentName, name: FeatureName): Task[Boolean] =
    db.transaction { c =>
      delete(c, "delete from flags where project = ? and environment = ? and feature = ?", project.value, environment.value, name.value)
      delete(c, "delete from features where project = ? and environment = ? and name = ?", project.value, environment.value, name.value)
    }

  /** What people say of the project's features, by feature. */
  def featureSettings(project: ProjectName): Task[Map[FeatureName, FeatureSettings]] =
    db.transaction { c =>
      val statement = c.prepareStatement("select feature, settings::text from feature_settings where project = ?")
      statement.setString(1, project.value)
      rows(statement)(r => FeatureName(r.getString(1)) -> decode[FeatureSettings](r.getString(2))).toMap
    }

  def saveFeatureSettings(project: ProjectName, feature: FeatureName, settings: FeatureSettings): Task[Unit] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into feature_settings (project, feature, settings, updated_at) values (?, ?, ?::jsonb, now())
          |on conflict (project, feature) do update set settings = excluded.settings, updated_at = now()""".stripMargin
      )
      statement.setString(1, project.value)
      statement.setString(2, feature.value)
      statement.setString(3, settings.toJson)
      statement.executeUpdate()
    }

  def segments(project: ProjectName, environment: EnvironmentName): Task[List[Segment]] =
    db.transaction { c =>
      val statement = c.prepareStatement("select segment::text from segments where project = ? and environment = ? order by name")
      statement.setString(1, project.value)
      statement.setString(2, environment.value)
      rows(statement)(r => decode[Segment](r.getString(1)))
    }

  def saveSegment(project: ProjectName, environment: EnvironmentName, segment: Segment): Task[Unit] =
    db.transaction(writeSegment(_, project, environment, segment))

  /** Saves the segment, in the transaction of `c`. */
  def writeSegment(c: Connection, project: ProjectName, environment: EnvironmentName, segment: Segment): Unit =
      val statement = c.prepareStatement(
        """insert into segments (project, environment, name, segment, updated_at) values (?, ?, ?, ?::jsonb, now())
          |on conflict (project, environment, name) do update set segment = excluded.segment, updated_at = now()""".stripMargin
      )
      statement.setString(1, project.value)
      statement.setString(2, environment.value)
      statement.setString(3, segment.name)
      statement.setString(4, segment.toJson)
      statement.executeUpdate()

  def deleteSegment(project: ProjectName, environment: EnvironmentName, name: String): Task[Boolean] =
    db.transaction(c => delete(c, "delete from segments where project = ? and environment = ? and name = ?", project.value, environment.value, name))

  /** The kinds of context of the organization. */
  def kinds: Task[List[ContextKindEntry]] =
    db.transaction(c =>
      rows(c.prepareStatement("select name, key_scope, description, key_name, key_type from context_kinds order by name"))(r =>
        ContextKindEntry(
          KindName(r.getString(1)),
          KeyScope.parse(r.getString(2)).fold(e => throw IllegalStateException(e), identity),
          r.getString(3),
          Option(r.getString(4)).map(n => KindKey(AttributeName.unsafe(n), keyType(r.getString(5)).getOrElse(throw IllegalStateException(s"Key type ${r.getString(5)}"))))
        )
      )
    )

  private def keyType(name: String): Option[KindKey.Type] = FieldType.parse(name).toOption.flatMap(KindKey.Type.of)

  /** Creates or edits a kind; its key scope is only written when it is created. */
  def saveKind(kind: ContextKindEntry): Task[Unit] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into context_kinds (name, key_scope, description, key_name, key_type) values (?, ?, ?, ?, ?)
          |on conflict (name) do update
          |set description = excluded.description, key_name = excluded.key_name, key_type = excluded.key_type""".stripMargin
      )
      statement.setString(1, kind.name.value)
      statement.setString(2, kind.keyScope.name)
      statement.setString(3, kind.description)
      statement.setString(4, kind.key.map(_.name).orNull)
      statement.setString(5, kind.key.map(_.`type`.field.name).orNull)
      statement.executeUpdate()
    }

  /** The key attributes published features (not removed) mark, by kind. */
  def kindKeysInUse: Task[Map[KindName, List[KindKeyUse]]] =
    db.transaction { c =>
      rows(c.prepareStatement(
        """select x ->> 'kind', x ->> 'name', x ->> 'type', count(distinct f.project || '/' || f.environment || '/' || f.name)::int,
          |       array_agg(distinct f.project order by f.project)
          |from features f, jsonb_array_elements(f.description -> 'fields') x
          |where f.removed_at is null and (x ->> 'key')::boolean is true
          |group by 1, 2, 3 order by 1, 4 desc""".stripMargin
      ))(r =>
        // A key of a type no key may have (published before keys were checked) is not listed: its feature is refused anyway
        for
          kind <- KindName.parse(r.getString(1)).toOption
          tpe  <- keyType(r.getString(3))
          name <- AttributeName(r.getString(2)).toOption
        yield kind -> KindKeyUse(KindKey(name, tpe), r.getInt(4), r.getArray(5).getArray.asInstanceOf[Array[String]].toList)
      ).flatten.groupMap(_._1)(_._2)
    }

  /** The segments of a kind, in every project and environment: (project, environment, segment). */
  def segmentsOfKind(kind: KindName): Task[List[(String, String, Segment)]] =
    db.transaction { c =>
      val statement = c.prepareStatement("select project, environment, segment::text from segments where segment ->> 'kind' = ? order by 1, 2")
      statement.setString(1, kind.value)
      rows(statement)(r => (r.getString(1), r.getString(2), decode[Segment](r.getString(3))))
    }

  /** The metrics measured on a kind: global ones, and local ones as project/name. */
  def metricsOfKind(kind: KindName): Task[List[String]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        "select name from metrics where unit_kind = ? union all select project || '/' || name from project_metrics where unit_kind = ? order by 1"
      )
      statement.setString(1, kind.value)
      statement.setString(2, kind.value)
      rows(statement)(_.getString(1))
    }

  def deleteKind(name: KindName): Task[Boolean] =
    db.transaction(c => delete(c, "delete from context_kinds where name = ?", name.value))

  /** Where every kind is used, by kind: published features (not removed), metrics and segments, per project and
    * environment. */
  def kindUses: Task[Map[KindName, List[KindUse]]] =
    db.transaction { c =>
      def counts(sql: String) = rows(c.prepareStatement(sql))(r => (r.getString(1), r.getString(2), r.getString(3)) -> r.getInt(4)).toMap
      val features = counts(
        """select x ->> 'kind', f.project, f.environment, count(distinct f.name)::int
          |from features f, jsonb_array_elements(f.description -> 'fields') x
          |where f.removed_at is null group by 1, 2, 3""".stripMargin
      )
      val metrics = counts(
        """select coalesce(l.unit_kind, g.unit_kind), p.project, p.environment, count(*)::int
          |from metric_publications p
          |left join project_metrics l on l.project = p.project and l.name = p.name
          |left join metrics g on g.name = p.name
          |where coalesce(l.unit_kind, g.unit_kind) is not null group by 1, 2, 3""".stripMargin
      )
      val segments = counts("select segment ->> 'kind', project, environment, count(*)::int from segments group by 1, 2, 3")
      (features.keySet ++ metrics.keySet ++ segments.keySet).toList.sorted
        .flatMap { key =>
          val (kind, project, environment) = key
          KindName.parse(kind).toOption.map(_ -> KindUse(project, environment, features.getOrElse(key, 0), metrics.getOrElse(key, 0), segments.getOrElse(key, 0)))
        }
        .groupMap(_._1)(_._2)
    }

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
