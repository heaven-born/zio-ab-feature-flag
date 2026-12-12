package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{Bucketing, EnvironmentName, EventBatch, FeatureDescription, FeatureName, FieldDescriptor, FlagConfig, KindName, MetricBetter, MetricDescription, MetricName, MetricPublication, MetricValueType, ProjectName, Rollout, RuleRef, VariantKey}
import zio.json.{DeriveJsonCodec, EncoderOps, JsonCodec}
import zio.{IO, Task, ZIO, ZLayer}

import java.time.format.DateTimeFormatter
import java.time.{Instant, ZoneOffset}
import scala.collection.mutable.ListBuffer

/** Whether a metric is global (of the organization: it counts the events of its source projects, its unit kind
  * having global ids) or local (of a project: only that project's events count). */
enum MetricScope derives CanEqual:
  case Global, Local

object MetricScope:
  given JsonCodec[MetricScope] = JsonCodec.string.transformOrFail(
    s => values.find(_.toString.toLowerCase == s).toRight(s"A metric is global or local, not '$s'"),
    _.toString.toLowerCase
  )

/** That a project published a metric in an environment, with its events of the last 7 days (none when ClickHouse
  * cannot be asked). */
final case class MetricPublished(project: String, environment: String, publishedAt: String, events7d: Option[Long]) derives CanEqual

/** A metric, for the UI: global or local (`scope`), its definition, the projects whose events count (`sources`: a
  * global metric's list, a local one's project) and where it was published. */
final case class MetricView(
  metric: MetricName,
  scope: MetricScope,
  unitKind: KindName,
  value: MetricValueType,
  better: MetricBetter,
  createdAt: String,
  sources: List[String],
  published: List[MetricPublished]
) derives CanEqual

object MetricView:
  given JsonCodec[MetricPublished] = DeriveJsonCodec.gen
  given JsonCodec[MetricView] = DeriveJsonCodec.gen

/** PUT /api/metrics/{name}: defines a global metric, or edits it: which way it improves, its source projects (whose
  * events count, and which may publish it). Its unit kind (with global ids) and value type are fixed once defined. */
final case class GlobalMetricDefinition(unitKind: KindName, value: MetricValueType, better: MetricBetter = MetricBetter.Higher, sources: List[ProjectName] = Nil) derives CanEqual

object GlobalMetricDefinition:
  given JsonCodec[GlobalMetricDefinition] = DeriveJsonCodec.gen

/** PUT .../metrics/{name} of a project: defines a local metric, or sets which way it improves. */
final case class LocalMetricDefinition(unitKind: KindName, value: MetricValueType, better: MetricBetter = MetricBetter.Higher) derives CanEqual

object LocalMetricDefinition:
  given JsonCodec[LocalMetricDefinition] = DeriveJsonCodec.gen

/** Settings of the organization. `strictMetrics`: publications (SDKs) may only name metrics already defined (in the
  * UI or the API); otherwise a new name becomes a local metric of the publishing project. */
final case class OrganizationSettings(strictMetrics: Boolean = false, hashUnitKeys: Boolean = true) derives CanEqual

object OrganizationSettings:
  given JsonCodec[OrganizationSettings] = DeriveJsonCodec.gen

/** One variation of an experiment for one metric. `mean`: per unit (for a conversion, the share of units that
  * converted). Against the control (Rollout.control, by default its first variation): `lift`, relative, with its 95% interval, and the p-value of
  * the difference (a z-test). `expectedShare`: what the rollout gives it, to compare with `share`. `variation`: its
  * key. */
final case class VariationResult(
  variation: VariantKey,
  units: Long,
  share: Double,
  expectedShare: Option[Double],
  converted: Long,
  mean: Double,
  variance: Double, // of the metric per unit (p(1-p) for a conversion): for the sample size the UI estimates
  control: Boolean,
  lift: Option[Double],
  liftLow: Option[Double],
  liftHigh: Option[Double],
  pValue: Option[Double]
) derives CanEqual

/** The results of an iteration of an experiment for the units of one kind (normally the one of its rollout).
  * Each unit counts with the variation it saw first, whatever it saw after (intention-to-treat): units leaving the
  * experiment, or seeing another variation, never skew the comparison, they only dilute it.
  * `mixed`: of the units, those that saw several variations of the rule (a key shared by several people...).
  * `sameUnit`: whether the metric is measured on these units; if not, nothing can be joined. */
final case class UnitResults(unitKind: KindName, sameUnit: Boolean, units: Long, mixed: Long, variations: List[VariationResult]) derives CanEqual

/** The results of an iteration of an experiment, judged by a metric. */
/** Which way a metric improves: PUT .../metrics/{name}/better. */
final case class MetricBetterBody(better: MetricBetter) derives CanEqual

object MetricBetterBody:
  given JsonCodec[MetricBetterBody] = DeriveJsonCodec.gen

/** `scope`: of the metric (global or local); `projects`: whose events of the metric were read (a global metric's
  * sources, or the experiment's project). */
final case class IterationResults(
  experiment: Experiment,
  iteration: Int,
  metric: MetricDescription,
  better: MetricBetter,
  scope: MetricScope,
  projects: List[String],
  results: List[UnitResults]
) derives CanEqual

object IterationResults:
  given JsonCodec[VariationResult] = DeriveJsonCodec.gen
  given JsonCodec[UnitResults] = DeriveJsonCodec.gen
  given JsonCodec[IterationResults] = DeriveJsonCodec.gen

/** A row of the per-variation aggregation in ClickHouse. */
private final case class VariationRow(metric: String, rule: String, unitKind: KindName, variation: VariantKey, mixed: Int, units: Long, converted: Long, sum: Double, sumSq: Double) derives CanEqual

private object VariationRow:
  given JsonCodec[VariationRow] = DeriveJsonCodec.gen

private final case class MetricCount(metric: String, project: String, environment: String, events: Long) derives CanEqual

private object MetricCount:
  given JsonCodec[MetricCount] = DeriveJsonCodec.gen

/** Metrics (described in Postgres) and the events of experiments (in ClickHouse): what SDKs send, and the results of
  * experiments, computed per unit: a unit counts once, with the variation it saw first and the metric events after. */
final class AnalyticsService(db: Db, clickHouse: ClickHouse, flags: FlagService):

  /** The rows of stopped iterations, by project/environment/experiment/iteration/metric (they no longer change). */
  private val stoppedRows = java.util.concurrent.ConcurrentHashMap[String, List[VariationRow]]()
  /** How long after a stop events may still arrive (SDKs send them in batches): rows are kept only after it. */
  private val LateEvents = 10 * 60 * 1000L

  private val Timestamp = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss.SSS").withZone(ZoneOffset.UTC)
  private def timestamp(millis: Long) = Timestamp.format(Instant.ofEpochMilli(millis))

  /** A metric as defined: global (`project` none, `sources` its list) or local to `project` (`sources` that one). */
  private final case class Defined(description: MetricDescription, better: MetricBetter, createdAt: String, project: Option[String], sources: List[String]):
    def name: MetricName = description.metric
    def scope: MetricScope = if project.isEmpty then MetricScope.Global else MetricScope.Local

  /** A definition as stored (checked when written: a bad one is a broken database). */
  private def stored(name: String, kind: String, value: String, better: String): (MetricDescription, MetricBetter) =
    def ok[A](e: Either[String, A]) = e.fold(error => throw IllegalStateException(s"Metric $name as stored: $error"), identity)
    MetricDescription(ok(MetricName.parse(name)), ok(KindName.parse(kind)), ok(MetricValueType.parse(value))) -> ok(MetricBetter.parse(better))

  private def globals: Task[List[Defined]] =
    db.transaction { c =>
      val rows = c.prepareStatement(
        """select m.name, m.unit_kind, m.value_type, m.better, m.created_at,
          |       coalesce(array_agg(s.project order by s.project) filter (where s.project is not null), '{}')
          |from metrics m left join global_metric_sources s on s.metric = m.name and s.removed_at is null
          |group by m.name order by m.name""".stripMargin
      ).executeQuery()
      val result = ListBuffer.empty[Defined]
      while rows.next() do
        val (description, better) = stored(rows.getString(1), rows.getString(2), rows.getString(3), rows.getString(4))
        result += Defined(description, better, rows.getTimestamp(5).toInstant.toString, None, rows.getArray(6).getArray.asInstanceOf[Array[String]].toList)
      result.toList
    }

  /** The local metrics of a project (of all, without one). */
  private def locals(project: Option[ProjectName]): Task[List[Defined]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """select project, name, unit_kind, value_type, better, created_at from project_metrics
          |where (? or project = ?) order by name, project""".stripMargin
      )
      statement.setBoolean(1, project.isEmpty)
      statement.setString(2, project.fold("")(_.value))
      val rows = statement.executeQuery()
      val result = ListBuffer.empty[Defined]
      while rows.next() do
        val owner = rows.getString(1)
        val (description, better) = stored(rows.getString(2), rows.getString(3), rows.getString(4), rows.getString(5))
        result += Defined(description, better, rows.getTimestamp(6).toInstant.toString, Some(owner), List(owner))
      result.toList
    }

  /** The metric named so for an experiment of the project: its local one, or a global one. */
  private def resolve(project: ProjectName, name: MetricName): Task[Option[Defined]] =
    locals(Some(project)).map(_.find(_.name == name)).flatMap(local => if local.nonEmpty then ZIO.succeed(local) else globals.map(_.find(_.name == name)))

  def settings: Task[OrganizationSettings] =
    db.transaction { c =>
      val rows = c.prepareStatement("select name, value from organization_settings").executeQuery()
      val values = ListBuffer.empty[(String, String)]
      while rows.next() do values += rows.getString(1) -> rows.getString(2)
      val all = values.toMap
      OrganizationSettings(strictMetrics = all.get("strict_metrics").contains("true"), hashUnitKeys = !all.get("hash_unit_keys").contains("false"))
    }

  def saveSettings(settings: OrganizationSettings): Task[OrganizationSettings] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into organization_settings (name, value) values (?, ?)
          |on conflict (name) do update set value = excluded.value""".stripMargin
      )
      List("strict_metrics" -> settings.strictMetrics, "hash_unit_keys" -> settings.hashUnitKeys).foreach { (name, value) =>
        statement.setString(1, name)
        statement.setString(2, value.toString)
        statement.addBatch()
      }
      statement.executeBatch()
    } *> ZIO.logInfo(s"Strict metrics: ${settings.strictMetrics}, hashed unit keys: ${settings.hashUnitKeys}") *> this.settings

  /** Publishes the metrics an SDK (or a script) of a project declares. A global metric's name: the project must be
    * one of its sources, and the definition match. A local one of the project: the definition must match. A new name
    * becomes a local metric of the project, unless the organization is strict (refused: define it first). All or
    * nothing; records that the project publishes them in the environment. */
  def publishMetrics(project: ProjectName, environment: EnvironmentName, publication: MetricPublication): IO[ApiError | Throwable, Unit] =
    val metrics = publication.metrics
    val invalid = metrics.groupBy(_.metric).collect { case (name, all) if all.distinct.size > 1 => s"Metric $name is published twice, differently" }
    def differs(m: MetricDescription, d: MetricDescription, where: String) =
      Option.when(d.unitKind != m.unitKind || d.value != m.value)(
        s"Metric ${m.metric} is defined $where as ${d.value} on ${d.unitKind}, not ${m.value} on ${m.unitKind}: rename it in the code, or fix the definition"
      )
    for
      _ <- flags.existing(project, environment)
      unknownKinds <- flags.undefinedKinds(metrics.map(m => m.unitKind -> s"metric ${m.metric}"))
      unkeyed <- flags.unkeyedKinds(metrics.map(m => m.unitKind -> s"metric ${m.metric}"))
      _ <- ZIO.when(invalid.nonEmpty || unknownKinds.nonEmpty || unkeyed.nonEmpty)(ZIO.fail(ApiError.Invalid(invalid.toList ++ unknownKinds ++ unkeyed)))
      global <- globals.map(_.map(d => d.name -> d).toMap)
      local <- locals(Some(project)).map(_.map(d => d.name -> d).toMap)
      strict <- settings.map(_.strictMetrics)
      problems = metrics.flatMap { m =>
                   global.get(m.metric) match
                     case Some(g) =>
                       differs(m, g.description, "in the organization (a global metric)").toList ++
                         Option.when(!g.sources.contains(project.value))(
                           s"Metric ${m.metric} is a global metric, and $project is not one of its sources " +
                             s"(${if g.sources.isEmpty then "none yet" else g.sources.mkString(", ")}): add it in Organization → Global metrics, or rename the metric"
                         )
                     case None => local.get(m.metric).flatMap(l => differs(m, l.description, s"in $project"))
                 }
      _ <- ZIO.when(problems.nonEmpty)(ZIO.fail(ApiError.Conflict(problems)))
      fresh = metrics.filterNot(m => global.contains(m.metric) || local.contains(m.metric)).distinct
      _ <- ZIO.when(strict && fresh.nonEmpty)(ZIO.fail(ApiError.Invalid(fresh.map(m =>
             s"Metric ${m.metric} is not defined, and only defined metrics may be published (strict): define it in the Metrics of $project first"
           ))))
      _ <- db.transaction { c =>
             val define = c.prepareStatement(
               "insert into project_metrics (project, name, unit_kind, value_type) values (?, ?, ?, ?) on conflict do nothing"
             )
             fresh.foreach { m =>
               define.setString(1, project.value)
               define.setString(2, m.metric.value)
               define.setString(3, m.unitKind.value)
               define.setString(4, m.value.name)
               define.addBatch()
             }
             define.executeBatch()
             val published = c.prepareStatement(
               """insert into metric_publications (name, project, environment, published_at) values (?, ?, ?, now())
                 |on conflict (name, project, environment) do update set published_at = now()""".stripMargin
             )
             metrics.map(_.metric).distinct.foreach { name =>
               published.setString(1, name.value)
               published.setString(2, project.value)
               published.setString(3, environment.value)
               published.addBatch()
             }
             published.executeBatch()
           }
      _ <- ZIO.logInfo(
             s"Metrics of $project in $environment: ${metrics.map(_.metric).mkString(", ")}" +
               (if fresh.nonEmpty then s" (new, local: ${fresh.map(_.metric).mkString(", ")})" else "")
           )
    yield ()

  private def checkDefinition(name: MetricName, unitKind: KindName): IO[ApiError | Throwable, Unit] =
    for
      unknownKinds <- flags.undefinedKinds(List(unitKind -> s"metric $name"))
      unkeyed <- flags.unkeyedKinds(List(unitKind -> s"metric $name"))
      _ <- ZIO.when(unknownKinds.nonEmpty || unkeyed.nonEmpty)(ZIO.fail(ApiError.Invalid(unknownKinds ++ unkeyed)))
    yield ()

  private def fixed(existing: Option[Defined], unitKind: KindName, value: MetricValueType): IO[ApiError, Unit] =
    ZIO.foreachDiscard(existing.map(_.description).filter(d => d.unitKind != unitKind || d.value != value))(d =>
      ZIO.fail(ApiError.Invalid(List(s"Metric ${d.metric} is ${d.value} on ${d.unitKind}: its unit kind and value type are fixed once defined")))
    )

  /** Defines a local metric of the project (from the UI or a script), or sets which way it improves. */
  def defineLocal(project: ProjectName, environment: EnvironmentName, name: MetricName, d: LocalMetricDefinition): IO[ApiError | Throwable, List[MetricView]] =
    for
      _ <- flags.existing(project, environment)
      _ <- checkDefinition(name, d.unitKind)
      _ <- globals.flatMap(gs => ZIO.foreachDiscard(gs.find(_.name == name))(_ =>
             ZIO.fail(ApiError.Invalid(List(s"$name is a global metric: a project cannot have a local one of that name")))
           ))
      existing <- locals(Some(project)).map(_.find(_.name == name))
      _ <- fixed(existing, d.unitKind, d.value)
      _ <- db.transaction { c =>
             val statement = c.prepareStatement(
               """insert into project_metrics (project, name, unit_kind, value_type, better) values (?, ?, ?, ?, ?)
                 |on conflict (project, name) do update set better = excluded.better""".stripMargin
             )
             statement.setString(1, project.value)
             statement.setString(2, name.value)
             statement.setString(3, d.unitKind.value)
             statement.setString(4, d.value.name)
             statement.setString(5, d.better.name)
             statement.executeUpdate()
           }
      _ <- ZIO.logInfo(s"Local metric $name of $project ${if existing.isEmpty then "defined" else s"improves when ${d.better.name}"}")
      all <- projectMetrics(project, environment)
    yield all

  def setLocalBetter(project: ProjectName, environment: EnvironmentName, name: MetricName, better: MetricBetter): IO[ApiError | Throwable, MetricView] =
    for
      existing <- locals(Some(project)).map(_.find(_.name == name))
      d <- ZIO.fromOption(existing).orElseFail(ApiError.NotFound(s"No local metric '$name' in $project"))
      all <- defineLocal(project, environment, name, LocalMetricDefinition(d.description.unitKind, d.description.value, better))
    yield all.find(m => m.metric == name && m.scope == MetricScope.Local).get

  /** The experiments using a metric (of a project, or of any for a global one): "name" (project, environment). */
  private def judging(name: MetricName, project: Option[ProjectName]): Task[List[String]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """select project, environment, name from experiments where ? = any (metrics) and (? or project = ?)
          |order by project, environment, name""".stripMargin
      )
      statement.setString(1, name.value)
      statement.setBoolean(2, project.isEmpty)
      statement.setString(3, project.fold("")(_.value))
      val rows = statement.executeQuery()
      val result = ListBuffer.empty[String]
      while rows.next() do result += s"\"${rows.getString(3)}\" (${rows.getString(1)}, ${rows.getString(2)})"
      result.toList.distinct
    }

  /** Deletes a local metric no experiment of the project uses. */
  def deleteLocal(project: ProjectName, environment: EnvironmentName, name: MetricName): IO[ApiError | Throwable, List[MetricView]] =
    for
      using_ <- judging(name, Some(project))
      _ <- ZIO.when(using_.nonEmpty)(ZIO.fail(ApiError.Invalid(List(s"Metric $name judges experiments: ${using_.mkString(", ")}"))))
      deleted <- db.transaction { c =>
                   val statement = c.prepareStatement("delete from project_metrics where project = ? and name = ?")
                   statement.setString(1, project.value)
                   statement.setString(2, name.value)
                   val done = statement.executeUpdate() > 0
                   val published = c.prepareStatement("delete from metric_publications where project = ? and name = ?")
                   published.setString(1, project.value)
                   published.setString(2, name.value)
                   published.executeUpdate()
                   done
                 }
      _ <- ZIO.unless(deleted)(ZIO.fail(ApiError.NotFound(s"No local metric '$name' in $project")))
      _ <- ZIO.logInfo(s"Local metric $name of $project deleted")
      all <- projectMetrics(project, environment)
    yield all

  /** The kind of a global metric must have global ids: its events of several projects are about the same units. */
  private def globalKind(name: MetricName, unitKind: KindName): IO[ApiError | Throwable, Unit] =
    flags.kinds.flatMap { kinds =>
      ZIO.unless(kinds.exists(k => k.name == unitKind && k.keyScope.contains(KeyScope.Global)))(ZIO.fail(ApiError.Invalid(List(
        s"Metric $name is measured on $unitKind, a kind without global ids: a global metric needs one (Organization → Contexts), or it stays local"
      ))))
    }.unit

  /** Defines a global metric, or edits it: which way it improves and its source projects (added or removed: logged). */
  def defineGlobal(name: MetricName, d: GlobalMetricDefinition): IO[ApiError | Throwable, List[MetricView]] =
    val sources = d.sources.map(_.value).distinct.sorted
    for
      _ <- checkDefinition(name, d.unitKind)
      _ <- globalKind(name, d.unitKind)
      known <- flags.projects.map(_.map(_.value).toSet)
      _ <- ZIO.when(sources.exists(!known(_)))(ZIO.fail(ApiError.Invalid(sources.filterNot(known).map(p => s"There is no project '$p'"))))
      existing <- globals.map(_.find(_.name == name))
      clashing <- locals(None).map(_.filter(_.name == name).flatMap(_.project))
      _ <- ZIO.when(existing.isEmpty && clashing.nonEmpty)(ZIO.fail(ApiError.Invalid(List(
             s"$name is a local metric of ${clashing.mkString(", ")}: make it global from there instead (its projects become its sources)"
           ))))
      _ <- fixed(existing, d.unitKind, d.value)
      _ <- db.transaction { c =>
             val statement = c.prepareStatement(
               """insert into metrics (name, unit_kind, value_type, better) values (?, ?, ?, ?)
                 |on conflict (name) do update set better = excluded.better""".stripMargin
             )
             statement.setString(1, name.value)
             statement.setString(2, d.unitKind.value)
             statement.setString(3, d.value.name)
             statement.setString(4, d.better.name)
             statement.executeUpdate()
             // Removed: its row ends (its events count until now). Added: from now, or from the beginning when the
             // metric is new (as a local metric counts its project's events)
             val removed = c.prepareStatement(
               "update global_metric_sources set removed_at = now() where metric = ? and removed_at is null and not (project = any (?))"
             )
             removed.setString(1, name.value)
             removed.setArray(2, c.createArrayOf("text", sources.toArray))
             removed.executeUpdate()
             val added = c.prepareStatement(
               """insert into global_metric_sources (metric, project, added_at)
                 |select ?, ?, case when ? then now() else 'epoch'::timestamptz end
                 |where not exists (select 1 from global_metric_sources where metric = ? and project = ? and removed_at is null)""".stripMargin
             )
             sources.foreach { p =>
               added.setString(1, name.value)
               added.setString(2, p)
               added.setBoolean(3, existing.nonEmpty)
               added.setString(4, name.value)
               added.setString(5, p)
               added.addBatch()
             }
             added.executeBatch()
           }
      before = existing.fold(Nil)(_.sources)
      _ <- ZIO.logInfo(
             s"Global metric $name ${if existing.isEmpty then "defined" else "edited"}; sources: ${sources.mkString(", ")}" +
               Option(sources.filterNot(before.contains)).filter(_ => existing.nonEmpty).filter(_.nonEmpty).fold("")(a => s" (added ${a.mkString(", ")})") +
               Option(before.filterNot(sources.contains)).filter(_.nonEmpty).fold("")(r => s" (removed ${r.mkString(", ")})")
           )
      all <- globalMetrics
    yield all

  def setGlobalBetter(name: MetricName, better: MetricBetter): IO[ApiError | Throwable, MetricView] =
    for
      existing <- globals.map(_.find(_.name == name))
      d <- ZIO.fromOption(existing).orElseFail(ApiError.NotFound(s"No global metric '$name'"))
      all <- defineGlobal(name, GlobalMetricDefinition(d.description.unitKind, d.description.value, better, d.sources.map(ProjectName(_))))
    yield all.find(_.metric == name).get

  /** Makes the local metrics of that name global: one metric, whose sources are their projects. They must be defined
    * alike, on a kind with global ids. Which way it improves: lower if any of them says so. */
  def promote(name: MetricName): IO[ApiError | Throwable, List[MetricView]] =
    for
      same <- locals(None).map(_.filter(_.name == name))
      _ <- ZIO.when(same.isEmpty)(ZIO.fail(ApiError.NotFound(s"No local metric '$name'")))
      _ <- globals.flatMap(gs => ZIO.foreachDiscard(gs.find(_.name == name))(_ => ZIO.fail(ApiError.Invalid(List(s"$name is global already")))))
      definitions = same.groupBy(d => (d.description.unitKind, d.description.value))
      _ <- ZIO.when(definitions.size > 1)(ZIO.fail(ApiError.Invalid(List(
             s"The local metrics $name differ: " + same.map(d => s"${d.project.get}: ${d.description.value} on ${d.description.unitKind}").mkString(", ") +
               ". Make them alike first (rename one in its code)"
           ))))
      first = same.head
      _ <- globalKind(name, first.description.unitKind)
      better = if same.exists(_.better == MetricBetter.Lower) then MetricBetter.Lower else MetricBetter.Higher
      projects = same.flatMap(_.project).distinct.sorted
      _ <- db.transaction { c =>
             val global = c.prepareStatement("insert into metrics (name, unit_kind, value_type, better) values (?, ?, ?, ?)")
             global.setString(1, name.value)
             global.setString(2, first.description.unitKind.value)
             global.setString(3, first.description.value.name)
             global.setString(4, better.name)
             global.executeUpdate()
             // Its projects stay sources without a break: their events count from the beginning, as they did
             val source = c.prepareStatement("insert into global_metric_sources (metric, project, added_at) values (?, ?, 'epoch')")
             projects.foreach { p =>
               source.setString(1, name.value)
               source.setString(2, p)
               source.addBatch()
             }
             source.executeBatch()
             val drop = c.prepareStatement("delete from project_metrics where name = ?")
             drop.setString(1, name.value)
             drop.executeUpdate()
           }
      _ <- ZIO.logInfo(s"Metric $name made global; sources: ${projects.mkString(", ")}")
      all <- globalMetrics
    yield all

  /** Deletes a global metric no experiment uses. */
  def deleteGlobal(name: MetricName): IO[ApiError | Throwable, List[MetricView]] =
    for
      using_ <- judging(name, None)
      _ <- ZIO.when(using_.nonEmpty)(ZIO.fail(ApiError.Invalid(List(s"Metric $name judges experiments: ${using_.mkString(", ")}"))))
      deleted <- db.transaction { c =>
                   val statement = c.prepareStatement("delete from metrics where name = ?")
                   statement.setString(1, name.value)
                   val done = statement.executeUpdate() > 0
                   val published = c.prepareStatement("delete from metric_publications where name = ?")
                   published.setString(1, name.value)
                   published.executeUpdate()
                   done
                 }
      _ <- ZIO.unless(deleted)(ZIO.fail(ApiError.NotFound(s"No global metric '$name'")))
      _ <- ZIO.logInfo(s"Global metric $name deleted")
      all <- globalMetrics
    yield all

  /** The global metrics, with where they were published. */
  def globalMetrics: IO[ApiError | Throwable, List[MetricView]] =
    globals.flatMap(views)

  /** The metrics an experiment of the project can use: its local ones, then the global ones. */
  def projectMetrics(project: ProjectName, environment: EnvironmentName): IO[ApiError | Throwable, List[MetricView]] =
    for
      _ <- flags.existing(project, environment)
      local <- locals(Some(project))
      global <- globals
      all <- views(local ++ global)
    yield all

  /** Views of metrics, with their publications (a global metric's by any project, a local one's by its project) and
    * their events of the last 7 days. */
  private def views(metrics: List[Defined]): Task[List[MetricView]] =
    for
      publications <- db.transaction { c =>
                        val rows = c.prepareStatement(
                          "select name, project, environment, published_at from metric_publications order by project, environment"
                        ).executeQuery()
                        val result = ListBuffer.empty[(String, String, String, String)]
                        while rows.next() do
                          result += ((rows.getString(1), rows.getString(2), rows.getString(3), rows.getTimestamp(4).toInstant.toString))
                        result.toList
                      }
      counts <- clickHouse
                  .query[MetricCount](
                    """SELECT metric, project, environment, count() AS events FROM metric_events
                      |WHERE ts >= now64(3) - INTERVAL 7 DAY
                      |GROUP BY metric, project, environment""".stripMargin,
                    Map.empty
                  )
                  .map(rows => Some(rows.map(r => (r.metric, r.project, r.environment) -> r.events).toMap))
                  .catchAll(e => ZIO.logWarning(s"Cannot count metric events: ${e.getMessage}").as(None))
    yield metrics.map { d =>
      val m = d.description
      MetricView(m.metric, d.scope, m.unitKind, m.value, d.better, d.createdAt, d.sources,
        publications.filter((name, project, _, _) => name == m.metric.value && d.project.forall(_ == project)).map((_, project, environment, at) =>
          MetricPublished(project, environment, at, counts.map(_.getOrElse((m.metric.value, project, environment), 0L)))
        ))
    }

  /** A ClickHouse array literal of strings. */
  private def quoted(values: List[String]): String =
    values.map(v => s"'${v.replace("\\", "\\\\").replace("'", "\\'")}'").mkString("[", ",", "]")

  /** Stores the events of a batch; a conversion is stored with the value 1. A batch whose keys are hashed otherwise
    * than the organization says is refused (they would never join). Events that could never count are dropped and
    * counted by reason (EventRejection): an exposure to a feature the project does not have, or on a kind that is
    * not defined or declares no key; a metric event of a metric not defined for the project (a local one, or a global
    * one it is a source of), on another kind than the metric's, or whose value does not fit its type. */
  def ingest(project: ProjectName, environment: EnvironmentName, batch: EventBatch): IO[ApiError | Throwable, Unit] =
    for
      _ <- flags.existing(project, environment)
      hashed <- settings.map(_.hashUnitKeys)
      _ <- ZIO.when(batch.hashedKeys != hashed)(ZIO.fail(ApiError.Invalid(List(
             s"${batch.service} sends ${if batch.hashedKeys then "hashed" else "raw"} unit keys, but the organization's are " +
               s"${if hashed then "hashed" else "raw"}: they would never join (set hashUnitKeys = $hashed in its AnalyticsConfig)"
           ))))
      kinds <- flags.kindKeys
      features <- flags.metadata(project, environment).map(_.map(_.feature).toSet)
      local <- locals(Some(project)).map(_.map(d => d.name -> d).toMap)
      global <- globals.map(_.filter(_.sources.contains(project.value)).map(d => d.name -> d).toMap)
      exposureProblems = batch.exposures.map { e =>
                           if !features.contains(e.feature) then Some(s"exposure to ${e.feature}, not a feature of $project in $environment")
                           else kinds.get(e.unitKind) match
                             case None          => Some(s"exposure on kind ${e.unitKind}, not defined")
                             case Some(None)    => Some(s"exposure on kind ${e.unitKind}, which declares no key")
                             case Some(Some(_)) => None
                         }
      metricProblems = batch.metrics.map { e =>
                         local.get(e.metric).orElse(global.get(e.metric)) match
                           case None => Some(s"metric ${e.metric}, not defined for $project (neither local, nor global with $project as a source)")
                           case Some(d) if d.description.unitKind != e.unitKind =>
                             Some(s"metric ${e.metric} on ${e.unitKind}, but it is measured on ${d.description.unitKind}")
                           case Some(d) if (d.description.value == MetricValueType.Conversion) != e.value.isEmpty =>
                             Some(s"metric ${e.metric} ${if e.value.isEmpty then "without" else "with"} a value, but it is ${d.description.value}")
                           case _ => None
                       }
      rejected = (exposureProblems ++ metricProblems).flatten.groupMapReduce(identity)(_ => 1L)(_ + _)
      _ <- ZIO.when(rejected.nonEmpty)(reject(project, environment, batch.service, rejected))
      exposures = batch.exposures.zip(exposureProblems).collect { case (e, None) => e }
      metrics = batch.metrics.zip(metricProblems).collect { case (e, None) => e }
      _ <- clickHouse.insert(
             "exposures",
             exposures.map(e =>
               Map(
                 "ts" -> timestamp(e.ts), "project" -> project.value, "environment" -> environment.value, "service" -> batch.service,
                 "feature" -> e.feature.value, "rule" -> e.rule.value, "variant" -> e.variant.value, "unit_kind" -> e.unitKind.value,
                 "unit_key" -> e.unitKey.value
               ).toJson
             )
           )
      _ <- clickHouse.insert(
             "metric_events",
             metrics.map(e =>
               Map(
                 "ts" -> timestamp(e.ts), "project" -> project.value, "environment" -> environment.value, "service" -> batch.service,
                 "metric" -> e.metric.value, "unit_kind" -> e.unitKind.value, "unit_key" -> e.unitKey.value
               ).toJson.dropRight(1) + s""","value":${e.value.getOrElse(1.0)}}"""
             )
           )
      _ <- ZIO.when(batch.dropped > 0)(
             ZIO.logWarning(s"${batch.service} ($project, $environment) dropped ${batch.dropped} analytics events")
           )
    yield ()

  private def reject(project: ProjectName, environment: EnvironmentName, service: String, reasons: Map[String, Long]): Task[Unit] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        """insert into event_rejections (project, environment, service, reason, events) values (?, ?, ?, ?, ?)
          |on conflict (project, environment, service, reason)
          |do update set events = event_rejections.events + excluded.events, last_at = now()""".stripMargin
      )
      reasons.foreach { (reason, n) =>
        statement.setString(1, project.value)
        statement.setString(2, environment.value)
        statement.setString(3, service)
        statement.setString(4, reason)
        statement.setLong(5, n)
        statement.addBatch()
      }
      statement.executeBatch()
    } *> ZIO.logWarning(s"$service ($project, $environment): events refused: ${reasons.map((r, n) => s"$n × $r").mkString("; ")}")

  /** The events of a project in an environment the server refused, by service and reason, latest first. */
  def rejections(project: ProjectName, environment: EnvironmentName): IO[ApiError | Throwable, List[EventRejection]] =
    flags.existing(project, environment) *> db.transaction { c =>
      val statement = c.prepareStatement(
        """select service, reason, events, first_at, last_at from event_rejections
          |where project = ? and environment = ? order by last_at desc""".stripMargin
      )
      statement.setString(1, project.value)
      statement.setString(2, environment.value)
      val rows = statement.executeQuery()
      val result = ListBuffer.empty[EventRejection]
      while rows.next() do
        result += EventRejection(rows.getString(1), rows.getString(2), rows.getLong(3),
          rows.getTimestamp(4).toInstant.toString, rows.getTimestamp(5).toInstant.toString)
      result.toList
    }

  /** Forgets the refused events of a project in an environment (once the services are fixed). */
  def clearRejections(project: ProjectName, environment: EnvironmentName): IO[ApiError | Throwable, List[EventRejection]] =
    flags.existing(project, environment) *> db.transaction { c =>
      val statement = c.prepareStatement("delete from event_rejections where project = ? and environment = ?")
      statement.setString(1, project.value)
      statement.setString(2, environment.value)
      statement.executeUpdate()
    } *> rejections(project, environment)

  /** The results of an iteration of an experiment (by default its last), judged by a metric (by default its primary
    * one): the units first exposed between the start and the stop of the iteration, by the rule of the experiment,
    * and their metric events after their first exposure, until the stop. The split and the control are the ones the
    * iteration recorded. */
  def results(
    project: ProjectName,
    environment: EnvironmentName,
    id: String,
    iteration: Option[Int],
    metric: Option[MetricName]
  ): IO[ApiError | Throwable, IterationResults] =
    for
      experiment <- flags.experiment(project, environment, id)
      all <- locals(Some(project))
      name <- ZIO.fromOption(metric.orElse(experiment.metrics.headOption).orElse(all.headOption.map(_.name)))
                .orElseFail(ApiError.NotFound(s"No metric to judge ${experiment.name} by"))
      results <- resultsOf(project, environment, id, iteration, List(name))
    yield results.head

  /** The results of an iteration by several metrics (by default the experiment's own), in one query: what its page
    * shows. */
  def resultsOf(
    project: ProjectName,
    environment: EnvironmentName,
    id: String,
    iteration: Option[Int],
    metrics: List[MetricName]
  ): IO[ApiError | Throwable, List[IterationResults]] =
    for
      experiment <- flags.experiment(project, environment, id)
      run <- ZIO.fromOption(iteration.fold(Some(experiment.current))(n => experiment.iterations.find(_.number == n)))
               .orElseFail(ApiError.NotFound(s"No iteration ${iteration.getOrElse("")} of ${experiment.name}"))
      names = if metrics.nonEmpty then metrics.distinct else experiment.metrics
      described <- ZIO.foreach(names)(name =>
                     resolve(project, name).someOrFail(ApiError.NotFound(s"No metric '$name' in $project, local or global"))
                   )
      windows <- ZIO.foreach(described)(d => windowsOf(d).map(d.name -> _)).map(_.toMap)
      rows <- rowsOf(project, environment, experiment, run, windows.toList)
    yield described.map { d =>
      val until = run.stoppedAt.getOrElse(Long.MaxValue)
      // The projects that were sources at some time of the iteration
      val counted = windows(d.name).filter(w => w.from < until && w.until > run.startedAt).map(_.project).distinct.sorted
      resultsFrom(experiment, run, d.description, d.better, d.scope, counted, rows.getOrElse(d.description.metric, Nil))
    }

  /** When the events of each project count for a metric: a local one, its project's always; a global one, each
    * source's while it was one (sources over time, V17). */
  private def windowsOf(d: Defined): Task[List[SourceWindow]] =
    d.project match
      case Some(p) => ZIO.succeed(List(SourceWindow(p, 0L, SourceWindow.Forever)))
      case None =>
        db.transaction { c =>
          val statement = c.prepareStatement(
            """select project, (extract(epoch from added_at) * 1000)::bigint, (extract(epoch from removed_at) * 1000)::bigint
              |from global_metric_sources where metric = ? order by project, added_at""".stripMargin
          )
          statement.setString(1, d.name.value)
          val rows = statement.executeQuery()
          val result = ListBuffer.empty[SourceWindow]
          while rows.next() do
            val removed = Option(rows.getObject(3)).map(_ => rows.getLong(3)) // null: still a source
            result += SourceWindow(rows.getString(1), rows.getLong(2), removed.getOrElse(SourceWindow.Forever))
          result.toList
        }

  /** Per metric, the per-variation rows of an iteration, from the events of the metric the projects given send:
    * one ClickHouse query for all the metrics not cached. A stopped iteration's rows no longer change (once late
    * events are in): they are kept, by metric and projects. */
  private def rowsOf(
    project: ProjectName,
    environment: EnvironmentName,
    experiment: Experiment,
    run: ExperimentIteration,
    scoped: List[(MetricName, List[SourceWindow])]
  ): Task[Map[MetricName, List[VariationRow]]] =
    val metrics = scoped.map(_._1)
    val windows = scoped.toMap
    val final_ = run.stoppedAt.exists(_ < java.lang.System.currentTimeMillis() - LateEvents)
    // The source windows in the key: they change when the sources do
    def key(metric: MetricName) = s"${project.value}/${environment.value}/${experiment.id}/${run.number}/${windows(metric).mkString(",")}/$metric"
    val cached = if final_ then metrics.flatMap(m => Option(stoppedRows.get(key(m))).map(m -> _)).toMap else Map.empty
    val missing = metrics.filterNot(cached.contains)
    if missing.isEmpty then ZIO.succeed(cached)
    else
      clickHouse.query[VariationRow](ResultsQuery, Map(
        "project" -> project.value, "environment" -> environment.value, "feature" -> experiment.feature.value,
        "metrics" -> quoted(missing.map(_.value)),
        "sources" -> quoted(missing.flatMap(m => windows(m).map(w => s"${w.project}/$m")).distinct),
        "windows" -> missing.flatMap(m => windows(m).map(w => s"(${quoted(List(s"${w.project}/$m")).drop(1).dropRight(1)},${w.from},${w.until})")).mkString("[", ",", "]"),
        "rule" -> experiment.rule.value,
        "since" -> run.startedAt.toString, "until" -> run.stoppedAt.getOrElse(4102444800000L).toString /* 2100: still running */
      )).map { rows =>
        val fresh = missing.map(m => m -> rows.filter(_.metric == m.value)).toMap
        if final_ then fresh.foreach((m, r) => stoppedRows.put(key(m), r))
        cached ++ fresh
      }

  private def resultsFrom(
    experiment: Experiment,
    run: ExperimentIteration,
    description: MetricDescription,
    better: MetricBetter,
    keyScope: MetricScope,
    projects: List[String],
    rows: List[VariationRow]
  ): IterationResults =
      val expected = run.snapshot.weights.map(w => w.variation -> w.weight.toDouble / Bucketing.TotalWeight).toMap
      val order = run.snapshot.variations.map(_.key).zipWithIndex.toMap
      val byKind = rows.groupBy(_.unitKind).toList.sortBy(_._1).map { (unitKind, group) =>
        val byVariation = group.groupBy(_.variation).toList.sortBy((k, _) => order.getOrElse(k, Int.MaxValue) -> k.value).map { (_, rows) =>
          rows.reduce((a, b) => a.copy(mixed = 0, units = a.units + b.units, converted = a.converted + b.converted, sum = a.sum + b.sum, sumSq = a.sumSq + b.sumSq))
        }
        UnitResults(
          unitKind,
          unitKind == description.unitKind,
          byVariation.map(_.units).sum,
          group.filter(_.mixed != 0).map(_.units).sum,
          compare(byVariation, description.value == MetricValueType.Conversion, expected, Some(run.snapshot.control), order)
        )
      }
      // Before any exposure: the unit of the rollout, with nothing in it yet
      val results =
        if byKind.nonEmpty then byKind
        else
          List(UnitResults(
            run.snapshot.unitKind,
            run.snapshot.unitKind == description.unitKind,
            0,
            0,
            compare(Nil, description.value == MetricValueType.Conversion, expected, Some(run.snapshot.control), order)
          ))
      IterationResults(experiment, run.number, description, better, keyScope, projects, results)

  /** Each variation against the control (the rollout's, else the first variation with units): means, relative lift
    * with a 95% interval, two-sided z-test. A control no unit has seen yet is listed with 0 units, and nothing is
    * compared with it. In the order of the variations (`order`: their indexes in the flag as the iteration recorded it). */
  private def compare(
    rows: List[VariationRow],
    conversion: Boolean,
    expected: Map[VariantKey, Double],
    control: Option[VariantKey],
    order: Map[VariantKey, Int]
  ): List[VariationResult] =
    val total = rows.map(_.units).sum.toDouble
    def stats(r: VariationRow): (Double, Double) =
      val n = r.units.toDouble
      if conversion then
        val p = r.converted / n
        (p, p * (1 - p))
      else
        val mean = r.sum / n
        (mean, math.max(0.0, r.sumSq / n - mean * mean))
    control.orElse(rows.headOption.map(_.variation)).toList.flatMap { c =>
      val controlRow = rows.find(_.variation == c)
      val unseen = Option.when(controlRow.isEmpty)(
        VariationResult(c, 0, 0, expected.get(c), 0, 0, 0, control = true, None, None, None, None)
      )
      val results = rows.map { r =>
        val (m, v) = stats(r)
        val isControl = r.variation == c
        val against = controlRow.filterNot(_ => isControl).map { cr =>
          val (mc, vc) = stats(cr)
          (mc, m - mc, math.sqrt(vc / cr.units + v / r.units))
        }
        def lift(f: (Double, Double, Double) => Double) =
          against.collect { case (mc, diff, se) if mc != 0 && se > 0 => f(mc, diff, se) }
        VariationResult(
          r.variation,
          r.units,
          if total > 0 then r.units / total else 0,
          expected.get(r.variation),
          r.converted,
          m,
          v,
          isControl,
          against.collect { case (mc, diff, _) if mc != 0 => diff / mc },
          lift((mc, diff, se) => (diff - 1.96 * se) / mc),
          lift((mc, diff, se) => (diff + 1.96 * se) / mc),
          against.collect { case (_, diff, se) if se > 0 => 2 * (1 - normalCdf(math.abs(diff / se))) }
        )
      }
      (unseen.toList ++ results).sortBy(r => order.getOrElse(r.variation, Int.MaxValue) -> r.variation.value)
    }

  /** Φ, by the error function (Abramowitz and Stegun 7.1.26, error below 1.5e-7). */
  private def normalCdf(z: Double): Double =
    val x = z / math.sqrt(2)
    val t = 1 / (1 + 0.3275911 * math.abs(x))
    val erf = 1 - (((((1.061405429 * t - 1.453152027) * t) + 1.421413741) * t - 0.284496736) * t + 0.254829592) * t * math.exp(-x * x)
    0.5 * (1 + math.signum(x) * erf)

  /** Per metric of `metrics`: the units first exposed in the iteration (first variation and time, how many variations
    * they saw), and only their events of those metrics after their first exposure; then per variation: units, units
    * with an event, the sum and sum of squares of their totals. One query for all the metrics; the events of units
    * outside the experiment are never read into the join. */
  private val ResultsQuery =
    """WITH firsts AS (
      |  SELECT rule, unit_kind, unit_key, argMin(variant, ts) AS first_variation, min(ts) AS first_ts, uniqExact(variant) AS seen
      |  FROM exposures
      |  WHERE project = {project:String} AND environment = {environment:String} AND feature = {feature:String}
      |    AND ts >= fromUnixTimestamp64Milli({since:Int64}) AND ts < fromUnixTimestamp64Milli({until:Int64})
      |    AND rule = {rule:String}
      |  GROUP BY rule, unit_kind, unit_key
      |),
      |units AS (
      |  SELECT rule, unit_kind, unit_key, first_variation, first_ts, seen, arrayJoin({metrics:Array(String)}) AS metric FROM firsts
      |),
      |events AS (
      |  SELECT metric, unit_kind, unit_key, ts, value FROM metric_events
      |  WHERE environment = {environment:String} AND metric IN {metrics:Array(String)}
      |    AND concat(project, '/', metric) IN {sources:Array(String)}
      |    AND arrayExists(w -> w.1 = concat(project, '/', metric) AND toUnixTimestamp64Milli(ts) >= w.2 AND toUnixTimestamp64Milli(ts) < w.3,
      |                    {windows:Array(Tuple(String, Int64, Int64))})
      |    AND ts >= fromUnixTimestamp64Milli({since:Int64}) AND ts < fromUnixTimestamp64Milli({until:Int64})
      |    AND (unit_kind, unit_key) IN (SELECT unit_kind, unit_key FROM firsts)
      |),
      |per_unit AS (
      |  SELECT u.metric AS metric, u.rule AS rule, u.unit_kind AS unit_kind, u.unit_key AS unit_key, u.first_variation AS first_variation, u.seen AS seen,
      |         countIf(e.unit_key != '' AND e.ts >= u.first_ts) AS hits,
      |         sumIf(e.value, e.unit_key != '' AND e.ts >= u.first_ts) AS total
      |  FROM units AS u LEFT JOIN events AS e ON e.metric = u.metric AND e.unit_kind = u.unit_kind AND e.unit_key = u.unit_key
      |  GROUP BY metric, rule, unit_kind, unit_key, first_variation, seen
      |)
      |SELECT metric, rule, unit_kind AS unitKind, toString(first_variation) AS variation, toInt32(seen > 1) AS mixed,
      |       count() AS units, countIf(hits > 0) AS converted, sum(total) AS sum, sum(total * total) AS sumSq
      |FROM per_unit
      |GROUP BY metric, rule, unitKind, variation, mixed
      |ORDER BY metric, rule, variation""".stripMargin

/** Events a service sent that the server refused, for one reason: how many, since when, until when. */
final case class EventRejection(service: String, reason: String, events: Long, firstAt: String, lastAt: String) derives CanEqual

object EventRejection:
  given JsonCodec[EventRejection] = DeriveJsonCodec.gen

/** A project counts for a metric from `from` until `until` (epoch ms). */
private final case class SourceWindow(project: String, from: Long, until: Long) derives CanEqual:
  override def toString: String = s"$project@$from-$until"

private object SourceWindow:
  /** 2100: still a source. */
  val Forever = 4102444800000L

object AnalyticsService:
  val layer: ZLayer[Db & ClickHouse & FlagService, Nothing, AnalyticsService] =
    ZLayer.fromFunction(AnalyticsService(_, _, _))
