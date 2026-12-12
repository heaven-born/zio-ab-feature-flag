package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{Bucketing, EnvironmentName, EventBatch, FeatureDescription, FeatureName, FieldDescriptor, FlagConfig, MetricBetter, MetricDescription, MetricPublication, MetricValueType, ProjectName, Rollout, RuleRef, VariantKey}
import zio.json.{DeriveJsonCodec, EncoderOps, JsonCodec}
import zio.{IO, Task, ZIO, ZLayer}

import java.time.format.DateTimeFormatter
import java.time.{Instant, ZoneOffset}
import scala.collection.mutable.ListBuffer

/** A metric of a project in an environment, for the UI: as published, with its events of the last 7 days
  * (none when ClickHouse cannot be asked). */
final case class MetricView(metric: String, unitKind: String, value: String, better: String, publishedAt: String, events7d: Option[Long])

object MetricView:
  given JsonCodec[MetricView] = DeriveJsonCodec.gen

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
)

/** The results of an iteration of an experiment for the units of one kind (normally the one of its rollout).
  * Each unit counts with the variation it saw first, whatever it saw after (intention-to-treat): units leaving the
  * experiment, or seeing another variation, never skew the comparison, they only dilute it.
  * `mixed`: of the units, those that saw several variations of the rule (a key shared by several people...).
  * `sameUnit`: whether the metric is measured on these units; if not, nothing can be joined. */
final case class UnitResults(unitKind: String, sameUnit: Boolean, units: Long, mixed: Long, variations: List[VariationResult])

/** The results of an iteration of an experiment, judged by a metric. */
/** Which way a metric improves: PUT .../metrics/{name}/better. */
final case class MetricBetterBody(better: String)

object MetricBetterBody:
  given JsonCodec[MetricBetterBody] = DeriveJsonCodec.gen

final case class IterationResults(experiment: Experiment, iteration: Int, metric: MetricDescription, better: String, results: List[UnitResults])

object IterationResults:
  given JsonCodec[VariationResult] = DeriveJsonCodec.gen
  given JsonCodec[UnitResults] = DeriveJsonCodec.gen
  given JsonCodec[IterationResults] = DeriveJsonCodec.gen

/** A row of the per-variation aggregation in ClickHouse. */
private final case class VariationRow(metric: String, rule: String, unitKind: String, variation: VariantKey, mixed: Int, units: Long, converted: Long, sum: Double, sumSq: Double)

private object VariationRow:
  given JsonCodec[VariationRow] = DeriveJsonCodec.gen

private final case class MetricCount(metric: String, events: Long)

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

  /** Replaces the descriptions of the metrics the SDK publishes; others stay (another service may send them). */
  def publishMetrics(project: ProjectName, environment: EnvironmentName, publication: MetricPublication): IO[ApiError | Throwable, Unit] =
    val errors = publication.metrics.flatMap { m =>
      Option.when(!MetricValueType.all.contains(m.value))(s"Metric ${m.metric}: unknown value type '${m.value}'")
    }
    for
      _ <- flags.existing(project, environment)
      _ <- ZIO.when(errors.nonEmpty)(ZIO.fail(ApiError.Invalid(errors)))
      _ <- db.transaction { c =>
             val statement = c.prepareStatement(
               """insert into metrics (project, environment, name, unit_kind, value_type, published_at)
                 |values (?, ?, ?, ?, ?, now())
                 |on conflict (project, environment, name) do update
                 |set unit_kind = excluded.unit_kind, value_type = excluded.value_type, published_at = now()""".stripMargin
             )
             publication.metrics.foreach { m =>
               statement.setString(1, project.value)
               statement.setString(2, environment.value)
               statement.setString(3, m.metric)
               statement.setString(4, m.unitKind)
               statement.setString(5, m.value)
               statement.addBatch()
             }
             statement.executeBatch()
           }
      _ <- ZIO.logInfo(s"Metrics of $project in $environment: ${publication.metrics.map(_.metric).mkString(", ")}")
    yield ()

  /** Sets which way a metric improves (MetricBetter): publishing it again keeps it. */
  def setBetter(project: ProjectName, environment: EnvironmentName, name: String, better: String): IO[ApiError | Throwable, MetricView] =
    for
      _ <- flags.existing(project, environment)
      _ <- ZIO.when(!MetricBetter.all.contains(better))(ZIO.fail(ApiError.Invalid(List(s"Better is higher or lower, not '$better'"))))
      found <- db.transaction { c =>
                 val statement = c.prepareStatement("update metrics set better = ? where project = ? and environment = ? and name = ?")
                 statement.setString(1, better)
                 statement.setString(2, project.value)
                 statement.setString(3, environment.value)
                 statement.setString(4, name)
                 statement.executeUpdate() > 0
               }
      _ <- ZIO.when(!found)(ZIO.fail(ApiError.NotFound(s"No metric '$name' in $project ($environment)")))
      all <- metrics(project, environment)
    yield all.find(_.metric == name).get

  private def described(project: ProjectName, environment: EnvironmentName): Task[List[(MetricDescription, String, String)]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        "select name, unit_kind, value_type, better, published_at from metrics where project = ? and environment = ? order by name"
      )
      statement.setString(1, project.value)
      statement.setString(2, environment.value)
      val rows = statement.executeQuery()
      val result = ListBuffer.empty[(MetricDescription, String, String)]
      while rows.next() do
        result += ((MetricDescription(rows.getString(1), rows.getString(2), rows.getString(3)), rows.getString(4), rows.getTimestamp(5).toInstant.toString))
      result.toList
    }

  def metrics(project: ProjectName, environment: EnvironmentName): IO[ApiError | Throwable, List[MetricView]] =
    for
      _ <- flags.existing(project, environment)
      all <- described(project, environment)
      counts <- clickHouse
                  .query[MetricCount](
                    """SELECT metric, count() AS events FROM metric_events
                      |WHERE project = {project:String} AND environment = {environment:String} AND ts >= now64(3) - INTERVAL 7 DAY
                      |GROUP BY metric""".stripMargin,
                    Map("project" -> project.value, "environment" -> environment.value)
                  )
                  .map(rows => Some(rows.map(r => r.metric -> r.events).toMap))
                  .catchAll(e => ZIO.logWarning(s"Cannot count metric events: ${e.getMessage}").as(None))
    yield all.map((m, better, at) => MetricView(m.metric, m.unitKind, m.value, better, at, counts.map(_.getOrElse(m.metric, 0L))))

  /** Stores the events of a batch; a conversion is stored with the value 1. */
  def ingest(project: ProjectName, environment: EnvironmentName, batch: EventBatch): IO[ApiError | Throwable, Unit] =
    for
      _ <- flags.existing(project, environment)
      _ <- clickHouse.insert(
             "exposures",
             batch.exposures.map(e =>
               Map(
                 "ts" -> timestamp(e.ts), "project" -> project.value, "environment" -> environment.value, "service" -> batch.service,
                 "feature" -> e.feature.value, "rule" -> e.rule.value, "variant" -> e.variant.value, "unit_kind" -> e.unitKind,
                 "unit_key" -> e.unitKey
               ).toJson
             )
           )
      _ <- clickHouse.insert(
             "metric_events",
             batch.metrics.map(e =>
               Map(
                 "ts" -> timestamp(e.ts), "project" -> project.value, "environment" -> environment.value, "service" -> batch.service,
                 "metric" -> e.metric, "unit_kind" -> e.unitKind, "unit_key" -> e.unitKey
               ).toJson.dropRight(1) + s""","value":${e.value.getOrElse(1.0)}}"""
             )
           )
      _ <- ZIO.when(batch.dropped > 0)(
             ZIO.logWarning(s"${batch.service} ($project, $environment) dropped ${batch.dropped} analytics events")
           )
    yield ()

  /** The results of an iteration of an experiment (by default its last), judged by a metric (by default its primary
    * one): the units first exposed between the start and the stop of the iteration, by the rule of the experiment,
    * and their metric events after their first exposure, until the stop. The split and the control are the ones the
    * iteration recorded. */
  def results(
    project: ProjectName,
    environment: EnvironmentName,
    id: String,
    iteration: Option[Int],
    metric: Option[String]
  ): IO[ApiError | Throwable, IterationResults] =
    for
      experiment <- flags.experiment(project, environment, id)
      all <- described(project, environment)
      name = metric.orElse(experiment.metrics.headOption).orElse(all.headOption.map(_._1.metric)).getOrElse("")
      results <- resultsOf(project, environment, id, iteration, List(name))
    yield results.head

  /** The results of an iteration by several metrics (by default the experiment's own), in one query: what its page
    * shows. */
  def resultsOf(
    project: ProjectName,
    environment: EnvironmentName,
    id: String,
    iteration: Option[Int],
    metrics: List[String]
  ): IO[ApiError | Throwable, List[IterationResults]] =
    for
      experiment <- flags.experiment(project, environment, id)
      run <- ZIO.fromOption(iteration.fold(Some(experiment.current))(n => experiment.iterations.find(_.number == n)))
               .orElseFail(ApiError.NotFound(s"No iteration ${iteration.getOrElse("")} of ${experiment.name}"))
      all <- described(project, environment)
      names = if metrics.nonEmpty then metrics.distinct else experiment.metrics
      described <- ZIO.foreach(names)(name =>
                     ZIO.fromOption(all.find(_._1.metric == name)).orElseFail(ApiError.NotFound(s"No metric '$name' in $project ($environment)"))
                   )
      rows <- rowsOf(project, environment, experiment, run, names)
    yield described.map((description, better, _) => resultsFrom(experiment, run, description, better, rows.getOrElse(description.metric, Nil)))

  /** Per metric, the per-variation rows of an iteration: one ClickHouse query for all the metrics not cached. A stopped
    * iteration's rows no longer change (once late events are in): they are kept, by metric. */
  private def rowsOf(project: ProjectName, environment: EnvironmentName, experiment: Experiment, run: ExperimentIteration, metrics: List[String]): Task[Map[String, List[VariationRow]]] =
    val final_ = run.stoppedAt.exists(_ < java.lang.System.currentTimeMillis() - LateEvents)
    def key(metric: String) = s"${project.value}/${environment.value}/${experiment.id}/${run.number}/$metric"
    val cached = if final_ then metrics.flatMap(m => Option(stoppedRows.get(key(m))).map(m -> _)).toMap else Map.empty
    val missing = metrics.filterNot(cached.contains)
    if missing.isEmpty then ZIO.succeed(cached)
    else
      clickHouse.query[VariationRow](ResultsQuery, Map(
        "project" -> project.value, "environment" -> environment.value, "feature" -> experiment.feature.value,
        "metrics" -> missing.map(m => s"'${m.replace("\\", "\\\\").replace("'", "\\'")}'").mkString("[", ",", "]"),
        "rule" -> experiment.rule.value,
        "since" -> run.startedAt.toString, "until" -> run.stoppedAt.getOrElse(4102444800000L).toString /* 2100: still running */
      )).map { rows =>
        val fresh = missing.map(m => m -> rows.filter(_.metric == m)).toMap
        if final_ then fresh.foreach((m, r) => stoppedRows.put(key(m), r))
        cached ++ fresh
      }

  private def resultsFrom(experiment: Experiment, run: ExperimentIteration, description: MetricDescription, better: String, rows: List[VariationRow]): IterationResults =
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
      IterationResults(experiment, run.number, description, better, results)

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
      |  WHERE project = {project:String} AND environment = {environment:String} AND metric IN {metrics:Array(String)}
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

object AnalyticsService:
  val layer: ZLayer[Db & ClickHouse & FlagService, Nothing, AnalyticsService] =
    ZLayer.fromFunction(AnalyticsService(_, _, _))
