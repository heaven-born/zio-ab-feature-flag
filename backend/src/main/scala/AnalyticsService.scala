package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{Bucketing, EnvironmentName, EventBatch, FeatureName, FlagConfig, MetricDescription, MetricPublication, MetricValueType, ProjectName, Rollout, RuleRef}
import zio.json.{DeriveJsonCodec, EncoderOps, JsonCodec}
import zio.{IO, Task, ZIO, ZLayer}

import java.time.format.DateTimeFormatter
import java.time.{Instant, ZoneOffset}
import scala.collection.mutable.ListBuffer

/** A metric of a project in an environment, for the UI: as published, with its events of the last 7 days
  * (none when ClickHouse cannot be asked). */
final case class MetricView(metric: String, unitKind: String, value: String, publishedAt: String, events7d: Option[Long])

object MetricView:
  given JsonCodec[MetricView] = DeriveJsonCodec.gen

/** One variation of an experiment for one metric. `mean`: per unit (for a conversion, the share of units that
  * converted). Against the control (the first variation): `lift`, relative, with its 95% interval, and the p-value of
  * the difference (a z-test). `expectedShare`: what the rollout gives it, to compare with `share`. */
final case class VariationResult(
  variation: Int,
  units: Long,
  share: Double,
  expectedShare: Option[Double],
  converted: Long,
  mean: Double,
  control: Boolean,
  lift: Option[Double],
  liftLow: Option[Double],
  liftHigh: Option[Double],
  pValue: Option[Double]
)

/** An experiment: the rollout of a rule (or of the default rule) marked as one. `rule`: the rule's stable id, or
  * "fallthrough"; `ruleIndex` and `condition`: where that rule is now and its condition, None when it is the
  * fallthrough or the rule was deleted. `mixed`: units that saw several variations (left out: the rollout changed under
  * them, or their key is shared). `sameUnit`: whether the metric is measured on the experiment's units; if not,
  * nothing can be joined. */
final case class ExperimentResult(
  rule: RuleRef,
  ruleIndex: Option[Int],
  condition: Option[String],
  unitKind: String,
  sameUnit: Boolean,
  units: Long,
  mixed: Long,
  variations: List[VariationResult]
)

final case class ExperimentResults(feature: FeatureName, metric: MetricDescription, since: Long, experiments: List[ExperimentResult])

object ExperimentResults:
  given JsonCodec[VariationResult] = DeriveJsonCodec.gen
  given JsonCodec[ExperimentResult] = DeriveJsonCodec.gen
  given JsonCodec[ExperimentResults] = DeriveJsonCodec.gen

/** A row of the per-variation aggregation in ClickHouse. */
private final case class VariationRow(rule: String, unitKind: String, variation: Int, mixed: Int, units: Long, converted: Long, sum: Double, sumSq: Double)

private object VariationRow:
  given JsonCodec[VariationRow] = DeriveJsonCodec.gen

private final case class MetricCount(metric: String, events: Long)

private object MetricCount:
  given JsonCodec[MetricCount] = DeriveJsonCodec.gen

/** Metrics (described in Postgres) and the events of experiments (in ClickHouse): what SDKs send, and the results of
  * experiments, computed per unit: a unit counts once, with the variation it saw first and the metric events after. */
final class AnalyticsService(db: Db, clickHouse: ClickHouse, flags: FlagService):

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

  private def described(project: ProjectName, environment: EnvironmentName): Task[List[(MetricDescription, String)]] =
    db.transaction { c =>
      val statement = c.prepareStatement(
        "select name, unit_kind, value_type, published_at from metrics where project = ? and environment = ? order by name"
      )
      statement.setString(1, project.value)
      statement.setString(2, environment.value)
      val rows = statement.executeQuery()
      val result = ListBuffer.empty[(MetricDescription, String)]
      while rows.next() do
        result += MetricDescription(rows.getString(1), rows.getString(2), rows.getString(3)) -> rows.getTimestamp(4).toInstant.toString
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
    yield all.map((m, at) => MetricView(m.metric, m.unitKind, m.value, at, counts.map(_.getOrElse(m.metric, 0L))))

  /** Stores the events of a batch; a conversion is stored with the value 1. */
  def ingest(project: ProjectName, environment: EnvironmentName, batch: EventBatch): IO[ApiError | Throwable, Unit] =
    for
      _ <- flags.existing(project, environment)
      _ <- clickHouse.insert(
             "exposures",
             batch.exposures.map(e =>
               Map(
                 "ts" -> timestamp(e.ts), "project" -> project.value, "environment" -> environment.value, "service" -> batch.service,
                 "feature" -> e.feature.value, "rule" -> e.rule.value, "unit_kind" -> e.unitKind, "unit_key" -> e.unitKey
               ).toJson.dropRight(1) + s""","variation":${e.variation}}"""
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

  /** The results of the experiments of a feature for a metric, from `since` (epoch ms; by default, when the flag was
    * last saved: its rollouts may have changed then). */
  def results(project: ProjectName, environment: EnvironmentName, feature: FeatureName, metric: String, since: Option[Long]): IO[ApiError | Throwable, ExperimentResults] =
    for
      view <- flags.feature(project, environment, feature)
      all <- described(project, environment)
      description <- ZIO.fromOption(all.map(_._1).find(_.metric == metric))
                       .orElseFail(ApiError.NotFound(s"No metric '$metric' in $project / $environment"))
      from = since.orElse(view.flag.map(f => Instant.parse(f.updatedAt).toEpochMilli)).getOrElse(0L)
      rows <- clickHouse.query[VariationRow](ResultsQuery, Map(
                "project" -> project.value, "environment" -> environment.value, "feature" -> feature.value, "metric" -> metric, "since" -> from.toString
              ))
    yield ExperimentResults(
      feature,
      description,
      from,
      // Rows of exposures labelled otherwise (before rules had ids) are left out.
      rows.flatMap(r => RuleRef.parse(r.rule).toOption.map(_ -> r)).groupBy((rule, r) => (rule, r.unitKind)).toList.map { case ((rule, unitKind), labelled) =>
        val group = labelled.map(_._2)
        val clean = group.filter(_.mixed == 0).sortBy(_.variation)
        val rules = view.flag.map(_.config.rules).getOrElse(Nil)
        val index = rule match
          case RuleRef.Rule(id)    => Some(rules.indexWhere(_.id.contains(id))).filter(_ >= 0)
          case RuleRef.Fallthrough => None
        val expected = view.flag.flatMap(f => rollout(f.config, rule)).map(_.weights.map(w => w.variation -> w.weight.toDouble / Bucketing.TotalWeight).toMap)
        ExperimentResult(
          rule,
          index,
          index.map(rules(_).rule),
          unitKind,
          unitKind == description.unitKind,
          clean.map(_.units).sum,
          group.filter(_.mixed != 0).map(_.units).sum,
          compare(clean, description.value == MetricValueType.Conversion, expected.getOrElse(Map.empty))
        )
      }.sortBy(x => (x.ruleIndex.getOrElse(Int.MaxValue), x.rule == RuleRef.Fallthrough, x.rule.value, x.unitKind))
    )

  private def rollout(config: FlagConfig, rule: RuleRef): Option[Rollout] = rule match
    case RuleRef.Fallthrough => config.fallthrough.rollout
    case RuleRef.Rule(id)    => config.rules.find(_.id.contains(id)).flatMap(_.rollout)

  /** Each variation against the first (the control): means, relative lift with a 95% interval, two-sided z-test. */
  private def compare(rows: List[VariationRow], conversion: Boolean, expected: Map[Int, Double]): List[VariationResult] =
    val total = rows.map(_.units).sum.toDouble
    def stats(r: VariationRow): (Double, Double) =
      val n = r.units.toDouble
      if conversion then
        val p = r.converted / n
        (p, p * (1 - p))
      else
        val mean = r.sum / n
        (mean, math.max(0.0, r.sumSq / n - mean * mean))
    rows.headOption.toList.flatMap { control =>
      val (mc, vc) = stats(control)
      rows.map { r =>
        val (m, v) = stats(r)
        val isControl = r eq control
        val se = math.sqrt(vc / control.units + v / r.units)
        val diff = m - mc
        val comparable = !isControl && mc != 0 && se > 0
        VariationResult(
          r.variation,
          r.units,
          if total > 0 then r.units / total else 0,
          expected.get(r.variation),
          r.converted,
          m,
          isControl,
          Option.when(!isControl && mc != 0)(diff / mc),
          Option.when(comparable)((diff - 1.96 * se) / mc),
          Option.when(comparable)((diff + 1.96 * se) / mc),
          Option.when(!isControl && se > 0)(2 * (1 - normalCdf(math.abs(diff / se))))
        )
      }
    }

  /** Φ, by the error function (Abramowitz and Stegun 7.1.26, error below 1.5e-7). */
  private def normalCdf(z: Double): Double =
    val x = z / math.sqrt(2)
    val t = 1 / (1 + 0.3275911 * math.abs(x))
    val erf = 1 - (((((1.061405429 * t - 1.453152027) * t) + 1.421413741) * t - 0.284496736) * t + 0.254829592) * t * math.exp(-x * x)
    0.5 * (1 + math.signum(x) * erf)

  /** Per unit: its first exposure (variation and time) and how many variations it saw; its metric events after the
    * first exposure. Then per variation: units, units with an event, and the sum and sum of squares of their totals. */
  private val ResultsQuery =
    """WITH firsts AS (
      |  SELECT rule, unit_kind, unit_key, argMin(variation, ts) AS first_variation, min(ts) AS first_ts, uniqExact(variation) AS seen
      |  FROM exposures
      |  WHERE project = {project:String} AND environment = {environment:String} AND feature = {feature:String}
      |    AND ts >= fromUnixTimestamp64Milli({since:Int64})
      |  GROUP BY rule, unit_kind, unit_key
      |),
      |events AS (
      |  SELECT unit_kind, unit_key, ts, value FROM metric_events
      |  WHERE project = {project:String} AND environment = {environment:String} AND metric = {metric:String}
      |    AND ts >= fromUnixTimestamp64Milli({since:Int64})
      |),
      |per_unit AS (
      |  SELECT f.rule AS rule, f.unit_kind AS unit_kind, f.unit_key AS unit_key, f.first_variation AS first_variation, f.seen AS seen,
      |         countIf(e.unit_key != '' AND e.ts >= f.first_ts) AS hits,
      |         sumIf(e.value, e.unit_key != '' AND e.ts >= f.first_ts) AS total
      |  FROM firsts AS f LEFT JOIN events AS e ON e.unit_kind = f.unit_kind AND e.unit_key = f.unit_key
      |  GROUP BY rule, unit_kind, unit_key, first_variation, seen
      |)
      |SELECT rule, unit_kind AS unitKind, toInt32(first_variation) AS variation, toInt32(seen > 1) AS mixed,
      |       count() AS units, countIf(hits > 0) AS converted, sum(total) AS sum, sum(total * total) AS sumSq
      |FROM per_unit
      |GROUP BY rule, unitKind, variation, mixed
      |ORDER BY rule, variation""".stripMargin

object AnalyticsService:
  val layer: ZLayer[Db & ClickHouse & FlagService, Nothing, AnalyticsService] =
    ZLayer.fromFunction(AnalyticsService(_, _, _))
