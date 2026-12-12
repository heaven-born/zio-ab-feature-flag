package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{EnvironmentName, FeatureDescription, FeatureName, FieldDescriptor, FlagConfig, FlagRule, ProjectName, RawExpr, ExpressionParser, Reach, Rollout, RuleId, RuleRef, Segment, Target, TypeChecker, VariantKey, Variation, WeightedVariation}
import zio.json.ast.Json
import zio.json.{DecoderOps, DeriveJsonCodec, EncoderOps, JsonCodec}
import zio.{Task, ZLayer}

import java.sql.{Connection, Timestamp}
import java.time.Instant
import scala.collection.mutable.ListBuffer

/** What an iteration of an experiment tested, as it was when it started: the rule (its name and condition; none for
  * the default rule), the variations (with their keys, which the split, the control and the results name them by), the
  * split, the control and the unit. Kept, so results stay readable after the rule changes or is deleted. The control,
  * the names and the variations' values and colors follow edits that do not restart the experiment. */
final case class ExperimentSnapshot(
  rule: RuleRef,
  ruleIndex: Option[Int],
  description: Option[String],
  condition: Option[String],
  variations: List[Variation],
  weights: List[WeightedVariation],
  control: VariantKey,
  bucketBy: Option[String],
  seed: Option[Long],
  unitKind: String,
  above: Option[Above] = None
)

object ExperimentSnapshot:
  given JsonCodec[ExperimentSnapshot] = DeriveJsonCodec.gen

/** What came before the rule when the iteration started: the targets and the rules above it, which take their
  * contexts first. Kept as it was at the start (edits that follow the snapshot leave it), so the UI tells when they
  * changed: the audience of the experiment changed too. None for iterations recorded before it was. */
final case class Above(rules: List[RuleAbove], targets: List[Target])

final case class RuleAbove(id: Option[RuleId], condition: String)

object Above:
  given JsonCodec[RuleAbove] = DeriveJsonCodec.gen
  given JsonCodec[Above] = DeriveJsonCodec.gen

/** One run of an experiment: from its start to its stop (none while it runs). `stopReason`: why it stopped (stopped
  * in the UI, restarted because its rollout changed, its rule deleted...). Times in epoch ms. */
final case class ExperimentIteration(number: Int, startedAt: Long, stoppedAt: Option[Long], stopReason: Option[String], snapshot: ExperimentSnapshot)

object ExperimentIteration:
  given JsonCodec[ExperimentIteration] = DeriveJsonCodec.gen

/** A named test of the rollout of a rule (or the default rule) of a flag: its hypothesis, the metrics that judge it
  * (the primary one first), its iterations. `status`: running or stopped; `winner`: the variation picked at the stop. */
final case class Experiment(
  id: String,
  feature: FeatureName,
  rule: RuleRef,
  name: String,
  hypothesis: String,
  metrics: List[String],
  status: String,
  winner: Option[VariantKey],
  createdAt: Long,
  iterations: List[ExperimentIteration]
):
  def running: Boolean = status == Experiment.Running
  def current: ExperimentIteration = iterations.maxBy(_.number)

object Experiment:
  val Running = "running"
  val Stopped = "stopped"
  given JsonCodec[Experiment] = DeriveJsonCodec.gen

/** A request to start an experiment on a rule (or the default rule, "fallthrough") whose rollout is saved.
  * `continue`: a stopped experiment of that rule to run again, as a new iteration, instead of a new one.
  * `control` and `reshuffle` (a new random seed, so units land in other buckets) change the rollout as it starts;
  * its unit is the rollout's Bucket by. */
final case class ExperimentStart(
  rule: RuleRef,
  name: String = "",
  hypothesis: String = "",
  metrics: List[String] = Nil,
  control: Option[VariantKey] = None,
  `continue`: Option[String] = None,
  reshuffle: Boolean = false
)

object ExperimentStart:
  given JsonCodec[ExperimentStart] = DeriveJsonCodec.gen

/** A request to stop an experiment: the winner, if one is picked, and whether its rule then serves it to everyone
  * there (instead of the rollout). */
final case class ExperimentStop(winner: Option[VariantKey] = None, serveWinner: Boolean = false)

object ExperimentStop:
  given JsonCodec[ExperimentStop] = DeriveJsonCodec.gen

/** `control`: of a running experiment, the variation the others are compared with (its rollout's control). */
final case class ExperimentEdit(
  name: String,
  hypothesis: String = "",
  metrics: List[String] = Nil,
  control: Option[VariantKey] = None
)

object ExperimentEdit:
  given JsonCodec[ExperimentEdit] = DeriveJsonCodec.gen

/** How the experiments of a flag follow a save of it: what to write. */
enum ExperimentChange:
  case Create(experiment: Experiment)
  /** A stopped experiment runs again: a new iteration. */
  case Continue(id: String, iteration: ExperimentIteration)
  /** Its rollout changed: the iteration stops, the next one starts. */
  case Restart(id: String, stopped: Int, at: Long, reason: String, next: ExperimentIteration)
  case Stop(id: String, number: Int, at: Long, reason: String, winner: Option[VariantKey])
  /** Edits that do not restart it (its control, the rule's name, the variation values): its snapshot follows. */
  case Update(id: String, number: Int, snapshot: ExperimentSnapshot)

object Experiments:

  /** The rule (none for the default rule) and rollout an experiment of `rule` tests in this flag, if it has them: a
    * rule turned off serves nothing. */
  def served(config: FlagConfig, rule: RuleRef): Option[(Option[(FlagRule, Int)], Rollout)] = rule match
    case RuleRef.Fallthrough => config.fallthrough.rollout.map(None -> _)
    case RuleRef.Rule(id) =>
      config.rules.zipWithIndex.find(_._1.id.contains(id)).filterNot(_._1.disabled).flatMap((r, i) => r.rollout.map(Some(r -> i) -> _))

  /** The rules above `ref` that evaluation checks (those turned on), with their indexes in the flag. */
  private def rulesAbove(config: FlagConfig, ref: RuleRef): Option[List[(FlagRule, Int)]] =
    served(config, ref).map((r, _) => config.rules.zipWithIndex.take(r.fold(config.rules.size)(_._2)).filterNot(_._1.disabled))

  /** The rollouts of the flag marked as experiments, by rule. */
  def marked(config: FlagConfig): List[RuleRef] =
    config.rules.flatMap(r => r.id.filter(_ => r.rollout.exists(_.experiment)).map(RuleRef.Rule(_))) ++
      Option.when(config.fallthrough.rollout.exists(_.experiment))(RuleRef.Fallthrough)

  /** The kind of the field a rollout buckets by: the unit of its experiment. */
  def unitKind(feature: FeatureDescription, rollout: Rollout): String =
    rollout.bucketBy match
      case Some(field) => FieldDescriptor.resolve(field, feature.fields)(_.kind, _.name).map(_.kind).getOrElse("")
      case None =>
        feature.fields.filter(_.key) match
          case List(key) => key.kind
          case _         => ""

  def snapshot(config: FlagConfig, rule: RuleRef, feature: FeatureDescription): Option[ExperimentSnapshot] =
    served(config, rule).map { (r, rollout) =>
      ExperimentSnapshot(
        rule,
        r.map(_._2),
        r.flatMap(_._1.description).filter(_.trim.nonEmpty),
        r.map(_._1.rule),
        config.variations,
        rollout.weights,
        rollout.controlVariation.getOrElse(config.variations.head.key),
        rollout.bucketBy,
        rollout.seed,
        unitKind(feature, rollout),
        Some(Above(
          config.rules.take(r.fold(config.rules.size)(_._2)).filterNot(_.disabled).map(x => RuleAbove(x.id, x.rule)),
          config.targets
        ))
      )
    }

  /** A running experiment owns its rule: a save may not restart or stop it (only its own stop may). What the save
    * would do to the running experiments, as errors for people; none when it leaves them be. */
  def locked(changes: List[ExperimentChange], experiments: List[Experiment], stop: Option[String], restarted: Set[String] = Set.empty): List[String] =
    def named(id: String) = experiments.find(_.id == id).fold(id)(e => s"Experiment \"${e.name}\" runs on ${label(e.current.snapshot)}")
    changes.collect {
      case ExperimentChange.Restart(id, _, _, reason, _) if !restarted.contains(id) =>
        s"${named(id)}: stop it to change who gets what (this would restart it, ${reason.stripPrefix("restarted: ")})"
      case ExperimentChange.Stop(id, _, _, reason, _) if !stop.contains(id) =>
        s"${named(id)}: stop it first (this would end it: $reason)"
    }

  /** The running experiments whose audience an edit of the flag changes: rules added, changed, moved or deleted
    * above their rule take other contexts out of it, or no longer do (Reach.audience; what cannot be proven counts).
    * With what changed it, for people. `segmentsAfter`: the segments after an edit of one (the flag the same): its
    * rules above then take others, and so does the experiment's own rule when it uses it. */
  def audienceChanges(
    feature: FeatureDescription,
    segments: List[Segment],
    previous: FlagConfig,
    next: FlagConfig,
    experiments: List[Experiment],
    segmentsAfter: Option[List[Segment]] = None
  ): List[(Experiment, List[String])] =
    val later = segmentsAfter.getOrElse(segments)
    def checkBefore(rule: String) = TypeChecker.check(rule, feature.fields, segments).toOption
    def check(rule: String) = TypeChecker.check(rule, feature.fields, later).toOption
    def changedSegments(rule: String) =
      ExpressionParser.parse(rule).toOption.toList.flatMap(RawExpr.segments).filter(n => segments.find(_.name == n) != later.find(_.name == n))
    def name(r: FlagRule, i: Int) = r.description.map(_.trim).filter(_.nonEmpty).getOrElse(s"Rule ${i + 1}")
    experiments.filter(_.running).flatMap { e =>
      for
        before <- rulesAbove(previous, e.rule)
        after  <- rulesAbove(next, e.rule)
        target  = served(next, e.rule).flatMap(_._1).map(_._1.rule)
        change  = Reach.audience(before.map(r => checkBefore(r._1.rule)), after.map(r => check(r._1.rule)), target.flatMap(check))
        own     = target.toList.flatMap(changedSegments)
        if !change.none || target.exists(check(_).isEmpty) || own.nonEmpty
      yield e -> (
        change.takers.map(k => s"${name.tupled(after(k))} takes users out of it") ++
          change.givers.map(k => s"${name.tupled(before(k))}, as it was, no longer takes users before it") ++
          own.map(n => s"its own rule uses segment \"$n\", which changes")
      )
    }

  /** The rules above the rule of `experiment` in `next` (indexes) that take contexts the rules above it did not. */
  def audienceTakers(feature: FeatureDescription, segments: List[Segment], previous: FlagConfig, next: FlagConfig, experiment: Experiment): List[Int] =
    def check(rule: String) = TypeChecker.check(rule, feature.fields, segments).toOption
    (for
      before <- rulesAbove(previous, experiment.rule)
      after  <- rulesAbove(next, experiment.rule)
      target  = served(next, experiment.rule).flatMap(_._1).map(_._1.rule)
    yield Reach.audience(before.map(r => check(r._1.rule)), after.map(r => check(r._1.rule)), target.flatMap(check)).takers.map(after(_)._2)).getOrElse(Nil)

  /** The flag with the rollout of `rule` starting again at `now`: a new iteration of its experiment. */
  def restartAt(config: FlagConfig, rule: RuleRef, now: Long): FlagConfig =
    def again(r: Rollout) = r.copy(startedAt = Some(now))
    rule match
      case RuleRef.Fallthrough => config.copy(fallthrough = config.fallthrough.copy(rollout = config.fallthrough.rollout.map(again)))
      case RuleRef.Rule(id)    => config.copy(rules = config.rules.map(r => if r.id.contains(id) then r.copy(rollout = r.rollout.map(again)) else r))

  /** How people see the rule: its name, else "Rule 2" or "Default rule". */
  def label(snapshot: ExperimentSnapshot): String =
    snapshot.description.getOrElse(snapshot.ruleIndex.fold("Default rule")(i => s"Rule ${i + 1}"))

  /** The changes of the experiments of a flag saved as `next` over `previous` (rollouts with their starts set by
    * FlagConfig.withExperimentStarts): a marked rollout without a running experiment starts one (as `starts` asks,
    * else with a default name); a running one whose rollout started again restarts; one whose rollout is gone or
    * no longer marked stops (with `stop`'s winner, when that is the one stopped). */
  def changes(
    feature: FeatureDescription,
    previous: Option[FlagConfig],
    next: FlagConfig,
    experiments: List[Experiment],
    starts: Map[RuleRef, ExperimentStart],
    stop: Option[(String, ExperimentStop)],
    now: Long,
    newId: () => String,
    restarts: Map[RuleRef, String] = Map.empty
  ): List[ExperimentChange] =
    val running = experiments.filter(_.running)
    val ongoing = running.flatMap { e =>
      val current = e.current
      served(next, e.rule).filter(_._2.experiment) match
        case None =>
          val reason =
            if stop.exists(_._1 == e.id) then "stopped"
            else if served(next, e.rule).isDefined then "no longer an experiment"
            else
              e.rule match
                case RuleRef.Fallthrough                                        => "the default rule serves one variation"
                case RuleRef.Rule(id) if next.rules.exists(r => r.id.contains(id) && r.disabled) => "the rule was turned off"
                case RuleRef.Rule(id) if next.rules.exists(_.id.contains(id))   => "the rule serves one variation"
                case _                                                          => "the rule was deleted"
          List(ExperimentChange.Stop(e.id, current.number, now, reason, stop.filter(_._1 == e.id).flatMap(_._2.winner)))
        case Some((_, rollout)) =>
          val snap = snapshot(next, e.rule, feature).get
          val started = rollout.startedAt.getOrElse(now)
          if started != current.startedAt then
            val before = previous.flatMap(served(_, e.rule))
            val why = List(
              before.exists(!_._2.weights.equals(rollout.weights)) -> "weights",
              before.exists(_._2.bucketBy != rollout.bucketBy) -> "Bucket by",
              before.exists(_._2.seed != rollout.seed) -> "seed",
              before.exists(_._1.map(_._1.rule) != served(next, e.rule).flatMap(_._1).map(_._1.rule)) -> "condition"
            ).collect { case (true, what) => what }
            val what = why.map(w => s"$w changed") ++ restarts.get(e.rule)
            val reason = if what.isEmpty then "restarted" else s"restarted: ${what.mkString(", ")}"
            List(ExperimentChange.Restart(e.id, current.number, started, reason, ExperimentIteration(current.number + 1, started, None, None, snap)))
          else
            val followed = snap.copy(above = current.snapshot.above) // what was above at the start stays
            if followed != current.snapshot then List(ExperimentChange.Update(e.id, current.number, followed)) else Nil
    }
    val covered = running.map(_.rule).toSet
    val starting = marked(next).filterNot(covered).flatMap { rule =>
      val snap = snapshot(next, rule, feature).get
      val started = served(next, rule).flatMap(_._2.startedAt).getOrElse(now)
      val asked = starts.get(rule)
      asked.flatMap(_.`continue`).flatMap(id => experiments.find(e => e.id == id && !e.running && e.rule == rule)) match
        case Some(old) =>
          List(ExperimentChange.Continue(old.id, ExperimentIteration(old.current.number + 1, started, None, None, snap)))
        case None =>
          val name = asked.map(_.name.trim).filter(_.nonEmpty).getOrElse(s"${feature.feature} · ${label(snap)}")
          List(ExperimentChange.Create(Experiment(
            newId(),
            feature.feature,
            rule,
            name,
            asked.fold("")(_.hypothesis.trim),
            asked.fold(Nil)(_.metrics.distinct),
            Experiment.Running,
            None,
            now,
            List(ExperimentIteration(1, started, None, None, snap))
          )))
    }
    ongoing ++ starting

/** Experiments and their iterations in Postgres. The writes take the connection of the flag's save, so a flag and
  * its experiments change together. */
final class ExperimentRepository(db: Db):

  def list(project: ProjectName, environment: EnvironmentName, feature: Option[FeatureName]): Task[List[Experiment]] =
    db.transaction(c => all(c, project, environment, feature))

  def get(project: ProjectName, environment: EnvironmentName, id: String): Task[Option[Experiment]] =
    db.transaction(c => all(c, project, environment, None, Some(id)).headOption)

  def edit(project: ProjectName, environment: EnvironmentName, id: String, edit: ExperimentEdit): Task[Boolean] =
    db.transaction { c =>
      val s = c.prepareStatement("update experiments set name = ?, hypothesis = ?, metrics = ? where project = ? and environment = ? and id = ?")
      s.setString(1, edit.name)
      s.setString(2, edit.hypothesis)
      s.setArray(3, c.createArrayOf("text", edit.metrics.distinct.toArray))
      s.setString(4, project.value)
      s.setString(5, environment.value)
      s.setString(6, id)
      s.executeUpdate() > 0
    }

  /** The experiments of a feature, read in the transaction of a save. */
  def all(c: Connection, project: ProjectName, environment: EnvironmentName, feature: Option[FeatureName], id: Option[String] = None): List[Experiment] =
    val s = c.prepareStatement(
      """select id, feature, rule, name, hypothesis, metrics, status, winner, created_at from experiments
        |where project = ? and environment = ? and (? or feature = ?) and (? or id = ?)
        |order by created_at desc""".stripMargin
    )
    s.setString(1, project.value)
    s.setString(2, environment.value)
    s.setBoolean(3, feature.isEmpty)
    s.setString(4, feature.fold("")(_.value))
    s.setBoolean(5, id.isEmpty)
    s.setString(6, id.getOrElse(""))
    val rows = ListBuffer.empty[Experiment]
    val r = s.executeQuery()
    while r.next() do
      rows += Experiment(
        r.getString(1),
        FeatureName(r.getString(2)),
        RuleRef.parse(r.getString(3)).fold(e => throw IllegalStateException(e), identity),
        r.getString(4),
        r.getString(5),
        r.getArray(6).getArray.asInstanceOf[Array[String]].toList,
        r.getString(7),
        Option(r.getString(8)).map(VariantKey(_)),
        r.getTimestamp(9).getTime,
        Nil
      )
    val ids = rows.map(_.id).toArray
    if ids.isEmpty then Nil
    else
      val its = c.prepareStatement(
        "select experiment, number, started_at, stopped_at, stop_reason, snapshot::text from experiment_iterations where experiment = any (?) order by number"
      )
      its.setArray(1, c.createArrayOf("text", ids.asInstanceOf[Array[AnyRef]]))
      val byExperiment = ListBuffer.empty[(String, ExperimentIteration)]
      val ir = its.executeQuery()
      while ir.next() do
        byExperiment += ir.getString(1) -> ExperimentIteration(
          ir.getInt(2),
          ir.getTimestamp(3).getTime,
          Option(ir.getTimestamp(4)).map(_.getTime),
          Option(ir.getString(5)),
          ir.getString(6).fromJson[ExperimentSnapshot].fold(e => throw IllegalStateException(s"Corrupt snapshot: $e"), identity)
        )
      val grouped = byExperiment.toList.groupMap(_._1)(_._2)
      rows.toList.map(e => e.copy(iterations = grouped.getOrElse(e.id, Nil)))

  /** Writes the changes of a save, in its transaction. */
  def write(c: Connection, project: ProjectName, environment: EnvironmentName, changes: List[ExperimentChange]): Unit =
    changes.foreach {
      case ExperimentChange.Create(e) =>
        val s = c.prepareStatement(
          """insert into experiments (id, project, environment, feature, rule, name, hypothesis, metrics, status, created_at)
            |values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)""".stripMargin
        )
        s.setString(1, e.id)
        s.setString(2, project.value)
        s.setString(3, environment.value)
        s.setString(4, e.feature.value)
        s.setString(5, e.rule.value)
        s.setString(6, e.name)
        s.setString(7, e.hypothesis)
        s.setArray(8, c.createArrayOf("text", e.metrics.toArray))
        s.setString(9, e.status)
        s.setTimestamp(10, Timestamp.from(Instant.ofEpochMilli(e.createdAt)))
        s.executeUpdate()
        e.iterations.foreach(addIteration(c, e.id, _))
      case ExperimentChange.Continue(id, iteration) =>
        status(c, id, Experiment.Running, None)
        addIteration(c, id, iteration)
      case ExperimentChange.Restart(id, stopped, at, reason, next) =>
        stopIteration(c, id, stopped, at, reason)
        addIteration(c, id, next)
      case ExperimentChange.Stop(id, number, at, reason, winner) =>
        stopIteration(c, id, number, at, reason)
        status(c, id, Experiment.Stopped, winner)
      case ExperimentChange.Update(id, number, snapshot) =>
        val s = c.prepareStatement("update experiment_iterations set snapshot = ?::jsonb where experiment = ? and number = ?")
        s.setString(1, snapshot.toJson)
        s.setString(2, id)
        s.setInt(3, number)
        s.executeUpdate()
    }

  private def addIteration(c: Connection, id: String, iteration: ExperimentIteration): Unit =
    val s = c.prepareStatement("insert into experiment_iterations (experiment, number, started_at, snapshot) values (?, ?, ?, ?::jsonb)")
    s.setString(1, id)
    s.setInt(2, iteration.number)
    s.setTimestamp(3, Timestamp.from(Instant.ofEpochMilli(iteration.startedAt)))
    s.setString(4, iteration.snapshot.toJson)
    s.executeUpdate()

  private def stopIteration(c: Connection, id: String, number: Int, at: Long, reason: String): Unit =
    val s = c.prepareStatement(
      "update experiment_iterations set stopped_at = ?, stop_reason = ? where experiment = ? and number = ? and stopped_at is null"
    )
    s.setTimestamp(1, Timestamp.from(Instant.ofEpochMilli(at)))
    s.setString(2, reason)
    s.setString(3, id)
    s.setInt(4, number)
    s.executeUpdate()

  private def status(c: Connection, id: String, status: String, winner: Option[VariantKey]): Unit =
    val s = c.prepareStatement("update experiments set status = ?, winner = ? where id = ?")
    s.setString(1, status)
    s.setString(2, winner.map(_.value).orNull)
    s.setString(3, id)
    s.executeUpdate()

object ExperimentRepository:
  val layer: ZLayer[Db, Nothing, ExperimentRepository] = ZLayer.fromFunction(ExperimentRepository(_))
