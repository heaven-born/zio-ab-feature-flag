package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{EnvironmentName, Evaluation, ExpressionParser, FeatureDescription, FeatureName, FlagChecker, FlagConfig, FlagEvaluator, FlagSnapshot, KindKey, KindName, MetricName, ProjectName, Publication, PublishMode, PublishResult, RawExpr, Reach, RuleId, RuleRef, Segment, Serve, TypeChecker}
import zio.json.ast.Json
import zio.json.{DeriveJsonCodec, JsonCodec}
import zio.stream.ZStream
import zio.{Clock, Hub, IO, Task, ZIO, ZLayer}

import java.time.Instant
import java.util.concurrent.TimeUnit

/** A feature of a project in an environment, for the UI: its description, its flag if any, and what is wrong with
  * the flag against the current description (a flag stays as saved when a new version of the code changes its feature). */
final case class FeatureView(
  description: FeatureDescription,
  publishedAt: String,
  removedAt: Option[String],
  flag: Option[FlagView],
  problems: List[String],
  settings: FeatureSettings = FeatureSettings()
) derives CanEqual

/** What people say of a feature, for all its environments (the code says the rest): what it is for, tags to find it
  * by, links (its ticket, design, docs). */
final case class FeatureSettings(description: String = "", tags: List[String] = Nil, links: List[FeatureLink] = Nil) derives CanEqual
final case class FeatureLink(title: String, url: String) derives CanEqual

object FeatureLink:
  given JsonCodec[FeatureLink] = DeriveJsonCodec.gen

object FeatureSettings:
  given JsonCodec[FeatureSettings] = DeriveJsonCodec.gen

  /** Trimmed: tags lowercase, once each; links without a URL dropped. */
  def cleaned(s: FeatureSettings): FeatureSettings =
    FeatureSettings(
      s.description.trim,
      s.tags.map(_.trim.toLowerCase).filter(_.nonEmpty).distinct,
      s.links.map(l => FeatureLink(l.title.trim, l.url.trim)).filter(_.url.nonEmpty)
    )

  def errors(s: FeatureSettings): List[String] =
    s.links.filterNot(l => l.url.startsWith("http://") || l.url.startsWith("https://")).map(l => s"Link '${l.url}' is not an http(s) URL") ++
      s.tags.filterNot(_.matches("[a-z0-9][a-z0-9._-]*")).map(t => s"Tag '$t': letters, digits, '.', '_' and '-' only")

final case class FlagView(config: FlagConfig, version: Long, updatedAt: String) derives CanEqual

object FlagView:
  given JsonCodec[FlagView] = DeriveJsonCodec.gen

object FeatureView:
  given JsonCodec[FeatureView] = DeriveJsonCodec.gen

/** What changed, for the streams of the UI and the SDKs. */
enum Change derives CanEqual:
  case Environments
  case Projects
  case Metadata(project: ProjectName, environment: EnvironmentName)
  case Flags(project: ProjectName, environment: EnvironmentName)
  /** Segments of the project in the environment changed: its flags may evaluate differently. */
  case Segments(project: ProjectName, environment: EnvironmentName)
  /** Experiments started, stopped or edited (for the UI). */
  case Experiments(project: ProjectName, environment: EnvironmentName)

/** A rule evaluation never gets to (`index`, from 0): `never` (it matches nothing) or `shadowed` (the rules `by`
  * above take every context it matches). */
final case class RuleReach(index: Int, reach: String, by: List[Int]) derives CanEqual

object RuleReach:
  given JsonCodec[RuleReach] = DeriveJsonCodec.gen

/** A running experiment whose audience an edit changes: `takers`, the rules above it (indexes) that take others. */
final case class AudienceShift(experiment: String, name: String, rule: String, takers: List[Int], reasons: List[String]) derives CanEqual

object AudienceShift:
  given JsonCodec[AudienceShift] = DeriveJsonCodec.gen

/** A flag ready to be written with its experiments (FlagService.prepare). */
private final case class Saving(
  project: ProjectName,
  environment: EnvironmentName,
  name: FeatureName,
  feature: FeatureDescription,
  previous: Option[FlagConfig],
  config: FlagConfig,
  starts: Map[RuleRef, ExperimentStart],
  stop: Option[(String, ExperimentStop)],
  restarts: Map[RuleRef, String],
  now: Long
) derives CanEqual

/** A save that would restart or stop a running experiment, refused. */
final case class Locked(errors: List[String]) extends RuntimeException(errors.mkString("; "))

enum ApiError derives CanEqual:
  case NotFound(message: String)
  case Invalid(errors: List[String])
  /** The request conflicts with what the server has (a publication in fail mode of features it has otherwise). */
  case Conflict(errors: List[String])

/** Projects and environments, and the features, flags and segments of a project in an environment. A feature has one
  * flag per environment; every service using the project's features gets its flags.
  * Projects and environments are created on purpose (in the UI), not by publications or SDKs: a misspelt name is
  * refused instead of creating one. */
final class FlagService(repository: FlagRepository, experimentStore: ExperimentRepository, changes: Hub[Change]):

  def environments: Task[List[EnvironmentName]] = repository.environments

  def projects: Task[List[ProjectName]] = repository.projects

  def createEnvironment(name: String): IO[ApiError | Throwable, List[EnvironmentName]] =
    create("environment", EnvironmentName.parse(name), repository.createEnvironment, Change.Environments) *> repository.environments

  def createProject(name: String): IO[ApiError | Throwable, List[ProjectName]] =
    create("project", ProjectName.parse(name), repository.createProject, Change.Projects) *> repository.projects

  private def create[N](what: String, parsed: Either[String, N], insert: N => Task[Boolean], change: Change): IO[ApiError | Throwable, Unit] =
    for
      name <- ZIO.fromEither(parsed).mapError(e => ApiError.Invalid(List(e)))
      created <- insert(name)
      _ <- ZIO.unless(created)(ZIO.fail(ApiError.Invalid(List(s"The $what '$name' already exists"))))
      _ <- ZIO.logInfo(s"The $what $name created")
      _ <- changes.publish(change)
    yield ()

  /** The kinds of context of the organization, with where each is used; kinds in use but not defined (published
    * before kinds were) are listed too, to be defined. */
  def kinds: Task[List[KindView]] =
    for
      defined <- repository.kinds
      uses <- repository.kindUses
      keys <- repository.kindKeysInUse
    yield
      val known = defined.map(_.name).toSet
      defined.map(k => KindView(k.name, defined = true, Some(k.keyScope), k.description, uses.getOrElse(k.name, Nil), k.key, keys.getOrElse(k.name, Nil))) ++
        uses.keys.toList.filterNot(known).sorted.map(name => KindView(name, defined = false, None, "", uses(name), None, keys.getOrElse(name, Nil)))

  /** The key each defined kind declares (none: it has none yet). */
  def kindKeys: Task[Map[KindName, Option[KindKey]]] = repository.kinds.map(_.map(k => k.name -> k.key).toMap)

  /** The names of the kinds defined. */
  def kindNames: Task[Set[KindName]] = repository.kinds.map(_.map(_.name).toSet)

  /** Creates a kind, or edits its description and key: its key scope cannot change once created (what its keys join
    * with depends on it). A key whose type the values of the kind's segments do not fit is refused (they would
    * never match): those segments are listed. Features marking another key are refused at their next publication. */
  def saveKind(name: KindName, edit: KindEdit): IO[ApiError | Throwable, List[KindView]] =
    for
      existing <- repository.kinds.map(_.find(_.name == name))
      _ <- ZIO.foreachDiscard(existing.filter(_.keyScope != edit.keyScope))(k =>
             ZIO.fail(ApiError.Invalid(List(s"The key scope of '$name' is ${k.keyScope.name}: it is fixed once the kind is created")))
           )
      keyErrors = edit.key.toList.flatMap(KindKey.check)
      _ <- ZIO.when(keyErrors.nonEmpty)(ZIO.fail(ApiError.Invalid(keyErrors)))
      segments <- edit.key.fold(ZIO.succeed(Nil))(k => repository.segmentsOfKind(name).map(_.flatMap((p, e, s) =>
                    KindKey.misfits(k.`type`.field, s.values).map(m => s"Segment ${s.name} ($p, $e): $m")
                  )))
      _ <- ZIO.when(segments.nonEmpty)(ZIO.fail(ApiError.Invalid(segments.map(_ + s": a key of type ${edit.key.get.`type`} would never match them, fix them first"))))
      _ <- ZIO.when(edit.key.isEmpty && existing.flatMap(_.key).nonEmpty)(
             repository.metricsOfKind(name).flatMap(ms => ZIO.when(ms.nonEmpty)(ZIO.fail(ApiError.Invalid(List(
               s"Metrics are measured on $name (${ms.mkString(", ")}): they identify units by its key, so it cannot be removed"
             )))))
           )
      _ <- ZIO.when(edit.key.isEmpty && existing.flatMap(_.key).nonEmpty)(
             repository.segmentsOfKind(name).flatMap(ss => ZIO.when(ss.nonEmpty)(ZIO.fail(ApiError.Invalid(List(
               s"$name has segments (${ss.map((p, e, s) => s"${s.name} in $p, $e").mkString("; ")}): they list keys, so its key cannot be removed"
             )))))
           )
      _ <- repository.saveKind(ContextKindEntry(name, edit.keyScope, edit.description.trim, edit.key.map(k => k.copy(name = k.name.trim))))
      _ <- ZIO.logInfo(s"Context kind $name ${if existing.isEmpty then "created" else "edited"}")
      all <- kinds
    yield all

  /** Deletes a kind nothing uses. */
  def deleteKind(name: KindName): IO[ApiError | Throwable, List[KindView]] =
    for
      uses <- repository.kindUses.map(_.getOrElse(name, Nil))
      _ <- ZIO.when(uses.nonEmpty)(ZIO.fail(ApiError.Invalid(List(
             s"'$name' is in use, in ${uses.map(u => s"${u.project} (${u.environment})").mkString(", ")}: it cannot be deleted"
           ))))
      deleted <- repository.deleteKind(name)
      _ <- ZIO.unless(deleted)(ZIO.fail(ApiError.NotFound(s"No kind '$name'")))
      all <- kinds
    yield all

  /** Errors for the kinds `used` (by what) that are not defined. */
  def undefinedKinds(used: List[(KindName, String)]): Task[List[String]] =
    kindNames.map { known =>
      used.filterNot((kind, _) => known(kind)).groupMap(_._1)(_._2).toList.sortBy(_._1).map { (kind, by) =>
        s"Kind '$kind' (${by.distinct.mkString(", ")}) is not a context kind of the organization: define it in Organization → Contexts first"
      }
    }

  /** Errors for the kinds `used` (by what) that are defined but declare no key: metrics identify units by it. */
  def unkeyedKinds(used: List[(KindName, String)]): Task[List[String]] =
    kindKeys.map { keys =>
      used.filter((kind, _) => keys.get(kind).exists(_.isEmpty)).groupMap(_._1)(_._2).toList.sortBy(_._1).map { (kind, by) =>
        s"Kind '$kind' (${by.distinct.mkString(", ")}) declares no key: a metric identifies its units by it, declare it in Organization → Contexts"
      }
    }

  /** The features of the project in the environment, as published (those still in the code). */
  def metadata(project: ProjectName, environment: EnvironmentName): IO[ApiError | Throwable, List[FeatureDescription]] =
    existing(project, environment) *>
      repository.features(project, environment).map(_.filter(_.removedAt.isEmpty).map(_.description))

  /** Publishes feature descriptions of the project (from sbt, CI or code): new ones are created; ones the server has
    * with another description (or marked removed) are replaced in override mode, refused in fail mode. */
  def publish(project: ProjectName, environment: EnvironmentName, publication: Publication): IO[ApiError | Throwable, PublishResult] =
    val features = publication.features
    val duplicates = features.groupBy(_.feature).collect { case (name, all) if all.size > 1 => name }
    for
      _ <- existing(project, environment)
      _ <- ZIO.when(duplicates.nonEmpty)(ZIO.fail(ApiError.Invalid(List(s"Several features named ${duplicates.mkString(", ")}"))))
      described = features.flatMap(FeatureDescription.check)
      _ <- ZIO.when(described.nonEmpty)(ZIO.fail(ApiError.Invalid(described)))
      unknown <- undefinedKinds(features.flatMap(f => f.fields.map(_.kind -> f.feature.value)))
      _ <- ZIO.when(unknown.nonEmpty)(ZIO.fail(ApiError.Invalid(unknown)))
      keyErrors <- kindKeys.map(KindKey.checkFeatures(features, _))
      _ <- ZIO.when(keyErrors.nonEmpty)(ZIO.fail(ApiError.Invalid(keyErrors)))
      stored <- repository.features(project, environment).map(_.map(f => f.description.feature -> f).toMap)
      (unchanged, toWrite) = features.partition(f => stored.get(f.feature).exists(s => s.description == f && s.removedAt.isEmpty))
      (updated, created) = toWrite.partition(f => stored.contains(f.feature))
      different = updated.filter(f => stored(f.feature).description != f)
      _ <- ZIO.when(publication.mode == PublishMode.Fail && different.nonEmpty)(
             ZIO.fail(ApiError.Conflict(different.map(f =>
               s"$project has the feature ${f.feature} in $environment, described otherwise (publish it in override mode to replace it)"
             )))
           )
      removed <- repository.publish(project, environment, toWrite, Option.when(publication.prune)(features.map(_.feature)))
      flags <- repository.flags(project, environment)
      segments <- repository.segments(project, environment)
      problems = different.flatMap { f =>
                   flags.find(_.config.feature == f.feature).toList.flatMap(flag =>
                     FlagChecker.check(flag.config, f, segments).left.toOption.toList.flatten.map(e => s"${f.feature}: $e")
                   )
                 }
      result = PublishResult(created.map(_.feature), updated.map(_.feature), unchanged.map(_.feature), removed, problems)
      _ <- ZIO.when(toWrite.nonEmpty || removed.nonEmpty)(
             ZIO.logInfo(s"Published to $project in $environment: ${created.size} created, ${updated.size} updated, ${removed.size} removed") *>
               changes.publish(Change.Metadata(project, environment))
           )
    yield result

  def features(project: ProjectName, environment: EnvironmentName): IO[ApiError | Throwable, List[FeatureView]] =
    for
      _        <- existing(project, environment)
      features <- repository.features(project, environment)
      flags    <- repository.flags(project, environment)
      segments <- repository.segments(project, environment)
      settings <- repository.featureSettings(project)
    yield
      val byFeature = flags.map(f => f.config.feature -> f).toMap
      features.map { feature =>
        view(feature, byFeature.get(feature.description.feature), segments)
          .copy(settings = settings.getOrElse(feature.description.feature, FeatureSettings()))
      }

  /** Saves what people say of a feature (for all the environments of the project). */
  def saveSettings(project: ProjectName, environment: EnvironmentName, name: FeatureName, settings: FeatureSettings): IO[ApiError | Throwable, FeatureView] =
    val cleaned = FeatureSettings.cleaned(settings)
    for
      _ <- feature(project, environment, name)
      errors = FeatureSettings.errors(cleaned)
      _ <- ZIO.when(errors.nonEmpty)(ZIO.fail(ApiError.Invalid(errors)))
      _ <- repository.saveFeatureSettings(project, name, cleaned)
      _ <- changes.publish(Change.Flags(project, environment))
      saved <- feature(project, environment, name)
    yield saved

  def feature(project: ProjectName, environment: EnvironmentName, name: FeatureName): IO[ApiError | Throwable, FeatureView] =
    features(project, environment).flatMap(all =>
      ZIO
        .fromOption(all.find(_.description.feature == name))
        .orElseFail(ApiError.NotFound(s"No feature '$name' in $project ($environment)"))
    )

  /** Errors of a rule of the feature (empty when valid): for the UI, while the rule is typed. */
  def checkRule(project: ProjectName, environment: EnvironmentName, name: FeatureName, rule: String): IO[ApiError | Throwable, List[String]] =
    feature(project, environment, name).zipWith(repository.segments(project, environment)) { (f, segments) =>
      TypeChecker.check(rule, f.description, segments).left.toOption.toList
    }

  /** The running experiments whose audience saving this flag (as the UI edits it) would change, and the rules above
    * them that change it (indexes in it): saving it starts their next iteration. */
  def audience(project: ProjectName, environment: EnvironmentName, name: FeatureName, config: FlagConfig): IO[ApiError | Throwable, List[AudienceShift]] =
    for
      current <- feature(project, environment, name)
      segments <- repository.segments(project, environment)
      running <- experimentStore.list(project, environment, Some(name))
    yield current.flag.toList.flatMap { saved =>
      Experiments.audienceChanges(current.description, segments, saved.config, config, running).map { (e, why) =>
        AudienceShift(e.id, e.name, Experiments.label(e.current.snapshot), Experiments.audienceTakers(current.description, segments, saved.config, config, e), why)
      }
    }

  /** The rules of a flag (saved or not, as the UI edits it) evaluation never gets to: matching nothing, or taken by
    * the rules above. */
  def reach(project: ProjectName, environment: EnvironmentName, name: FeatureName, config: FlagConfig): IO[ApiError | Throwable, List[RuleReach]] =
    feature(project, environment, name).zipWith(repository.segments(project, environment)) { (f, segments) =>
      // A rule turned off is reached by nothing and covers nothing: no hint on it, and it shadows none below
      Reach.of(config.rules.map(r => Option.when(!r.disabled)(r).flatMap(r => TypeChecker.check(r.rule, f.description, segments).toOption))).zipWithIndex.collect {
        case (_, i) if config.rules(i).disabled => RuleReach(i, "off", Nil)
        case (Reach.Never, i)        => RuleReach(i, "never", Nil)
        case (Reach.Shadowed(by), i) => RuleReach(i, "shadowed", by)
      }
    }

  /** What a flag (saved or not, as the UI edits it) serves for a context given by field (`kind.name`): a preview. */
  def evaluate(
    project: ProjectName,
    environment: EnvironmentName,
    name: FeatureName,
    config: FlagConfig,
    context: Map[String, Json]
  ): IO[ApiError | Throwable, Evaluation] =
    for
      current  <- feature(project, environment, name)
      segments <- repository.segments(project, environment)
      checked  <- ZIO.fromEither(FlagChecker.check(config, current.description, segments)).mapError(ApiError.Invalid(_))
    yield FlagEvaluator.evaluate(name, checked, context)

  def segments(project: ProjectName, environment: EnvironmentName): IO[ApiError | Throwable, List[Segment]] =
    existing(project, environment) *> repository.segments(project, environment)

  /** Creates or replaces a segment, and streams it to the SDKs of the project in the environment. */
  /** Saves a segment. An edit that changes who reaches running experiments (a rule above theirs, or their own,
    * uses it) is refused with a Conflict, unless `newIteration`: they then start their next iteration. */
  def saveSegment(
    project: ProjectName,
    environment: EnvironmentName,
    name: String,
    segment: Segment,
    newIteration: Boolean = false
  ): IO[ApiError | Throwable, List[Segment]] =
    val cleaned = segment.copy(values = segment.values.map(_.trim).filter(_.nonEmpty).distinct)
    for
      _ <- existing(project, environment)
      _ <- ZIO.when(cleaned.name != name)(ZIO.fail(ApiError.Invalid(List(s"The segment is '${cleaned.name}', not '$name'"))))
      unknown <- undefinedKinds(List(cleaned.kind -> s"segment ${cleaned.name}"))
      _ <- ZIO.when(unknown.nonEmpty)(ZIO.fail(ApiError.Invalid(unknown)))
      key <- kindKeys.map(_.get(cleaned.kind).flatten)
      errors = Segment.check(cleaned, key)
      _ <- ZIO.when(errors.nonEmpty)(ZIO.fail(ApiError.Invalid(errors)))
      before <- repository.segments(project, environment)
      after = before.filterNot(_.name == name) :+ cleaned
      flags <- repository.flags(project, environment)
      features <- repository.features(project, environment)
      running <- experimentStore.list(project, environment, None).map(_.filter(_.running))
      moved = flags.flatMap { flag =>
                features.find(_.description.feature == flag.config.feature).toList.flatMap { f =>
                  val mine = running.filter(_.feature == flag.config.feature)
                  Experiments.audienceChanges(f.description, before, flag.config, flag.config, mine, Some(after)).map(flag.config -> _)
                }
              }
      _ <- ZIO.when(moved.nonEmpty && !newIteration)(ZIO.fail(ApiError.Conflict(moved.map { case (config, (e, why)) =>
             s"Experiment \"${e.name}\" (${config.feature}, ${Experiments.label(e.current.snapshot)}): ${why.mkString("; ")}"
           })))
      // The segment, the flags whose experiments start their next iteration and those iterations: all or none
      savings <- ZIO.foreach(moved.groupBy(_._1.feature).toList) { (feature, ms) =>
                   val restarts = ms.map(m => m._2._1.rule -> s"segment \"$name\" changed who reaches it").toMap
                   prepare(project, environment, feature, ms.head._1, after, restartFor = restarts)
                 }
      changed <- repository.transaction { c =>
                   repository.writeSegment(c, project, environment, cleaned)
                   savings.flatMap(write(c, _))
                 }.mapError {
                   case Locked(errors) => ApiError.Invalid(errors)
                   case other          => other
                 }
      _ <- ZIO.when(savings.nonEmpty)(changes.publish(Change.Flags(project, environment)))
      _ <- ZIO.when(changed.nonEmpty)(changes.publish(Change.Experiments(project, environment)))
      _ <- ZIO.logInfo(s"Segment $project/$environment/$name saved (${cleaned.values.size} values)")
      _ <- changes.publish(Change.Segments(project, environment))
      all <- repository.segments(project, environment)
    yield all

  /** Deletes a segment no flag rule of the project in the environment uses. */
  def deleteSegment(project: ProjectName, environment: EnvironmentName, name: String): IO[ApiError | Throwable, Unit] =
    for
      flags <- repository.flags(project, environment)
      users = flags.filter(f => f.config.rules.exists(r => ExpressionParser.parse(r.rule).toOption.exists(RawExpr.segments(_).contains(name))))
      _ <- ZIO.when(users.nonEmpty)(
             ZIO.fail(ApiError.Invalid(List(s"Segment '$name' is used by ${users.map(_.config.feature).mkString(", ")}")))
           )
      deleted <- repository.deleteSegment(project, environment, name)
      _ <- ZIO.unless(deleted)(ZIO.fail(ApiError.NotFound(s"No segment '$name' in $project ($environment)")))
      _ <- changes.publish(Change.Segments(project, environment))
    yield ()

  /** Checks the flag against its feature, then stores it and streams it to the SDKs of the project in the environment.
    * Its experiments follow, in the same transaction (Experiments.changes): `starts` names experiments started on its
    * rules, `stop` the one stopped. */
  def save(
    project: ProjectName,
    environment: EnvironmentName,
    name: FeatureName,
    edited: FlagConfig,
    starts: Map[RuleRef, ExperimentStart] = Map.empty,
    stop: Option[(String, ExperimentStop)] = None,
    newIteration: Boolean = false,
    restartFor: Map[RuleRef, String] = Map.empty
  ): IO[ApiError | Throwable, FeatureView] =
    for
      segments <- repository.segments(project, environment)
      saving <- prepare(project, environment, name, edited, segments, starts, stop, newIteration, restartFor)
      changed <- repository.transaction(write(_, saving)).mapError {
                   case Locked(errors) => ApiError.Invalid(errors)
                   case other          => other
                 }
      _ <- ZIO.logInfo(s"Flag $project/$environment/$name saved${if changed.isEmpty then "" else s", experiments: ${changed.map(_.productPrefix).mkString(", ")}"}")
      _ <- changes.publish(Change.Flags(project, environment))
      _ <- ZIO.when(changed.nonEmpty)(changes.publish(Change.Experiments(project, environment)))
      saved <- feature(project, environment, name)
    yield saved

  /** The colors of the variations: #rrggbb or "" (the UI picks), none twice. */
  private def checkColors(config: FlagConfig): Either[List[String], Unit] =
    val picked = config.variations.map(_.color).filter(_.nonEmpty)
    val errors =
      picked.filterNot(_.matches("#[0-9a-fA-F]{6}")).map(c => s"Color '$c' is not #rrggbb") ++
        picked.groupBy(_.toLowerCase).collect { case (c, cs) if cs.size > 1 => s"Two variations have the color $c" }
    if errors.isEmpty then Right(()) else Left(errors)

  /** A flag ready to be written: checked against its feature and `segments` (as they will be), with the starts of
    * its experiments set. An edit above a running experiment that changes who reaches it starts its next iteration,
    * once asked to (`newIteration`); `restartFor`, the rules whose experiments start their next one anyway. */
  private def prepare(
    project: ProjectName,
    environment: EnvironmentName,
    name: FeatureName,
    edited: FlagConfig,
    segments: List[Segment],
    starts: Map[RuleRef, ExperimentStart] = Map.empty,
    stop: Option[(String, ExperimentStop)] = None,
    newIteration: Boolean = false,
    restartFor: Map[RuleRef, String] = Map.empty
  ): IO[ApiError | Throwable, Saving] =
    for
      current <- feature(project, environment, name)
      now <- Clock.currentTime(TimeUnit.MILLISECONDS)
      stored = current.flag.map(f => f.config -> Instant.parse(f.updatedAt).toEpochMilli)
      started = FlagConfig.withExperimentStarts(FlagConfig.withRuleIds(edited), stored.map(_._1), now, stored.fold(now)(_._2))
      _ <- ZIO.when(started.feature != name)(ZIO.fail(ApiError.Invalid(List(s"The flag is for '${started.feature}', not '$name'"))))
      _ <- ZIO.fromEither(FlagChecker.check(started, current.description, segments)).mapError(ApiError.Invalid(_))
      _ <- ZIO.fromEither(checkColors(started)).mapError(ApiError.Invalid(_))
      running <- experimentStore.list(project, environment, Some(name))
      moved = stored.fold(Nil)((previous, _) => Experiments.audienceChanges(current.description, segments, previous, started, running))
      _ <- ZIO.when(moved.nonEmpty && !newIteration)(ZIO.fail(ApiError.Conflict(moved.map { (e, why) =>
             s"Experiment \"${e.name}\" (${Experiments.label(e.current.snapshot)}): ${why.mkString("; ")}"
           })))
      restarts = moved.map(_._1.rule -> "the rules above changed who reaches it").toMap ++ restartFor
    yield Saving(project, environment, name, current.description, stored.map(_._1),
      restarts.keys.foldLeft(started)((c, rule) => Experiments.restartAt(c, rule, now)), starts, stop, restarts, now)

  /** Writes a prepared flag and its experiments' changes in the transaction of `c`: a save that would restart or
    * stop a running experiment it was not asked to throws Locked (rolling the transaction back). */
  private def write(c: java.sql.Connection, s: Saving): List[ExperimentChange] =
    repository.writeFlag(c, s.project, s.environment, s.config)
    val experiments = experimentStore.all(c, s.project, s.environment, Some(s.name))
    val all = Experiments.changes(s.feature, s.previous, s.config, experiments, s.starts, s.stop, s.now, () => RuleId.random().value, s.restarts)
    val locked = Experiments.locked(all, experiments, s.stop.map(_._1), experiments.filter(e => e.running && s.restarts.contains(e.rule)).map(_.id).toSet)
    if locked.nonEmpty then throw Locked(locked)
    // A bug if it breaks: the save is rolled back rather than leaving the flag and its experiments apart
    val broken = Experiments.inconsistencies(s.config, experiments, all)
    if broken.nonEmpty then throw IllegalStateException(s"${s.project}/${s.environment}/${s.name}: ${broken.mkString("; ")}")
    experimentStore.write(c, s.project, s.environment, all)
    all

  def experiments(project: ProjectName, environment: EnvironmentName, feature: Option[FeatureName]): IO[ApiError | Throwable, List[Experiment]] =
    existing(project, environment) *> experimentStore.list(project, environment, feature)

  def experiment(project: ProjectName, environment: EnvironmentName, id: String): IO[ApiError | Throwable, Experiment] =
    existing(project, environment) *>
      experimentStore.get(project, environment, id).someOrFail(ApiError.NotFound(s"No experiment '$id' in $project ($environment)"))

  /** Starts an experiment on the saved rollout of a rule (or of the default rule): marks the rollout as one and saves
    * the flag, which records the experiment and its first iteration (or the next one, for `continue`). */
  def startExperiment(project: ProjectName, environment: EnvironmentName, name: FeatureName, start: ExperimentStart): IO[ApiError | Throwable, Experiment] =
    def invalid(message: String) = ZIO.fail(ApiError.Invalid(List(message)))
    for
      view <- feature(project, environment, name)
      config <- ZIO.fromOption(view.flag.map(_.config)).orElseFail(ApiError.Invalid(List("The feature has no flag yet: save one first")))
      rollout <- ZIO.fromOption(Experiments.served(config, start.rule).map(_._2))
                   .orElseFail(ApiError.Invalid(List("This rule serves no percentage rollout: save one first, then start the experiment")))
      _ <- ZIO.when(rollout.experiment)(invalid("An experiment is already running on this rule"))
      _ <- ZIO.when(start.metrics.isEmpty && start.`continue`.isEmpty)(invalid("Pick the metric that judges the experiment"))
      seed <- ZIO.when(start.reshuffle)(zio.Random.nextIntBounded(Int.MaxValue).map(_.toLong + 1))
      marked = rollout.copy(
                 experiment = true,
                 control = start.control.orElse(rollout.control),
                 seed = seed.orElse(rollout.seed)
               )
      next = start.rule match
               case RuleRef.Fallthrough => config.copy(fallthrough = Serve.rollout(marked))
               case RuleRef.Rule(id)    => config.copy(rules = config.rules.map(r => if r.id.contains(id) then r.copy(serve = Serve.rollout(marked)) else r))
      _ <- save(project, environment, name, next, starts = Map(start.rule -> start))
      all <- experimentStore.list(project, environment, Some(name))
      started <- ZIO.fromOption(all.find(e => e.running && e.rule == start.rule)).orElseFail(RuntimeException("The experiment did not start"))
    yield started

  /** Stops a running experiment: its rollout is no longer one, or its rule serves the winner (`serveWinner`). */
  def stopExperiment(project: ProjectName, environment: EnvironmentName, id: String, stop: ExperimentStop): IO[ApiError | Throwable, Experiment] =
    for
      e <- experiment(project, environment, id)
      _ <- ZIO.unless(e.running)(ZIO.fail(ApiError.Invalid(List("The experiment is not running"))))
      _ <- ZIO.when(stop.serveWinner && stop.winner.isEmpty)(ZIO.fail(ApiError.Invalid(List("Pick the winner to serve"))))
      view <- feature(project, environment, e.feature)
      config <- ZIO.fromOption(view.flag.map(_.config)).orElseFail(ApiError.Invalid(List("The flag is gone")))
      rollout <- ZIO.fromOption(Experiments.served(config, e.rule).map(_._2)).orElseFail(ApiError.Invalid(List("The rule is gone")))
      served = (stop.winner.filter(_ => stop.serveWinner)) match
                 case Some(w) => Serve.variation(w)
                 case None    => Serve.rollout(rollout.copy(experiment = false))
      next = e.rule match
               case RuleRef.Fallthrough => config.copy(fallthrough = served)
               case RuleRef.Rule(rid)   => config.copy(rules = config.rules.map(r => if r.id.contains(rid) then r.copy(serve = served) else r))
      _ <- save(project, environment, e.feature, next, stop = Some(id -> stop))
      stopped <- experiment(project, environment, id)
    yield stopped

  def editExperiment(project: ProjectName, environment: EnvironmentName, id: String, edit: ExperimentEdit): IO[ApiError | Throwable, Experiment] =
    for
      _ <- ZIO.when(edit.name.trim.isEmpty)(ZIO.fail(ApiError.Invalid(List("The experiment needs a name"))))
      e <- experiment(project, environment, id)
      _ <- ZIO.foreachDiscard(edit.control.filter(_ => e.running).filter(_ != e.current.snapshot.control)) { control =>
             for
               view <- feature(project, environment, e.feature)
               config <- ZIO.fromOption(view.flag.map(_.config)).orElseFail(ApiError.Invalid(List("The flag is gone")))
               rollout <- ZIO.fromOption(Experiments.served(config, e.rule).map(_._2)).orElseFail(ApiError.Invalid(List("The rule is gone")))
               next = Serve.rollout(rollout.copy(control = Some(control)))
               edited = e.rule match
                          case RuleRef.Fallthrough => config.copy(fallthrough = next)
                          case RuleRef.Rule(rid)   => config.copy(rules = config.rules.map(r => if r.id.contains(rid) then r.copy(serve = next) else r))
               _ <- save(project, environment, e.feature, edited)
             yield ()
           }
      _ <- experimentStore.edit(project, environment, id, edit.copy(name = edit.name.trim, hypothesis = edit.hypothesis.trim))
      _ <- changes.publish(Change.Experiments(project, environment))
      edited <- experiment(project, environment, id)
    yield edited

  /** Rollouts marked as experiments without a running experiment (marked before experiments were recorded, or by
    * a client of the API) get one, with a default name; running experiments whose rollout is gone stop. */
  def reconcileExperiments: Task[Unit] =
    for
      projects <- repository.projects
      environments <- repository.environments
      _ <- ZIO.foreachDiscard(for p <- projects; e <- environments yield (p, e)) { (project, environment) =>
             for
               features <- repository.features(project, environment)
               flags <- repository.flags(project, environment)
               now <- Clock.currentTime(TimeUnit.MILLISECONDS)
               changed <- repository.transaction { c =>
                            flags.flatMap { flag =>
                              features.find(_.description.feature == flag.config.feature).toList.flatMap { feature =>
                                val experiments = experimentStore.all(c, project, environment, Some(flag.config.feature))
                                val all = Experiments.changes(feature.description, Some(flag.config), flag.config, experiments, Map.empty, None, now, () => RuleId.random().value)
                                  .filter {
                                    case _: ExperimentChange.Create | _: ExperimentChange.Stop => true
                                    case _                                                    => false
                                  }
                                experimentStore.write(c, project, environment, all)
                                all
                              }
                            }
                          }
               _ <- ZIO.when(changed.nonEmpty)(ZIO.logInfo(s"Experiments of $project in $environment reconciled: ${changed.size} changes"))
             yield ()
           }
    yield ()

  def deleteFlag(project: ProjectName, environment: EnvironmentName, name: FeatureName): IO[ApiError | Throwable, Unit] =
    repository.deleteFlag(project, environment, name).flatMap {
      case true  => changes.publish(Change.Flags(project, environment)).unit
      case false => ZIO.fail(ApiError.NotFound(s"No flag for '$name' in $project ($environment)"))
    }

  def deleteFeature(project: ProjectName, environment: EnvironmentName, name: FeatureName): IO[ApiError | Throwable, Unit] =
    repository.deleteFeature(project, environment, name).flatMap {
      case true =>
        changes.publish(Change.Metadata(project, environment)) *> changes.publish(Change.Flags(project, environment)).unit
      case false => ZIO.fail(ApiError.NotFound(s"No feature '$name' in $project ($environment)"))
    }

  /** The flags and segments of a project in an environment, on subscription and again whenever one of them changes. */
  def flagSnapshots(project: ProjectName, environment: EnvironmentName): ZStream[Any, ApiError | Throwable, FlagSnapshot] =
    ZStream.fromZIO(existing(project, environment)) *>
      ZStream.unwrapScoped(
        changes.subscribe.map { queue =>
          val snapshot =
            repository.flags(project, environment).map(_.map(_.config)).zipWith(repository.segments(project, environment))(FlagSnapshot(_, _))
          ZStream.fromZIO(snapshot) ++
            ZStream
              .fromQueue(queue)
              .collect {
                case Change.Flags(`project`, `environment`)    => ()
                case Change.Segments(`project`, `environment`) => ()
              }
              .mapZIO(_ => snapshot)
        }
      )

  def changeStream: ZStream[Any, Nothing, Change] =
    ZStream.unwrapScoped(ZStream.fromHubScoped(changes))

  /** Fails with NotFound for a project or an environment that was not created. */
  def existing(project: ProjectName, environment: EnvironmentName): IO[ApiError | Throwable, Unit] =
    for
      projects <- repository.projects
      _ <- ZIO.unless(projects.contains(project))(
             ZIO.fail(ApiError.NotFound(s"Unknown project '$project' (there are ${projects.mkString(", ")})"))
           )
      environments <- repository.environments
      _ <- ZIO.unless(environments.contains(environment))(
             ZIO.fail(ApiError.NotFound(s"Unknown environment '$environment' (there are ${environments.mkString(", ")})"))
           )
    yield ()

  private def view(feature: StoredFeature, flag: Option[StoredFlag], segments: List[Segment]): FeatureView =
    FeatureView(
      feature.description,
      feature.publishedAt,
      feature.removedAt,
      flag.map(f => FlagView(f.config, f.version, f.updatedAt)),
      flag.flatMap(f => FlagChecker.check(f.config, feature.description, segments).left.toOption).getOrElse(Nil)
    )

object FlagService:
  val layer: ZLayer[FlagRepository & ExperimentRepository, Nothing, FlagService] =
    ZLayer {
      for
        repository <- ZIO.service[FlagRepository]
        experiments <- ZIO.service[ExperimentRepository]
        hub <- Hub.unbounded[Change]
      yield FlagService(repository, experiments, hub)
    }
