package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{EnvironmentName, FeatureName, ProjectName, Evaluation, ExpressionParser, FeatureDescription, FlagChecker, FlagConfig, FlagEvaluator, FlagSnapshot, Publication, PublishMode, PublishResult, RawExpr, Segment, TypeChecker}
import zio.json.ast.Json
import zio.json.{DeriveJsonCodec, JsonCodec}
import zio.stream.ZStream
import zio.{Hub, IO, Task, ZIO, ZLayer}

/** A feature of a project in an environment, for the UI: its description, its flag if any, and what is wrong with
  * the flag against the current description (a flag stays as saved when a new version of the code changes its feature). */
final case class FeatureView(
  description: FeatureDescription,
  publishedAt: String,
  removedAt: Option[String],
  flag: Option[FlagView],
  problems: List[String]
)

final case class FlagView(config: FlagConfig, version: Long, updatedAt: String)

object FlagView:
  given JsonCodec[FlagView] = DeriveJsonCodec.gen

object FeatureView:
  given JsonCodec[FeatureView] = DeriveJsonCodec.gen

/** What changed, for the streams of the UI and the SDKs. */
enum Change:
  case Environments
  case Projects
  case Metadata(project: ProjectName, environment: EnvironmentName)
  case Flags(project: ProjectName, environment: EnvironmentName)
  /** Segments of the project in the environment changed: its flags may evaluate differently. */
  case Segments(project: ProjectName, environment: EnvironmentName)

enum ApiError:
  case NotFound(message: String)
  case Invalid(errors: List[String])
  /** The request conflicts with what the server has (a publication in fail mode of features it has otherwise). */
  case Conflict(errors: List[String])

/** Projects and environments, and the features, flags and segments of a project in an environment. A feature has one
  * flag per environment; every service using the project's features gets its flags.
  * Projects and environments are created on purpose (in the UI), not by publications or SDKs: a misspelt name is
  * refused instead of creating one. */
final class FlagService(repository: FlagRepository, changes: Hub[Change]):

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
    yield
      val byFeature = flags.map(f => f.config.feature -> f).toMap
      features.map(feature => view(feature, byFeature.get(feature.description.feature), segments))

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
  def saveSegment(project: ProjectName, environment: EnvironmentName, name: String, segment: Segment): IO[ApiError | Throwable, List[Segment]] =
    val cleaned = segment.copy(values = segment.values.map(_.trim).filter(_.nonEmpty).distinct)
    for
      _ <- existing(project, environment)
      _ <- ZIO.when(cleaned.name != name)(ZIO.fail(ApiError.Invalid(List(s"The segment is '${cleaned.name}', not '$name'"))))
      errors = Segment.check(cleaned)
      _ <- ZIO.when(errors.nonEmpty)(ZIO.fail(ApiError.Invalid(errors)))
      _ <- repository.saveSegment(project, environment, cleaned)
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

  /** Checks the flag against its feature, then stores it and streams it to the SDKs of the project in the environment. */
  def save(project: ProjectName, environment: EnvironmentName, name: FeatureName, edited: FlagConfig): IO[ApiError | Throwable, FeatureView] =
    val config = FlagConfig.withRuleIds(edited)
    for
      current <- feature(project, environment, name)
      _ <- ZIO.when(config.feature != name)(ZIO.fail(ApiError.Invalid(List(s"The flag is for '${config.feature}', not '$name'"))))
      segments <- repository.segments(project, environment)
      _ <- ZIO.fromEither(FlagChecker.check(config, current.description, segments)).mapError(ApiError.Invalid(_))
      _ <- repository.save(project, environment, config)
      _ <- ZIO.logInfo(s"Flag $project/$environment/$name saved")
      _ <- changes.publish(Change.Flags(project, environment))
      saved <- feature(project, environment, name)
    yield saved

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
  val layer: ZLayer[FlagRepository, Nothing, FlagService] =
    ZLayer {
      for
        repository <- ZIO.service[FlagRepository]
        hub <- Hub.unbounded[Change]
      yield FlagService(repository, hub)
    }
