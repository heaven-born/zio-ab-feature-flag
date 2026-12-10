package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{Evaluation, ExpressionParser, FeatureDescription, FlagChecker, FlagConfig, FlagEvaluator, FlagSnapshot, RawExpr, Segment, TypeChecker}
import zio.json.ast.Json
import zio.json.{DeriveJsonCodec, JsonCodec}
import zio.stream.ZStream
import zio.{Hub, IO, Task, ZIO, ZLayer}

/** A feature of a service in an environment, for the UI: its description, its flag if any, and what is wrong with
  * the flag against the current description (a flag stays as saved when a new version of the code changes its feature). */
final case class FeatureView(
  service: String,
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
  case Metadata(environment: String, service: String)
  case Flags(environment: String, service: String)
  /** Segments of the environment changed: the flags of every service there may evaluate differently. */
  case Segments(environment: String)

enum ApiError:
  case NotFound(message: String)
  case Invalid(errors: List[String])

/** Environments, and the features and flags of each: a feature of a service in an environment, with its own flag.
  * Environments are created on purpose (in the UI), not by SDKs: an SDK configured with a misspelt environment
  * is refused instead of creating one. */
final class FlagService(repository: FlagRepository, changes: Hub[Change]):

  private val EnvironmentName = "[a-z][a-z0-9-]{0,39}".r

  def environments: Task[List[String]] = repository.environments

  def createEnvironment(name: String): IO[ApiError | Throwable, List[String]] =
    for
      _ <- ZIO.unless(EnvironmentName.matches(name))(
             ZIO.fail(ApiError.Invalid(List(s"'$name' is not a valid environment name: lowercase letters, digits and '-'")))
           )
      created <- repository.createEnvironment(name)
      _ <- ZIO.unless(created)(ZIO.fail(ApiError.Invalid(List(s"Environment '$name' already exists"))))
      _ <- ZIO.logInfo(s"Environment $name created")
      _ <- changes.publish(Change.Environments)
      all <- repository.environments
    yield all

  def publish(environment: String, service: String, features: List[FeatureDescription]): IO[ApiError | Throwable, Unit] =
    val duplicates = features.groupBy(_.feature).collect { case (name, all) if all.size > 1 => name }
    for
      _ <- existing(environment)
      _ <- ZIO.when(service.trim.isEmpty)(ZIO.fail(ApiError.Invalid(List("The service name is empty"))))
      _ <- ZIO.when(duplicates.nonEmpty)(ZIO.fail(ApiError.Invalid(List(s"Several features named ${duplicates.mkString(", ")}"))))
      _ <- repository.publish(environment, service, features)
      _ <- ZIO.logInfo(s"$service published ${features.size} features to $environment")
      _ <- changes.publish(Change.Metadata(environment, service))
    yield ()

  def features(environment: String): IO[ApiError | Throwable, List[FeatureView]] =
    for
      _        <- existing(environment)
      features <- repository.features(environment)
      flags    <- repository.flags(environment)
      segments <- repository.segments(environment)
    yield
      val byFeature = flags.map(f => (f.service, f.config.feature) -> f).toMap
      features.map(feature => view(feature, byFeature.get(feature.service -> feature.description.feature), segments))

  def feature(environment: String, service: String, name: String): IO[ApiError | Throwable, FeatureView] =
    features(environment).flatMap(all =>
      ZIO
        .fromOption(all.find(f => f.service == service && f.description.feature == name))
        .orElseFail(ApiError.NotFound(s"No feature '$name' of service '$service' in $environment"))
    )

  /** Errors of a rule of the feature (empty when valid): for the UI, while the rule is typed. */
  def checkRule(environment: String, service: String, name: String, rule: String): IO[ApiError | Throwable, List[String]] =
    feature(environment, service, name).zipWith(repository.segments(environment)) { (f, segments) =>
      TypeChecker.check(rule, f.description, segments).left.toOption.toList
    }

  /** What a flag (saved or not, as the UI edits it) serves for a context given by field (`kind.name`): a preview. */
  def evaluate(
    environment: String,
    service: String,
    name: String,
    config: FlagConfig,
    context: Map[String, Json]
  ): IO[ApiError | Throwable, Evaluation] =
    for
      current  <- feature(environment, service, name)
      segments <- repository.segments(environment)
      checked  <- ZIO.fromEither(FlagChecker.check(config, current.description, segments)).mapError(ApiError.Invalid(_))
    yield FlagEvaluator.evaluate(name, checked, context)

  def segments(environment: String): IO[ApiError | Throwable, List[Segment]] =
    existing(environment) *> repository.segments(environment)

  /** Creates or replaces a segment, and streams it to the SDKs of every service of the environment. */
  def saveSegment(environment: String, name: String, segment: Segment): IO[ApiError | Throwable, List[Segment]] =
    val cleaned = segment.copy(values = segment.values.map(_.trim).filter(_.nonEmpty).distinct)
    for
      _ <- existing(environment)
      _ <- ZIO.when(cleaned.name != name)(ZIO.fail(ApiError.Invalid(List(s"The segment is '${cleaned.name}', not '$name'"))))
      errors = Segment.check(cleaned)
      _ <- ZIO.when(errors.nonEmpty)(ZIO.fail(ApiError.Invalid(errors)))
      _ <- repository.saveSegment(environment, cleaned)
      _ <- ZIO.logInfo(s"Segment $environment/$name saved (${cleaned.values.size} values)")
      _ <- changes.publish(Change.Segments(environment))
      all <- repository.segments(environment)
    yield all

  /** Deletes a segment no flag rule of the environment uses. */
  def deleteSegment(environment: String, name: String): IO[ApiError | Throwable, Unit] =
    for
      flags <- repository.flags(environment)
      users = flags.filter(f => f.config.rules.exists(r => ExpressionParser.parse(r.rule).toOption.exists(RawExpr.segments(_).contains(name))))
      _ <- ZIO.when(users.nonEmpty)(
             ZIO.fail(ApiError.Invalid(List(s"Segment '$name' is used by ${users.map(f => s"${f.service} / ${f.config.feature}").mkString(", ")}")))
           )
      deleted <- repository.deleteSegment(environment, name)
      _ <- ZIO.unless(deleted)(ZIO.fail(ApiError.NotFound(s"No segment '$name' in $environment")))
      _ <- changes.publish(Change.Segments(environment))
    yield ()

  /** Checks the flag against its feature, then stores it and streams it to the SDKs of the service in the environment. */
  def save(environment: String, service: String, name: String, config: FlagConfig): IO[ApiError | Throwable, FeatureView] =
    for
      current <- feature(environment, service, name)
      _ <- ZIO.when(config.feature != name)(ZIO.fail(ApiError.Invalid(List(s"The flag is for '${config.feature}', not '$name'"))))
      segments <- repository.segments(environment)
      _ <- ZIO.fromEither(FlagChecker.check(config, current.description, segments)).mapError(ApiError.Invalid(_))
      _ <- repository.save(environment, service, config)
      _ <- ZIO.logInfo(s"Flag $environment/$service/$name saved")
      _ <- changes.publish(Change.Flags(environment, service))
      saved <- feature(environment, service, name)
    yield saved

  def deleteFlag(environment: String, service: String, name: String): IO[ApiError | Throwable, Unit] =
    repository.deleteFlag(environment, service, name).flatMap {
      case true  => changes.publish(Change.Flags(environment, service)).unit
      case false => ZIO.fail(ApiError.NotFound(s"No flag for '$name' of service '$service' in $environment"))
    }

  def deleteFeature(environment: String, service: String, name: String): IO[ApiError | Throwable, Unit] =
    repository.deleteFeature(environment, service, name).flatMap {
      case true =>
        changes.publish(Change.Metadata(environment, service)) *> changes.publish(Change.Flags(environment, service)).unit
      case false => ZIO.fail(ApiError.NotFound(s"No feature '$name' of service '$service' in $environment"))
    }

  /** The flags of a service in an environment and the segments there, on subscription and again whenever one of
    * them changes. */
  def flagSnapshots(environment: String, service: String): ZStream[Any, ApiError | Throwable, FlagSnapshot] =
    ZStream.fromZIO(existing(environment)) *>
      ZStream.unwrapScoped(
        changes.subscribe.map { queue =>
          val snapshot =
            repository.flags(environment, service).map(_.map(_.config)).zipWith(repository.segments(environment))(FlagSnapshot(_, _))
          ZStream.fromZIO(snapshot) ++
            ZStream
              .fromQueue(queue)
              .collect {
                case Change.Flags(`environment`, `service`) => ()
                case Change.Segments(`environment`)         => ()
              }
              .mapZIO(_ => snapshot)
        }
      )

  def changeStream: ZStream[Any, Nothing, Change] =
    ZStream.unwrapScoped(ZStream.fromHubScoped(changes))

  /** Fails with NotFound for an environment that was not created. */
  def existing(environment: String): IO[ApiError | Throwable, Unit] =
    repository.environments.flatMap { all =>
      ZIO.unless(all.contains(environment))(
        ZIO.fail(ApiError.NotFound(s"Unknown environment '$environment' (there are ${all.mkString(", ")})"))
      ).unit
    }

  private def view(feature: StoredFeature, flag: Option[StoredFlag], segments: List[Segment]): FeatureView =
    FeatureView(
      feature.service,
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
