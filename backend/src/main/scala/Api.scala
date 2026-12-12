package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{EnvironmentName, EventBatch, FeatureName, FlagConfig, KindName, MetricName, MetricPublication, ProjectName, Publication, Segment}
import zio.json.ast.Json
import zio.json.{DecoderOps, DeriveJsonCodec, EncoderOps, JsonCodec, JsonEncoder}
import zio.http.*
import zio.http.codec.PathCodec
import zio.stream.ZStream
import zio.{Duration, IO, ZIO}

/** A new environment or project. */
final case class NewName(name: String) derives CanEqual

object NewName:
  given JsonCodec[NewName] = DeriveJsonCodec.gen

/** A preview: what this flag (as edited, saved or not) serves for this context (values by `kind.name`). */
final case class Preview(flag: FlagConfig, context: Map[String, Json]) derives CanEqual

object Preview:
  given JsonCodec[Preview] = DeriveJsonCodec.gen

final case class RuleCheck(rule: String) derives CanEqual

object RuleCheck:
  given JsonCodec[RuleCheck] = DeriveJsonCodec.gen

final case class Errors(errors: List[String]) derives CanEqual

object Errors:
  given JsonCodec[Errors] = DeriveJsonCodec.gen

/** The HTTP API. Features, flags, segments and metadata belong to a project in an environment:
  * /api/projects/{project}/environments/{env}/...
  *  - for the UI: projects and environments; features with their flags, rule checks, previews, saving and deleting
  *    flags, segments; a stream of changes;
  *  - for tools (sbt, CI) and SDKs: the metadata (feature descriptions), read and published at .../metadata;
  *    a stream of the flags (Server-Sent Events) at /api/sdk/flags?project=...&environment=...;
  *  - analytics: SDKs publish their metrics at .../metrics and send events (exposures, metric events) to .../events;
  *    the UI reads the metrics and the results of a feature's experiments at .../features/{name}/results?metric=... */
object Api:

  private val heartbeat = Duration.fromSeconds(15)

  private def flags[A](f: FlagService => ZIO[Any, ApiError | Throwable, A]) = ZIO.serviceWithZIO[FlagService](f)

  private def analytics[A](f: AnalyticsService => ZIO[Any, ApiError | Throwable, A]) = ZIO.serviceWithZIO[AnalyticsService](f)

  private val scope: PathCodec[(String, String)] = Root / "api" / "projects" / string("project") / "environments" / string("env")

  /** A name from a path, checked: an invalid one is a 400 (a path codec that fails would be a 500 in zio-http). */
  private def named[N](parse: String => Either[String, N], text: String): IO[ApiError, N] =
    ZIO.fromEither(parse(text)).mapError(e => ApiError.Invalid(List(e)))

  private def metric(name: String): IO[ApiError, MetricName] = named(MetricName.parse, name)

  private def scoped(project: String, env: String): IO[ApiError, (ProjectName, EnvironmentName)] =
    named(ProjectName.parse, project).zip(named(EnvironmentName.parse, env))

  private def scoped(project: String, env: String, feature: String): IO[ApiError, (ProjectName, EnvironmentName, FeatureName)] =
    scoped(project, env).zip(named(FeatureName.parse, feature))

  val routes: Routes[FlagService & AnalyticsService, Nothing] = Routes(
    Method.GET / "api" / "environments" -> handler { (_: Request) =>
      respond(flags(_.environments))
    },
    Method.POST / "api" / "environments" -> handler { (request: Request) =>
      respond(body[NewName](request).flatMap(e => flags(_.createEnvironment(e.name))))
    },
    Method.GET / "api" / "kinds" -> handler { (_: Request) =>
      respond(flags(_.kinds))
    },
    Method.PUT / "api" / "kinds" / string("name") -> handler { (name: String, request: Request) =>
      respond(named(KindName.parse, name).zip(body[KindEdit](request)).flatMap((kind, edit) => flags(_.saveKind(kind, edit))))
    },
    Method.DELETE / "api" / "kinds" / string("name") -> handler { (name: String, _: Request) =>
      respond(named(KindName.parse, name).flatMap(kind => flags(_.deleteKind(kind))))
    },
    // Global metrics (of the organization): listed, defined or edited (better, sources), made global from local
    // ones of that name, deleted
    Method.GET / "api" / "metrics" -> handler { (_: Request) =>
      respond(analytics(_.globalMetrics))
    },
    Method.PUT / "api" / "metrics" / string("name") -> handler { (name: String, request: Request) =>
      respond(metric(name).zip(body[GlobalMetricDefinition](request)).flatMap((m, d) => analytics(_.defineGlobal(m, d))))
    },
    Method.PUT / "api" / "metrics" / string("name") / "better" -> handler { (name: String, request: Request) =>
      respond(metric(name).zip(body[MetricBetterBody](request)).flatMap((m, b) => analytics(_.setGlobalBetter(m, b.better))))
    },
    Method.POST / "api" / "metrics" / string("name") / "promote" -> handler { (name: String, _: Request) =>
      respond(metric(name).flatMap(m => analytics(_.promote(m))))
    },
    Method.DELETE / "api" / "metrics" / string("name") -> handler { (name: String, _: Request) =>
      respond(metric(name).flatMap(m => analytics(_.deleteGlobal(m))))
    },
    Method.GET / "api" / "organization" / "settings" -> handler { (_: Request) =>
      respond(analytics(_.settings))
    },
    Method.PUT / "api" / "organization" / "settings" -> handler { (request: Request) =>
      respond(body[OrganizationSettings](request).flatMap(s => analytics(_.saveSettings(s))))
    },
    Method.GET / "api" / "projects" -> handler { (_: Request) =>
      respond(flags(_.projects))
    },
    Method.POST / "api" / "projects" -> handler { (request: Request) =>
      respond(body[NewName](request).flatMap(p => flags(_.createProject(p.name))))
    },
    Method.GET / scope / "features" -> handler { (p: String, e: String, _: Request) =>
      respond(scoped(p, e).flatMap((project, env) => flags(_.features(project, env))))
    },
    Method.GET / scope / "features" / string("name") -> handler { (p: String, e: String, n: String, _: Request) =>
      respond(scoped(p, e, n).flatMap((project, env, name) => flags(_.feature(project, env, name))))
    },
    Method.DELETE / scope / "features" / string("name") -> handler { (p: String, e: String, n: String, _: Request) =>
      respond(scoped(p, e, n).flatMap((project, env, name) => flags(_.deleteFeature(project, env, name))).as(Errors(Nil)))
    },
    Method.PUT / scope / "features" / string("name") / "settings" -> handler { (p: String, e: String, n: String, request: Request) =>
      respond(scoped(p, e).zip(body[FeatureSettings](request)).flatMap((project, env, s) => flags(_.saveSettings(project, env, FeatureName(n), s))))
    },
    Method.POST / scope / "features" / string("name") / "check-rule" -> handler { (p: String, e: String, n: String, request: Request) =>
      respond(
        scoped(p, e, n).zip(body[RuleCheck](request))
          .flatMap((project, env, name, check) => flags(_.checkRule(project, env, name, check.rule)))
          .map(Errors(_))
      )
    },
    Method.POST / scope / "features" / string("name") / "audience" -> handler { (p: String, e: String, n: String, request: Request) =>
      respond(
        scoped(p, e, n).zip(body[FlagConfig](request))
          .flatMap((project, env, name, config) => flags(_.audience(project, env, name, config)))
      )
    },
    Method.POST / scope / "features" / string("name") / "reach" -> handler { (p: String, e: String, n: String, request: Request) =>
      respond(
        scoped(p, e, n).zip(body[FlagConfig](request))
          .flatMap((project, env, name, config) => flags(_.reach(project, env, name, config)))
      )
    },
    Method.POST / scope / "features" / string("name") / "evaluate" -> handler { (p: String, e: String, n: String, request: Request) =>
      respond(
        scoped(p, e, n).zip(body[Preview](request))
          .flatMap((project, env, name, preview) => flags(_.evaluate(project, env, name, preview.flag, preview.context)))
      )
    },
    Method.PUT / scope / "flags" / string("name") -> handler { (p: String, e: String, n: String, request: Request) =>
      val newIteration = request.queryParam("newIteration").contains("true")
      respond(scoped(p, e, n).zip(body[FlagConfig](request)).flatMap((project, env, name, config) => flags(_.save(project, env, name, config, newIteration = newIteration))))
    },
    Method.DELETE / scope / "flags" / string("name") -> handler { (p: String, e: String, n: String, _: Request) =>
      respond(scoped(p, e, n).flatMap((project, env, name) => flags(_.deleteFlag(project, env, name))).as(Errors(Nil)))
    },
    Method.GET / scope / "segments" -> handler { (p: String, e: String, _: Request) =>
      respond(scoped(p, e).flatMap((project, env) => flags(_.segments(project, env))))
    },
    Method.PUT / scope / "segments" / string("name") -> handler { (p: String, e: String, name: String, request: Request) =>
      val newIteration = request.queryParam("newIteration").contains("true")
      respond(scoped(p, e).zip(body[Segment](request)).flatMap((project, env, segment) => flags(_.saveSegment(project, env, name, segment, newIteration))))
    },
    Method.DELETE / scope / "segments" / string("name") -> handler { (p: String, e: String, name: String, _: Request) =>
      respond(scoped(p, e).flatMap((project, env) => flags(_.deleteSegment(project, env, name))).as(Errors(Nil)))
    },
    Method.GET / scope / "metadata" -> handler { (p: String, e: String, _: Request) =>
      respond(scoped(p, e).flatMap((project, env) => flags(_.metadata(project, env))))
    },
    Method.POST / scope / "metadata" -> handler { (p: String, e: String, request: Request) =>
      respond(scoped(p, e).zip(body[Publication](request)).flatMap((project, env, publication) => flags(_.publish(project, env, publication))))
    },
    // The metrics of a project: its local ones and the global ones; a local one defined, its better set, deleted
    Method.GET / scope / "metrics" -> handler { (p: String, e: String, _: Request) =>
      respond(scoped(p, e).flatMap((project, env) => analytics(_.projectMetrics(project, env))))
    },
    Method.PUT / scope / "metrics" / string("name") -> handler { (p: String, e: String, name: String, request: Request) =>
      respond(scoped(p, e).zip(metric(name)).zip(body[LocalMetricDefinition](request)).flatMap((project, env, m, d) => analytics(_.defineLocal(project, env, m, d))))
    },
    Method.PUT / scope / "metrics" / string("name") / "better" -> handler { (p: String, e: String, name: String, request: Request) =>
      respond(scoped(p, e).zip(metric(name)).zip(body[MetricBetterBody](request)).flatMap((project, env, m, b) => analytics(_.setLocalBetter(project, env, m, b.better))))
    },
    Method.DELETE / scope / "metrics" / string("name") -> handler { (p: String, e: String, name: String, _: Request) =>
      respond(scoped(p, e).zip(metric(name)).flatMap((project, env, m) => analytics(_.deleteLocal(project, env, m))))
    },
    Method.POST / scope / "metrics" -> handler { (p: String, e: String, request: Request) =>
      respond(
        scoped(p, e).zip(body[MetricPublication](request))
          .flatMap((project, env, publication) => analytics(_.publishMetrics(project, env, publication)))
          .as(Errors(Nil))
      )
    },
    Method.GET / scope / "events" / "rejections" -> handler { (p: String, e: String, _: Request) =>
      respond(scoped(p, e).flatMap((project, env) => analytics(_.rejections(project, env))))
    },
    Method.DELETE / scope / "events" / "rejections" -> handler { (p: String, e: String, _: Request) =>
      respond(scoped(p, e).flatMap((project, env) => analytics(_.clearRejections(project, env))))
    },
    Method.POST / scope / "events" -> handler { (p: String, e: String, request: Request) =>
      respond(scoped(p, e).zip(body[EventBatch](request)).flatMap((project, env, batch) => analytics(_.ingest(project, env, batch))).as(Errors(Nil)))
    },
    // Experiments: all of them (or a feature's: ?feature=), one, started on a rule, stopped, edited, and the results
    // of an iteration (?iteration=, by default the last; ?metric=, by default the primary one)
    Method.GET / scope / "experiments" -> handler { (p: String, e: String, request: Request) =>
      val feature = request.queryParam("feature")
      respond(
        scoped(p, e).zip(ZIO.foreach(feature)(named(FeatureName.parse, _)))
          .flatMap((project, env, f) => flags(_.experiments(project, env, f)))
      )
    },
    Method.GET / scope / "experiments" / string("id") -> handler { (p: String, e: String, id: String, _: Request) =>
      respond(scoped(p, e).flatMap((project, env) => flags(_.experiment(project, env, id))))
    },
    Method.POST / scope / "features" / string("name") / "experiments" -> handler { (p: String, e: String, n: String, request: Request) =>
      respond(scoped(p, e, n).zip(body[ExperimentStart](request)).flatMap((project, env, name, start) => flags(_.startExperiment(project, env, name, start))))
    },
    Method.POST / scope / "experiments" / string("id") / "stop" -> handler { (p: String, e: String, id: String, request: Request) =>
      respond(scoped(p, e).zip(body[ExperimentStop](request)).flatMap((project, env, stop) => flags(_.stopExperiment(project, env, id, stop))))
    },
    Method.PUT / scope / "experiments" / string("id") -> handler { (p: String, e: String, id: String, request: Request) =>
      respond(scoped(p, e).zip(body[ExperimentEdit](request)).flatMap((project, env, edit) => flags(_.editExperiment(project, env, id, edit))))
    },
    // The results by several metrics at once (?metrics=A,B; by default the experiment's own): its page
    Method.GET / scope / "experiments" / string("id") / "results" / "all" -> handler { (p: String, e: String, id: String, request: Request) =>
      val iteration = request.queryParam("iteration").flatMap(_.toIntOption)
      val metrics = request.queryParam("metrics").toList.flatMap(_.split(',')).map(_.trim).filter(_.nonEmpty)
      respond(scoped(p, e).zip(ZIO.foreach(metrics)(metric)).flatMap((project, env, ms) => analytics(_.resultsOf(project, env, id, iteration, ms))))
    },
    Method.GET / scope / "experiments" / string("id") / "results" -> handler { (p: String, e: String, id: String, request: Request) =>
      val iteration = request.queryParam("iteration").flatMap(_.toIntOption)
      val metric = request.queryParam("metric").filter(_.nonEmpty)
      respond(scoped(p, e).zip(ZIO.foreach(metric)(this.metric)).flatMap((project, env, m) => analytics(_.results(project, env, id, iteration, m))))
    },
    Method.GET / "api" / "events" -> handler { (_: Request) =>
      def scoped(project: ProjectName, env: EnvironmentName, extra: String = "") =
        s"""{"project":${project.toJson},"environment":${env.toJson}$extra}"""
      ZIO.serviceWith[FlagService](service =>
        events(service.changeStream.map {
          case Change.Environments           => event("environments", "{}")
          case Change.Projects               => event("projects", "{}")
          case Change.Metadata(project, env) => event("change", scoped(project, env))
          case Change.Flags(project, env)    => event("change", scoped(project, env))
          case Change.Segments(project, env) => event("change", scoped(project, env, ""","segments":true"""))
          case Change.Experiments(project, env) => event("change", scoped(project, env, ""","experiments":true"""))
        })
      )
    },
    // The flags of a project in an environment: /api/sdk/flags?project=shop&environment=production
    Method.GET / "api" / "sdk" / "flags" -> handler { (request: Request) =>
      (request.queryParam("project").map(ProjectName.parse), request.queryParam("environment").map(EnvironmentName.parse)) match
        case (Some(Left(error)), _) =>
          ZIO.succeed(Response.json(Errors(List(error)).toJson).status(Status.BadRequest))
        case (_, Some(Left(error))) =>
          ZIO.succeed(Response.json(Errors(List(error)).toJson).status(Status.BadRequest))
        case (Some(Right(project)), Some(Right(env))) =>
          respond(
            flags(s => s.existing(project, env).as(s.flagSnapshots(project, env).map(snapshot => event("flags", snapshot.toJson))))
          )(using streamResponse)
        case _ =>
          ZIO.succeed(
            Response.json(Errors(List("The query parameters 'project' and 'environment' are required")).toJson).status(Status.BadRequest)
          )
    }
  )

  /** An SSE stream as a response; a failure in the stream ends the connection (the SDK reconnects). */
  private val streamResponse: ResponseOf[ZStream[Any, ApiError | Throwable, String]] =
    stream => events(stream.mapError {
      case e: Throwable => e
      case e: ApiError  => RuntimeException(e.toString)
    })

  /** How a successful result becomes a response: as JSON by default. */
  trait ResponseOf[A]:
    def apply(a: A): Response

  object ResponseOf:
    given json[A: JsonEncoder]: ResponseOf[A] = a => Response.json(a.toJson)

  private def event(name: String, data: String): String = s"event: $name\ndata: $data\n\n"

  /** An SSE response, with a comment every 15 s: proxies keep the connection, clients notice a dead one. */
  private def events(stream: ZStream[Any, Throwable, String]): Response =
    val withHeartbeat = stream.merge(ZStream.tick(heartbeat).as(": heartbeat\n\n"), ZStream.HaltStrategy.Either)
    Response(
      Status.Ok,
      Headers(Header.ContentType(MediaType.text.`event-stream`), Header.CacheControl.NoCache),
      Body.fromCharSequenceStreamChunked(withHeartbeat)
    )

  private def body[A: zio.json.JsonDecoder](request: Request): ZIO[Any, ApiError | Throwable, A] =
    request.body.asString.flatMap(text => ZIO.fromEither(text.fromJson[A]).mapError(e => ApiError.Invalid(List(s"Bad JSON: $e"))))

  private def respond[R, A](effect: ZIO[R, ApiError | Throwable, A])(using toResponse: ResponseOf[A]): ZIO[R, Nothing, Response] =
    effect.fold(
      {
        case ApiError.NotFound(message) => Response.json(Errors(List(message)).toJson).status(Status.NotFound)
        case ApiError.Invalid(errors)   => Response.json(Errors(errors).toJson).status(Status.BadRequest)
        case ApiError.Conflict(errors)  => Response.json(Errors(errors).toJson).status(Status.Conflict)
        case e: Throwable               => Response.json(Errors(List(String.valueOf(e.getMessage))).toJson).status(Status.InternalServerError)
      },
      toResponse(_)
    ).tapDefect(cause => ZIO.logErrorCause("Request failed", cause))
