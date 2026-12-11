package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{EnvironmentName, EventBatch, FeatureName, FlagConfig, MetricPublication, ProjectName, Publication, Segment}
import zio.json.ast.Json
import zio.json.{DecoderOps, DeriveJsonCodec, EncoderOps, JsonCodec, JsonEncoder}
import zio.http.*
import zio.http.codec.PathCodec
import zio.stream.ZStream
import zio.{Duration, ZIO}

/** A new environment or project. */
final case class NewName(name: String)

object NewName:
  given JsonCodec[NewName] = DeriveJsonCodec.gen

/** A preview: what this flag (as edited, saved or not) serves for this context (values by `kind.name`). */
final case class Preview(flag: FlagConfig, context: Map[String, Json])

object Preview:
  given JsonCodec[Preview] = DeriveJsonCodec.gen

final case class RuleCheck(rule: String)

object RuleCheck:
  given JsonCodec[RuleCheck] = DeriveJsonCodec.gen

final case class Errors(errors: List[String])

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

  /** A name in a path, checked: a request with an invalid one matches no route. */
  private def named[N](name: String, parse: String => Either[String, N], value: N => String): PathCodec[N] =
    PathCodec.string(name).transformOrFailLeft(parse)(value)

  private val scope: PathCodec[(ProjectName, EnvironmentName)] =
    Root / "api" / "projects" / named("project", ProjectName.parse, _.value) / "environments" / named("env", EnvironmentName.parse, _.value)

  private val feature: PathCodec[FeatureName] = named("name", FeatureName.parse, _.value)

  val routes: Routes[FlagService & AnalyticsService, Nothing] = Routes(
    Method.GET / "api" / "environments" -> handler { (_: Request) =>
      respond(flags(_.environments))
    },
    Method.POST / "api" / "environments" -> handler { (request: Request) =>
      respond(body[NewName](request).flatMap(e => flags(_.createEnvironment(e.name))))
    },
    Method.GET / "api" / "projects" -> handler { (_: Request) =>
      respond(flags(_.projects))
    },
    Method.POST / "api" / "projects" -> handler { (request: Request) =>
      respond(body[NewName](request).flatMap(p => flags(_.createProject(p.name))))
    },
    Method.GET / scope / "features" -> handler { (project: ProjectName, env: EnvironmentName, _: Request) =>
      respond(flags(_.features(project, env)))
    },
    Method.GET / scope / "features" / feature -> handler { (project: ProjectName, env: EnvironmentName, name: FeatureName, _: Request) =>
      respond(flags(_.feature(project, env, name)))
    },
    Method.DELETE / scope / "features" / feature -> handler { (project: ProjectName, env: EnvironmentName, name: FeatureName, _: Request) =>
      respond(flags(_.deleteFeature(project, env, name)).as(Errors(Nil)))
    },
    Method.POST / scope / "features" / feature / "check-rule" ->
      handler { (project: ProjectName, env: EnvironmentName, name: FeatureName, request: Request) =>
        respond(body[RuleCheck](request).flatMap(check => flags(_.checkRule(project, env, name, check.rule))).map(Errors(_)))
      },
    Method.POST / scope / "features" / feature / "evaluate" ->
      handler { (project: ProjectName, env: EnvironmentName, name: FeatureName, request: Request) =>
        respond(body[Preview](request).flatMap(p => flags(_.evaluate(project, env, name, p.flag, p.context))))
      },
    Method.PUT / scope / "flags" / feature -> handler { (project: ProjectName, env: EnvironmentName, name: FeatureName, request: Request) =>
      respond(body[FlagConfig](request).flatMap(config => flags(_.save(project, env, name, config))))
    },
    Method.DELETE / scope / "flags" / feature -> handler { (project: ProjectName, env: EnvironmentName, name: FeatureName, _: Request) =>
      respond(flags(_.deleteFlag(project, env, name)).as(Errors(Nil)))
    },
    Method.GET / scope / "segments" -> handler { (project: ProjectName, env: EnvironmentName, _: Request) =>
      respond(flags(_.segments(project, env)))
    },
    Method.PUT / scope / "segments" / string("name") -> handler { (project: ProjectName, env: EnvironmentName, name: String, request: Request) =>
      respond(body[Segment](request).flatMap(segment => flags(_.saveSegment(project, env, name, segment))))
    },
    Method.DELETE / scope / "segments" / string("name") -> handler { (project: ProjectName, env: EnvironmentName, name: String, _: Request) =>
      respond(flags(_.deleteSegment(project, env, name)).as(Errors(Nil)))
    },
    Method.GET / scope / "metadata" -> handler { (project: ProjectName, env: EnvironmentName, _: Request) =>
      respond(flags(_.metadata(project, env)))
    },
    Method.POST / scope / "metadata" -> handler { (project: ProjectName, env: EnvironmentName, request: Request) =>
      respond(body[Publication](request).flatMap(p => flags(_.publish(project, env, p))))
    },
    Method.GET / scope / "metrics" -> handler { (project: ProjectName, env: EnvironmentName, _: Request) =>
      respond(analytics(_.metrics(project, env)))
    },
    Method.POST / scope / "metrics" -> handler { (project: ProjectName, env: EnvironmentName, request: Request) =>
      respond(body[MetricPublication](request).flatMap(p => analytics(_.publishMetrics(project, env, p))).as(Errors(Nil)))
    },
    Method.POST / scope / "events" -> handler { (project: ProjectName, env: EnvironmentName, request: Request) =>
      respond(body[EventBatch](request).flatMap(batch => analytics(_.ingest(project, env, batch))).as(Errors(Nil)))
    },
    Method.GET / scope / "features" / feature / "results" ->
      handler { (project: ProjectName, env: EnvironmentName, name: FeatureName, request: Request) =>
        request.queryParam("metric") match
          case Some(metric) =>
            val since = request.queryParam("since").flatMap(_.toLongOption)
            respond(analytics(_.results(project, env, name, metric, since)))
          case None =>
            ZIO.succeed(Response.json(Errors(List("The query parameter 'metric' is required")).toJson).status(Status.BadRequest))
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
