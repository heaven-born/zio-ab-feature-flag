package org.bvakulenko.abff.backend

import org.bvakulenko.abff.rules.{FeatureDescription, FlagConfig, Segment}
import zio.json.ast.Json
import zio.json.{DecoderOps, DeriveJsonCodec, EncoderOps, JsonCodec, JsonEncoder}
import zio.http.*
import zio.stream.ZStream
import zio.{Duration, ZIO}

/** What an SDK publishes at startup: the features of a service, in the environment it runs in. */
final case class Metadata(environment: String, service: String, features: List[FeatureDescription])

object Metadata:
  given JsonCodec[Metadata] = DeriveJsonCodec.gen

final case class NewEnvironment(name: String)

object NewEnvironment:
  given JsonCodec[NewEnvironment] = DeriveJsonCodec.gen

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

/** The HTTP API:
  *  - for the UI: environments; the features (of every service) of an environment with their flags, rule checks,
  *    saving and deleting flags, a stream of changes. A feature is addressed by environment, service and name:
  *    /api/environments/{env}/services/{service}/...;
  *  - for SDKs: publishing the metadata of a service in an environment, a stream of its flags there (Server-Sent Events). */
object Api:

  private val heartbeat = Duration.fromSeconds(15)

  private def flags[A](f: FlagService => ZIO[Any, ApiError | Throwable, A]) = ZIO.serviceWithZIO[FlagService](f)

  val routes: Routes[FlagService, Nothing] = Routes(
    Method.GET / "api" / "environments" -> handler { (_: Request) =>
      respond(flags(_.environments))
    },
    Method.POST / "api" / "environments" -> handler { (request: Request) =>
      respond(body[NewEnvironment](request).flatMap(e => flags(_.createEnvironment(e.name))))
    },
    Method.GET / "api" / "environments" / string("env") / "features" -> handler { (env: String, _: Request) =>
      respond(flags(_.features(env)))
    },
    Method.GET / "api" / "environments" / string("env") / "services" / string("service") / "features" / string("name") ->
      handler { (env: String, service: String, name: String, _: Request) =>
        respond(flags(_.feature(env, service, name)))
      },
    Method.DELETE / "api" / "environments" / string("env") / "services" / string("service") / "features" / string("name") ->
      handler { (env: String, service: String, name: String, _: Request) =>
        respond(flags(_.deleteFeature(env, service, name)).as(Errors(Nil)))
      },
    Method.POST / "api" / "environments" / string("env") / "services" / string("service") / "features" / string("name") /
      "check-rule" -> handler { (env: String, service: String, name: String, request: Request) =>
        respond(body[RuleCheck](request).flatMap(check => flags(_.checkRule(env, service, name, check.rule))).map(Errors(_)))
      },
    Method.POST / "api" / "environments" / string("env") / "services" / string("service") / "features" / string("name") /
      "evaluate" -> handler { (env: String, service: String, name: String, request: Request) =>
        respond(body[Preview](request).flatMap(p => flags(_.evaluate(env, service, name, p.flag, p.context))))
      },
    Method.GET / "api" / "environments" / string("env") / "segments" -> handler { (env: String, _: Request) =>
      respond(flags(_.segments(env)))
    },
    Method.PUT / "api" / "environments" / string("env") / "segments" / string("name") ->
      handler { (env: String, name: String, request: Request) =>
        respond(body[Segment](request).flatMap(segment => flags(_.saveSegment(env, name, segment))))
      },
    Method.DELETE / "api" / "environments" / string("env") / "segments" / string("name") ->
      handler { (env: String, name: String, _: Request) =>
        respond(flags(_.deleteSegment(env, name)).as(Errors(Nil)))
      },
    Method.PUT / "api" / "environments" / string("env") / "services" / string("service") / "flags" / string("name") ->
      handler { (env: String, service: String, name: String, request: Request) =>
        respond(body[FlagConfig](request).flatMap(config => flags(_.save(env, service, name, config))))
      },
    Method.DELETE / "api" / "environments" / string("env") / "services" / string("service") / "flags" / string("name") ->
      handler { (env: String, service: String, name: String, _: Request) =>
        respond(flags(_.deleteFlag(env, service, name)).as(Errors(Nil)))
      },
    Method.GET / "api" / "events" -> handler { (_: Request) =>
      ZIO.serviceWith[FlagService](service =>
        events(service.changeStream.map {
          case Change.Environments           => event("environments", "{}")
          case Change.Metadata(env, service) => event("change", s"""{"environment":${env.toJson},"service":${service.toJson}}""")
          case Change.Flags(env, service)    => event("change", s"""{"environment":${env.toJson},"service":${service.toJson}}""")
          case Change.Segments(env)          => event("change", s"""{"environment":${env.toJson},"segments":true}""")
        })
      )
    },
    Method.POST / "api" / "sdk" / "metadata" -> handler { (request: Request) =>
      respond(body[Metadata](request).flatMap(m => flags(_.publish(m.environment, m.service, m.features))).as(Errors(Nil)))
    },
    // The flags of one service in one environment: /api/sdk/flags?environment=production&service=shop
    Method.GET / "api" / "sdk" / "flags" -> handler { (request: Request) =>
      (request.queryParam("environment"), request.queryParam("service")) match
        case (Some(env), Some(service)) =>
          respond(
            flags(s => s.existing(env).as(s.flagSnapshots(env, service).map(snapshot => event("flags", snapshot.toJson))))
          )(using streamResponse)
        case _ =>
          ZIO.succeed(
            Response.json(Errors(List("The query parameters 'environment' and 'service' are required")).toJson).status(Status.BadRequest)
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
        case e: Throwable               => Response.json(Errors(List(String.valueOf(e.getMessage))).toJson).status(Status.InternalServerError)
      },
      toResponse(_)
    ).tapDefect(cause => ZIO.logErrorCause("Request failed", cause))
