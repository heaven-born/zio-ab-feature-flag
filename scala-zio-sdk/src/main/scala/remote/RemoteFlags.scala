package org.bvakulenko.zio.abff
package remote

import flag.{FlagStore, LiveFlagStore}
import metadata.{Compatibility, IncompatibleFeatures, MetadataClient}
import schema.FeatureSchemas

import zio.json.DecoderOps
import zio.metrics.Metric
import zio.{Clock, Duration, IO, Promise, Ref, Schedule, Tag, Task, UIO, ZIO, ZLayer}

import java.io.{BufferedReader, InputStream, InputStreamReader}
import java.net.{URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets

/** Where the flag server is and how to talk to it.
  *  - `project`: the project whose features this app uses, as created in the UI. Several apps may use one project:
  *    they get the same flags;
  *  - `environment`: where this app runs (development, production...), as created in the UI: flags are configured
  *    per environment. A project or environment the server does not know is refused (and retried, like a lost
  *    connection);
  *  - `initialWait`: how long building the layer waits for the first flags;
  *  - `withoutFlags`: what the app does when neither the server (in initialWait) nor the cache gives flags at
  *    startup: FailStart (the default) fails the layer with NoFlags; ServeFallbacks starts serving the fallbacks of
  *    the features until flags come, warning every `fallbackWarning`;
  *  - `idleTimeout`: a connection without any data (the server sends a heartbeat every 15 s) is considered dead;
  *  - reconnects back off from `minBackoff` to `maxBackoff`;
  *  - `cacheTimeout`: how long a FlagCache may take to load or save before RemoteFlags goes on without it;
  *  - `checkFeatures`: check that the server's descriptions of the project's features fit the code (see RemoteFlags). */
final case class RemoteConfig(
  baseUrl: String,
  project: ProjectName,
  environment: EnvironmentName,
  initialWait: Duration = Duration.fromSeconds(3),
  connectTimeout: Duration = Duration.fromSeconds(5),
  idleTimeout: Duration = Duration.fromSeconds(45),
  minBackoff: Duration = Duration.fromMillis(500),
  maxBackoff: Duration = Duration.fromSeconds(30),
  cacheTimeout: Duration = Duration.fromSeconds(2),
  checkFeatures: Boolean = true,
  withoutFlags: WithoutFlags = WithoutFlags.FailStart,
  fallbackWarning: Duration = Duration.fromSeconds(30)
)

/** What an app does when it has no flags at startup: the server cannot be reached and no FlagCache has them.
  * The fallbacks in the code may be behind the flags (a feature on for everyone for months, its fallback still
  * false; a feature turned off in an incident), so serving them is not always safe. */
enum WithoutFlags:
  /** Do not start: building RemoteFlags.layer fails with NoFlags (a deploy waits for the old instances). */
  case FailStart
  /** Start, serving the fallbacks until the flags come (logged as a warning, every fallbackWarning). */
  case ServeFallbacks

/** RemoteFlags got no flags at startup, from the server nor the cache, and RemoteConfig.withoutFlags is FailStart. */
final case class NoFlags(baseUrl: String, project: ProjectName, environment: EnvironmentName, waited: Duration)
    extends RuntimeException(
      s"No flags of $project in $environment: $baseUrl gave none in ${waited.toMillis} ms and no FlagCache has them. " +
        "Not starting, as the fallbacks in the code may differ from the flags (RemoteConfig.withoutFlags = FailStart). " +
        "Give a FlagCache, raise RemoteConfig.initialWait, or set RemoteConfig.withoutFlags = WithoutFlags.ServeFallbacks " +
        "to start serving the fallbacks until the flags come."
    )

/** Whether the app has flags (from the server or the cache) rather than the fallbacks: for a readiness probe, so
  * an instance gets traffic once it serves the flags. RemoteFlags.layer provides it. */
final class FlagsReady private[remote] (has: Ref[Boolean], first: Promise[Nothing, Unit]):
  /** Has flags now. */
  def ready: UIO[Boolean] = has.get
  /** Waits until it has. */
  def await: UIO[Unit] = first.await

object FlagsReady:
  def ready: ZIO[FlagsReady, Nothing, Boolean] = ZIO.serviceWithZIO[FlagsReady](_.ready)

/** Flags from the flag server (backend/), kept up to date by a stream of the flags of the project in its
  * environment (Server-Sent Events): all of them on connection, and again on every change.
  *
  * It does not publish the features: they are published on purpose, with the sbt task featuresPublish or
  * MetadataClient. It checks them: the server's descriptions of the project's features must fit the code
  * (FeatureCompatibility), as flags are made for them. When building the layer, a misfit fails it with
  * IncompatibleFeatures: the app does not start with flags it cannot serve. Features the server does not have are
  * logged (they serve their fallbacks). If the server cannot be reached then, the check is made on connection, and a
  * misfit is logged as an error.
  *
  * When the server is down or the connection is lost, evaluations go on with the last flags (or the cached ones)
  * while it reconnects with a backoff. Without either at startup, RemoteConfig.withoutFlags decides: fail (the
  * default) or serve the fallbacks. FlagsReady says whether it has flags, for a readiness probe; the gauge
  * abff_serving_fallbacks is 1 while it serves the fallbacks.
  * The flags received are saved to a FlagCache, to start from them when the server is down at startup. */
object RemoteFlags:

  private case class StreamLost(reason: String) extends RuntimeException(reason)

  /** Serving the fallbacks (no flags yet): 1, else 0. */
  val servingFallbacks = Metric.gauge("abff_serving_fallbacks")

  /** Needs the FlagCache to start from when the server is down: FlagCache.none for none. Fails with
    * IncompatibleFeatures if the server's features do not fit the code, and with NoFlags if it has no flags at
    * startup and withoutFlags is FailStart. */
  def layer[F[_, _], C](config: RemoteConfig)(using
    Tag[FeatureSchemas[F, C]],
    Tag[FlagStore[F]]
  ): ZLayer[FeatureSchemas[F, C] & FlagCache, IncompatibleFeatures | NoFlags, FlagStore[F] & FlagsReady] =
    ZLayer.scopedEnvironment {
      for
        schemas <- ZIO.service[FeatureSchemas[F, C]]
        cache <- ZIO.service[FlagCache]
        store = LiveFlagStore[F](FlagState.NotReady)
        client <- ZIO.fromAutoCloseable(
                    ZIO.succeed(HttpClient.newBuilder().connectTimeout(config.connectTimeout).build())
                  )
        metadata = MetadataClient(config.baseUrl.stripSuffix("/"), client, config.connectTimeout)
        checked <- Ref.make(!config.checkFeatures)
        _ <- ZIO.when(config.checkFeatures)(checkAtStart(config, metadata, schemas, checked))
        cached <- loadCached(config, cache, schemas, store)
        first <- Promise.make[Nothing, Unit]
        hasFlags <- Ref.make(cached)
        anyFlags <- Promise.make[Nothing, Unit]
        _ <- ZIO.when(cached)(anyFlags.succeed(()))
        _ <- keepConnected(config, client, metadata, schemas, store, cache, first, checked).forkScoped
        received <- first.await.timeout(config.initialWait)
        _ <- (first.await *> hasFlags.set(true) *> anyFlags.succeed(())).forkScoped
        _ <- (received, cached, config.withoutFlags) match
               case (Some(_), _, _) => servingFallbacks.set(0.0)
               case (None, true, _) =>
                 servingFallbacks.set(0.0) *>
                   ZIO.logWarning(s"No flags from ${config.baseUrl} yet: serving the cached flags until they come")
               case (None, false, WithoutFlags.FailStart) =>
                 val error = NoFlags(config.baseUrl, config.project, config.environment, config.initialWait)
                 ZIO.logError(error.getMessage) *> ZIO.fail(error)
               case (None, false, WithoutFlags.ServeFallbacks) =>
                 servingFallbacks.set(1.0) *> warnWhileFallbacks(config, anyFlags).forkScoped.unit
      yield zio.ZEnvironment[FlagStore[F], FlagsReady](store, FlagsReady(hasFlags, anyFlags))
    }

  /** Warns now and every fallbackWarning while the fallbacks are served (no flags yet); says when the flags come. */
  private def warnWhileFallbacks(config: RemoteConfig, anyFlags: Promise[Nothing, Unit]): UIO[Unit] =
    Clock.instant.flatMap { since =>
      val warn = ZIO.logWarning(
        s"Serving the FALLBACKS of every feature since $since: no flags from ${config.baseUrl} yet and no cached ones " +
          "(RemoteConfig.withoutFlags = ServeFallbacks). They may differ from the flags; check the flag server."
      )
      (warn *> ZIO.sleep(config.fallbackWarning)).forever.race(anyFlags.await) *>
        servingFallbacks.set(0.0) *> ZIO.logInfo(s"Flags received from ${config.baseUrl}: no longer serving the fallbacks")
    }

  /** The server's features of the project against the code: a misfit fails; a server that cannot be reached in
    * initialWait leaves `checked` false, for the first session to check. */
  private def checkAtStart[F[_, _], C](
    config: RemoteConfig,
    metadata: MetadataClient,
    schemas: FeatureSchemas[F, C],
    checked: Ref[Boolean]
  ): IO[IncompatibleFeatures, Unit] =
    metadata.check(config.project, config.environment, schemas.descriptions).timeout(config.initialWait).either.flatMap {
      case Right(Some(compatibility)) =>
        checked.set(true) *> logUnpublished(config, compatibility) *>
          ZIO.unless(compatibility.compatible)(ZIO.fail(IncompatibleFeatures(config.project, config.environment, compatibility.problems))).unit
      case Right(None) =>
        ZIO.logWarning(s"Cannot check the features against ${config.baseUrl}: no answer in ${config.initialWait.toMillis} ms; checking on connection")
      case Left(e) =>
        ZIO.logWarning(s"Cannot check the features against ${config.baseUrl}: ${e.getMessage}; checking on connection")
    }

  /** The check of a session (when the start could not make it): a misfit is logged, the app goes on. */
  private def checkOnConnection[F[_, _], C](
    config: RemoteConfig,
    metadata: MetadataClient,
    schemas: FeatureSchemas[F, C],
    checked: Ref[Boolean]
  ): Task[Unit] =
    ZIO.unlessZIO(checked.get) {
      metadata.check(config.project, config.environment, schemas.descriptions).flatMap { compatibility =>
        checked.set(true) *> logUnpublished(config, compatibility) *>
          ZIO.unless(compatibility.compatible)(
            ZIO.logError(IncompatibleFeatures(config.project, config.environment, compatibility.problems).getMessage)
          )
      }
    }.unit

  private def logUnpublished(config: RemoteConfig, compatibility: Compatibility): UIO[Unit] =
    ZIO.when(compatibility.unpublished.nonEmpty)(
      ZIO.logWarning(
        s"Not published to ${config.environment}, serving their fallbacks: ${compatibility.unpublished.mkString(", ")}"
      )
    ).unit

  /** Starts from the cached flags, if the cache has some. Whether it had. */
  private def loadCached[F[_, _], C](
    config: RemoteConfig,
    cache: FlagCache,
    schemas: FeatureSchemas[F, C],
    store: LiveFlagStore[F]
  ): UIO[Boolean] =
    cache
      .load(config.project, config.environment)
      .timeoutFail(RuntimeException(s"no answer in ${config.cacheTimeout.toMillis} ms"))(config.cacheTimeout)
      .flatMap {
        case None => ZIO.succeed(false)
        case Some(cached) =>
          val problems = store.update(schemas, cached.snapshot.flags, cached.snapshot.segments)
          ZIO.foreachDiscard(problems)(p => ZIO.logWarning(s"Cached flags: $p")) *>
            ZIO.succeed(store.setState(FlagState.Cached)) *>
            ZIO.logInfo(s"Starting from the cached flags received at ${cached.receivedAt}").as(true)
      }
      .catchAllCause(cause => ZIO.logWarningCause("Cannot load the cached flags, going on without them", cause).as(false))

  private def saveCached(config: RemoteConfig, cache: FlagCache, snapshot: FlagSnapshot): UIO[Unit] =
    Clock.instant
      .flatMap(now => cache.save(config.project, config.environment, CachedFlags(snapshot, now)))
      .timeoutFail(RuntimeException(s"no answer in ${config.cacheTimeout.toMillis} ms"))(config.cacheTimeout)
      .catchAllCause(cause => ZIO.logWarningCause("Cannot save the flags to the cache", cause))

  /** Sessions forever: a session ends when the connection fails; the next one starts after a backoff,
    * which restarts from the minimum after a session that received flags. */
  private def keepConnected[F[_, _], C](
    config: RemoteConfig,
    client: HttpClient,
    metadata: MetadataClient,
    schemas: FeatureSchemas[F, C],
    store: LiveFlagStore[F],
    cache: FlagCache,
    first: Promise[Nothing, Unit],
    checked: Ref[Boolean]
  ): UIO[Nothing] =
    Ref.make(0).flatMap { failures =>
      val attempt =
        for
          received <- Ref.make(false)
          _ <- (checkOnConnection(config, metadata, schemas, checked) *> session(config, client, schemas, store, cache, first, received)).catchAll(e =>
                 ZIO.logWarning(s"Flag server ${config.baseUrl}: ${e.getMessage}")
               )
          // The connection is lost: flags from the server may now be out of date (cached ones stay cached)
          _ <- ZIO.succeed(if store.state == FlagState.Live then store.setState(FlagState.Stale))
          ok <- received.get
          n <- if ok then failures.set(0).as(0) else failures.updateAndGet(_ + 1)
          delay = backoff(config, n)
          _ <- ZIO.logInfo(s"Reconnecting to ${config.baseUrl} in ${delay.toMillis} ms")
          _ <- ZIO.sleep(delay)
        yield ()
      attempt.forever
    }

  private def backoff(config: RemoteConfig, failures: Int): Duration =
    val millis = config.minBackoff.toMillis * math.pow(2, math.min(failures, 16)).toLong
    Duration.fromMillis(math.min(millis, config.maxBackoff.toMillis))

  private def session[F[_, _], C](
    config: RemoteConfig,
    client: HttpClient,
    schemas: FeatureSchemas[F, C],
    store: LiveFlagStore[F],
    cache: FlagCache,
    first: Promise[Nothing, Unit],
    received: Ref[Boolean]
  ): Task[Unit] =
      ZIO.scoped {
        for
          body <- ZIO.acquireRelease(open(config, client))(in => ZIO.succeed(in.close()))
          reader = BufferedReader(InputStreamReader(body, StandardCharsets.UTF_8))
          _ <- ZIO.logInfo(s"Connected to ${config.baseUrl}, streaming the flags of ${config.project} in ${config.environment}")
          _ <- readEvents(config, reader, body) { (event, data) =>
                 if event != "flags" then ZIO.unit
                 else
                   for
                     snapshot <- ZIO.fromEither(data.fromJson[FlagSnapshot]).mapError(e => StreamLost(s"bad flags: $e"))
                     problems = store.update(schemas, snapshot.flags, snapshot.segments)
                     _ <- ZIO.succeed(store.setState(FlagState.Live))
                     _ <- ZIO.foreachDiscard(problems)(ZIO.logWarning(_))
                     _ <- ZIO.logInfo(s"Flags updated: ${snapshot.flags.size} flags, ${snapshot.segments.size} segments")
                     _ <- received.set(true) *> first.succeed(())
                     _ <- saveCached(config, cache, snapshot)
                   yield ()
               }
        yield ()
      }

  private def encode(value: String): String = URLEncoder.encode(value, StandardCharsets.UTF_8)

  private def open(config: RemoteConfig, client: HttpClient): Task[InputStream] =
    val request = HttpRequest
      .newBuilder(URI.create(s"${config.baseUrl}/api/sdk/flags?project=${encode(config.project.value)}&environment=${encode(config.environment.value)}"))
      .header("Accept", "text/event-stream")
      .GET()
      .build()
    // Not HttpRequest.timeout: newer JDKs apply it to the whole body, so it would cut the stream. The ZIO timeout
    // covers the response headers only, and cancels the request.
    ZIO
      .fromCompletableFuture(client.sendAsync(request, HttpResponse.BodyHandlers.ofInputStream()))
      .timeoutFail(StreamLost(s"no response in ${config.connectTimeout.toSeconds} s"))(config.connectTimeout)
      .flatMap { response =>
      if response.statusCode == 200 then ZIO.succeed(response.body)
      else ZIO.succeed(response.body.close()) *> ZIO.fail(StreamLost(s"flag stream refused (${response.statusCode})"))
    }

  /** Reads Server-Sent Events (`event:` and `data:` lines, a blank line ends an event, `:` lines are comments)
    * until the stream ends, fails or is idle longer than idleTimeout. A blocked read is cancelled by closing it. */
  private def readEvents(config: RemoteConfig, reader: BufferedReader, body: InputStream)(
    handle: (String, String) => Task[Unit]
  ): Task[Unit] =
    val readLine =
      ZIO
        .attemptBlockingCancelable(reader.readLine())(ZIO.succeed(body.close()))
        .timeoutFail(StreamLost(s"no data for ${config.idleTimeout.toSeconds} s"))(config.idleTimeout)

    def loop(event: String, data: List[String]): Task[Unit] =
      readLine.flatMap {
        case null                           => ZIO.fail(StreamLost("the server closed the stream"))
        case ""                             =>
          (if data.isEmpty then ZIO.unit else handle(event, data.reverse.mkString("\n"))) *> loop("message", Nil)
        case line if line.startsWith(":")   => loop(event, data)
        case line if line.startsWith("event:") => loop(line.drop(6).trim, data)
        case line if line.startsWith("data:")  => loop(event, line.drop(5).stripPrefix(" ") :: data)
        case _                              => loop(event, data)
      }

    loop("message", Nil)
