package org.bvakulenko.zio.abff
package remote

import flag.{FlagStore, LiveFlagStore}
import metadata.{Compatibility, IncompatibleFeatures, MetadataClient}
import schema.FeatureSchemas

import zio.json.DecoderOps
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
  *  - `initialWait`: how long building the layer waits for the first flags (then the fallbacks are served until they come);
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
  checkFeatures: Boolean = true
)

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
  * When the server is down or the connection is lost, evaluations go on with the last flags (or the cached ones, or
  * the fallbacks, before the first ones) while it reconnects with a backoff.
  * The flags received are saved to a FlagCache, to start from them when the server is down at startup. */
object RemoteFlags:

  private case class StreamLost(reason: String) extends RuntimeException(reason)

  /** Needs the FlagCache to start from when the server is down: FlagCache.none for none. Fails with
    * IncompatibleFeatures if the server's features do not fit the code. */
  def layer[F[_, _], C](config: RemoteConfig)(using
    Tag[FeatureSchemas[F, C]],
    Tag[FlagStore[F]]
  ): ZLayer[FeatureSchemas[F, C] & FlagCache, IncompatibleFeatures, FlagStore[F]] =
    ZLayer.scoped {
      for
        schemas <- ZIO.service[FeatureSchemas[F, C]]
        cache <- ZIO.service[FlagCache]
        store = LiveFlagStore[F]()
        client <- ZIO.fromAutoCloseable(
                    ZIO.succeed(HttpClient.newBuilder().connectTimeout(config.connectTimeout).build())
                  )
        metadata = MetadataClient(config.baseUrl.stripSuffix("/"), client, config.connectTimeout)
        checked <- Ref.make(!config.checkFeatures)
        _ <- ZIO.when(config.checkFeatures)(checkAtStart(config, metadata, schemas, checked))
        cached <- loadCached(config, cache, schemas, store)
        first <- Promise.make[Nothing, Unit]
        _ <- keepConnected(config, client, metadata, schemas, store, cache, first, checked).forkScoped
        received <- first.await.timeout(config.initialWait)
        _ <- ZIO.when(received.isEmpty)(
               ZIO.logWarning(
                 s"No flags from ${config.baseUrl} yet: serving ${if cached then "the cached flags" else "the fallbacks"} until they come"
               )
             )
      yield store: FlagStore[F]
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
