package org.bvakulenko.zio.abff
package remote

import flag.{FlagStore, LiveFlagStore}
import schema.FeatureSchemas

import zio.json.{DecoderOps, EncoderOps}
import zio.{Clock, Duration, Promise, Ref, Schedule, Tag, Task, UIO, URLayer, ZIO, ZLayer}

import java.io.{BufferedReader, InputStream, InputStreamReader}
import java.net.{URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets

/** Where the flag server is and how to talk to it.
  *  - `environment`: where this app runs (development, production...), as created in the UI: flags are configured
  *    per environment. An environment the server does not know is refused (and retried, like a lost connection);
  *  - `service`: the name of this app. Its features and flags belong to it: two services may have features of
  *    the same name. The UI shows it before the feature names;
  *  - `initialWait`: how long building the layer waits for the first flags (then defaults are served until they come);
  *  - `idleTimeout`: a connection without any data (the server sends a heartbeat every 15 s) is considered dead;
  *  - reconnects back off from `minBackoff` to `maxBackoff`;
  *  - `cacheTimeout`: how long a FlagCache may take to load or save before RemoteFlags goes on without it. */
final case class RemoteConfig(
  baseUrl: String,
  environment: String,
  service: String,
  initialWait: Duration = Duration.fromSeconds(3),
  connectTimeout: Duration = Duration.fromSeconds(5),
  idleTimeout: Duration = Duration.fromSeconds(45),
  minBackoff: Duration = Duration.fromMillis(500),
  maxBackoff: Duration = Duration.fromSeconds(30),
  cacheTimeout: Duration = Duration.fromSeconds(2)
)

/** Flags from the flag server (backend/), kept up to date by a stream:
  *  1. publishes the metadata of the features (FeatureSchemas.descriptions), so the UI shows them and the server
  *     checks flags against them;
  *  2. subscribes to the flags of the service in its environment (Server-Sent Events): all of them on connection, and again on every
  *     change.
  * When the server is down or the connection is lost, evaluations go on with the last flags (or the cached ones, or
  * the defaults, before the first ones) while it reconnects with a backoff, publishing the metadata again.
  * The flags received are saved to a FlagCache, to start from them when the server is down at startup. */
object RemoteFlags:

  private case class StreamLost(reason: String) extends RuntimeException(reason)

  /** Needs the FlagCache to start from when the server is down: FlagCache.none for none. */
  def layer[F[_, _], C](config: RemoteConfig)(using
    Tag[FeatureSchemas[F, C]],
    Tag[FlagStore[F]]
  ): URLayer[FeatureSchemas[F, C] & FlagCache, FlagStore[F]] =
    ZLayer.scoped {
      for
        schemas <- ZIO.service[FeatureSchemas[F, C]]
        cache <- ZIO.service[FlagCache]
        store = LiveFlagStore[F]()
        cached <- loadCached(config, cache, schemas, store)
        first <- Promise.make[Nothing, Unit]
        client <- ZIO.fromAutoCloseable(
                    ZIO.succeed(HttpClient.newBuilder().connectTimeout(config.connectTimeout).build())
                  )
        _ <- keepConnected(config, client, schemas, store, cache, first).forkScoped
        received <- first.await.timeout(config.initialWait)
        _ <- ZIO.when(received.isEmpty)(
               ZIO.logWarning(
                 s"No flags from ${config.baseUrl} yet: serving ${if cached then "the cached flags" else "defaults"} until they come"
               )
             )
      yield store: FlagStore[F]
    }

  /** Starts from the cached flags, if the cache has some. Whether it had. */
  private def loadCached[F[_, _], C](
    config: RemoteConfig,
    cache: FlagCache,
    schemas: FeatureSchemas[F, C],
    store: LiveFlagStore[F]
  ): UIO[Boolean] =
    cache
      .load(config.environment, config.service)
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
      .flatMap(now => cache.save(config.environment, config.service, CachedFlags(snapshot, now)))
      .timeoutFail(RuntimeException(s"no answer in ${config.cacheTimeout.toMillis} ms"))(config.cacheTimeout)
      .catchAllCause(cause => ZIO.logWarningCause("Cannot save the flags to the cache", cause))

  /** Sessions forever: a session ends when the connection fails; the next one starts after a backoff,
    * which restarts from the minimum after a session that received flags. */
  private def keepConnected[F[_, _], C](
    config: RemoteConfig,
    client: HttpClient,
    schemas: FeatureSchemas[F, C],
    store: LiveFlagStore[F],
    cache: FlagCache,
    first: Promise[Nothing, Unit]
  ): UIO[Nothing] =
    Ref.make(0).flatMap { failures =>
      val attempt =
        for
          received <- Ref.make(false)
          _ <- session(config, client, schemas, store, cache, first, received).catchAll(e =>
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
    publishMetadata(config, client, schemas) *>
      ZIO.scoped {
        for
          body <- ZIO.acquireRelease(open(config, client))(in => ZIO.succeed(in.close()))
          reader = BufferedReader(InputStreamReader(body, StandardCharsets.UTF_8))
          _ <- ZIO.logInfo(s"Connected to ${config.baseUrl}, streaming the flags of ${config.service} in ${config.environment}")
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

  private def publishMetadata[F[_, _], C](config: RemoteConfig, client: HttpClient, schemas: FeatureSchemas[F, C]): Task[Unit] =
    val json =
      s"""{"environment":${config.environment.toJson},"service":${config.service.toJson},"features":${schemas.descriptions.toJson}}"""
    val request = HttpRequest
      .newBuilder(URI.create(s"${config.baseUrl}/api/sdk/metadata"))
      .timeout(java.time.Duration.ofMillis(config.connectTimeout.toMillis))
      .header("Content-Type", "application/json")
      .POST(HttpRequest.BodyPublishers.ofString(json))
      .build()
    ZIO
      .attemptBlocking(client.send(request, HttpResponse.BodyHandlers.ofString()))
      .flatMap { response =>
        if response.statusCode == 200 then ZIO.logInfo(s"Published ${schemas.descriptions.size} features to ${config.environment}")
        else ZIO.fail(StreamLost(s"metadata rejected (${response.statusCode}): ${response.body}"))
      }

  private def encode(value: String): String = URLEncoder.encode(value, StandardCharsets.UTF_8)

  private def open(config: RemoteConfig, client: HttpClient): Task[InputStream] =
    val request = HttpRequest
      .newBuilder(URI.create(s"${config.baseUrl}/api/sdk/flags?environment=${encode(config.environment)}&service=${encode(config.service)}"))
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
