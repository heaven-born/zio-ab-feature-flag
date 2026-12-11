package org.bvakulenko.zio.abff
package remote

import zio.json.{DeriveJsonCodec, JsonCodec}
import zio.{Task, ULayer, ZIO, ZLayer}

import java.time.Instant

/** The last flags received from the flag server, as a FlagCache keeps them: the snapshot (flags and segments) and
  * when it was received. Its JSON codec is there for caches that store text (a file, a Redis string). */
final case class CachedFlags(snapshot: FlagSnapshot, receivedAt: Instant)

object CachedFlags:
  given JsonCodec[CachedFlags] = DeriveJsonCodec.gen

/** Where RemoteFlags keeps the last flags it received, so that a service started while the flag server is down
  * serves them instead of the fallbacks: a file, Redis, a database... Provide one as a layer:
  * {{{
  * RemoteFlags.layer[ShopFeatures, RequestInfo](config)  // needs FeatureSchemas and a FlagCache
  *   ... .provide(..., FlagCache.none)                   // or a layer of your FlagCache
  * }}}
  * RemoteFlags:
  *  - loads the entry of its project and environment when its layer is built, before connecting; flags from the
  *    server replace the cached ones as soon as they come;
  *  - saves every snapshot it receives (on connection and on every change);
  *  - never fails because of the cache: an error or a call longer than RemoteConfig.cacheTimeout is logged, and the
  *    service goes on (without cached flags, or without saving them).
  * Several projects and environments may share one cache: entries are keyed by both. Cached flags are compiled like
  * flags from the server, so an entry written by another version of the code is fine: flags that no longer fit are
  * skipped (the fallbacks are served for them). */
trait FlagCache:

  /** The entry of the project in the environment, if any. */
  def load(project: ProjectName, environment: EnvironmentName): Task[Option[CachedFlags]]

  /** Replaces the entry of the project in the environment. */
  def save(project: ProjectName, environment: EnvironmentName, flags: CachedFlags): Task[Unit]

object FlagCache:

  /** No cache: a service started while the flag server is down serves the fallbacks until it connects. */
  val none: ULayer[FlagCache] =
    ZLayer.succeed(new FlagCache:
      def load(project: ProjectName, environment: EnvironmentName): Task[Option[CachedFlags]] = ZIO.none
      def save(project: ProjectName, environment: EnvironmentName, flags: CachedFlags): Task[Unit] = ZIO.unit
    )
