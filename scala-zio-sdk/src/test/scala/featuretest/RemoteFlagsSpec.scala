package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.{ErrorKind, FlagState, EvaluationReason, FeatureService, FeatureServiceLive, FlagConfig, FlagRule, FlagSnapshot, Serve}
import org.bvakulenko.zio.abff.{EnvironmentName, FeatureName, ProjectName}
import org.bvakulenko.zio.abff.remote.{CachedFlags, FlagCache, NoFlags, RemoteConfig, RemoteFlags, WithoutFlags}
import org.bvakulenko.zio.abff.schema.FeatureSchemas
import ShopFixtures.requestContext

import zio.{Duration, Ref, Task, ZIO, ZLayer}
import zio.json.ast.Json
import zio.test.{Spec, TestAspect, ZIOSpecDefault, assertTrue, suite, test}

import java.time.{Instant, LocalDate}
import scala.language.implicitConversions
import ShopFixtures.{keyed, given}

/** RemoteFlags with the flag server down: it starts from what its FlagCache has. */
object RemoteFlagsSpec extends ZIOSpecDefault:

  /** A test double: entries in memory, by project and environment. */
  final class MemoryCache(entries: Ref[Map[(ProjectName, EnvironmentName), CachedFlags]]) extends FlagCache:
    def load(project: ProjectName, environment: EnvironmentName): Task[Option[CachedFlags]] = entries.get.map(_.get(project -> environment))
    def save(project: ProjectName, environment: EnvironmentName, flags: CachedFlags): Task[Unit] = entries.update(_.updated(project -> environment, flags))

  private val beta = FlagConfig(
    FeatureName("Beta"), on = true, keyed(Json.Bool(false), Json.Bool(true)), List(FlagRule("""email endsWith "@acme.com"""", 1)), Serve.variation(0), 0
  )

  private def cacheWith(entries: Map[(ProjectName, EnvironmentName), CachedFlags]) =
    ZLayer(Ref.make(entries).map(MemoryCache(_): FlagCache))

  // A port nothing listens on: the server is down
  private val config = RemoteConfig("http://127.0.0.1:1", ProjectName("visitors"), EnvironmentName("production"), initialWait = Duration.fromMillis(200),
    withoutFlags = WithoutFlags.ServeFallbacks)

  private val anna = Visitor("anna", "anna@acme.com", Nil, "1.0", LocalDate.of(2024, 1, 1))

  private def betaFor(cache: ZLayer[Any, Nothing, FlagCache], config: RemoteConfig = config) =
    ZIO
      .serviceWithZIO[FeatureService[VisitorFeatures, RequestContext]](_(VisitorFeatures.Beta).variationDetail(anna))
      .provideSome[RequestContext](
        ZLayer.succeed(FeatureSchemas[VisitorFeatures, RequestContext]),
        cache,
        RemoteFlags.layer[VisitorFeatures, RequestContext](config),
        FeatureServiceLive.layer[VisitorFeatures, RequestContext]()
      )

  def spec: Spec[Any, Any] = suite("RemoteFlags")(
    test("starts from the cached flags of its project and environment while the server is down") {
      val cached = CachedFlags(FlagSnapshot(List(beta), Nil), Instant.parse("2026-12-01T10:00:00Z"))
      for
        fromCache <- betaFor(cacheWith(Map((ProjectName("visitors"), EnvironmentName("production")) -> cached)))
        otherEnv  <- betaFor(cacheWith(Map((ProjectName("visitors"), EnvironmentName("development")) -> cached)))
        noCache   <- betaFor(FlagCache.none)
      yield assertTrue(
        fromCache.value && fromCache.reason == EvaluationReason.RuleMatch(0) && fromCache.flags == FlagState.Cached,
        !otherEnv.value && otherEnv.reason == EvaluationReason.Error(ErrorKind.NotReady),
        !noCache.value && noCache.flags == FlagState.NotReady
      )
    },
    test("without flags nor a cache, FailStart (the default) does not start; the cache lets it") {
      val strict = config.copy(withoutFlags = WithoutFlags.FailStart)
      val cached = CachedFlags(FlagSnapshot(List(beta), Nil), Instant.parse("2026-12-01T10:00:00Z"))
      for
        failed <- betaFor(FlagCache.none, strict).exit
        fromCache <- betaFor(cacheWith(Map((ProjectName("visitors"), EnvironmentName("production")) -> cached)), strict)
      yield assertTrue(failed.causeOption.flatMap(_.failureOption).exists(_.isInstanceOf[NoFlags]), fromCache.value)
    },
    test("a failing cache does not stop the service") {
      val broken = ZLayer.succeed(new FlagCache:
        def load(project: ProjectName, environment: EnvironmentName): Task[Option[CachedFlags]] = ZIO.fail(RuntimeException("Redis is down"))
        def save(project: ProjectName, environment: EnvironmentName, flags: CachedFlags): Task[Unit] = ZIO.unit
      )
      betaFor(broken).map(detail => assertTrue(!detail.value))
    }
    // The live clock: RemoteFlags waits for the server (initialWait), which the TestClock would never let pass
  ).provideLayer(requestContext) @@ TestAspect.withLiveClock @@ TestAspect.timeout(Duration.fromSeconds(30))
