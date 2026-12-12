package org.bvakulenko.zio.abff
package analytics

import zio.json.EncoderOps
import zio.{Chunk, Clock, Duration, Queue, Scope, Task, UIO, ULayer, URLayer, ZIO, ZLayer}

import java.net.URI
import java.net.URLEncoder
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.TimeUnit.MILLISECONDS
import java.util.concurrent.atomic.AtomicLong

/** How the events of experiments are collected and sent.
  *  - `project`, `environment`: where they belong; `service`: this app, as sent with them;
  *  - events are sent in batches of at most `maxBatch`, every `flushInterval`, and when the layer is released;
  *  - at most `capacity` events wait: more are dropped (and counted), never slowing the app down;
  *  - an exposure of a unit to a variation is sent once per `exposureWindow` (evaluations repeat a lot);
  *  - `hashUnitKeys`: unit keys are sent as a hash of the kind and the key (not the project), so the server never
  *    sees the ids of customers or accounts. Every service hashes alike, so exposures and metrics join, across
  *    projects too for a kind with global ids (the server decides what joins by the kind's key scope). A hash, not
  *    anonymity: predictable keys can be guessed back. */
final case class AnalyticsConfig(
  project: ProjectName,
  environment: EnvironmentName,
  service: String,
  flushInterval: Duration = Duration.fromSeconds(10),
  maxBatch: Int = 500,
  capacity: Int = 10000,
  exposureWindow: Duration = Duration.fromSeconds(600),
  hashUnitKeys: Boolean = true
)

/** Where batches of events go: the flag server (EventSink.http), the customer's own pipeline, or nowhere. */
trait EventSink:
  def send(project: ProjectName, environment: EnvironmentName, batch: EventBatch): Task[Unit]
  /** The metric descriptions, published at startup so the UI offers them to experiments. */
  def publishMetrics(project: ProjectName, environment: EnvironmentName, metrics: List[MetricDescription]): Task[Unit]

object EventSink:

  /** Drops every event. */
  val none: EventSink = new EventSink:
    def send(project: ProjectName, environment: EnvironmentName, batch: EventBatch): Task[Unit] = ZIO.unit
    def publishMetrics(project: ProjectName, environment: EnvironmentName, metrics: List[MetricDescription]): Task[Unit] = ZIO.unit

  /** The flag server at `baseUrl` (backend/): POST .../events and .../metrics of the project in the environment. */
  def http(baseUrl: String, timeout: Duration = Duration.fromSeconds(5)): ZLayer[Any, Nothing, EventSink] =
    ZLayer.scoped {
      ZIO
        .fromAutoCloseable(ZIO.succeed(HttpClient.newBuilder().connectTimeout(java.time.Duration.ofMillis(timeout.toMillis)).build()))
        .map(client => HttpEventSink(baseUrl.stripSuffix("/"), client, timeout))
    }

  private final class HttpEventSink(baseUrl: String, client: HttpClient, timeout: Duration) extends EventSink:

    private def encode(value: String) = URLEncoder.encode(value, StandardCharsets.UTF_8).replace("+", "%20")

    private def post(project: ProjectName, environment: EnvironmentName, path: String, body: String): Task[Unit] =
      val request = HttpRequest
        .newBuilder(URI.create(s"$baseUrl/api/projects/${encode(project.value)}/environments/${encode(environment.value)}/$path"))
        .timeout(java.time.Duration.ofMillis(timeout.toMillis))
        .header("Content-Type", "application/json")
        .POST(HttpRequest.BodyPublishers.ofString(body))
        .build()
      ZIO.fromCompletableFuture(client.sendAsync(request, HttpResponse.BodyHandlers.ofString())).flatMap { response =>
        ZIO.unless(response.statusCode == 200)(
          ZIO.fail(RuntimeException(s"POST $path answered ${response.statusCode}: ${response.body}"))
        ).unit
      }

    def send(project: ProjectName, environment: EnvironmentName, batch: EventBatch): Task[Unit] =
      post(project, environment, "events", batch.toJson)

    def publishMetrics(project: ProjectName, environment: EnvironmentName, metrics: List[MetricDescription]): Task[Unit] =
      post(project, environment, "metrics", MetricPublication(metrics).toJson)

/** Collects the events of experiments (exposures from FeatureService, metrics from Metrics) and sends them in the
  * background. Recording never fails and never waits: events that do not fit are dropped and counted. */
trait Analytics:
  def exposure(feature: FeatureName, rule: RuleRef, variant: VariantKey, unitKind: String, unitKey: String): UIO[Unit]
  def metric(metric: String, unitKind: String, unitKey: String, value: Option[Double]): UIO[Unit]
  def publishMetrics(metrics: List[MetricDescription]): UIO[Unit]

object Analytics:

  /** Records nothing. */
  val disabled: Analytics = new Analytics:
    def exposure(feature: FeatureName, rule: RuleRef, variant: VariantKey, unitKind: String, unitKey: String): UIO[Unit] = ZIO.unit
    def metric(metric: String, unitKind: String, unitKey: String, value: Option[Double]): UIO[Unit] = ZIO.unit
    def publishMetrics(metrics: List[MetricDescription]): UIO[Unit] = ZIO.unit

  val none: ULayer[Analytics] = ZLayer.succeed(disabled)

  /** Records an exposure for every evaluation in an experiment that served a variation
    * (EvaluationDetail.experiment): the hook FeatureServiceLive.withAnalytics adds. */
  def hook(analytics: Analytics): EvaluationHook =
    new EvaluationHook:
      override def after(context: HookContext, detail: EvaluationDetail[?]): UIO[Unit] =
        (detail.experiment, detail.variant) match
          case (Some(e), Some(variant)) => analytics.exposure(context.feature, e.rule, variant, e.unitKind, e.unitKey)
          case _                        => ZIO.unit

  /** Sends to the EventSink; what is waiting is sent when the layer is released. */
  def layer(config: AnalyticsConfig): URLayer[EventSink, Analytics] =
    ZLayer.scoped {
      for
        sink <- ZIO.service[EventSink]
        queue <- Queue.dropping[Either[ExposureEvent, MetricEvent]](config.capacity)
        live = LiveAnalytics(config, sink, queue)
        _ <- live.flushAll.repeat(zio.Schedule.spaced(config.flushInterval)).forkScoped
        _ <- ZIO.addFinalizer(live.flushAll.timeout(Duration.fromSeconds(5)))
      yield live: Analytics
    }

  /** To the flag server at `baseUrl`. */
  def http(baseUrl: String, config: AnalyticsConfig): ULayer[Analytics] =
    EventSink.http(baseUrl) >>> layer(config)

  private final class LiveAnalytics(
    config: AnalyticsConfig,
    sink: EventSink,
    queue: Queue[Either[ExposureEvent, MetricEvent]]
  ) extends Analytics:

    private val dropped = AtomicLong(0)
    // the last time an exposure was sent, by feature, rule, variant and unit
    private val exposed = ConcurrentHashMap[String, java.lang.Long]()
    private val windowMillis = config.exposureWindow.toMillis

    private def hashed(unitKind: String, unitKey: String): String =
      if !config.hashUnitKeys then unitKey
      else
        val digest = MessageDigest.getInstance("SHA-256").digest(s"$unitKind|$unitKey".getBytes(StandardCharsets.UTF_8))
        digest.iterator.take(16).map(b => f"${b & 0xff}%02x").mkString

    private def offer(event: Either[ExposureEvent, MetricEvent]): UIO[Unit] =
      queue.offer(event).flatMap(accepted => ZIO.unless(accepted)(ZIO.succeed(dropped.incrementAndGet())).unit)

    def exposure(feature: FeatureName, rule: RuleRef, variant: VariantKey, unitKind: String, unitKey: String): UIO[Unit] =
      Clock.currentTime(MILLISECONDS).flatMap { now =>
        val key = hashed(unitKind, unitKey)
        val dedup = s"$feature|${rule.value}|${variant.value}|$unitKind|$key"
        val last = exposed.get(dedup)
        if last != null && now - last < windowMillis then ZIO.unit
        else
          if exposed.size > 100000 then exposed.clear()
          exposed.put(dedup, now)
          offer(Left(ExposureEvent(now, feature, rule, variant, unitKind, key)))
      }

    def metric(metric: String, unitKind: String, unitKey: String, value: Option[Double]): UIO[Unit] =
      Clock.currentTime(MILLISECONDS).flatMap(now => offer(Right(MetricEvent(now, metric, unitKind, hashed(unitKind, unitKey), value))))

    def publishMetrics(metrics: List[MetricDescription]): UIO[Unit] =
      sink.publishMetrics(config.project, config.environment, metrics)
        .timeout(Duration.fromSeconds(5))
        .catchAll(e => ZIO.logWarning(s"Cannot publish the metrics: ${e.getMessage}"))
        .unit

    /** Sends everything waiting, in batches; a batch that fails is dropped (and counted), the next ones still go. */
    def flushAll: UIO[Unit] =
      queue.takeUpTo(config.maxBatch).flatMap { events =>
        val lost = dropped.getAndSet(0)
        if events.isEmpty && lost == 0 then ZIO.unit
        else
          val batch = EventBatch(
            config.service,
            events.collect { case Left(e) => e }.toList,
            events.collect { case Right(e) => e }.toList,
            lost
          )
          sink.send(config.project, config.environment, batch).catchAll(e =>
            ZIO.succeed(dropped.addAndGet(events.size + lost)) *> ZIO.logWarning(s"Cannot send ${events.size} analytics events: ${e.getMessage}")
          ) *> ZIO.when(events.size == config.maxBatch)(flushAll).unit
      }
