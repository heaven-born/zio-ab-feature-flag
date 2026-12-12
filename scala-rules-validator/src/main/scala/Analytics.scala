package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}

/** A metric as an SDK declares it: what experiments can be judged by.
  *  - `unitKind`: the kind of context it is measured on (customer, account): the unit an experiment splits by, so
  *    only experiments whose rollout buckets by a field of that kind can use it;
  *  - `value`: MetricValueType: a conversion (it happened) or a number summed per unit. */
final case class MetricDescription(metric: String, unitKind: String, value: String)

/** Which way a metric improves (set on the server, not by SDKs): a guardrail warns when an experiment moves it the
  * other way. */
object MetricBetter:
  val Higher = "higher"
  val Lower = "lower"
  val all: List[String] = List(Higher, Lower)

object MetricDescription:
  given JsonCodec[MetricDescription] = DeriveJsonCodec.gen

object MetricValueType:
  /** Counted once per unit: did it happen after the unit saw a variation. */
  val Conversion = "conversion"
  val IntType = "int"
  val DoubleType = "double"
  val all: List[String] = List(Conversion, IntType, DoubleType)

/** A unit saw a variation of a feature in an experiment: an evaluation whose rule (or default rule) serves a rollout
  * marked as an experiment. `rule`: the id of that rule, or the fallthrough. `unitKey`: the value of the rollout's
  * bucketBy field, hashed by the SDK unless configured otherwise. `variant`: the key of the variation it saw.
  * `ts`: epoch milliseconds. */
final case class ExposureEvent(ts: Long, feature: FeatureName, rule: RuleRef, variant: VariantKey, unitKind: String, unitKey: String)

object ExposureEvent:
  given JsonCodec[ExposureEvent] = DeriveJsonCodec.gen

/** A metric happened for a unit: `value` for a number, none for a conversion. `unitKey` hashed as in ExposureEvent. */
final case class MetricEvent(ts: Long, metric: String, unitKind: String, unitKey: String, value: Option[Double] = None)

object MetricEvent:
  given JsonCodec[MetricEvent] = DeriveJsonCodec.gen

/** Events an SDK sends to a project in an environment (POST .../events), batched. `service`: the app that sent them.
  * `dropped`: events the SDK dropped since its last batch (its buffer was full). */
final case class EventBatch(
  service: String,
  exposures: List[ExposureEvent] = Nil,
  metrics: List[MetricEvent] = Nil,
  dropped: Long = 0
)

object EventBatch:
  given JsonCodec[EventBatch] = DeriveJsonCodec.gen

/** The metric descriptions an SDK publishes at startup for a project in an environment (POST .../metrics). */
final case class MetricPublication(metrics: List[MetricDescription])

object MetricPublication:
  given JsonCodec[MetricPublication] = DeriveJsonCodec.gen
