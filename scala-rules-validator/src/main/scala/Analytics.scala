package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}

/** A metric as an SDK declares it: what experiments can be judged by.
  *  - `unitKind`: the kind of context it is measured on (customer, account): the unit an experiment splits by, so
  *    only experiments whose rollout buckets by a field of that kind can use it;
  *  - `value`: MetricValueType: a conversion (it happened) or a number summed per unit. */
final case class MetricDescription(metric: MetricName, unitKind: KindName, value: MetricValueType) derives CanEqual

/** Which way a metric improves (set on the server, not by SDKs): a guardrail warns when an experiment moves it the
  * other way. In JSON "higher" or "lower". */
enum MetricBetter derives CanEqual:
  case Higher, Lower
  def name: String = toString.toLowerCase

object MetricBetter:
  def parse(name: String): Either[String, MetricBetter] =
    values.find(_.name == name).toRight(s"Better is higher or lower, not '$name'")
  given JsonCodec[MetricBetter] = JsonCodec.string.transformOrFail(parse, _.name)

object MetricDescription:
  given JsonCodec[MetricDescription] = DeriveJsonCodec.gen

/** The values of a metric. In JSON "conversion" (counted once per unit: did it happen after the unit saw a
  * variation), "int" or "double" (a number summed per unit). */
enum MetricValueType derives CanEqual:
  case Conversion, IntType, DoubleType
  def name: String = this match
    case Conversion => "conversion"
    case IntType    => "int"
    case DoubleType => "double"
  override def toString: String = name

object MetricValueType:
  def parse(name: String): Either[String, MetricValueType] =
    values.find(_.name == name).toRight(s"The value type is ${values.map(_.name).mkString(", ")}, not '$name'")
  given JsonCodec[MetricValueType] = JsonCodec.string.transformOrFail(parse, _.name)

/** A unit saw a variation of a feature in an experiment: an evaluation whose rule (or default rule) serves a rollout
  * marked as an experiment. `rule`: the id of that rule, or the fallthrough. `unitKey`: the value of the rollout's
  * bucketBy field, hashed by the SDK unless configured otherwise. `variant`: the key of the variation it saw.
  * `ts`: epoch milliseconds. */
final case class ExposureEvent(ts: Long, feature: FeatureName, rule: RuleRef, variant: VariantKey, unitKind: KindName, unitKey: UnitKey) derives CanEqual

object ExposureEvent:
  given JsonCodec[ExposureEvent] = DeriveJsonCodec.gen

/** A metric happened for a unit: `value` for a number, none for a conversion. `unitKey` hashed as in ExposureEvent. */
final case class MetricEvent(ts: Long, metric: MetricName, unitKind: KindName, unitKey: UnitKey, value: Option[Double] = None) derives CanEqual

object MetricEvent:
  given JsonCodec[MetricEvent] = DeriveJsonCodec.gen

/** Events an SDK sends to a project in an environment (POST .../events), batched. `service`: the app that sent them.
  * `hashedKeys`: whether its unit keys are hashed (they must be as the organization says: hashed and raw keys never
  * join). `dropped`: events the SDK dropped since its last batch (its buffer was full). */
final case class EventBatch(
  service: String,
  hashedKeys: Boolean,
  exposures: List[ExposureEvent] = Nil,
  metrics: List[MetricEvent] = Nil,
  dropped: Long = 0
) derives CanEqual

object EventBatch:
  given JsonCodec[EventBatch] = DeriveJsonCodec.gen

/** The metric descriptions an SDK publishes at startup for a project in an environment (POST .../metrics). */
final case class MetricPublication(metrics: List[MetricDescription]) derives CanEqual

object MetricPublication:
  given JsonCodec[MetricPublication] = DeriveJsonCodec.gen
