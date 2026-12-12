package org.bvakulenko.zio.abff

import scala.annotation.implicitNotFound

/** A metric measured on units of type U with values of type V: what experiments are judged by.
  *  - U is a context type with a key attribute (see Key): the unit an experiment splits by. A metric event is about
  *    one unit, identified by its key; it counts for an experiment whose rollout buckets by that kind;
  *  - V is Unit for a conversion (it happened), Int or Double for a number summed per unit (revenue, items).
  * A metric family is an enum whose cases are metrics:
  * {{{
  * enum ShopMetrics[U, V](using ContextKind[U, ?], MetricValue[V]) extends Metric[U, V]:
  *   case CheckoutCompleted extends ShopMetrics[Customer, Unit]
  *   case Revenue           extends ShopMetrics[Customer, Double]
  * object ShopMetrics:
  *   given MetricFamily[ShopMetrics] = MetricFamily(values)
  * }}}
  * Metrics are sent with Metrics.track; they know nothing of features: the server joins them with the exposures of
  * an experiment by unit. */
abstract class Metric[U, V](using val unitKind: ContextKind[U, ?], val valueType: MetricValue[V]):

  /** The name of the metric: its case's name. */
  def name: String = toString

  /** The key of a unit: what joins its metric events with its exposures. */
  private[abff] def keyOf(unit: U): String =
    unitKind.keyName match
      case Some(key) => String.valueOf(unitKind.fields(key).function(unit))
      case None      => throw IllegalStateException(s"Metric $name: kind '${unitKind.kind}' has no key attribute")

  def description: MetricDescription = MetricDescription(MetricName(name), KindName(unitKind.kind), valueType.name)

/** The types metric values may have: Unit (a conversion), Int and Double (numbers summed per unit). */
@implicitNotFound("A metric's values are Unit (a conversion), Int or Double, not ${V}")
trait MetricValue[V]:
  /** MetricValueType of the descriptions. */
  def name: MetricValueType
  /** What an event carries: none for a conversion. */
  def toNumber(value: V): Option[Double]

object MetricValue:

  given MetricValue[Unit] with
    def name = MetricValueType.Conversion
    def toNumber(value: Unit): Option[Double] = None

  given MetricValue[Int] with
    def name = MetricValueType.IntType
    def toNumber(value: Int): Option[Double] = Some(value.toDouble)

  given MetricValue[Double] with
    def name = MetricValueType.DoubleType
    def toNumber(value: Double): Option[Double] = Some(value)

/** The metric family M (an enum of Metrics): its metrics, published to the server so the UI offers them to experiments.
  * Give it with `given MetricFamily[MyMetrics] = MetricFamily(values)` in the enum's companion. */
final class MetricFamily[M[U, V] <: Metric[U, V]] private (val metrics: List[Metric[?, ?]]):
  def descriptions: List[MetricDescription] = metrics.map(_.description)

object MetricFamily:

  /** Fails if two metrics have one name, or a metric's kind has no key attribute (nothing to identify a unit by). */
  def apply[M[U, V] <: Metric[U, V]](metrics: Seq[Metric[?, ?]]): MetricFamily[M] =
    val all = metrics.toList
    all.foreach(m => MetricName.parse(m.name).left.foreach(e => throw IllegalArgumentException(e)))
    val duplicates = all.groupBy(_.name).collect { case (name, ms) if ms.size > 1 => name }
    require(duplicates.isEmpty, s"Several metrics named ${duplicates.mkString(", ")}")
    all.filter(_.unitKind.keyName.isEmpty).foreach { m =>
      throw IllegalArgumentException(s"Metric ${m.name}: its units, of kind '${m.unitKind.kind}', have no key attribute")
    }
    new MetricFamily[M](all)
