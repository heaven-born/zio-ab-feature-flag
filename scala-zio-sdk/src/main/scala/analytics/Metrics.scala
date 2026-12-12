package org.bvakulenko.zio.abff
package analytics

import zio.{Tag, UIO, URLayer, ZIO, ZLayer}

/** Sends the events of the metrics of the family M (an enum of Metrics), to judge experiments by.
  * {{{
  * metrics.track(CheckoutCompleted, customer)       // a conversion
  * metrics.track(Revenue, customer, order.total)    // a value, summed per customer
  * }}}
  * The unit's type is the metric's: a metric of customers takes a Customer, so its events join the exposures of
  * experiments that split customers. Never fails nor waits (see Analytics). */
trait Metrics[M[U, V] <: Metric[U, V]]:

  /** A conversion of the unit: the metric happened for it. */
  def track[U](metric: M[U, Unit], unit: U): UIO[Unit]

  /** A value of the metric for the unit. */
  def track[U, V](metric: M[U, V], unit: U, value: V): UIO[Unit]

final class MetricsLive[M[U, V] <: Metric[U, V]](analytics: Analytics) extends Metrics[M]:

  def track[U](metric: M[U, Unit], unit: U): UIO[Unit] =
    send(metric, unit, None)

  def track[U, V](metric: M[U, V], unit: U, value: V): UIO[Unit] =
    send(metric, unit, metric.valueType.toNumber(value))

  private def send[U, V](metric: M[U, V], unit: U, value: Option[Double]): UIO[Unit] =
    ZIO.suspendSucceed(analytics.metric(MetricName(metric.name), KindName(metric.unitKind.kind), metric.keyOf(unit), value))
      .catchAllDefect(e => ZIO.logWarning(s"Metric ${metric.name} not sent: ${e.getMessage}"))

object Metrics:

  /** Publishes the family's metrics (so the UI offers them to experiments) and sends their events with Analytics. */
  def layer[M[U, V] <: Metric[U, V]](using family: MetricFamily[M], tag: Tag[Metrics[M]]): URLayer[Analytics, Metrics[M]] =
    ZLayer {
      for
        analytics <- ZIO.service[Analytics]
        _ <- analytics.publishMetrics(family.descriptions).forkDaemon
      yield MetricsLive[M](analytics): Metrics[M]
    }
