package org.bvakulenko.abff.backend

import zio.json.{DecoderOps, JsonDecoder}
import zio.{Duration, Schedule, Task, ZIO, ZLayer}

import java.net.{URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets

final case class ClickHouseConfig(url: String, database: String, user: String, password: String) derives CanEqual

object ClickHouseConfig:
  def fromEnv: ClickHouseConfig =
    ClickHouseConfig(
      sys.env.getOrElse("CLICKHOUSE_URL", "http://localhost:8123"),
      sys.env.getOrElse("CLICKHOUSE_DB", "abff"),
      sys.env.getOrElse("CLICKHOUSE_USER", "abff"),
      sys.env.getOrElse("CLICKHOUSE_PASSWORD", "abff")
    )

/** ClickHouse over its HTTP interface: the exposures and metric events of experiments (docker-compose.yml). */
final class ClickHouse(config: ClickHouseConfig, client: HttpClient):

  private def encode(value: String) = URLEncoder.encode(value, StandardCharsets.UTF_8)

  /** Runs a statement. `params`: query parameters, referenced in it as {name:Type}, never spliced into the SQL. */
  private def run(sql: String, body: Option[String], params: Map[String, String]): Task[String] =
    val query = (Map(
      "database" -> config.database,
      "output_format_json_quote_64bit_integers" -> "0"
    ) ++ params.map((k, v) => s"param_$k" -> v)).map((k, v) => s"$k=${encode(v)}").mkString("&")
    val text = body.fold(sql)(rows => s"$sql\n$rows")
    val request = HttpRequest
      .newBuilder(URI.create(s"${config.url.stripSuffix("/")}/?$query"))
      .header("X-ClickHouse-User", config.user)
      .header("X-ClickHouse-Key", config.password)
      .timeout(java.time.Duration.ofSeconds(30))
      .POST(HttpRequest.BodyPublishers.ofString(text))
      .build()
    ZIO.fromCompletableFuture(client.sendAsync(request, HttpResponse.BodyHandlers.ofString())).flatMap { response =>
      if response.statusCode == 200 then ZIO.succeed(response.body)
      else ZIO.fail(RuntimeException(s"ClickHouse answered ${response.statusCode}: ${response.body.take(500)}"))
    }

  def execute(sql: String): Task[Unit] = run(sql, None, Map.empty).unit

  /** Inserts rows given as JSON objects (one per line), by column name. */
  def insert(table: String, rows: Seq[String]): Task[Unit] =
    ZIO.when(rows.nonEmpty)(run(s"INSERT INTO $table FORMAT JSONEachRow", Some(rows.mkString("\n")), Map.empty)).unit

  /** The rows of a query, decoded from JSONEachRow (the query must not have a FORMAT). */
  def query[A: JsonDecoder](sql: String, params: Map[String, String] = Map.empty): Task[List[A]] =
    run(s"$sql\nFORMAT JSONEachRow", None, params).flatMap { body =>
      ZIO.foreach(body.linesIterator.filter(_.nonEmpty).toList)(line =>
        ZIO.fromEither(line.fromJson[A]).mapError(e => RuntimeException(s"Unexpected ClickHouse row ($e): $line"))
      )
    }

object ClickHouse:

  /** The tables, created when missing, then brought up to date. Partitioned by month; sorted so that the rows of a
    * unit are together, for the per-unit aggregation of experiment results.
    * Exposures name the variation by its key (`variant`). `variation` is its index, from before variations had keys:
    * the rows of then read it as their variant, the key their variation was given ("0", "1"...). */
  private val schema = List(
    """CREATE TABLE IF NOT EXISTS exposures (
      |  ts          DateTime64(3, 'UTC'),
      |  received_at DateTime64(3, 'UTC') DEFAULT now64(3),
      |  project     LowCardinality(String),
      |  environment LowCardinality(String),
      |  service     LowCardinality(String),
      |  feature     LowCardinality(String),
      |  rule        LowCardinality(String),
      |  variation   UInt16 DEFAULT 0,
      |  variant     LowCardinality(String) DEFAULT toString(variation),
      |  unit_kind   LowCardinality(String),
      |  unit_key    String
      |) ENGINE = MergeTree
      |PARTITION BY toYYYYMM(ts)
      |ORDER BY (project, environment, feature, rule, unit_kind, unit_key, ts)""".stripMargin,
    """CREATE TABLE IF NOT EXISTS metric_events (
      |  ts          DateTime64(3, 'UTC'),
      |  received_at DateTime64(3, 'UTC') DEFAULT now64(3),
      |  project     LowCardinality(String),
      |  environment LowCardinality(String),
      |  service     LowCardinality(String),
      |  metric      LowCardinality(String),
      |  unit_kind   LowCardinality(String),
      |  unit_key    String,
      |  value       Float64
      |) ENGINE = MergeTree
      |PARTITION BY toYYYYMM(ts)
      |ORDER BY (project, environment, metric, unit_kind, unit_key, ts)""".stripMargin,
    // Tables from before variation keys
    "ALTER TABLE exposures ADD COLUMN IF NOT EXISTS variant LowCardinality(String) DEFAULT toString(variation) AFTER variation"
  )

  /** The client, with the tables created. Retries while ClickHouse starts. */
  val layer: ZLayer[ClickHouseConfig, Throwable, ClickHouse] =
    ZLayer.scoped {
      for
        config <- ZIO.service[ClickHouseConfig]
        client <- ZIO.fromAutoCloseable(ZIO.succeed(HttpClient.newBuilder().connectTimeout(java.time.Duration.ofSeconds(5)).build()))
        clickHouse = ClickHouse(config, client)
        _ <- ZIO.foreachDiscard(schema)(clickHouse.execute)
               .tapError(e => ZIO.logWarning(s"Cannot create the ClickHouse tables (${e.getMessage}), retrying"))
               .retry(Schedule.spaced(Duration.fromSeconds(2)) && Schedule.recurs(30))
        _ <- ZIO.logInfo(s"ClickHouse at ${config.url}, database ${config.database}")
      yield clickHouse
    }
