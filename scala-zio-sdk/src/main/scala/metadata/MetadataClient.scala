package org.bvakulenko.zio.abff
package metadata

import zio.json.{DecoderOps, DeriveJsonCodec, EncoderOps, JsonCodec}
import zio.{Duration, IO, Scope, Task, ZIO}

import java.net.{URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets

/** The flag server refused a request (an unknown environment, a publication in fail mode of features it has
  * described otherwise...), or answered something else than expected. */
final case class MetadataRequestFailed(status: Int, errors: List[String])
    extends RuntimeException(s"Flag server answered $status: ${errors.mkString("; ")}")

/** What the server has for the features of a project: the features whose descriptions do not fit the code (with
  * why), and the features it does not have (not published: they serve their fallbacks). */
final case class Compatibility(problems: List[String], unpublished: List[FeatureName]):
  def compatible: Boolean = problems.isEmpty

/** The server has descriptions of features that the code cannot serve the flags of. */
final case class IncompatibleFeatures(project: ProjectName, environment: EnvironmentName, problems: List[String])
    extends RuntimeException(
      s"The flag server's features of $project in $environment do not fit the code:\n  - ${problems.mkString("\n  - ")}\n" +
        "Publish the features of this version of the code (sbt featuresPublish, or MetadataClient.publish)"
    )

/** The feature metadata of projects on the flag server: what the sbt tasks use, for code that automates it. */
final class MetadataClient private[abff] (baseUrl: String, client: HttpClient, timeout: Duration):

  private final case class ServerErrors(errors: List[String])
  private given JsonCodec[ServerErrors] = DeriveJsonCodec.gen

  /** The features of the project in the environment, as published (and still in the code). */
  def fetch(project: ProjectName, environment: EnvironmentName): Task[List[FeatureDescription]] =
    send(request(project, environment).GET()).flatMap(body =>
      ZIO.fromEither(body.fromJson[List[FeatureDescription]]).mapError(e => MetadataRequestFailed(200, List(s"bad metadata: $e")))
    )

  /** Publishes the features of the manifest to the environment. See PublishMode; `prune` marks the project's
    * features that the manifest does not have as removed from the code (for a manifest of all of them). */
  def publish(environment: EnvironmentName, manifest: FeatureManifest, mode: PublishMode = PublishMode.Fail, prune: Boolean = false): Task[PublishResult] =
    val body = Publication(manifest.features, mode, prune).toJson
    send(request(manifest.project, environment).header("Content-Type", "application/json").POST(HttpRequest.BodyPublishers.ofString(body)))
      .flatMap(text =>
        ZIO.fromEither(text.fromJson[PublishResult]).mapError(e => MetadataRequestFailed(200, List(s"bad result: $e")))
      )

  /** Whether the server's features of the project fit the code's descriptions (see FeatureCompatibility). */
  def check(project: ProjectName, environment: EnvironmentName, descriptions: List[FeatureDescription]): Task[Compatibility] =
    fetch(project, environment).map { server =>
      val (problems, unpublished) = FeatureCompatibility.check(descriptions, server)
      Compatibility(problems, unpublished)
    }

  private def encode(value: String): String = URLEncoder.encode(value, StandardCharsets.UTF_8).replace("+", "%20")

  private def request(project: ProjectName, environment: EnvironmentName): HttpRequest.Builder =
    HttpRequest
      .newBuilder(URI.create(s"$baseUrl/api/projects/${encode(project.value)}/environments/${encode(environment.value)}/metadata"))
      .timeout(java.time.Duration.ofMillis(timeout.toMillis))

  private def send(builder: HttpRequest.Builder): Task[String] =
    ZIO
      .fromCompletableFuture(client.sendAsync(builder.build(), HttpResponse.BodyHandlers.ofString()))
      .flatMap { response =>
        if response.statusCode == 200 then ZIO.succeed(response.body)
        else
          val errors = response.body.fromJson[ServerErrors].map(_.errors).getOrElse(List(response.body))
          ZIO.fail(MetadataRequestFailed(response.statusCode, errors))
      }

object MetadataClient:

  /** A client of the flag server at `baseUrl` (e.g. http://localhost:8080), closed with the scope. */
  def scoped(baseUrl: String, timeout: Duration = Duration.fromSeconds(10)): ZIO[Scope, Nothing, MetadataClient] =
    ZIO
      .fromAutoCloseable(ZIO.succeed(HttpClient.newBuilder().connectTimeout(java.time.Duration.ofMillis(timeout.toMillis)).build()))
      .map(MetadataClient(baseUrl.stripSuffix("/"), _, timeout))
