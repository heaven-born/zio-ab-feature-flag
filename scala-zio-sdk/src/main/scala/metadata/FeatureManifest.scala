package org.bvakulenko.zio.abff
package metadata

import schema.FeatureSchemas

import zio.json.{DecoderOps, EncoderOps}
import zio.{Task, ZIO}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** The descriptions of a project's features (FeatureSchemas.descriptions): what the flag server needs to show them
  * in the UI and check their flags. Written as JSON files to commit (one per feature), published to an environment
  * with MetadataClient, before or after the code that uses the features is deployed. */
final case class FeatureManifest(project: ProjectName, features: List[FeatureDescription]):

  /** The named features only, or all of them when no name is given; an unknown name is an error. */
  def select(names: Seq[String]): Either[String, FeatureManifest] =
    if names.isEmpty then Right(this)
    else
      val unknown = names.filterNot(n => features.exists(_.feature.value == n))
      if unknown.nonEmpty then
        Left(s"$project has no feature ${unknown.mkString(", ")} (it has ${features.map(_.feature).mkString(", ")})")
      else Right(copy(features = features.filter(f => names.contains(f.feature.value))))

object FeatureManifest:

  def of[F[_, _], C](project: ProjectName, schemas: FeatureSchemas[F, C]): FeatureManifest =
    FeatureManifest(project, schemas.descriptions)

  /** Where the description of a feature is written: `directory/project/Feature.json`. */
  def file(directory: Path, project: ProjectName, feature: FeatureName): Path = directory.resolve(project.value).resolve(s"$feature.json")

  /** Writes a file per feature of the manifest. `complete`: the manifest has all the project's features, so files of
    * features it does not have (removed from the code) are deleted. The files written and deleted. */
  def write(manifest: FeatureManifest, directory: Path, complete: Boolean): Task[(List[Path], List[Path])] =
    ZIO.attemptBlocking {
      val dir = directory.resolve(manifest.project.value)
      Files.createDirectories(dir)
      val written = manifest.features.map { feature =>
        val path = file(directory, manifest.project, feature.feature)
        Files.writeString(path, feature.toJsonPretty + "\n", StandardCharsets.UTF_8)
        path
      }
      val stale =
        if !complete then Nil
        else jsonFiles(dir).filterNot(written.contains)
      stale.foreach(Files.delete)
      (written, stale)
    }

  /** The project's features from the files written by `write`. */
  def read(directory: Path, project: ProjectName): Task[FeatureManifest] =
    ZIO.attemptBlocking {
      val dir = directory.resolve(project.value)
      if !Files.isDirectory(dir) then throw IllegalArgumentException(s"No feature descriptions of $project in $dir")
      val features = jsonFiles(dir).map { path =>
        Files.readString(path, StandardCharsets.UTF_8).fromJson[FeatureDescription] match
          case Right(feature) => feature
          case Left(error)    => throw IllegalArgumentException(s"$path: $error")
      }
      FeatureManifest(project, features.sortBy(_.feature))
    }

  private def jsonFiles(dir: Path): List[Path] =
    val stream = Files.list(dir)
    try stream.iterator.asScala.filter(_.getFileName.toString.endsWith(".json")).toList.sorted
    finally stream.close()

/** The features of a project that some code declares, for the tools (the sbt tasks featuresGenerate and
  * featuresPublish, FeaturesCli): declare it as an object and name it in the build.
  * {{{
  * object ShopManifest extends ProjectManifest(ProjectName("shop")):
  *   def descriptions = FeatureSchemas[ShopFeatures, RequestInfo].descriptions
  * }}} */
abstract class ProjectManifest(val project: ProjectName):
  def descriptions: List[FeatureDescription]
  final def manifest: FeatureManifest = FeatureManifest(project, descriptions)
