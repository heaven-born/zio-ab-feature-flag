package org.bvakulenko.zio.abff
package tools

import metadata.{FeatureManifest, MetadataClient, MetadataRequestFailed, ProjectManifest}

import zio.{Console, ExitCode, Task, ZIO, ZIOAppArgs, ZIOAppDefault}

import java.nio.file.{Path, Paths}

/** The command line behind the sbt tasks featuresGenerate and featuresPublish, run in the classpath of the code that declares the features:
  * {{{
  * generate <manifest object> <directory> [Feature ...]
  * publish  <manifest object> <directory> <environment> [--override] [--prune] [Feature ...]
  * }}}
  *  - `manifest object`: the ProjectManifest object (its fully qualified name);
  *  - generate writes `directory/project/Feature.json` for the named features, or for all of them (then deleting the
  *    files of features the code no longer has);
  *  - publish sends those files (all, or the named ones) to the environment. A feature the server has described
  *    otherwise fails the publication, unless `--override`. `--prune` (with all features only) marks the project's
  *    features without a file as removed from the code.
  * The flag server is at FLAGS_URL (http://localhost:8080 by default). */
object FeaturesCli extends ZIOAppDefault:

  private val flagServer = sys.env.getOrElse("FLAGS_URL", "http://localhost:8080")

  private final case class Usage(message: String) extends RuntimeException(message)

  /** A failure is printed (without a stack trace) and exits with 1, so that sbt and CI fail. */
  def run: ZIO[ZIOAppArgs, Any, Unit] =
    getArgs.flatMap(args => command(args.toList)).catchAll { e =>
      val message = e match
        case e: Usage                 => e.message
        case e: MetadataRequestFailed => s"Refused by $flagServer (${e.status}):\n  - ${e.errors.mkString("\n  - ")}"
        case e: Throwable             => String.valueOf(e.getMessage)
      Console.printLineError(message).orDie *> exit(ExitCode.failure)
    }

  private def command(args: List[String]): Task[Unit] = args match
    case "generate" :: manifest :: directory :: names => generate(load(manifest), Paths.get(directory), names)
    case "publish" :: manifest :: directory :: environment :: rest if !environment.startsWith("--") =>
      val (options, names) = rest.partition(_.startsWith("--"))
      val unknown = options.filterNot(Set("--override", "--prune"))
      if unknown.nonEmpty then ZIO.fail(Usage(s"Unknown options ${unknown.mkString(", ")}: --override, --prune"))
      else
        ZIO.fromEither(EnvironmentName.parse(environment)).mapError(Usage(_)).flatMap(env =>
          publish(load(manifest), Paths.get(directory), env, names, options.contains("--override"), options.contains("--prune"))
        )
    case _ =>
      ZIO.fail(Usage(
        """Usage:
          |  generate <manifest object> <directory> [Feature ...]
          |  publish  <manifest object> <directory> <environment> [--override] [--prune] [Feature ...]""".stripMargin
      ))

  private def load(name: String): ProjectManifest =
    try Class.forName(s"$name$$").getField("MODULE$").get(null).asInstanceOf[ProjectManifest]
    catch
      case _: ClassNotFoundException => throw Usage(s"No object $name: name the ProjectManifest object")
      case _: ClassCastException     => throw Usage(s"$name is not a ProjectManifest")

  private def generate(declared: ProjectManifest, directory: Path, names: List[String]): Task[Unit] =
    for
      manifest <- ZIO.fromEither(declared.manifest.select(names)).mapError(Usage(_))
      (written, deleted) <- FeatureManifest.write(manifest, directory, complete = names.isEmpty)
      _ <- ZIO.foreachDiscard(written)(p => Console.printLine(s"Wrote $p"))
      _ <- ZIO.foreachDiscard(deleted)(p => Console.printLine(s"Deleted $p (no longer in the code)"))
    yield ()

  private def publish(
    declared: ProjectManifest,
    directory: Path,
    environment: EnvironmentName,
    names: List[String],
    overriding: Boolean,
    prune: Boolean
  ): Task[Unit] =
    for
      _ <- ZIO.when(prune && names.nonEmpty)(ZIO.fail(Usage("--prune publishes all the features: name none")))
      files <- FeatureManifest.read(directory, declared.project)
      manifest <- ZIO.fromEither(files.select(names)).mapError(Usage(_))
      stale = manifest.features.filterNot(f => declared.descriptions.contains(f)).map(_.feature) ++
                (if names.isEmpty then declared.descriptions.map(_.feature).filterNot(n => files.features.exists(_.feature == n)) else Nil)
      _ <- ZIO.when(stale.nonEmpty)(
             Console.printLine(s"Warning: the files differ from the code for ${stale.distinct.mkString(", ")}: run featuresGenerate to update them")
           )
      mode = if overriding then PublishMode.Override else PublishMode.Fail
      result <- ZIO.scoped(MetadataClient.scoped(flagServer).flatMap(_.publish(environment, manifest, mode, prune)))
      _ <- Console.printLine(s"Published ${declared.project} to $environment at $flagServer")
      _ <- ZIO.foreachDiscard(List(
             "created" -> result.created,
             "updated" -> result.updated,
             "unchanged" -> result.unchanged,
             "marked removed from the code" -> result.removed
           ).filter(_._2.nonEmpty)) { (what, features) => Console.printLine(s"  $what: ${features.mkString(", ")}") }
      _ <- ZIO.when(result.problems.nonEmpty)(
             Console.printLine(s"  flags that no longer fit (fix them in the UI):\n    - ${result.problems.mkString("\n    - ")}")
           )
    yield ()
