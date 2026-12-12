ThisBuild / scalaVersion := "3.10.1"
ThisBuild / organization := "org.bvakulenko"

val zioVersion = "2.1.27"
val zioJsonVersion = "1.1.0"
val zioSchemaVersion = "1.9.2"
val ironVersion = "3.4.1"

val zioTest = Seq(
  libraryDependencies ++= Seq(
    "dev.zio" %% "zio-test" % zioVersion % Test,
    "dev.zio" %% "zio-test-sbt" % zioVersion % Test
  ),
  testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")
)

/** Feature metadata, from the sbt shell of the sbt project that declares the features (see FeaturesCli in scala-zio-sdk):
  *  - featuresGenerate [Feature ...]: writes the descriptions of all its features, or of the named ones, as JSON
  *    files to commit, in featuresDirectory/<project>/<Feature>.json;
  *  - featuresPublish <environment> [--override] [--prune] [Feature ...]: publishes those files (all, or the named
  *    ones) to the flag server at FLAGS_URL. A feature the server has described otherwise fails it, unless --override.
  * An sbt project gets them with `.settings(featureTasks("the.ProjectManifest.object"))`. */
val featuresManifest = settingKey[String]("The ProjectManifest object: the features the code declares, and their project")
val featuresDirectory = settingKey[File]("Where featuresGenerate writes the descriptions of the features")
val featuresGenerate = inputKey[Unit]("Writes the descriptions of all features, or of the named ones, as JSON: [Feature ...]")
val featuresPublish = inputKey[Unit]("Publishes the descriptions of the features: <environment> [--override] [--prune] [Feature ...]")

def featureTasks(manifest: String): Seq[Setting[?]] = Seq(
  featuresManifest := manifest,
  featuresDirectory := baseDirectory.value / "features",
  featuresGenerate := Def.inputTaskDyn {
    val args = Def.spaceDelimited("[Feature ...]").parsed
    val command = ("generate" +: featuresManifest.value +: featuresDirectory.value.getPath +: args).mkString(" ")
    (Compile / runMain).toTask(s" org.bvakulenko.zio.abff.tools.FeaturesCli $command")
  }.evaluated,
  featuresPublish := Def.inputTaskDyn {
    val args = Def.spaceDelimited("<environment> [--override] [--prune] [Feature ...]").parsed
    val command = ("publish" +: featuresManifest.value +: featuresDirectory.value.getPath +: args).mkString(" ")
    (Compile / runMain).toTask(s" org.bvakulenko.zio.abff.tools.FeaturesCli $command")
  }.evaluated
)

lazy val root = (project in file("."))
  .aggregate(rulesValidator, zioSdk, zioSdkExample, backend)
  .settings(
    name := "zio-ab-feature-flag",
    publish / skip := true
  )

/** Server side: the rule language, feature descriptions (JSON) and the rule TypeChecker, to check rules from a UI.
  * No ZIO runtime, ASM or macros. */
lazy val rulesValidator = (project in file("scala-rules-validator"))
  .settings(
    name := "scala-rules-validator",
    // The model and the server compare only what can be equal: a KindName with a String, or a MetricName with a
    // KindName, does not compile (opaque types are Strings underneath)
    scalacOptions += "-language:strictEquality",
    idePackagePrefix := Some("org.bvakulenko.abff.rules"),
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio-json" % zioJsonVersion,
      // Refined types: the constraints of a value in its type (Weight = Int :| Interval.Closed[0, 100000])
      "io.github.iltotore" %% "iron" % ironVersion,
      "io.github.iltotore" %% "iron-zio-json" % ironVersion
    ),
    zioTest
  )

/** Client side: typed features and variations, `variation`, contexts and compiled flags. Checks rules with scala-rules-validator. */
lazy val zioSdk = (project in file("scala-zio-sdk"))
  .dependsOn(rulesValidator)
  .settings(
    name := "scala-zio-sdk",
    idePackagePrefix := Some("org.bvakulenko.zio.abff"),
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio" % zioVersion,
      "org.ow2.asm" % "asm" % "9.11.1"
    ),
    zioTest
  )

/** A runnable ZIO app using the SDK. Kept out of scala-zio-sdk: code that expands the SDK's macros
  * belongs to another module than the macros (IntelliJ's compile server hangs otherwise). */
lazy val zioSdkExample = (project in file("scala-zio-sdk-example"))
  .dependsOn(zioSdk)
  .settings(
    name := "scala-zio-sdk-example",
    idePackagePrefix := Some("org.bvakulenko.zio.abff.example"),
    publish / skip := true,
    run / fork := true,
    run / connectInput := true,
    // The health endpoints of LiveMain (readiness: FlagsReady)
    libraryDependencies += "dev.zio" %% "zio-http" % "3.12.0",
    featureTasks("org.bvakulenko.zio.abff.example.ShopManifest")
  )

/** The flag server for the UI (frontend/) and the SDKs: feature metadata published by the sbt tasks (or code), flags
  * edited in the UI and checked with scala-rules-validator, stored in Postgres (docker-compose.yml, schema by the
  * Flyway migrations in backend/src/main/resources/db/migration) and streamed to SDKs (SSE).
  * Run with: sbt backend/run */
lazy val backend = (project in file("backend"))
  .dependsOn(rulesValidator)
  .settings(
    name := "abff-backend",
    scalacOptions += "-language:strictEquality",
    idePackagePrefix := Some("org.bvakulenko.abff.backend"),
    publish / skip := true,
    run / fork := true,
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio" % zioVersion,
      "dev.zio" %% "zio-http" % "3.12.0",
      "org.postgresql" % "postgresql" % "42.7.15",
      "com.zaxxer" % "HikariCP" % "7.1.0",
      "org.flywaydb" % "flyway-core" % "13.14.0",
      "org.flywaydb" % "flyway-database-postgresql" % "13.14.0"
    )
  )
