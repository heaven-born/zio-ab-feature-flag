ThisBuild / scalaVersion := "3.10.1"
ThisBuild / organization := "org.bvakulenko"

val zioVersion = "2.1.27"
val zioJsonVersion = "1.1.0"
val zioSchemaVersion = "1.9.2"

val zioTest = Seq(
  libraryDependencies ++= Seq(
    "dev.zio" %% "zio-test" % zioVersion % Test,
    "dev.zio" %% "zio-test-sbt" % zioVersion % Test
  ),
  testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")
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
    idePackagePrefix := Some("org.bvakulenko.abff.rules"),
    libraryDependencies += "dev.zio" %% "zio-json" % zioJsonVersion,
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
    run / connectInput := true
  )

/** The flag server for the UI (frontend/) and the SDKs: feature metadata published by SDKs, flags edited in the UI
  * and checked with scala-rules-validator, stored in Postgres (docker-compose.yml, schema by the Flyway migrations
  * in backend/src/main/resources/db/migration) and streamed to SDKs (SSE).
  * Run with: sbt backend/run */
lazy val backend = (project in file("backend"))
  .dependsOn(rulesValidator)
  .settings(
    name := "abff-backend",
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
