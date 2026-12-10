ThisBuild / scalaVersion := "3.10.1"
ThisBuild / organization := "org.bvakulenko"

val zioVersion = "2.1.27"
val zioJsonVersion = "0.10.0"
val zioSchemaVersion = "1.9.2"

val zioTest = Seq(
  libraryDependencies ++= Seq(
    "dev.zio" %% "zio-test" % zioVersion % Test,
    "dev.zio" %% "zio-test-sbt" % zioVersion % Test
  ),
  testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")
)

lazy val root = (project in file("."))
  .aggregate(rulesValidator, zioSdk, zioSdkExample)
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
    publish / skip := true
  )
