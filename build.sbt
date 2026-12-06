scalaVersion := "3.10.1"

val zioVersion = "2.1.27"
val zioSchemaVersion = "1.9.2"

lazy val root = rootProject
  .settings(
    name := "zio-ab-feature-flag",
    idePackagePrefix := Some("org.bvakulenko.zio.abff"),
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio" % zioVersion,
      "dev.zio" %% "zio-schema" % zioSchemaVersion,
      "dev.zio" %% "zio-schema-derivation" % zioSchemaVersion,
      "asm" % "asm" % "3.3.1"
    )
  )
