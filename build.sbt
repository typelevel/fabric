// Scala versions
val scala213 = "2.13.18"

val scala3 = "3.3.8"

val scala2 = List(scala213)
val scalaVersions = scala3 :: scala2

name := "fabric"
ThisBuild / tlBaseVersion := "1.30"
ThisBuild / organization := "org.typelevel"
ThisBuild / startYear := Some(2021)
ThisBuild / licenses := Seq(License.MIT)
ThisBuild / scalaVersion := scala3
ThisBuild / javaOptions ++= Seq("-Xss50M")
ThisBuild / javacOptions ++= Seq("-source", "1.8", "-target", "1.8")
ThisBuild / crossScalaVersions := scalaVersions

// Scala Native test-interface patch versions are binary compatible — scalatest 3.2.20 / scalacheck 1.18.0
// pin older 0.5.x versions but Scala Native itself depends on 0.5.11. Downgrade the eviction error to a
// warning so the build resolves to 0.5.11.
ThisBuild / evictionErrorLevel := Level.Warn

ThisBuild / publishTo := sonatypePublishToBundle.value
ThisBuild / sonatypeProfileName := "org.typelevel"
ThisBuild / licenses := Seq(
  "MIT" -> url("https://github.com/typelevel/fabric/blob/master/LICENSE")
)
ThisBuild / sonatypeProjectHosting := Some(
  xerial.sbt.Sonatype.GitHubHosting("typelevel", "fabric", "matt@outr.com")
)
ThisBuild / homepage := Some(url("https://github.com/typelevel/fabric"))
ThisBuild / scmInfo := Some(
  ScmInfo(
    url("https://github.com/typelevel/fabric"),
    "scm:git@github.com:typelevel/fabric.git"
  )
)
ThisBuild / developers := List(tlGitHubDev("darkfrog26", "Matt Hicks"))

// Dependency versions
val collectionCompatVersion: String = "2.14.0"

val reactifyVersion: String = "4.2.0"

val scalaTestVersion: String = "3.2.20"

val scalaCheckVersion: String = "3.2.19.0"

// Parse module dependencies
val literallyVersion: String = "1.2.0"

val jacksonVersion: String = "2.21.10"

val apacheCommonsTextVersion: String = "1.15.0"

val typesafeConfigVersion: String = "1.4.9"

val jsoniterJavaVersion: String = "0.9.23"

// Benchmarks
val circeVersion: String = "0.14.17"

val uPickleVersion: String = "3.3.1"

// Documentation: versions forced over the ones mdoc brings in, which have known vulnerabilities
val undertowVersion: String = "2.4.4.Final"

val jlineVersion: String = "3.30.15"

val jsoupVersion: String = "1.24.1"

// The Scala 3 compiler brings in JLine, both through mdoc and through Scala Native's compiler plugin
val jlineOverrides: Seq[ModuleID] =
  Seq("jline-reader", "jline-terminal", "jline-terminal-jni", "jline-native").map("org.jline" % _ % jlineVersion)

lazy val root = tlCrossRootProject.aggregate(
  core.js,
  core.jvm,
  core.native,
  io.js,
  io.jvm,
  io.native,
  reactify.js,
  reactify.jvm,
  reactify.native
)

lazy val core = crossProject(JSPlatform, JVMPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .settings(
    name := "fabric-core",
    mimaPreviousArtifacts := Set.empty,
    libraryDependencies ++= Seq(
      "org.scalatest" %%% "scalatest" % scalaTestVersion % Test,
      "org.scalatestplus" %%% "scalacheck-1-18" % scalaCheckVersion % Test
    ),
    libraryDependencies ++= (
      if (scalaVersion.value.startsWith("3")) {
        Nil
      } else {
        Seq(
          "org.scala-lang.modules" %%% "scala-collection-compat" % collectionCompatVersion,
          "org.scala-lang" % "scala-reflect" % scalaVersion.value
        )
      }
    ),
    Compile / unmanagedSourceDirectories ++= {
      val major = if (scalaVersion.value.startsWith("3")) "-3" else "-2"
      List(CrossType.Pure, CrossType.Full).flatMap(
        _.sharedSrcDir(baseDirectory.value, "main").toList.map(f => file(f.getPath + major))
      )
    }
  )
  .nativeSettings(dependencyOverrides ++= jlineOverrides)

lazy val io = crossProject(JSPlatform, JVMPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .settings(
    name := "fabric-io",
    mimaPreviousArtifacts := Set.empty,
    libraryDependencies ++= Seq(
      "org.typelevel" %% "literally" % literallyVersion,
      "com.jsoniter" % "jsoniter" % jsoniterJavaVersion,
      "com.fasterxml.jackson.core" % "jackson-core" % jacksonVersion % Provided,
      "org.scalatest" %%% "scalatest" % scalaTestVersion % Test,
      "org.scalatestplus" %%% "scalacheck-1-18" % scalaCheckVersion % Test
    )
  )
  .jvmSettings(
    libraryDependencies ++= Seq(
      "org.apache.commons" % "commons-text" % apacheCommonsTextVersion % Test,
      "com.fasterxml.jackson.core" % "jackson-core" % jacksonVersion,
      "com.fasterxml.jackson.dataformat" % "jackson-dataformat-yaml" % jacksonVersion,
      "com.fasterxml.jackson.dataformat" % "jackson-dataformat-xml" % jacksonVersion,
      "com.typesafe" % "config" % typesafeConfigVersion
    )
  )
  .nativeSettings(dependencyOverrides ++= jlineOverrides)
  .dependsOn(core)

lazy val reactify = crossProject(JSPlatform, JVMPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .settings(
    name := "fabric-reactify",
    mimaPreviousArtifacts := Set.empty,
    libraryDependencies ++= Seq(
      "com.outr" %%% "reactify" % reactifyVersion,
      "org.scalatest" %%% "scalatest" % scalaTestVersion % Test,
      "org.scalatestplus" %%% "scalacheck-1-18" % scalaCheckVersion % Test
    )
  )
  .nativeSettings(dependencyOverrides ++= jlineOverrides)
  .dependsOn(core)

lazy val bench = project
  .in(file("bench"))
  .enablePlugins(JmhPlugin)
  .dependsOn(io.jvm)
  .settings(
    name := "fabric-benchmarks",
    libraryDependencies ++= Seq(
      "io.circe" %% "circe-generic" % circeVersion,
      "io.circe" %% "circe-parser" % circeVersion,
      "com.lihaoyi" %% "upickle" % uPickleVersion
    )
  )

lazy val docs = project
  .in(file("documentation"))
  .dependsOn(io.jvm)
  .enablePlugins(MdocPlugin)
  .settings(
    mdocVariables := Map("VERSION" -> version.value),
    mdocOut := file("."),
    dependencyOverrides ++= Seq(
      "io.undertow" % "undertow-core" % undertowVersion,
      "org.jsoup" % "jsoup" % jsoupVersion
    ),
    dependencyOverrides ++= jlineOverrides
  )

lazy val util = project.in(file("util"))
