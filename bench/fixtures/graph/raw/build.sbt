import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*

organization         := "rocks.earlyeffect"
organizationName     := "Early Effect"
organizationHomepage := Some(uri("https://www.earlyeffect.rocks"))
version              := "0.0.1-SNAPSHOT"
scalaVersion         := "3.10.1"

publish / skip  := true
publishArtifact := false

scalacOptions ++= Seq("-deprecation", "-feature", "-Wunused:all")

lazy val core = project
  .in(file("core"))
  .settings(name := "core")

lazy val coreJs = project
  .in(file("core"))
  .enablePlugins(ScalaJSPlugin)
  .settings(name := "core-js")

lazy val service = project
  .in(file("service"))
  .dependsOn(core)
  .settings(name := "service")

lazy val app = project
  .in(file("app"))
  .dependsOn(service)
  .settings(name := "app")

lazy val web = project
  .in(file("web"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(coreJs)
  .settings(
    name                            := "web",
    scalaJSUseMainModuleInitializer := true,
    libraryDependencies ++= Seq(
      "io.github.cquiroz" % "scala-java-time_sjs1_3" % "2.7.0"  % Test,
      "dev.zio"           % "zio-test_sjs1_3"        % "2.1.27" % Test,
      "dev.zio"           % "zio-test-sbt_sjs1_3"    % "2.1.27" % Test,
    ),
    testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework"),
  )

lazy val idle = project
  .in(file("idle"))
  .settings(name := "idle")

lazy val root = project
  .in(file("."))
  .aggregate(core, coreJs, service, app, web, idle)
  .settings(
    name          := "graph",
    sourcesInBase := false,
  )
