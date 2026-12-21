ThisBuild / organization := "rocks.earlyeffect"
ThisBuild / version      := "0.0.1-SNAPSHOT"
ThisBuild / scalaVersion := "3.10.1"

lazy val lab = project
  .in(file("lab"))
  .settings(
    name                             := "lab",
    libraryDependencies += "dev.zio" %% "zio" % "2.1.27",
    excludeFilter                    := "*Plugin.scala",
  )

lazy val core = project
  .in(file("core"))
  .settings(
    name               := "core",
    crossScalaVersions := Seq("2.13.18", "3.10.1"),
    scalacOptions ++= {
      if (scalaVersion.value.startsWith("2.13")) Seq("-Xsource:3") else Nil
    },
  )

lazy val app = project
  .in(file("app"))
  .dependsOn(core)
  .settings(
    name := "app",
    Compile / sourceGenerators += Def.task {
      val out = (Compile / sourceManaged).value / "BuildInfo.scala"
      IO.write(out, "package bench\n\nobject BuildInfo:\n  def version: String = \"0.0.1-SNAPSHOT\"\n")
      Seq(out)
    }.taskValue,
  )

lazy val root = project
  .in(file("."))
  .aggregate(lab, core, app)
  .settings(
    name          := "luminary-lab",
    sourcesInBase := false,
  )
