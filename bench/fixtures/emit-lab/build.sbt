ThisBuild / organization := "rocks.earlyeffect"
ThisBuild / version      := "0.0.1-SNAPSHOT"
ThisBuild / scalaVersion := "3.10.1"

lazy val gen = project
  .in(file("gen"))
  .settings(
    name                             := "gen",
    libraryDependencies += "dev.zio" %% "zio" % "2.1.27",
  )

lazy val app = project
  .in(file("app"))
  .settings(
    name := "app",
    Compile / sourceGenerators += Def.task {
      val out = (Compile / sourceManaged).value / "Generated.scala"
      IO.write(out, "package bench\n\nobject Generated:\n  def value: Int = 1\n")
      Seq(out)
    }.taskValue,
  )

lazy val root = project
  .in(file("."))
  .aggregate(gen, app)
  .settings(
    name          := "emit-lab",
    sourcesInBase := false,
  )
