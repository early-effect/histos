MyVersions.settings

organization := "rocks.earlyeffect"
version      := "0.0.1-SNAPSHOT"
scalaVersion := (MyVersions.scala: String)

publish / skip  := true
publishArtifact := false

lazy val echo = project
  .in(file("echo"))
  .settings(
    name                             := "echo",
    libraryDependencies += "dev.zio" %% "zio" % "2.1.27",
  )

lazy val app = project
  .in(file("app"))
  .settings(name := "app")

lazy val root = project
  .in(file("."))
  .aggregate(echo, app)
  .settings(
    name          := "plugin-lab",
    sourcesInBase := false,
  )
