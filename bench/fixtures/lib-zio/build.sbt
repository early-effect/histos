MyVersions.settings

organization := "rocks.earlyeffect"
version      := "0.0.1-SNAPSHOT"
scalaVersion := (MyVersions.scala: String)

lazy val lib = project
  .in(file("lib"))
  .settings(
    name := "lib",
    MyVersions.tests,
    testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework"),
  )

lazy val root = project
  .in(file("."))
  .aggregate(lib)
  .settings(
    name          := "lib-zio",
    sourcesInBase := false,
  )
