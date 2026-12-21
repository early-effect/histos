organization := "rocks.earlyeffect"
version      := "0.0.1-SNAPSHOT"
scalaVersion := "3.10.1"

lazy val lib = project
  .in(file("lib"))
  .settings(
    name := "lib",
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio"          % "2.1.27",
      "dev.zio" %% "zio-test"     % "2.1.27" % Test,
      "dev.zio" %% "zio-test-sbt" % "2.1.27" % Test,
    ),
    testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework"),
  )

lazy val root = project
  .in(file("."))
  .aggregate(lib)
  .settings(
    name          := "lib-zio",
    sourcesInBase := false,
  )
