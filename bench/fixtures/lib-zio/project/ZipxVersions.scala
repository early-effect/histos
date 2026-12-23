import zipx.*

object MyVersions extends ZipxVersions:
  val sbt: SbtVersion     = SbtVersion("2.1.2")
  val scala: ScalaVersion = ScalaVersion("3.10.1")

  val zio        = Lib("dev.zio", "zio", "2.1.27")
  val zioTest    = zio.mod("zio-test")
  val zioTestSbt = zio.mod("zio-test-sbt")
  val scalafmt   = Plugin("org.scalameta", "sbt-scalafmt", "2.6.2")

  def tests = library(zio, zioTest.test, zioTestSbt.test)
end MyVersions
