import histos.*

object build extends HistosBuild:
  def graph =
    val scala3     = scala"3.10.1"
    val zio        = dep"dev.zio::zio:2.1.27"
    val zioTest    = dep"dev.zio::zio-test:2.1.27"
    val zioTestSbt = dep"dev.zio::zio-test-sbt:2.1.27"
    val lib        = module("lib", Jvm)(scala3)
      .libraryDependencies(zio)
      .testDependencies(zioTest, zioTestSbt)
    Projects.organization(organization"rocks.earlyeffect")(
      ships(Ship("lib").next(0, 0, 1)(lib)),
      lib,
    )
