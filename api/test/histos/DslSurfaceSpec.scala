package histos

import histos.suite.HistosSpec

import zio.test.*

/** The 1.0 build DSL. A removed type fails this suite at compile time. */
object DslSurfaceSpec extends HistosSpec:
  def spec = suite("1.0 DSL")(
    test("the build DSL types a consumer compiles against are present") {
      val ship  = Ship("dsl")
      val names = List(
        classOf[HistosBuild].getName,
        classOf[ProjectGraph].getName,
        classOf[Module].getName,
        classOf[ShipDef].getName,
        classOf[ScalacFlag].getName,
        classOf[Resolver].getName,
        classOf[SemanticDbMode].getName,
        classOf[Scalafix].getName,
        classOf[MavenCredentials].getName,
        Projects.getClass.getName,
      )
      assertTrue(
        ship.name.value == "dsl",
        names == List(
          "histos.HistosBuild",
          "histos.ProjectGraph",
          "histos.Module",
          "histos.ShipDef",
          "histos.ScalacFlag",
          "histos.Resolver",
          "histos.SemanticDbMode",
          "histos.Scalafix",
          "histos.MavenCredentials",
          "histos.Projects$",
        ),
      )
    }
  )
