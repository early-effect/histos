package histos

import histos.plugin.EnvName
import histos.suite.HistosSpec

import zio.test.*

object AdopterSurfaceSpec extends HistosSpec:
  private val scala3 = scala"3.10.1"
  private val core   = module("core", Jvm)(scala3)

  def spec = suite("adopter surface")(
    test("Xsource3 is -Xsource:3 on 2.13 and silent on Scala 3") {
      val flags = ScalacFlags.of(ScalacFlag.Xsource3)
      assertTrue(
        flags.argv(Some(ScalaVersion("2.13.18"))) == List("-Xsource:3"),
        flags.argv(Some(scala3)).isEmpty,
        flags.canonical == "xsource-3",
      )
    },
    test("a Maven resolver can name credential environment variables") {
      val creds = MavenCredentials(EnvName("GH_USER"), EnvName("GH_TOKEN"))
      val maven = Resolver.Maven(RepositoryUrl("https://maven.pkg.github.com/acme/lib"), Some(creds))
      assertTrue(
        maven match
          case Resolver.Maven(_, Some(found)) => found == creds
          case _                              => false
      )
    },
    test("a module records compiler plugins and SemanticDB") {
      val plugin = dep"org.wartremover::wartremover:3.2.7"
      val built  = core.compilerPlugin(plugin).semanticdb(SemanticDbMode.Off)
      val graph  = Projects(built)
      assertTrue(
        graph.map(_.projects.collect { case module: Module => (module.compilerPlugins, module.semanticdb) }) ==
          Right(List((List(plugin), SemanticDbMode.Off)))
      )
    },
    test("scalafix is a graph fact") {
      val graph = Projects.scalafix(core)
      assertTrue(graph.map(_.scalafix) == Right(Scalafix.On(ScalafixConf.Root)))
    },
  )
end AdopterSurfaceSpec
