import bench.GenPlugin
import histos.*
import histos.plugin.*
import zio.*

object build extends HistosBuild:
  def graph =
    val scala3 = scala"3.10.1"
    val zio    = dep"dev.zio::zio:2.1.27"
    val gen    = module("gen", Jvm)(scala3).libraryDependencies(zio).pluginLibrary
    val app    = module("app", Jvm)(scala3)
    Projects(gen, app)

  override def services =
    BuildServices.default
      .plugin[GenPlugin](ZLayer.succeed(GenPlugin()))
end build
