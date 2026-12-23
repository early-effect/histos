import bench.EchoPlugin
import histos.*
import histos.plugin.*
import zio.*

object build extends HistosBuild:
  def graph =
    val scala3 = scala"3.10.1"
    val zio    = dep"dev.zio::zio:2.1.27"
    val echo   = module("echo", Jvm)(scala3).libraryDependencies(zio)
    val plugin = module("plugin", Jvm)(scala3).dependsOn(echo).pluginLibrary.libraryDependencies(zio)
    val app    = module("app", Jvm)(scala3)
    Projects(echo, plugin, app)

  override def services =
    BuildServices.default
      .plugin[EchoPlugin](ZLayer.succeed(EchoPlugin()))
end build
