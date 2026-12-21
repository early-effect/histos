import histos.*
import histos.plugin.*

object plugins extends HistosPlugins:
  val lab = module("lab", Jvm)(scala"3.10.1")
    .libraryDependencies(dep"dev.zio::zio:2.1.27")
    .pluginLibrary
  def sources = PluginCatalog(PluginSources.module(lab))
end plugins
