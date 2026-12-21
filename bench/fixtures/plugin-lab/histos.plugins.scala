import histos.*
import histos.plugin.*

object plugins extends HistosPlugins:
  val plugin = module("plugin", Jvm)(scala"3.10.1")
    .pluginLibrary
    .libraryDependencies(dep"dev.zio::zio:2.1.27")
  def sources = PluginCatalog(PluginSources.module(plugin))
end plugins
