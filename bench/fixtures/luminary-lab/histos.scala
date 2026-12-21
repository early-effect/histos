import bench.{BuildInfoPlugin, DeployPlugin, DockerPlugin}
import histos.*
import histos.plugin.*
import zio.*

object build extends HistosBuild:
  def graph =
    val scala2  = scala"2.13.18"
    val scala3  = scala"3.10.1"
    val zio     = dep"dev.zio::zio:2.1.27"
    val lab     = module("lab", Jvm)(scala3).libraryDependencies(zio).pluginLibrary
    val core    = module("core", Jvm)(scala2, scala3).scalac(ScalacFlag.Xsource3)
    val app     = module("app", Jvm)(scala3).dependsOn(core)
    Projects
      .organization(organization"rocks.earlyeffect")
      .scalafix(
        ships(Ship("luminary-lab").next(0, 0, 1)(core, app)),
        lab,
        core,
        app,
      )

  override def github = Github.layer

  override def services =
    BuildServices.default
      .plugin[BuildInfoPlugin](ZLayer.succeed(BuildInfoPlugin()))
      .plugin[DockerPlugin](ZLayer.succeed(DockerPlugin()))
      .plugin[DeployPlugin](ZLayer.succeed(DeployPlugin()))
end build
