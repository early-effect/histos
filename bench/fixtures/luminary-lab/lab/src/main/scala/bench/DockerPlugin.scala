package bench

import histos.plugin.*

import zio.{Scope, ZIO}

final case class DockerPlugin() extends HistosPlugin:
  val id: PluginId = PluginId("bench.docker")
  def contribute: Contribution =
    Contribution(
      List(
        DeclaredTask(
          TaskName("image"),
          Seal.Open,
          Set(Need.Docker),
          Nil,
          Nil,
          Nil,
        )
      ),
      List(CommandSpec(CommandName("image"), Nil, TaskName("image"), PluginDetail("Ask Docker for its version"))),
      Nil,
    )
  def run(request: RunRequest): ZIO[Scope & PluginScopes, PluginRunError, PluginOutput] =
    Program
      .run(List("docker", "version", "--format", "{{.Server.Version}}"), request.repo, request.events)
      .flatMap: code =>
        if code == 0 then ZIO.succeed(PluginOutput("docker", Nil))
        else ZIO.fail(PluginRunError.Failed(PluginDetail("docker version failed")))
end DockerPlugin
