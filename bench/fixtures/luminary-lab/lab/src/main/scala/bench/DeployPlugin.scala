package bench

import histos.plugin.*

import java.nio.file.Files

import zio.{Scope, ZIO}

final case class DeployPlugin() extends HistosPlugin:
  val id: PluginId = PluginId("bench.deploy")
  def contribute: Contribution =
    Contribution(
      List(
        DeclaredTask(
          TaskName("deploy"),
          Seal.Open,
          Set.empty,
          Nil,
          List(DeclaredOutput.File(OutputName("stamp"), RepoPath("target/deploy/stamp"))),
          Nil,
        )
      ),
      List(CommandSpec(CommandName("deploy"), Nil, TaskName("deploy"), PluginDetail("Write the deploy stamp"))),
      Nil,
    )
  def run(request: RunRequest): ZIO[Scope & PluginScopes, PluginRunError, PluginOutput] =
    request.file(OutputName("stamp")) match
      case Left(error) => ZIO.fail(error)
      case Right(path) =>
        ZIO
          .attemptBlocking {
            Files.createDirectories(path.getParent)
            Files.writeString(path, "deployed\n")
          }
          .mapError(_ => PluginRunError.Failed(PluginDetail("could not write the deploy stamp")))
          .as(PluginOutput("deployed", List(WrittenFile(OutputName("stamp"), RepoPath("target/deploy/stamp")))))
end DeployPlugin
