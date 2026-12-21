package bench

import histos.*
import histos.plugin.*

import java.nio.file.Files

import zio.{Scope, ZIO}

final case class BuildInfoPlugin() extends HistosPlugin:
  val id: PluginId = PluginId("bench.buildinfo")
  def contribute: Contribution =
    Contribution(
      List(
        DeclaredTask(
          TaskName("emit"),
          Seal.Hermetic,
          Set.empty,
          Nil,
          List(DeclaredOutput.Directory(OutputName("generated"), RepoPath("generated"))),
          List(TaskDep.Emit(ProjectName("app"))),
        )
      ),
      Nil,
      Nil,
    )
  def run(request: RunRequest): ZIO[Scope & PluginScopes, PluginRunError, PluginOutput] =
    request.directory(OutputName("generated")) match
      case Left(error) => ZIO.fail(error)
      case Right(path) =>
        ZIO
          .attemptBlocking {
            Files.createDirectories(path)
            Files.writeString(
              path.resolve("BuildInfo.scala"),
              "package bench\n\nobject BuildInfo:\n  def version: String = \"0.0.1-SNAPSHOT\"\n",
            )
          }
          .mapError(_ => PluginRunError.Failed(PluginDetail("could not write BuildInfo.scala")))
          .as(PluginOutput("buildinfo", Nil, List(WrittenDirectory(OutputName("generated"), RepoPath("generated")))))
end BuildInfoPlugin
