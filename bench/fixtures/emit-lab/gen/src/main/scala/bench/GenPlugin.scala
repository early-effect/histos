package bench

import histos.*
import histos.plugin.*

import java.nio.file.Files

import zio.{Scope, ZIO}

final case class GenPlugin() extends HistosPlugin:
  val id: PluginId             = PluginId("bench.gen")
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
              path.resolve("Generated.scala"),
              "package bench\n\nobject Generated:\n  def value: Int = 1\n",
            )
          }
          .mapError(_ => PluginRunError.Failed(PluginDetail("could not write Generated.scala")))
          .as(PluginOutput("generated", Nil, List(WrittenDirectory(OutputName("generated"), RepoPath("generated")))))
