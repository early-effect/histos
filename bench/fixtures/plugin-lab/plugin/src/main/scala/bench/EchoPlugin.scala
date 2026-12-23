package bench

import histos.plugin.*

import zio.{Scope, ZIO}

final case class EchoPlugin() extends HistosPlugin:
  val id: PluginId             = PluginId("bench.echo")
  def contribute: Contribution =
    Contribution(
      List(
        DeclaredTask(
          TaskName("ping"),
          Seal.Hermetic,
          Set.empty,
          Nil,
          Nil,
          Nil,
        )
      ),
      Nil,
      Nil,
    )
  def run(request: RunRequest): ZIO[Scope & PluginScopes, PluginRunError, PluginOutput] =
    ZIO.succeed(PluginOutput("pong", Nil))
