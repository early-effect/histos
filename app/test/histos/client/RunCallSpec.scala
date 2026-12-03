package histos.client

import histos.{MainClass, Platform}
import histos.build.BuildEvent
import histos.plugin.PluginArgs
import histos.report.{CallResult, Report}
import histos.server.{Attendance, Call, Feed, RunLaunch}
import histos.suite.HistosSpec

import java.nio.charset.StandardCharsets
import java.nio.file.Path

import zio.Chunk
import zio.test.*

object RunCallSpec extends HistosSpec:
  def spec = suite("an mcp run")(
    test("omitted arguments are an empty tool overlay and an empty argv") {
      val call = Session.runCall("app", None, PluginArgs.empty)
      assertTrue(call == Right(Call.Run("app", None, RunLaunch.Tool(Map.empty, None), Nil)))
    },
    test("a named variable is the overlay and the directory stays unset") {
      val call = Session.runCall(
        "app",
        Some("jvm"),
        PluginArgs.empty,
        env = Map("TERRET_POLICY" -> "Clamp"),
        argv = List("hello"),
      )
      assertTrue(
        call == Right(
          Call.Run(
            "app",
            Some(histos.PlatformSelection.only(Platform.Jvm)),
            RunLaunch.Tool(Map("TERRET_POLICY" -> "Clamp"), None),
            List("hello"),
          )
        )
      )
    },
    test("main selects the same entry point as the CLI"):
      val call = Session.runCall("app", None, PluginArgs.empty, main = Some("example.Main"))
      assertTrue(
        call == Right(Call.Run("app", None, RunLaunch.Tool(Map.empty, None), Nil, Some(MainClass("example.Main"))))
      )
    ,
    test("program stdout is the report output and build lines stay out of it"):
      val bytes  = Chunk.fromArray("café\n".getBytes(StandardCharsets.UTF_8))
      val done   = CallResult.Reported(Report.empty)
      val report =
        Session.spoken(
          Path.of("."),
          List(
            Feed.Event(BuildEvent.Out("compiled app")),
            Feed.Event(BuildEvent.Err("warning")),
            Feed.Output(bytes.take(4)),
            Feed.Output(bytes.drop(4)),
            Feed.Done(done),
          ),
          attendance = Attendance.Program,
        )
      assertTrue(
        report == Right(
          CallResult.Reported(Report.empty.copy(out = Chunk("café"), err = Chunk("compiled app", "warning")))
        )
      ),
  )
