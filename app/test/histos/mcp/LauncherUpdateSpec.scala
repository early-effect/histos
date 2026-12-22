package histos.mcp

import heddle.mcp.protocol.{CallToolResult, ListToolsResult, ProtocolVersion, RequestMeta}
import histos.cache.ContentStore
import histos.client.Session
import histos.jdk.{Machine, Os}
import histos.load.Loader
import histos.publish.{IvyRoot, LauncherPin}
import histos.resolve.Resolve
import histos.supply.DoctorSurface
import histos.native.NativeOrigin
import histos.toolchain.Architecture
import histos.report.Report
import histos.suite.HistosSpec
import histos.workflow.WorkflowAction
import histos.workspace.Workspace

import java.nio.file.Path

import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

object LauncherUpdateSpec extends HistosSpec:
  import LauncherUpdate.*

  private val oldPin = "0.7.3"
  private val newPin = "0.8.0"

  private final case class Fixture(repo: Path, updater: LauncherUpdate, steps: Ref[List[Step]])

  private def fixture(next: String, updateCode: Int = 0, workflowCode: Int = 0) =
    for
      repo    <- Workspace.work("mcp-launcher")
      _       <- Workspace.writeString(repo.resolve(LauncherPin.file), s"histos.version=$oldPin\n")
      steps   <- Ref.make(List.empty[Step])
      updater <- LauncherUpdate.make(new Shim:
        def run(at: Path, step: Step): UIO[Execution] =
          steps.update(_ :+ step) *> (step match
            case Step.Update(_, _) =>
              Workspace
                .writeString(at.resolve(LauncherPin.file), s"histos.version=$next\n")
                .orDieWith(error => new java.io.IOException(error.message))
                .as(Execution.Exited(updateCode, List("update output")))
            case Step.Workflow(_) => ZIO.succeed(Execution.Exited(workflowCode, List("workflow output")))))
    yield Fixture(repo, updater, steps)

  private def request(method: String, params: Json.Obj): Json.Obj =
    val metadata = Json.Obj(
      RequestMeta.VersionKey    -> Json.Str(ProtocolVersion.Current.value),
      RequestMeta.ClientCapsKey -> Json.Obj(),
    )
    Json.Obj(
      "jsonrpc" -> Json.Str("2.0"),
      "id"      -> Json.Num(1),
      "method"  -> Json.Str(method),
      "params"  -> Json.Obj((params.fields.toList :+ ("_meta" -> metadata))*),
    )

  private def resultOf[A: JsonDecoder](response: Option[Json]): Option[A] =
    response.collect { case obj: Json.Obj => obj }.flatMap(_.get("result")).flatMap(_.as[A].toOption)

  def spec = suite("MCP launcher update")(
    test("the live catalog and update wire contract use the registered names"):
      ZIO.scoped:
        for
          f    <- fixture(newPin)
          desk <- Session.desk
          cache = f.repo.resolve("cache")
          host  = Machine(
            Map.empty,
            f.repo.toString,
            Os.Linux,
            Architecture.X86_64,
            cache,
            f.repo,
            None,
            NativeOrigin.Central,
          )
          mcp     <- ZIO.fromEither(HistosMcp.tools(f.repo, f.repo.resolve("api.jar"), host, desk, f.updater))
          replies <- mcp
            .handle(request("tools/list", Json.Obj()))
            .zip(
              mcp.handle(
                request(
                  "tools/call",
                  Json.Obj(
                    "name"      -> Json.Str("update"),
                    "arguments" -> Json.Obj("yes" -> Json.Bool(true), "workflow" -> Json.Bool(true)),
                  ),
                )
              )
            )
            .provideSome[Scope](
              Loader.durable,
              Resolve.offline(coursier.cache.CacheDefaults.location.toPath),
              ZLayer.succeed(ContentStore.in(cache)),
              IvyRoot.ivy2Local,
              DoctorSurface.reads,
            )
          steps <- f.steps.get
          names  = resultOf[ListToolsResult](replies._1).map(_.tools.map(_.name).toSet)
          result = resultOf[CallToolResult](replies._2).flatMap(_.structuredContent).flatMap(_.as[Result].toOption)
        yield assertTrue(
          names.contains(HistosMcp.toolNames),
          result.contains(Result(oldPin, newPin, Status.Updated, List("update output"), List("workflow output"))),
          steps == List(Step.Update(false, PinForm.Keep), Step.Workflow(WorkflowAction.Update)),
        )
    ,
    test("empty JSON requires confirmation; security-only never writes even with confirmation"):
      ZIO.scoped:
        for
          f        <- fixture(newPin)
          preview  <- f.updater.run(f.repo, Request())
          security <- f.updater.run(f.repo, Request(yes = true, security = true, workflow = true))
          steps    <- f.steps.get
          pin      <- LauncherPin.read(f.repo)
        yield assertTrue(
          "{}".fromJson[Request] == Right(Request()),
          preview == Result(oldPin, oldPin, Status.Confirm),
          security == Result(oldPin, oldPin, Status.SecurityUnavailable),
          steps.isEmpty,
          pin.version == oldPin,
        )
    ,
    test("workflow uses the selected launcher after updating a moving pin whose text stays the same"):
      ZIO.scoped:
        for
          f      <- fixture(oldPin)
          result <- f.updater.run(f.repo, Request(yes = true, stable = true, pin = PinForm.Follow, workflow = true))
          steps  <- f.steps.get
        yield assertTrue(
          result == Result(oldPin, oldPin, Status.Unchanged, List("update output"), List("workflow output")),
          steps.map(_.words) == List(
            List("update", "--no-client", "--stable", "--follow"),
            List("workflow", "--update"),
          ),
        )
    ,
    test("a standalone update reports both pins and the next workflow call uses the selected launcher"):
      ZIO.scoped:
        for
          f      <- fixture(newPin)
          before <- f.updater.workflow(f.repo, WorkflowAction.Check)(ZIO.succeed(Report.empty))
          result <- f.updater.run(f.repo, Request(yes = true))
          after  <- f.updater.workflow(f.repo, WorkflowAction.Update)(ZIO.succeed(Report.empty))
          steps  <- f.steps.get
        yield assertTrue(
          before == Report.empty,
          result == Result(oldPin, newPin, Status.Updated, List("update output")),
          after.out == Chunk("workflow output"),
          steps == List(Step.Update(false, PinForm.Keep), Step.Workflow(WorkflowAction.Update)),
        )
    ,
    test("a failed launcher skips workflow and reports a pin already written by the shim"):
      ZIO.scoped:
        for
          f      <- fixture(newPin, updateCode = 1)
          before <- f.updater.workflow(f.repo, WorkflowAction.Check)(ZIO.succeed(Report.empty))
          result <- f.updater.run(f.repo, Request(yes = true, workflow = true))
          after  <- f.updater.workflow(f.repo, WorkflowAction.Check)(ZIO.succeed(Report.empty))
          steps  <- f.steps.get
        yield assertTrue(
          before == Report.empty,
          result.status == Status.UpdateFailed,
          result.oldPin == oldPin,
          result.newPin == newPin,
          after == Report.empty,
          steps == List(Step.Update(false, PinForm.Keep)),
        )
    ,
    test("launcher config cannot fail MCP startup"):
      ZIO.scoped:
        for
          repo   <- Workspace.work("mcp-launcher-config")
          _      <- Workspace.writeString(repo.resolve(LauncherPin.file), s"histos.version=$oldPin\n")
          update <- LauncherUpdate.live(Map("HISTOS_HOME" -> "relative/home"), "/tmp/mcp-home")
          result <- update.run(repo, Request())
        yield assertTrue(result.status == Status.Confirm)
    ,
    test("workflow failure leaves the new pin in place and reports the failed stage"):
      ZIO.scoped:
        for
          f      <- fixture(newPin, workflowCode = 1)
          result <- f.updater.run(f.repo, Request(yes = true, workflow = true))
          pin    <- LauncherPin.read(f.repo)
        yield assertTrue(
          result.status == Status.WorkflowFailed,
          result.newPin == newPin,
          result.workflowOutput == List("workflow output", "Histos exited with status 1"),
          pin.version == newPin,
        ),
  )
end LauncherUpdateSpec
