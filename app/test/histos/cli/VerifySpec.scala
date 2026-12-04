package histos.cli

import histos.{PlannedAction, PlannedTask, ProjectAction, ProjectNeed, ProjectTaskId, VerifyRun}
import histos.plugin.{JobName, TaskName}
import histos.suite.HistosSpec

import zio.{Ref, ZIO}
import zio.test.*

object VerifySpec extends HistosSpec:
  def spec = suite("verify")(
    test("verify is a built-in with its own CLI root") {
      for
        verify <- Cli.parse(List("verify")).either
        job    <- Cli.parse(List("verify", "--job", "verify-compile")).either
        cache  <- Cli.parse(List("cache", "verify")).either
        bad    <- Cli.parse(List("verify", "extra")).either
      yield assertTrue(
        verify == Right(Command.Verify(None)),
        job == Right(Command.Verify(Some(JobName("verify-compile")))),
        cache == Right(Command.CacheVerify(Nil)),
        bad.isLeft,
      )
    },
    test("shared prerequisites execute once; failures block dependents and leave independent tasks running") {
      val first    = ProjectTaskId.named("first")
      val rejected = ProjectTaskId.named("rejected")
      val last     = ProjectTaskId.named("last")
      val blocked  = ProjectTaskId.named("blocked")
      val action   = PlannedAction.Declared(ProjectAction.Check(VerifyRun.BuiltIn(TaskName("doc"))))
      val checks   = List(
        PlannedTask(first, action, Nil, None),
        PlannedTask(rejected, action, List(ProjectNeed(first)), None),
        PlannedTask(blocked, action, List(ProjectNeed(rejected)), None),
        PlannedTask(last, action, List(ProjectNeed(first)), None),
      )
      val ok   = Completed(CliExit.Success, "", "", Playback.Heard)
      val fail = Completed(CliExit.Failed, "", "explanation", Playback.Held)
      for
        seen   <- Ref.make(List.empty[ProjectTaskId])
        result <- Verify.schedule(checks, Map.empty) { (task, _) =>
          seen.update(_ :+ task.id).as((if task.id == rejected then fail else ok) -> None)
        }
        order <- seen.get
        out   <- TestConsole.output
        err   <- TestConsole.outputErr
      yield assertTrue(
        result.get(rejected.name).contains(Verify.Outcome.Failed),
        result.get(blocked.name).contains(Verify.Outcome.Blocked),
        order == List(first, rejected, last),
        out.toList.map(_.trim) == List("PASS first", "FAIL rejected", "BLOCKED blocked: rejected", "PASS last"),
        err.toList.map(_.trim) == List("explanation"),
      )
    },
  )
