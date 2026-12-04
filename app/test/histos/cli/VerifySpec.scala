package histos.cli

import histos.plugin.JobName
import histos.suite.HistosSpec

import zio.{Ref, ZIO}
import zio.test.*

object VerifySpec extends HistosSpec:
  def spec = suite("verify")(
    test("verify is a built-in with its own CLI root") {
      for
        verify <- Cli.parse(List("verify")).either
        cache  <- Cli.parse(List("cache", "verify")).either
        bad    <- Cli.parse(List("verify", "extra")).either
      yield assertTrue(verify == Right(Command.Verify), cache == Right(Command.CacheVerify(Nil)), bad.isLeft)
    },
    test("checks run sequentially in one runtime and keep going after a failure") {
      val first    = JobName("first")
      val rejected = JobName("rejected")
      val last     = JobName("last")
      val ok       = Completed(CliExit.Success, "", "", Playback.Heard)
      val fail     = Completed(CliExit.Failed, "", "explanation", Playback.Held)
      for
        seen <- Ref.make(List.empty[JobName])
        checks = List(first -> ok, rejected -> fail, last -> ok).map { (name, result) =>
          name -> seen.update(_ :+ name).as(result)
        }
        result <- Verify.chain(checks)
        order  <- seen.get
        out    <- TestConsole.output
        err    <- TestConsole.outputErr
      yield assertTrue(
        result.exit == CliExit.Failed,
        order == List(first, rejected, last),
        out.toList.map(_.trim) == List("PASS first", "FAIL rejected", "PASS last"),
        err.toList.map(_.trim) == List("explanation"),
      )
    },
    test("all passing checks succeed") {
      Verify
        .chain(List(JobName("first") -> ZIO.succeed(Completed(CliExit.Success, "", "", Playback.Heard))))
        .map(done => assertTrue(done.exit == CliExit.Success))
    },
  )
