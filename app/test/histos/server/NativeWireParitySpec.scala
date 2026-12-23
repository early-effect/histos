package histos.server

import histos.cli.{Cli, CliParseError}
import histos.client.{Batch, CallerFacts}
import histos.lock.{EnvelopeFault, InvocationEnvelope, LockMode}
import histos.plugin.CommandIdentity
import histos.report.WireJson.given
import histos.suite.HistosSpec
import histos.testrun.{SuitePattern, TagName, TestFilter, TestMode, TestTerm}
import histos.{Jvm, PlatformSelection, ProjectName, ScalaSelection, ScalaToken, TestSelection, TestTargets}

import zio.ZIO
import zio.json.*
import zio.test.*

object NativeWireParitySpec extends HistosSpec:
  def spec =
    val parity = suite("native and JVM command parity")(
      test("test selection carries an empty affected mask and all explicit filters to the daemon") {
        val args = List(
          "test",
          "--suite",
          """["core","tools"]""",
          "--affected",
          "[]",
          "--platform",
          "jvm",
          "--scala",
          "3",
          "--quick",
          "--only",
          "*CacheSpec",
          "--test",
          "replay",
          "--tag",
          "unit",
          "--ignore-tag",
          "slow",
          "--lock=frozen",
        )
        val selection = TestSelection(
          TestTargets.Filtered(List(ProjectName("core"), ProjectName("tools"))),
          PlatformSelection.only(Jvm),
          affected = Some(Nil),
          scala = ScalaSelection.Only(ScalaToken.Series3, Nil),
        )
        val expected = Call.Test(
          selection,
          List(SuitePattern("*CacheSpec")),
          TestMode.Quick,
          TestFilter(List(TestTerm("replay")), List(TagName("unit")), List(TagName("slow"))),
        )
        val expectedWire = (expected, Some(LockMode.Frozen), CommandIdentity.Test(selection))

        for
          line   <- Cli.parseLine(args)
          call   <- Cli.callOf(line.command).someOrFail(CliParseError.Rejected)
          jvm    <- CallerFacts.cli(call, line.lock, prompts = false).map(posted)
          native <- Batch.parse(args) match
            case Right(Batch.Parsed.Ready(nativeCall, disposition)) =>
              CallerFacts
                .native(nativeCall, Map.empty, prompts = false, lock = disposition)
                .map(envelope => Some(posted(envelope)))
            case _ => ZIO.none
        yield assertTrue(jvm == Right(expectedWire), native.contains(Right(expectedWire)))
      },
      test("suite eligibility and named targets are rejected by both parsers") {
        val args = List("test", "core", "--suite", """["core"]""")
        Cli
          .parseLine(args)
          .either
          .map: jvm =>
            assertTrue(
              Batch.parse(args).isLeft,
              jvm == Left(CliParseError.Pattern("test --suite cannot be combined with named projects")),
            )
      },
    )
    parity @@ TestAspect.tag("unit")
  end spec

  private def posted(envelope: InvocationEnvelope): Either[EnvelopeFault, (Call, Option[LockMode], CommandIdentity)] =
    InvocationEnvelope
      .decode(envelope.toJson)
      .map: received =>
        (received.call, received.lock, received.context.command)
end NativeWireParitySpec
