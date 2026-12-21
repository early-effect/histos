package histos.client

import histos.{Platform, PlatformSelection, TestSelection, TestTargets}
import histos.lock.{CallIdentity, ExecutionKind, LockMode}
import histos.plugin.Interaction
import histos.server.{Call, CatalogQuery, ProofAsk, ResolveAction, WatchPolicy}
import histos.ProjectName
import histos.report.WireJson.given
import histos.suite.HistosSpec

import zio.json.*
import zio.test.*

object BatchRunSpec extends HistosSpec:
  def spec = suite("run arguments on the native client")(
    test("tokens after -- are the program arguments and jvm stays the platform") {
      assertTrue(
        Batch.parse(List("run", "app", "jvm", "--", "hello", "world")) ==
          Right(
            Batch.Parsed.Program("app", Some(PlatformSelection.only(Platform.Jvm)), List("hello", "world"))
          )
      )
    },
    test("a run without -- has an empty argument list") {
      assertTrue(
        Batch.parse(List("run", "app", "jvm")) ==
          Right(Batch.Parsed.Program("app", Some(PlatformSelection.only(Platform.Jvm)), Nil))
      )
    },
    test("a token before -- is not an argument") {
      assertTrue(Batch.parse(List("run", "app", "jvm", "extra")).isLeft)
    },
    test("a flag after -- is an argument") {
      assertTrue(
        Batch.parse(List("run", "app", "--", "--verbose")) ==
          Right(Batch.Parsed.Program("app", None, List("--verbose")))
      )
    },
    test("a lock flag is encoded on the native envelope") {
      assertTrue(
        Batch.parse(List("compile", "--lock=frozen")) ==
          Right(Batch.Parsed.Ready(Call.Compile(Nil), Some(LockMode.Frozen))),
        Batch.parse(List("compile", "app")) == Right(Batch.Parsed.Ready(Call.Compile(List(ProjectName("app"))))),
      )
    },
    test("native test omission is All and named requests retain focused intent") {
      val app   = ProjectName("app")
      val all   = Call.Test(TestSelection(), Nil, histos.testrun.TestMode.Run, histos.testrun.TestFilter.empty)
      val named = Call.Test(
        TestSelection(TestTargets.Named(app, Nil)),
        Nil,
        histos.testrun.TestMode.Run,
        histos.testrun.TestFilter.empty,
      )
      val quick = Call.Test(TestSelection(), Nil, histos.testrun.TestMode.Quick, histos.testrun.TestFilter.empty)
      val jvm   = Call.Test(
        TestSelection(platforms = PlatformSelection.only(Platform.Jvm)),
        Nil,
        histos.testrun.TestMode.Run,
        histos.testrun.TestFilter.empty,
      )
      assertTrue(
        Batch.parse(List("test")) == Right(Batch.Parsed.Ready(all)),
        Batch.parse(List("test", "app")) == Right(Batch.Parsed.Ready(named)),
        Batch.parse(List("test", "--quick")) == Right(Batch.Parsed.Ready(quick)),
        Batch.parse(List("test", "--platform", "jvm")) == Right(Batch.Parsed.Ready(jvm)),
        Batch.parse(List("test", "--quick", "--quick")).isLeft,
        Batch.parse(List("test", "--lock=frozen")) == Right(Batch.Parsed.Ready(all, Some(LockMode.Frozen))),
      )
    },
    test("rerun words retain filtered eligibility, platform union and an empty affected mask") {
      val app       = ProjectName("app")
      val selection = TestSelection(
        TestTargets.Filtered(List(app)),
        PlatformSelection.only(Platform.Jvm, Platform.Js),
        Some(Nil),
      )
      val call     = Call.Test(selection, Nil, histos.testrun.TestMode.Run, histos.testrun.TestFilter.empty)
      val expected = List("test", "--suite", "[\"app\"]", "--platform", "jvm,js", "--affected", "[]")
      assertTrue(
        CallIdentity.words(call) == expected,
        CallIdentity.rerun(call, histos.lock.LockMode.Local) ==
          "histos test --suite '[\"app\"]' --platform jvm,js --affected '[]' --lock=local",
        CallIdentity.words(
          Call.PreviewTest(selection, Nil, histos.testrun.TestMode.Run, histos.testrun.TestFilter.empty)
        ) ==
          "preview" :: expected,
        call.toJson.fromJson[Call] == Right(call),
      )
    },
    test("rerun words retain explicit main and forwarded arguments") {
      val call = Call.Run(
        "app",
        Some(PlatformSelection.only(Platform.Js)),
        histos.server.RunLaunch.Tool(Map.empty, None),
        List("--verbose", "hello world", "a'b", ""),
        Some(histos.MainClass("demo.Main")),
      )
      assertTrue(
        CallIdentity.words(call) == List(
          "run",
          "app",
          "--platform",
          "js",
          "--main",
          "demo.Main",
          "--",
          "--verbose",
          "hello world",
          "a'b",
          "",
        ),
        CallIdentity.rerun(call, histos.lock.LockMode.Local) ==
          "histos run app --platform js --main demo.Main --lock=local -- --verbose 'hello world' 'a'\\''b' ''",
        CallIdentity.words(Call.Compile(List(ProjectName("app")), PlatformSelection.only(Platform.Native))) ==
          List("compile", "app", "--platform", "native"),
      )
    },
    test("resolve --refresh is a native call and frozen refresh is usage") {
      assertTrue(
        Batch.parse(List("resolve", "--refresh")) ==
          Right(Batch.Parsed.Ready(Call.Resolve(ResolveAction.Refresh(Nil)))),
        Batch.parse(List("resolve", "--refresh", "shots")) ==
          Right(Batch.Parsed.Ready(Call.Resolve(ResolveAction.Refresh(List(ProjectName("shots")))))),
        Batch.parse(List("resolve", "--refresh", "--lock=frozen")).isLeft,
        Batch.parse(List("resolve")) == Right(Batch.Parsed.Ready(Call.Resolve(ResolveAction.Verify))),
      )
    },
    test("complete stays on the client even when the kind is unknown") {
      assertTrue(
        Batch.parse(List("complete", "projects")) == Right(Batch.Parsed.Names(Some(CatalogQuery.Projects))),
        Batch.parse(List("complete", "modules")) == Right(Batch.Parsed.Names(Some(CatalogQuery.Modules))),
        Batch.parse(List("complete", "plugins")) == Right(Batch.Parsed.Names(Some(CatalogQuery.Plugins))),
        Batch.parse(List("complete", "flags", "ship")) == Right(Batch.Parsed.Names(Some(CatalogQuery.Flags("ship")))),
        Batch.parse(List("complete")) == Right(Batch.Parsed.Names(None)),
        Batch.parse(List("complete", "nope")) == Right(Batch.Parsed.Names(None)),
        Batch.parse(List("complete", "flags")) == Right(Batch.Parsed.Names(None)),
      )
    },
    test("session commands, watch, and a contributed root parse on the native client") {
      assertTrue(
        Batch.parse(List("version")) == Right(Batch.Parsed.Version()),
        Batch.parse(List("stop")) == Right(Batch.Parsed.Stop),
        Batch.parse(List("reload")) == Right(Batch.Parsed.Reload),
        Batch.parse(List("reboot")) == Right(Batch.Parsed.Reboot),
        Batch.parse(List("~", "compile")) ==
          Right(Batch.Parsed.Watch(Batch.Parsed.Ready(Call.Compile(Nil)), WatchPolicy.After)),
        Batch.parse(List("~", "--restart", "run", "app")) ==
          Right(
            Batch.Parsed.Watch(Batch.Parsed.Program("app", None, Nil), WatchPolicy.Restart)
          ),
        Batch.parse(List("~", "--restart", "compile")).isLeft,
        Batch.parse(List("hello", "world")) == Right(Batch.Parsed.Ready(Call.Contributed(List("hello", "world")))),
        Batch.parse(List("publish", "check", "--base", "all")) ==
          Right(Batch.Parsed.Ready(Call.PublishCheck(Nil, ProofAsk.Base(Some("all"))))),
        Batch.parse(List("bsp")) == Right(Batch.Parsed.Jvm("bsp", Nil)),
        Batch.parse(List("mcp")) == Right(Batch.Parsed.Jvm("mcp", Nil)),
        Batch.parse(List("server")) == Right(Batch.Parsed.Jvm("server", Nil)),
        Batch.parse(List("portal")) == Right(Batch.Parsed.Jvm("portal", Nil)),
        Batch.parse(List("help")) == Right(Batch.Parsed.Local(Batch.LocalCommand.Help(Nil))),
        Batch.parse(List("compile", "--nope")).isLeft,
      )
    },
    test("the native caller reads ci and interaction from the process it starts in") {
      for
        posted <- CallerFacts.native(Call.Compile(Nil), Map("CI" -> "true"), prompts = false)
        locked <- CallerFacts.native(Call.Compile(Nil), Map.empty, prompts = false, Some(LockMode.Frozen))
      yield assertTrue(
        CallerFacts.execution(Map("CI" -> "true")) == ExecutionKind.Ci,
        CallerFacts.execution(Map("GITHUB_ACTIONS" -> "true")) == ExecutionKind.Ci,
        CallerFacts.execution(Map.empty) == ExecutionKind.Local,
        CallerFacts.interaction(true) == Interaction.Offers,
        CallerFacts.interaction(false) == Interaction.Unattended,
        posted.context.client == CallerFacts.native,
        posted.context.execution == ExecutionKind.Ci,
        posted.context.interaction == Interaction.Unattended,
        posted.lock.isEmpty,
        locked.lock.contains(LockMode.Frozen),
        posted.toJson.fromJson[histos.lock.InvocationEnvelope] == Right(posted),
        locked.toJson.fromJson[histos.lock.InvocationEnvelope] == Right(locked),
      )
    },
  )
