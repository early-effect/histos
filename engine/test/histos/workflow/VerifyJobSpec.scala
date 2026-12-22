package histos.workflow

import histos.doctor.DoctorPlacement
import histos.plugin.{
  Cond,
  Contribution,
  DeclaredTask,
  EventKind,
  HistosPlugin,
  JobName,
  On,
  PluginId,
  PluginOutput,
  PluginTaskId,
  RegisteredPlugin,
  RunRequest,
  Seal,
  RepoPath,
  Site,
  SiteJob,
  SitePublish,
  TaskJob,
  TaskName,
  Trigger,
}
import histos.suite.HistosSpec
import histos.supply.SupplyChain
import histos.{
  Axis,
  BuildError,
  ClientLink,
  JobTimeout,
  Js,
  JsEnv,
  Jvm,
  NodeFloor,
  ProjectGraph,
  Projects,
  RunnerTools,
  ScalaVersion,
  Ship,
  Splits,
  ToolRevision,
  TaskProjection,
  TestSelection,
  VerifyClean,
  VerifyRun,
  VerifyTask,
  module,
  ships,
}

import java.nio.charset.StandardCharsets.UTF_8
import zio.ZIO
import zio.test.*

object VerifyJobSpec extends HistosSpec:
  private val ShipCommit              = "0123456789abcdef0123456789abcdef01234567"
  private val Setup                   = "early-effect/histos/.github/actions/setup@"
  private val api                     = module("api", Jvm)(ScalaVersion("3.10.1"))
  private val host: VerifyRun.BuiltIn = VerifyRun.BuiltIn(TaskName("host"))

  private val llvm: RunnerTools = RunnerTools(None, Some(ToolRevision("21.1.8")), None)
  private val node: RunnerTools = RunnerTools(Some(NodeFloor(25)), None, None)

  private val browser: RunnerTools =
    RunnerTools(Some(NodeFloor(25)), None, Some(ToolRevision("1.62.1")))

  def spec = suite("verify jobs")(
    test("a together verify that cleans forgets the store before the checks") {
      val graph = Projects
        .verify(VerifyTask.InProcess(JobName("test"), VerifyRun.Tests(TestSelection())))
        .projectTasksIn(TaskProjection.Together)
        .verifyClean(VerifyClean.Full)(api)
      assertTrue(render(graph, NpmLock.Absent).exists { body =>
        val verify = slice(body, "verify")
        val at     = verify.indexOf("./histos clean --full")
        at >= 0 && verify.indexOf("./histos verify", at) > at
      })
    },
    test("merge-tree runs only on a default-branch push with three read grants") {
      val rendered = render(Projects(api), NpmLock.Absent)
      assertTrue(rendered.exists: body =>
        val gate         = slice(body, "merge-tree")
        val verify       = slice(body, "verify")
        val verification = verify.linesIterator.find(_.startsWith("    if:")).getOrElse("")
        gate.contains(s"if: \"${Workflow.onDefaultPush}\"") &&
        gate.linesIterator.filter(_.matches("      [a-z-]+: (read|write)")).toList ==
          List("      contents: read", "      pull-requests: read", "      checks: read") &&
          gate.contains("persist-credentials: false") && !gate.contains("./histos") &&
          verification.contains(
            "github.event_name == 'pull_request' || github.event_name == 'workflow_dispatch' || github.event_name == 'push'"
          ) &&
          verification.contains(s"!(${Workflow.onDefaultPush} && needs.merge-tree.result == 'success'") &&
          verify.contains("::notice file=.github/workflows/ci.yml"))
    },
    test("main-only plugin tasks wait for real or reused verification; PR-only tasks keep their prerequisites") {
      val task = TaskName("report")
      val pr   = new Trigger:
        val on   = List(On.pullRequest)
        val cond = Cond.Event(EventKind.PullRequest)
      val main  = TaskJob(JobName("main-report"), task, trigger = Trigger.DefaultPush)
      val pull  = TaskJob(JobName("pr-report"), task, trigger = pr)
      val graph = Projects(api).map(_.withPlugins(List(registered(task, List(main, pull)))))
      assertTrue(render(graph, NpmLock.Absent).exists: body =>
        val mainJob = slice(body, "main-report")
        val pullJob = slice(body, "pr-report")
        mainJob.contains("needs: [verify, merge-tree]") && acceptsReusedVerify(mainJob) &&
        !pullJob.contains("merge-tree") && pullJob.contains("github.event_name == 'pull_request'"))
    },
    suite("merge-tree decision")(
      test("skips for a matching merged PR with a successful verify of the tested tree")(gateDecision("match", true)),
      test("runs for a different PR head tree")(gateDecision("mismatch", false)),
      test("runs when the pushed commit has no associated PR")(gateDecision("missing-pr", false)),
      test("runs when the latest verify failed")(gateDecision("failed", false)),
      test("runs when there is no verify check")(gateDecision("missing-check", false)),
      test("runs when a successful check tested a different merge tree")(gateDecision("wrong-proof", false)),
      test("runs when a check completed after the merge")(gateDecision("late-check", false)),
      test("runs on a PR lookup error")(gateDecision("api-failure", false)),
      test("runs on a check lookup error")(gateDecision("checks-error", false)),
      test("runs for a direct push associated with a PR merged at a different SHA")(gateDecision("direct", false)),
      test("runs for a forced update even if the SHA once qualified")(gateDecision("forced", false)),
    ),
    test("whole, matrix, and typed tests wait for the sibling checks and compile") {
      val supply     = SupplyChain(checkName = JobName("security-check"))
      val audit      = PluginTaskId(PluginId("rocks.earlyeffect.heddle-build"), TaskName("browser-check"))
      val before     = VerifyRun.PluginBeforeTests(audit)
      val check      = VerifyTask(JobName("browser-check"), before)
      val typed      = VerifyTask(JobName("typed-tests"), VerifyRun.Tests(histos.TestSelection()))
      val configured = Projects.scalafmt.supplyChain(supply).verify(check).verify(typed)
      val other      = module("other", Jvm)(ScalaVersion("3.10.1"))
      val library    = ships(Ship("libs").next(0, 1, 0)(api, other))
      val plugin     = registered(audit.name, Nil)
      val whole      = render(configured(library, api, other).map(_.withPlugins(List(plugin))), NpmLock.Absent)
      val matrix     =
        render(configured(Splits.of(Axis.Module), library, api, other).map(_.withPlugins(List(plugin))), NpmLock.Absent)
      val prerequisites                = "affected, format, compile"
      def gates(body: String): Boolean =
        val test    = slice(body, "test")
        val browser = slice(body, "browser-check")
        waitsForSuccess(test, s"$prerequisites, verify") && test.contains("needs.affected.outputs.modules") &&
        waitsForSuccess(slice(body, "typed-tests"), prerequisites) &&
        waitsForSuccess(slice(body, "compile"), "affected, format") &&
        waitsForSuccess(slice(body, "verify-checks"), prerequisites) &&
        slice(body, "verify-checks").contains("./histos verify --job verify-checks") &&
        slice(body, "verify").contains("needs: [verify-checks, browser-check, typed-tests, merge-tree]") &&
        slice(body, "verify").contains("needs.typed-tests.result == 'success'") &&
        waitsForSuccess(browser, prerequisites) && browser.contains("./histos verify --job browser-check") &&
        slice(body, "supply-chain").isEmpty
      assertTrue(
        whole.map(body => gates(body) && !slice(body, "test").contains("strategy:")) == Right(true),
        matrix.map(body => gates(body) && slice(body, "test").contains("matrix:")) == Right(true),
        before.command == VerifyRun.Plugin(audit).command,
      )
    },
    test("projected jobs publish run-scoped receipts and classes, and download by exact producer outputs") {
      import histos.*
      val id      = ProjectTaskId.named("core-classes")
      val next    = ProjectTaskId.named("app-classes")
      val gate    = ProjectTaskId.named("gate")
      val app     = module("app", Jvm)(ScalaVersion("3.10.1")).dependsOn(api)
      val produce = ProjectTask(
        id,
        ProjectAction.Compile(Cell(ProjectName("api"), ScalaVersion("3.10.1"), Jvm)),
        product = Some(ProjectProduct.Classes()),
      )
      val consume = ProjectTask(
        next,
        ProjectAction.Compile(Cell(ProjectName("app"), ScalaVersion("3.10.1"), Jvm)),
        List(ProjectNeed(id, Some(TaskHandoff.Product)), ProjectNeed(gate, Some(TaskHandoff.Receipt))),
      )
      val check      = ProjectTask(gate, ProjectAction.Check(host))
      val configured =
        Projects.withoutVerify(VerifyCheck.values*).projectTask(produce).projectTask(check).projectTask(consume)
      val split = render(configured.projectTasksIn(TaskProjection.Split)(api, app), NpmLock.Absent)
      val mixed = render(
        configured.projectTasksIn(TaskProjection.Mixed(List(TaskGroup(JobName("prepare"), List(id, gate)))))(api, app),
        NpmLock.Absent,
      )
      val together = render(configured(api, app), NpmLock.Absent)
      val invalid  = render(
        Projects
          .projectTasksIn(TaskProjection.Split)
          .projectTask(produce)
          .projectTask(consume.copy(needs = List(ProjectNeed(id))))(api, app),
        NpmLock.Absent,
      )
      val unsupported = render(
        Projects
          .projectTasksIn(TaskProjection.Split)
          .projectTask(produce.copy(product = Some(ProjectProduct.Classes(HandoffBackend.OciRegistry))))
          .projectTask(check)
          .projectTask(consume)(api, app),
        NpmLock.Absent,
      )
      def exports(job: String, count: Int): Boolean =
        job.linesIterator.count(_.contains(ActionPins.uploadArtifact.line)) == count &&
          job.contains("github.run_id") && job.contains("github.run_attempt") && job.contains("retention-days: 1") &&
          job.contains("if-no-files-found: error") && job.contains("include-hidden-files: true") && job.contains(
            "outputs.artifact-id"
          )
      def imports(job: String, source: String, count: Int): Boolean =
        job.linesIterator.count(_.contains(ActionPins.downloadArtifact.line)) == count &&
          job.linesIterator.count(_.contains(s"needs.$source.outputs.")) >= 2 && job.contains("HISTOS_HANDOFF_SHA_0")
      assertTrue(
        together.exists(body =>
          slice(body, "verify").contains("./histos verify") && !slice(body, "verify").contains("verify &") && !body
            .contains(
              "task-imports"
            )
        ),
        split.exists(body =>
          exports(slice(body, "verify-core-classes"), 1) && exports(slice(body, "verify-gate"), 1) &&
            imports(slice(body, "verify-app-classes"), "verify-core-classes", 2) &&
            waitsForSuccess(slice(body, "verify-app-classes"), "affected, compile, verify-core-classes, verify-gate") &&
            configured.projectTasksIn(TaskProjection.Split)(api, app).exists { graph =>
              val required = Workflow.requiredJobs(graph)
              required.contains("verify") && required.contains("test") && !required.contains("verify-app-classes")
            }
        ),
        mixed.exists(body =>
          exports(slice(body, "prepare"), 2) && imports(slice(body, "verify-checks"), "prepare", 2) &&
            slice(body, "verify").contains("needs: [prepare, verify-checks, merge-tree]")
        ),
        invalid.left.toOption.exists(_.toString.contains("declare a receipt or product handoff")),
        unsupported.left.toOption.exists(_.toString.contains("unsupported product or backend")),
      )
    },
    test("an unknown plugin gate is refused only when rendering the linked graph") {
      val audit    = PluginTaskId(PluginId("rocks.earlyeffect.heddle-build"), TaskName("browser-check"))
      val task     = VerifyTask(JobName("browser-check"), VerifyRun.PluginBeforeTests(audit))
      val built    = Projects.verify(task)(api)
      val unknown  = BuildError.PluginGraph(histos.PluginGraphFault.UnknownPluginTask(audit.plugin, audit.name))
      val unlinked = render(built, NpmLock.Absent)
      val mismatch = render(built.map(_.withPlugins(List(registered(TaskName("other-task"), Nil)))), NpmLock.Absent)
      assertTrue(built.map(_.verify) == Right(List(task)), unlinked == Left(unknown), mismatch == Left(unknown))
    },
    test("format is not skipped on merge group and release events that still run affected") {
      val trigger = new Trigger:
        val on   = List(On.MergeGroup, On.Release)
        val cond = Cond.AnyOf(List(Cond.Event(EventKind.MergeGroup), Cond.Event(EventKind.Release)))
      val task = TaskName("describe")
      val job  = TaskJob(JobName("event-check"), task, trigger = trigger)
      val text = render(Projects.scalafmt(api).map(_.withPlugins(List(registered(task, List(job))))), NpmLock.Absent)
      assertTrue(
        text.map(body =>
          body.linesIterator.contains("  merge_group:") && body.linesIterator.contains("  release:")
        ) == Right(true),
        text.map(body => !slice(body, "format").linesIterator.exists(_.startsWith("    if:"))) == Right(true),
        text.map(body => slice(body, "affected").linesIterator.contains("    needs: [format]")) == Right(true),
        text.map(body => waitsForSuccess(slice(body, "compile"), "affected, format")) == Right(true),
        text.map(body => waitsForSuccess(slice(body, "test"), "affected, format, compile, verify")) == Right(true),
      )
    },
    test("split Pages workflow emits only local build and deploy dependencies") {
      val task = TaskName("describe")
      val job  = SiteJob(
        JobName("docs"),
        task,
        Site(RepoPath("target/site"), SitePublish.Automatic),
        trigger = Trigger.Paths(::("docs/**", Nil)),
      )
      val output = for
        graph    <- Projects.scalafmt(api)
        pin      <- RenderingShip.from(ShipCommit)
        rendered <- JobYaml.render(graph.withPlugins(List(registered(task, List(job)))), "main")(using pin)
      yield rendered.files.find(_.name == "histos-docs.yml").map(_.body)
      val needs = output.map(_.map(_.linesIterator.filter(_.startsWith("    needs:")).toList))
      assertTrue(needs == Right(Some(List("    needs: [docs]"))))
    },
    test("matrix tests require successful compile without losing the affected output or Native tools") {
      val native = histos
        .module("native", histos.Native)(ScalaVersion("3.10.1"))
        .clang(histos.ClangMajor(21))
        .link(histos.NativeLibrary.Ssl)
      val text = render(Projects(Splits.of(Axis.Platform), api, native), NpmLock.Absent)
      assertTrue(text.exists: body =>
        val job = slice(body, "test")
        waitsForSuccess(job, "affected, compile, verify") && job.contains(
          "needs.affected.outputs.modules"
        ) &&
        job.contains("matrix.openssl == 'true'") && matrixRow(job, "native").contains("openssl: \"true\""))
    },
    test("typed JVM verify tests run test, install the JDK floor and all selected browsers") {
      val tools = browser.copy(
        jdk = Some(histos.JdkFloor(25)),
        browsers = Set(histos.Browser.Chromium, histos.Browser.Firefox, histos.Browser.WebKit),
      )
      val selected = histos.TestSelection(
        histos.TestTargets.Named(histos.ProjectName("api"), Nil),
        histos.PlatformSelection.only(Jvm),
      )
      val task = VerifyTask(JobName("browsers"), VerifyRun.Tests(selected))
      val text = render(Projects.scalafmt.runnerTools(tools).verify(task)(api), NpmLock.Absent)
      assertTrue(text.exists: body =>
        val job = slice(body, "browsers")
        waitsForSuccess(job, "affected, format, compile") && job.contains("./histos verify --job browsers") &&
        job.contains("setup-java") && job.contains("java-version: \"25\"") &&
        job.contains("setup-node") && job.contains("install chromium firefox webkit") &&
        job.contains("install-deps chromium firefox webkit") && !job.contains("id: llvm"))
    },
    test("selected JVM cells on a cross module do not install Native or Node tools") {
      val cross = histos
        .module("cross", Jvm, Js, histos.Native)(ScalaVersion("3.10.1"))
        .clang(histos.ClangMajor(21))
        .link(histos.NativeLibrary.Ssl)
      val selected = histos.TestSelection(
        histos.TestTargets.Named(histos.ProjectName("cross"), Nil),
        histos.PlatformSelection.only(Jvm),
      )
      val task  = VerifyTask(JobName("jvm-check"), VerifyRun.Tests(selected))
      val built = Projects.runnerTools(llvm.copy(node = Some(NodeFloor(25)))).verify(task)(cross)
      val text  = render(built, NpmLock.Absent)
      assertTrue(text.exists: body =>
        val job = slice(body, "jvm-check")
        job.contains("./histos verify --job jvm-check") && !job.contains("setup-node") && !job.contains(
          "id: llvm"
        ) && !job.contains("libssl-dev"))
    },
    test("JS verify tests require successful compile and install Node") {
      val web      = module("web", Js)(ScalaVersion("3.10.1"))
      val selected = histos.TestSelection(platforms = histos.PlatformSelection.only(Js))
      val task     = VerifyTask(JobName("js-check"), VerifyRun.Tests(selected))
      val text     = render(Projects.runnerTools(node).verify(task)(web), NpmLock.Absent)
      assertTrue(text.exists: body =>
        val job = slice(body, "js-check")
        waitsForSuccess(job, "affected, compile") && job.contains("./histos verify --job js-check") &&
        job.contains("setup-node"))
    },
    test("typed tests keep only emitted prerequisites when there are no modules or ships") {
      val task      = VerifyTask(JobName("empty-check"), VerifyRun.Tests(histos.TestSelection()))
      val bare      = render(Projects.verify(task)(), NpmLock.Absent)
      val formatted = render(Projects.scalafmt.verify(task)(), NpmLock.Absent)
      assertTrue(
        bare.map(body =>
          List("test", "compile", "versions", "format").forall(slice(body, _).isEmpty) &&
            waitsForSuccess(slice(body, "empty-check"), "affected")
        ) == Right(true),
        formatted.map(body => waitsForSuccess(slice(body, "empty-check"), "affected, format")) == Right(true),
      )
    },
    test("Native verify tests install LLVM and OpenSSL from the requested cells") {
      val native = histos
        .module("native", histos.Native)(ScalaVersion("3.10.1"))
        .clang(histos.ClangMajor(21))
        .link(histos.NativeLibrary.Ssl)
      val selected = histos.TestSelection(
        histos.TestTargets.Named(histos.ProjectName("native"), Nil),
        histos.PlatformSelection.only(histos.Native),
      )
      val task = VerifyTask(JobName("native-check"), VerifyRun.Tests(selected))
      val text = render(Projects.runnerTools(llvm).verify(task)(native), NpmLock.Absent)
      assertTrue(text.exists: body =>
        val job = slice(body, "native-check")
        waitsForSuccess(job, "affected, compile") && job.contains("./histos verify --job native-check") &&
        job.contains("id: llvm") && job.contains(
          "libssl-dev"
        ) && !job.contains("setup-node"))
    },
    test("verify uses one command and restores the compile store once") {
      val native = module("native", histos.Native)(ScalaVersion("3.10.1")).clang(histos.ClangMajor(21))
      val text   = render(
        Projects.runnerTools(llvm).docCheck(ships(Ship("libs").next(0, 1, 0)(api, native)), api, native),
        NpmLock.Absent,
      )
      assertTrue(text.exists: body =>
        val job      = slice(body, "verify")
        val affected = slice(body, "affected")
        val checks   = List("workflow", "supply-chain", "versions", "semver-check", "scaladoc")
        val commands = job.linesIterator.filter(_.contains("./histos ")).map(_.trim).toList
        commands.exists(line => line.contains("./histos verify") && !line.contains("&")) &&
        !commands.exists(_.contains("./histos stop")) &&
        !job.contains("wait $pid") &&
        checks.forall(slice(body, _).isEmpty) &&
        waitsForSuccess(job, "affected, compile") && job.contains("actions: read") &&
        job.contains("id: llvm") && job.linesIterator.count(_.contains("id: store")) == 1 &&
        job.linesIterator.count(_.contains(".github/actions/setup@")) == 1 && job.contains("PR_BASE") &&
        !job.contains("HISTOS_CACHE_MODE") && !job.contains("actions/cache/save@") &&
        affected.contains("./histos affected") && !affected.contains("&") && !body.contains("git merge-base"))
    },
    test("custom checks share verify and removed defaults drop their setup") {
      val node       = RunnerTools.empty.copy(node = Some(NodeFloor(25)))
      val web        = module("web", Js)(ScalaVersion("3.10.1"))
      val custom     = VerifyTask.InProcess(JobName("web-tests"), VerifyRun.Tests(histos.TestSelection()))
      val configured = Projects
        .runnerTools(node)
        .withoutVerify(histos.VerifyCheck.SupplyChain, histos.VerifyCheck.SemverCheck)
        .verify(custom)(ships(Ship("libs").next(0, 1, 0)(api)), api, web)
      val text = render(configured, NpmLock.Present)
      assertTrue(text.exists: body =>
        val job = slice(body, "verify")
        job.contains("./histos verify") && job.contains("setup-node") && job.contains("npm ci") &&
        slice(body, "web-tests").isEmpty &&
        !job.contains("histos-osv-") && !job.contains("GH_TOKEN") && !job.contains("actions: read") &&
        !job.contains("PR_BASE"))
    },
    test("a Together projection ending in the full suite folds compile, test, format and cache seeding into verify") {
      import histos.*
      val pack       = TaskName("pack")
      val docs       = SiteJob(JobName("docs"), pack, Site(RepoPath("target/site"), SitePublish.Automatic))
      val plugin     = registered(pack, List(docs))
      val native     = module("native", Native)(scala"3.10.1").clang(ClangMajor(21))
      val test       = VerifyTask.InProcess(JobName("test"), VerifyRun.Tests(TestSelection()))
      val configured = Projects.scalafmt
        .runnerTools(browser.copy(llvm = llvm.llvm))
        .verify(test)
        .projectTasksIn(TaskProjection.Together)
      val graph = configured(api, native).map(_.withPlugins(List(plugin)))
      assertTrue(
        graph.map(Workflow.requiredJobs) == Right(List("verify")),
        render(graph, NpmLock.Absent).exists { body =>
          val verify   = slice(body, "verify")
          val commands = verify.linesIterator.filter(_.contains("./histos ")).map(_.trim).toList
          commands.exists(line => line.contains("./histos verify") && !line.contains("&")) &&
          !verify.contains("./histos stop") && !verify.contains("verify &") &&
          List("format", "affected", "compile", "test", "cache-seed").forall(slice(body, _).isEmpty) &&
          verify.contains("fmt --check") && verify.contains("id: llvm") && verify.contains("id: playwright") &&
          verify.contains("HISTOS_CACHE_MODE") && verify.contains("actions/cache/save@") &&
          slice(body, "docs").contains("needs: [verify, merge-tree]") &&
          slice(body, "pages").contains("needs: [docs, verify, merge-tree]") &&
          slice(body, "dependency-snapshot").contains("needs: [verify, merge-tree]") &&
          List("docs", "pages", "dependency-snapshot").forall(name => acceptsReusedVerify(slice(body, name)))
        },
      )
    },
    test("a toolchain ship runs verify-client and omits the jar verify job") {
      val launcher = module("launcher", Jvm)(ScalaVersion("3.10.1")).assembly(histos.MainClass("tool.Main"))
      val client   = module("client", histos.Native)(ScalaVersion("3.10.1"))
        .clang(histos.ClangMajor(21))
        .main(histos.MainClass("tool.Client"))
      val catalog = ships(Ship("tool").next(0, 1, 0)(launcher, client).toolchain(launcher = launcher, client = client))
      val suite   = VerifyTask.InProcess(JobName("test"), VerifyRun.Tests(TestSelection()))
      val graph   =
        Projects.runnerTools(llvm).verify(suite).projectTasksIn(TaskProjection.Together)(catalog, launcher, client)
      assertTrue(
        graph.map(Workflow.requiredJobs) == Right(List("verify-client")),
        render(graph, NpmLock.Absent).exists { body =>
          val linked = slice(body, "verify-client")
          slice(body, "verify").isEmpty &&
          linked.contains("needs: [merge-tree]") &&
          !linked.contains("client: \"false\"") &&
          linked.contains("./histos verify") && !linked.contains("verify &") &&
          linked.contains("Record the verified pull request tree") &&
          slice(body, "merge-tree").contains("check_name=verify-client")
        },
      )
    },
    test("a focused test or a suite that is followed by another task keeps the stock jobs") {
      import histos.*
      val selection = TestSelection(platforms = PlatformSelection.only(Jvm))
      val focused   = VerifyTask.InProcess(JobName("focused"), VerifyRun.Tests(selection))
      val full      = VerifyTask.InProcess(JobName("full"), VerifyRun.Tests(TestSelection()))
      val later     = VerifyTask.InProcess(JobName("after-tests"), host)
      val together  = Projects.projectTasksIn(TaskProjection.Together)
      val builds    = List(together.verify(focused)(api), together.verify(full).verify(later)(api))
      assertTrue(
        builds.forall(build =>
          render(build, NpmLock.Absent).exists(body => List("compile", "test").forall(slice(body, _).nonEmpty))
        )
      )
    },
    test("a user job cannot collide with the stock verify job") {
      val task = VerifyTask(JobName("verify"), host)
      assertTrue(Projects.verify(task)(api) == Left(BuildError.Ci(histos.CiFault.VerifyJobTaken(task.name))))
    },
    test("main CI runs required verification instead of publishing from skipped PR-only checks") {
      val text = render(Projects.docCheck.scalafmt(api), NpmLock.Absent)
      assertTrue(text.exists: body =>
        List("test", "verify").forall(name => slice(body, name).contains("github.event_name == 'push'")))
    },
    test("affected installs the toolchain and every later job restores it") {
      val text = render(Projects(api), NpmLock.Absent)
      assertTrue(
        text.map { body =>
          val first = slice(body, "affected")
          !first.contains("needs:") && first.contains(".github/actions/setup@") &&
          slice(body, "verify").contains("needs: [affected, compile, merge-tree]") &&
          slice(body, "dependency-snapshot").contains("needs: [affected, verify, merge-tree]") &&
          slice(body, "cache-seed").contains("needs: [affected, compile, verify, merge-tree]")
        } == Right(true)
      )
    },
    test("without formatting, compile requires affected and the whole test job requires compile") {
      val text = render(Projects(api), NpmLock.Absent)
      assertTrue(text.exists: body =>
        val job = slice(body, "test")
        slice(body, "format").isEmpty && waitsForSuccess(slice(body, "compile"), "affected") &&
        waitsForSuccess(job, "affected, compile, verify") && job.contains(
          "needs.affected.outputs.modules"
        ) &&
        !job.contains("strategy:") && body.contains(Setup) && !body.contains("publish:") &&
        !body.contains("install/histos toolchain install"))
    },
    test("a catalog with docs and format installs the pin and sets the semver-check base") {
      val text = render(
        Projects.docCheck.scalafmt(ships(Ship("libs").next(0, 1, 0)(api)), api),
        NpmLock.Absent,
      )
      assertTrue(text.exists: body =>
        !body.contains("\n  publish:\n") && !body.contains("\n  client:\n") && !body.contains("name: host") &&
          slice(body, "test").contains(Setup) &&
          waitsForSuccess(slice(body, "test"), "affected, format, compile, verify") &&
          slice(body, "verify").contains("PR_BASE"))
    },
    test("format gates affected and compile, and compile saves the store later jobs restore") {
      val text = render(
        Projects.docCheck.scalafmt(ships(Ship("libs").next(0, 1, 0)(api)), api),
        NpmLock.Absent,
      )
      assertTrue(text.exists: body =>
        val format   = slice(body, "format")
        val affected = slice(body, "affected")
        val compile  = slice(body, "compile")
        val suite    = slice(body, "test")
        val doc      = slice(body, "verify")
        val seed     = slice(body, "cache-seed")
        !format.contains("needs:") && format.contains("scala-cli") && format.contains("fmt --check .") &&
        format.contains("v1.14.0") &&
        format.contains("7a55547894ecbc9cbf8682c5b2eb3680df0a305dc490e80a491ab873601baaa7") &&
        !format.contains("./histos") && !format.contains("doctor") &&
        affected.linesIterator.contains("    needs: [format]") && !affected.linesIterator.exists(
          _.startsWith("    if:")
        ) &&
        waitsForSuccess(compile, "affected, format") &&
        compile.contains("./histos compile --tests") && compile.contains("actions/cache/save@") &&
        compile.contains("actions: write") && !compile.contains("npm ci") &&
        waitsForSuccess(suite, "affected, format, compile, verify") && suite.contains(
          "actions/cache/restore@"
        ) &&
        !suite.contains("actions/cache/save@") && !suite.contains("actions: write") &&
        doc.contains("needs: [affected, format, compile, merge-tree]") && doc.contains("actions/cache/restore@") &&
        !doc.contains("actions/cache/save@") &&
        seed.contains("needs: [affected, format, compile, verify, merge-tree]") && acceptsReusedVerify(seed))
    },
    test("a workflow-only doctor drops preflight and keeps the supply-chain doctor") {
      val text = render(
        Projects.testLog.supplyChain(SupplyChain(placement = DoctorPlacement.WorkflowJobOnly))(api),
        NpmLock.Absent,
      )
      assertTrue(text.exists: body =>
        val supply = slice(body, "verify")
        !slice(body, "test").contains("--preflight") && !slice(body, "affected").contains("--preflight") &&
        !slice(body, "compile").contains("--preflight") && !supply.contains("--preflight") &&
        supply.contains("./histos verify") && supply.contains("histos-osv-"))
    },
    test("a pin verify task runs on the setup action and does not publish") {
      val task = VerifyTask(JobName("client"), host, ClientLink.Skip)
      val text = render(Projects.scalafmt.verify(task)(api), NpmLock.Absent)
      assertTrue(
        text.map { body =>
          val job = slice(body, "client")
          waitsForSuccess(job, "affected, format, compile") && job.contains("./histos verify --job client") && job
            .contains(Setup)
        } == Right(true),
        text.map(_.contains("toolchain install --client")) == Right(false),
        text.map(_.contains("publish:")) == Right(false),
      )
    },
    test("the browser link audit plugin remains scoped to its own task after affected") {
      val audit = PluginTaskId(PluginId("rocks.earlyeffect.heddle-build"), TaskName("browser-check"))
      val task  = VerifyTask(JobName("browser-check"), VerifyRun.Plugin(audit))
      val text  = render(Projects.scalafmt.verify(task)(api), NpmLock.Absent)
      assertTrue(text.exists: body =>
        val job = slice(body, "browser-check")
        waitsForSuccess(job, "affected, format, compile") && job.contains("./histos verify --job browser-check"))
    },
    test("jsdom with a lockfile runs npm ci after node and before the suite") {
      val web  = module("web", Js)(ScalaVersion("3.10.1")).jsEnv(JsEnv.Jsdom)
      val text = render(Projects.runnerTools(node)(web), NpmLock.Present)
      assertTrue(text.map(body => lockedJs(slice(body, "test"))) == Right(true))
    },
    test("node with a lockfile runs npm ci after node and before the suite") {
      val web  = module("web", Js)(ScalaVersion("3.10.1"))
      val text = render(Projects.runnerTools(node)(web), NpmLock.Present)
      assertTrue(text.map(body => lockedJs(slice(body, "test"))) == Right(true))
    },
    test("a jvm module installs neither node nor npm ci") {
      val absent  = render(Projects.runnerTools(node)(api), NpmLock.Absent)
      val present = render(Projects.runnerTools(node)(api), NpmLock.Present)
      assertTrue(
        absent.map(body => bare(slice(body, "test"))) == Right(true),
        present.map(body => bare(slice(body, "test"))) == Right(true),
      )
    },
    test("javascript without a lockfile installs node and does not run npm ci") {
      val web  = module("web", Js)(ScalaVersion("3.10.1"))
      val text = render(Projects.runnerTools(node)(web), NpmLock.Absent)
      assertTrue(
        text.map { body =>
          val job = slice(body, "test")
          job.contains("setup-node") && !job.contains("npm ci")
        } == Right(true)
      )
    },
    test("playwright on a jvm module does not run npm ci") {
      val text = render(Projects.runnerTools(browser)(api), NpmLock.Present)
      assertTrue(
        text.map { body =>
          val job = slice(body, "test")
          job.contains("setup-node") && job.contains("npm install --prefix") && job.contains("chekhov") &&
          !job.contains("npm ci")
        } == Right(true)
      )
    },
    test("the emitted Playwright step bounds retries and falls back only on dependency failure") {
      val rendered = render(Projects.runnerTools(browser)(api), NpmLock.Absent)
      for
        body <- ZIO.fromEither(rendered)
        script = slice(body, "test").linesIterator
          .dropWhile(!_.startsWith("          dir=\"$HOME/.cache/chekhov/playwright/"))
          .takeWhile(_.startsWith("          "))
          .map(_.drop(10).replace("${{ steps.playwright.outputs.cache-hit }}", "true"))
          .mkString("\n")
        default   <- runPlaywrightScript(script, "default")
        recovered <- runPlaywrightScript(script, "recover")
        exhausted <- runPlaywrightScript(script, "exhausted")
        malformed <- runPlaywrightScript(script, "malformed")
      yield
        val runner                                = "runner sources"
        val azure                                 = "https://azure.archive.ubuntu.com/ubuntu/"
        val canonical                             = "https://archive.ubuntu.com/ubuntu/"
        def updates(output: String): List[String] = output.linesIterator.collect {
          case line if line.startsWith("apt update: ") => line.stripPrefix("apt update: ")
        }.toList
        def installs(output: String): List[String] = output.linesIterator.collect {
          case line if line.startsWith("apt install: ") => line.stripPrefix("apt install: ")
        }.toList
        assertTrue(
          default._1 == 0,
          updates(default._2) == List(runner),
          installs(default._2) == List(runner),
          recovered._1 == 0,
          updates(recovered._2) == List(runner, azure, canonical),
          installs(recovered._2) == List(azure, canonical),
          recovered._2.contains("privileged apt exited 124"),
          recovered._2.contains("privileged apt exited 100"),
          recovered._2.linesIterator.count(_.contains("install exited 1; retrying")) == 2,
          exhausted._1 == 1,
          installs(exhausted._2) == List(azure, canonical),
          malformed._1 == 1,
          malformed._2.contains("Unexpected Playwright apt package list"),
          !malformed._2.contains("privileged apt"),
          List(default, recovered, exhausted, malformed).forall(_._2.linesIterator.contains("apt temp removed")),
        )
    },
    test("a module split guards npm ci and marks only the javascript cell") {
      val web  = module("web", Js)(ScalaVersion("3.10.1"))
      val text = render(Projects.runnerTools(node)(Splits.of(Axis.Module), web, api), NpmLock.Present)
      assertTrue(
        text.map { body =>
          val job = slice(body, "test")
          job.contains("matrix.npm == 'true'") && job.contains("run: \"npm ci\"") &&
          matrixRow(job, "web").contains("npm: \"true\"") && matrixRow(job, "api").contains("npm: \"false\"")
        } == Right(true)
      )
    },
    test("scaladoc and cache-seed install node and do not run npm ci") {
      val web  = module("web", Js)(ScalaVersion("3.10.1"))
      val text = render(
        Projects.runnerTools(node).docCheck(ships(Ship("docs").next(0, 1, 0)(web)), web),
        NpmLock.Present,
      )
      assertTrue(
        text.map { body =>
          val suite = slice(body, "test")
          val seed  = slice(body, "cache-seed")
          val doc   = slice(body, "verify")
          suite.contains("npm ci") && !seed.contains("npm ci") && !doc.contains("npm ci") &&
          !slice(body, "compile").contains("npm ci") && slice(body, "compile").contains("setup-node") &&
          seed.contains("setup-node") && doc.contains("setup-node")
        } == Right(true)
      )
    },
    test("omission leaves only the merge-tree timeout") {
      val text = render(Projects(api), NpmLock.Absent)
      assertTrue(text.exists: body =>
        body.linesIterator.count(_.contains("timeout-minutes")) == 1 &&
          slice(body, "merge-tree").contains("timeout-minutes: 3"))
    },
    test("an explicit job timeout is written on every job, with a shorter merge-tree cap") {
      val text = render(Projects.jobTimeout(JobTimeout.minutes(90))(api), NpmLock.Absent)
      assertTrue(text.exists { body =>
        val lines = body.split("\n", -1)
        val jobs  = lines.count(_.trim.startsWith("runs-on:"))
        val caps  = lines.count(_.trim == "timeout-minutes: 90")
        jobs > 1 && jobs == caps + 1 && slice(body, "merge-tree").contains("timeout-minutes: 3")
      })
    },
  )

  private def gateDecision(scenario: String, skip: Boolean) =
    val fixture = """export GITHUB_REPOSITORY=owner/repo GITHUB_SHA=merged DEFAULT_BRANCH=main GITHUB_OUTPUT=/dev/stdout
                    |export TREE_NOTICE='Histos verified tree' FORCED_PUSH=false
                    |if [[ "$1" == forced ]]; then FORCED_PUSH=true; fi
                    |scenario=$1
                    |fixture_head=0123456789abcdef0123456789abcdef01234567
                    |git() {
                    |  [[ "$*" == 'rev-parse --verify merged^{tree}' ]] || return 2
                    |  printf '%s\n' tree
                    |}
                    |gh() {
                    |  case "$*" in
                    |    'api --paginate --slurp repos/owner/repo/commits/merged/pulls')
                    |      case "$scenario" in
                    |        api-failure) return 1 ;;
                    |        missing-pr) printf '[[]]\n'; return 0 ;;
                    |        direct) merged=older ;;
                    |        *) merged=merged ;;
                    |      esac
                    |      printf '[[{"number":17,"state":"closed","merged_at":"2026-12-04T21:00:00Z","merge_commit_sha":"%s","head":{"sha":"%s"},"base":{"ref":"main","repo":{"full_name":"owner/repo"}}}]]\n' "$merged" "$fixture_head" ;;
                    |    "api repos/owner/repo/git/commits/$fixture_head --jq .tree.sha")
                    |      if [[ "$scenario" == mismatch ]]; then printf 'different\n'; else printf 'tree\n'; fi ;;
                    |    "api --paginate --slurp repos/owner/repo/commits/$fixture_head/check-runs?check_name=verify&filter=all")
                    |      check() {
                    |        printf '{"id":%s,"name":"verify","app":{"slug":"github-actions"},"head_sha":"%s","status":"completed","conclusion":"%s","started_at":"2026-12-04T20:00:00Z","completed_at":"2026-12-04T%s:30:00Z"}' "$1" "$fixture_head" "$2" "$3"
                    |      }
                    |      case "$scenario" in
                    |        checks-error) return 1 ;;
                    |        missing-check) printf '[{"check_runs":[]}]\n'; return 0 ;;
                    |      esac
                    |      printf '[{"check_runs":['
                    |      case "$scenario" in
                    |        failed) check 8 success 20; printf ','; check 9 failure 20 ;;
                    |        late-check) check 9 success 21 ;;
                    |        *) check 9 success 20 ;;
                    |      esac
                    |      printf ']}]\n' ;;
                    |    'api --paginate --slurp repos/owner/repo/check-runs/9/annotations')
                    |      if [[ "$scenario" == wrong-proof ]]; then tree=other; else tree=tree; fi
                    |      printf '[[{"annotation_level":"notice","title":"Histos verified tree","message":"PR 17: %s"}]]\n' "$tree" ;;
                    |    *) return 2 ;;
                    |  esac
                    |}""".stripMargin
    runBash(s"$fixture\n${Workflow.mergeTreeScript()}", scenario).map { case (code, text) =>
      assertTrue(code == 0, text.trim == s"skip-verify=$skip")
    }

  private def runPlaywrightScript(script: String, scenario: String) =
    val fixture = """sandbox=$(mktemp -d)
                    |trap 'rm -rf "$sandbox"' EXIT
                    |export HOME="$sandbox"
                    |mkdir -p "$HOME/.cache/chekhov/playwright/1.62.1/node_modules/playwright"
                    |export scenario=$1
                    |export fixture_bin="$sandbox/bin"
                    |export PATH="$fixture_bin:$PATH"
                    |mkdir "$fixture_bin" "$sandbox/temp"
                    |mktemp() { command mktemp -d "$sandbox/temp/apt.XXXXXXXX"; }
                    |cp() {
                    |  if [ "$1" = -R ] && [ "$2" = /etc/apt/sources.list.d ]; then
                    |    mkdir "$3"
                    |    cat > "$3/ubuntu.sources" <<'SOURCES'
                    |Types: deb
                    |URIs: mirror+file:/etc/apt/apt-mirrors.txt
                    |Suites: resolute resolute-updates
                    |Components: main universe
                    |Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg
                    |SOURCES
                    |  else
                    |    command cp "$@"
                    |  fi
                    |}
                    |npm() { exit 91; }
                    |cat > "$fixture_bin/node" <<'NODE'
                    |#!/bin/bash -e
                    |[[ "$1" == "$HOME/.cache/chekhov/playwright/1.62.1/node_modules/playwright/cli.js" &&
                    |   "$2 $3" == 'install-deps firefox' ]] || exit 92
                    |which sudo >/dev/null
                    |names='fonts-unifont libstdc++6 libgtk-3-0t64'
                    |if [[ "$scenario" == malformed ]]; then names+='; id'; fi
                    |sudo -- sh -c "apt-get update&& apt-get install -y --no-install-recommends $names" || exit 1
                    |NODE
                    |cat > "$fixture_bin/sudo" <<'SUDO'
                    |#!/bin/bash -e
                    |[[ "$1 $2 $3 $4 $5 $6 $7" == '-n -- /usr/bin/timeout --kill-after=5s 180s /bin/bash -c' ]] || exit 93
                    |shift 5
                    |export PATH="$fixture_bin:/usr/bin:/bin"
                    |export privileged_apt=1
                    |"$@" || { code=$?; echo "privileged apt exited $code"; exit "$code"; }
                    |SUDO
                    |cat > "$fixture_bin/apt-get" <<'APT'
                    |#!/bin/bash -e
                    |expected='-o Acquire::Retries=1 -o Acquire::http::Timeout=10 -o Acquire::https::Timeout=10 -o APT::Update::Error-Mode=any'
                    |[[ "$privileged_apt" == 1 && "$1 $2 $3 $4 $5 $6 $7 $8" == "$expected" ]] || exit 94
                    |shift 8
                    |uri='runner sources'
                    |if [[ "$1" == -o && "$2" == Dir::Etc::sourceparts=* ]]; then
                    |  sources="${2#*=}/ubuntu.sources"
                    |  grep -Fxq 'Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg' "$sources"
                    |  grep -Fxq 'Suites: resolute resolute-updates' "$sources"
                    |  grep -Fxq 'Components: main universe' "$sources"
                    |  uri=$(awk '/^URIs:/ { print $2 }' "$sources")
                    |  shift 2
                    |fi
                    |case "$*" in
                    |  update)
                    |    echo "apt update: $uri"
                    |    if [[ "$uri" == 'runner sources' && "$scenario" != default ]]; then exit 124; fi ;;
                    |  'install -y --no-install-recommends fonts-unifont libstdc++6 libgtk-3-0t64')
                    |    echo "apt install: $uri"
                    |    if [[ "$uri" == https://azure.* || "$scenario" == exhausted ]]; then exit 100; fi ;;
                    |  *) exit 95 ;;
                    |esac
                    |APT
                    |chmod +x "$fixture_bin/"*
                    |set +e
                    |(set -e""".stripMargin
    val cleanup = """ )
                    |code=$?
                    |if compgen -G "$sandbox/temp/*" >/dev/null; then exit 96; fi
                    |echo 'apt temp removed'
                    |exit "$code"""".stripMargin
    runBash(s"$fixture\n$script\n$cleanup", scenario)

  private def runBash(script: String, scenario: String) =
    ZIO.scoped:
      for
        process <- ZIO.acquireRelease(
          ZIO.attemptBlocking(
            new ProcessBuilder("bash", "-eo", "pipefail", "-c", script, "bash", scenario)
              .redirectErrorStream(true)
              .start()
          )
        )(process => ZIO.succeed { val _ = process.destroyForcibly() })
        output <- ZIO.fromAutoCloseable(ZIO.succeed(process.getInputStream))
        text   <- ZIO.attemptBlocking(String(output.readAllBytes, UTF_8))
        code   <- ZIO.attemptBlocking(process.waitFor())
      yield (code, text)

  private def acceptsReusedVerify(job: String): Boolean =
    job.contains("needs.verify.result == 'success'") && job.contains("needs.verify.result == 'skipped'") &&
      job.contains("needs.merge-tree.result == 'success'") && job.contains(
        "needs.merge-tree.outputs.skip-verify == 'true'"
      )

  private def waitsForSuccess(job: String, needs: String): Boolean =
    val lines = job.linesIterator.toList
    val runOn =
      "github.event_name == 'pull_request' || github.event_name == 'workflow_dispatch' || github.event_name == 'push'"
    val gate    = s"    needs: [$needs, merge-tree]"
    val parents = needs.split(", ").filterNot(_ == "verify")
    val event   = lines.find(_.startsWith("    if:")).getOrElse("")
    event.contains(runOn) && (
      (lines.contains(s"    needs: [$needs]") && event == s"    if: \"$runOn\"") ||
        (lines.contains(gate) && parents.forall(name => event.contains(s"needs.$name.result == 'success'")) &&
          (if needs.endsWith("verify") then acceptsReusedVerify(job)
           else
             event.contains("&& !(github.event_name == 'push'") && event.contains(
               "needs.merge-tree.outputs.skip-verify == 'true'"
             )))
    )

  /** `npm ci` follows `setup-node`, precedes the suite, and is not the Chekhov prefix install. */
  private def lockedJs(job: String): Boolean =
    val nodeAt = job.indexOf("setup-node")
    val ciAt   = job.indexOf("run: \"npm ci\"")
    val testAt = job.indexOf("./histos test")
    nodeAt >= 0 && ciAt > nodeAt && testAt > ciAt && !job.contains("npm install --prefix") && !job.contains(
      "chekhov"
    ) &&
    !job.contains("matrix.npm")

  private def bare(job: String): Boolean =
    !job.contains("setup-node") && !job.contains("npm ci")

  private def registered(task: TaskName, jobs: List[histos.plugin.CiJob]): RegisteredPlugin =
    val plugin = new HistosPlugin:
      val id                       = PluginId("rocks.earlyeffect.heddle-build")
      def contribute: Contribution =
        Contribution(List(DeclaredTask(task, Seal.Hermetic, Set.empty, Nil, Nil, Nil)), Nil, jobs)
      def run(request: RunRequest) = ZIO.succeed(PluginOutput("", Nil))
    RegisteredPlugin(plugin.id, plugin.contribute)(plugin)

  private def render(
      built: Either[BuildError, ProjectGraph],
      lock: NpmLock,
  ): Either[CiError | BuildError | histos.testrun.TestSelectionError, String] =
    built match
      case Left(error)  => Left(error)
      case Right(graph) =>
        RenderingShip.from(ShipCommit) match
          case Left(error) => Left(error)
          case Right(ship) =>
            given RenderingShip = ship
            given CiBranch      = CiBranch("main")
            Workflow.render(graph, lock)

  private def slice(text: String, name: String): String =
    val lines = text.split("\n", -1).toVector
    val start = lines.indexWhere(_ == s"  $name:")
    lines.lift(start) match
      case None       => ""
      case Some(head) =>
        val rest = lines.drop(start + 1).takeWhile(line => !jobHead(line))
        (head +: rest).mkString("\n")

  private def matrixRow(job: String, name: String): String =
    val lines = job.split("\n", -1).toVector
    val start = lines.indexWhere(_.contains(s"- name: \"$name\""))
    lines.lift(start) match
      case None       => ""
      case Some(head) =>
        val rest = lines.drop(start + 1).takeWhile(line => !line.contains("- name:"))
        (head +: rest).mkString("\n")

  private def jobHead(line: String): Boolean =
    val body = line.dropWhile(_ == ' ')
    line.startsWith("  ") && !line.startsWith("   ") && body.endsWith(":") && body.indexOf(' ') < 0 && body.length > 1
end VerifyJobSpec
