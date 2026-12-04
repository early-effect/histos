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
  VerifyRun,
  VerifyTask,
  module,
  ships,
}

import java.nio.charset.StandardCharsets.UTF_8
import zio.ZIO
import zio.test.*

object VerifyJobSpec extends HistosSpec:
  private val ShipCommit = "0123456789abcdef0123456789abcdef01234567"
  private val Setup      = "early-effect/histos/.github/actions/setup@"
  private val api        = module("api", Jvm)(ScalaVersion("3.10.1"))
  private val host       = VerifyRun.BuiltIn(TaskName("host"))

  private val llvm: RunnerTools = RunnerTools(None, Some(ToolRevision("21.1.8")), None)
  private val node: RunnerTools = RunnerTools(Some(NodeFloor(25)), None, None)

  private val browser: RunnerTools =
    RunnerTools(Some(NodeFloor(25)), None, Some(ToolRevision("1.62.1")))

  def spec = suite("verify jobs")(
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
      val needs                        = "affected, format, compile, verify, browser-check"
      def gates(body: String): Boolean =
        val test    = slice(body, "test")
        val browser = slice(body, "browser-check")
        waitsForSuccess(test, needs) && test.contains("needs.affected.outputs.modules") &&
        waitsForSuccess(slice(body, "typed-tests"), needs) &&
        waitsForSuccess(slice(body, "compile"), "affected, format") &&
        waitsForSuccess(slice(body, "verify"), "affected, format, compile") &&
        slice(body, "verify").contains("name: \"security-check\"") &&
        waitsForSuccess(browser, "affected") && browser.contains(s"./histos run ${audit.render}") &&
        slice(body, "supply-chain").isEmpty
      assertTrue(
        whole.map(body => gates(body) && !slice(body, "test").contains("strategy:")) == Right(true),
        matrix.map(body => gates(body) && slice(body, "test").contains("matrix:")) == Right(true),
        before.command == VerifyRun.Plugin(audit).command,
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
        waitsForSuccess(job, "affected, format, compile, verify") && job.contains(
          "./histos test api --platform jvm"
        ) && !job
          .contains("./histos run test") &&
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
        job.contains("./histos test cross --platform jvm") && !job.contains("setup-node") && !job.contains(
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
        waitsForSuccess(job, "affected, compile, verify") && job.contains(
          "./histos test --platform js"
        ) &&
        job.contains("setup-node"))
    },
    test("typed tests keep only emitted prerequisites when there are no modules or ships") {
      val task      = VerifyTask(JobName("empty-check"), VerifyRun.Tests(histos.TestSelection()))
      val bare      = render(Projects.verify(task)(), NpmLock.Absent)
      val formatted = render(Projects.scalafmt.verify(task)(), NpmLock.Absent)
      assertTrue(
        bare.map(body =>
          List("test", "compile", "versions", "format").forall(slice(body, _).isEmpty) &&
            waitsForSuccess(slice(body, "empty-check"), "affected, verify")
        ) == Right(true),
        formatted.map(body => waitsForSuccess(slice(body, "empty-check"), "affected, format, verify")) == Right(true),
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
        waitsForSuccess(job, "affected, compile, verify") && job.contains(
          "./histos test native --platform native"
        ) &&
        job.contains("id: llvm") && job.contains(
          "libssl-dev"
        ) && !job.contains("setup-node"))
    },
    test("stock verify names each check and restores the compile store once") {
      val native = module("native", histos.Native)(ScalaVersion("3.10.1")).clang(histos.ClangMajor(21))
      val text   = render(
        Projects.runnerTools(llvm).docCheck(ships(Ship("libs").next(0, 1, 0)(api, native)), api, native),
        NpmLock.Absent,
      )
      assertTrue(text.exists: body =>
        val job        = slice(body, "verify")
        val affected   = slice(body, "affected")
        val checks     = List("Doctor", "Generated workflows", "supply-chain", "Versions", "Compatibility", "Scaladoc")
        val formerJobs = List("workflow", "supply-chain", "versions", "compatibility", "scaladoc")
        val names      = job.linesIterator.collect {
          case line if line.startsWith("      - name: ") =>
            line.stripPrefix("      - name: ").stripPrefix("\"").stripSuffix("\"")
        }.toSet
        checks.forall(names.contains) && names.contains("Start verification server") &&
        formerJobs.forall(slice(body, _).isEmpty) &&
        waitsForSuccess(job, "affected, compile") && job.contains("actions: read") &&
        job.contains("id: llvm") && job.linesIterator.count(_.contains("id: store")) == 1 &&
        job.linesIterator.count(_.contains(".github/actions/setup@")) == 1 &&
        job.contains("run: \"./histos publish check\"") && job.contains("PR_BASE") &&
        job.contains("steps.audit.outcome == 'failure'") && !job.contains("HISTOS_CACHE_MODE") &&
        !job.contains("actions/cache/save@") && !job.contains("doctor --area release") &&
        affected.contains("./histos affected ||") && !body.contains("git merge-base"))
    },
    test("the catalog and doc checks are independently optional") {
      val catalog     = ships(Ship("libs").next(0, 1, 0)(api))
      val docsOnly    = render(Projects.docCheck(api), NpmLock.Absent)
      val catalogOnly = render(Projects(catalog, api), NpmLock.Absent)
      val empty       = render(Projects(), NpmLock.Absent)
      assertTrue(
        docsOnly.exists(body =>
          val job = slice(body, "verify")
          job.contains("./histos run doc") && !job.contains("./histos run versions") &&
          !job.contains("./histos publish check") && !job.contains("actions: read")
        ),
        catalogOnly.exists(body =>
          val job = slice(body, "verify")
          job.contains("./histos run versions") && job.contains("./histos publish check") &&
          !job.contains("./histos run doc") && !job.contains("id: llvm")
        ),
        empty.exists(body =>
          val job = slice(body, "verify")
          waitsForSuccess(job, "affected") && !job.contains("id: store") && job.contains("./histos deps audit")
        ),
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
          slice(body, "verify").contains("needs: [affected, compile]") &&
          slice(body, "dependency-snapshot").contains("needs: [affected]") &&
          slice(body, "cache-seed").contains("needs: [affected, compile]")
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
    test("a catalog with docs and format installs the pin and checks compatibility") {
      val text = render(
        Projects.docCheck.scalafmt(ships(Ship("libs").next(0, 1, 0)(api)), api),
        NpmLock.Absent,
      )
      assertTrue(text.exists: body =>
        !body.contains("\n  publish:\n") && !body.contains("\n  client:\n") && !body.contains("name: host") &&
          slice(body, "test").contains(Setup) &&
          waitsForSuccess(slice(body, "test"), "affected, format, compile, verify") &&
          slice(body, "verify").contains("./histos publish check"))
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
        doc.contains("needs: [affected, format, compile]") && doc.contains("actions/cache/restore@") &&
        !doc.contains("actions/cache/save@") &&
        seed.contains("needs: [affected, format, compile]") && seed.contains("needs.*.result"))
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
        supply.contains("./histos doctor") && supply.contains("./histos workflow --check") &&
        supply.contains("./histos deps audit"))
    },
    test("a pin verify task runs on the setup action and does not publish") {
      val task = VerifyTask(JobName("client"), host, ClientLink.Skip)
      val text = render(Projects.scalafmt.verify(task)(api), NpmLock.Absent)
      assertTrue(
        text.map { body =>
          val job = slice(body, "client")
          waitsForSuccess(job, "affected") && job.contains("./histos run host") && job.contains(Setup)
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
        waitsForSuccess(job, "affected") && job.contains(s"./histos run ${audit.render}"))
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
    test("omission writes no timeout-minutes") {
      val text = render(Projects(api), NpmLock.Absent)
      assertTrue(text.exists(!_.contains("timeout-minutes")))
    },
    test("an explicit job timeout is written on every job") {
      val text = render(Projects.jobTimeout(JobTimeout.minutes(90))(api), NpmLock.Absent)
      assertTrue(text.exists { body =>
        val lines = body.split("\n", -1)
        val jobs  = lines.count(_.trim.startsWith("runs-on:"))
        val caps  = lines.count(_.trim == "timeout-minutes: 90")
        jobs > 0 && jobs == caps
      })
    },
  )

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
    ZIO.scoped:
      for
        process <- ZIO.acquireRelease(
          ZIO.attemptBlocking(
            new ProcessBuilder("bash", "-eo", "pipefail", "-c", s"$fixture\n$script\n$cleanup", "bash", scenario)
              .redirectErrorStream(true)
              .start()
          )
        )(process => ZIO.succeed { val _ = process.destroyForcibly() })
        output <- ZIO.fromAutoCloseable(ZIO.succeed(process.getInputStream))
        text   <- ZIO.attemptBlocking(String(output.readAllBytes, UTF_8))
        code   <- ZIO.attemptBlocking(process.waitFor())
      yield (code, text)

  private def waitsForSuccess(job: String, needs: String): Boolean =
    val lines = job.linesIterator.toList
    lines.contains(s"    needs: [$needs]") && lines.contains(
      "    if: \"github.event_name == 'pull_request' || github.event_name == 'workflow_dispatch' || github.event_name == 'push'\""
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
