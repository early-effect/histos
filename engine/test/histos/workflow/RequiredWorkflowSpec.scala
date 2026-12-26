package histos.workflow

import histos.*
import histos.plugin.JobName
import histos.suite.HistosSpec
import histos.supply.{Snapshot, SupplyChain}
import histos.testrun.TagName
import histos.version.{CommitSha, ShipToolchain}

import zio.ZIO
import zio.test.*

object RequiredWorkflowSpec extends HistosSpec:
  private val commit          = CommitSha("0123456789abcdef0123456789abcdef01234567")
  private given RenderingShip = RenderingShip(commit)
  private given CiBranch      = CiBranch("main")

  def spec =
    val checks = suite("required workflow")(
      test("one native verify job proves the pull request tree before the default push can reuse its check") {
        for
          graph <- ZIO.fromEither(fixture)
          plan  <- ZIO.fromEither(ProjectTaskPlan(graph))
          yaml  <- ZIO.fromEither(Workflow.render(graph, NpmLock.Absent))
        yield
          val jobs      = workflowJobs(yaml)
          val verify    = job(jobs, "verify")
          val mergeTree = job(jobs, "merge-tree")
          val snapshot  = job(jobs, "dependency-snapshot")
          val pin       = s"uses: early-effect/histos/.github/actions/setup@${commit.value} # ${commit.value}"
          val run       = "      - run: \"./histos verify\""
          val proof     = "      - name: Record the verified pull request tree"
          val runStep   = step(verify, run)
          val proofStep = step(verify, proof)
          assertTrue(
            Workflow.requiredJobs(graph) == List("verify"),
            jobs.collect { case JobHeader(name) => name }.toSet == Set("verify", "merge-tree", "dependency-snapshot"),
            jobs.count(_ == "  verify:") == 1,
            plan.jobs.flatMap(_.tasks).map(_.id.value).takeRight(3) == List("unit", "prepare-toolchain", "integration"),
            verify.contains("    needs: [merge-tree]"),
            when(verify).contains("&& !(github.event_name == 'push'"),
            when(verify).contains("needs.merge-tree.outputs.skip-verify == 'true'"),
            before(verify, pin, run),
            before(verify, "LLVM-21.1.8-Linux-X64.tar.xz", run),
            !verify.exists(_.contains("client: \"false\"")),
            !verify.exists(_.contains("playwright")),
            verify.count(_ == run) == 1,
            !runStep.exists(line => line.startsWith("        continue-on-error:") || line.startsWith("        if:")),
            before(verify, run, proof),
            proofStep.contains("        if: github.event_name == 'pull_request'"),
            proofStep.exists(_.contains("title=Histos verified tree::PR %s: %s")),
            mergeTree.exists(_.contains("check_name=verify&filter=all")),
            mergeTree.exists(_.contains(".name == \"verify\"")),
            mergeTree.exists(_.contains(".conclusion == \"success\"")),
            mergeTree.exists(_.contains("\"$tree\" == \"$head_tree\"")),
            mergeTree.exists(_.contains("--arg proof \"PR $(jq -r .number <<< \"$pr\"): $tree\"")),
            snapshot.contains("    needs: [verify, merge-tree]"),
            when(snapshot).contains("needs.verify.result == 'success'"),
            when(snapshot).contains("needs.verify.result == 'skipped' && needs.merge-tree.result == 'success'"),
            snapshot.contains("      - run: \"./histos doctor --preflight dependency-snapshot\""),
            snapshot.contains("      - run: \"./histos deps snapshot --submit\""),
            before(snapshot, "doctor --preflight dependency-snapshot", "deps snapshot --submit"),
            before(snapshot, "deps snapshot --submit", "GH_TOKEN: ${{ github.token }}"),
            !step(snapshot, "      - run: \"./histos doctor --preflight dependency-snapshot\"")
              .exists(_.contains("GH_TOKEN")),
          )
      },
      test("Together keeps the stock mixed-platform suite alongside tagged JVM verification") {
        for
          graph <- ZIO.fromEither(mixed.projectTasksIn(TaskProjection.Together).verify(required)(launcher, client))
          yaml  <- ZIO.fromEither(Workflow.render(graph, NpmLock.Absent))
        yield
          val jobs = workflowJobs(yaml)
          assertTrue(
            Workflow.requiredJobs(graph).contains("test"),
            job(jobs, "verify").contains("      - run: \"./histos verify\""),
            job(jobs, "test").exists(_.contains("./histos test --affected")),
          )
      },
      test("Together still folds the mixed-platform suite with an unrestricted terminal Tests check") {
        val suite = VerifyTask.InProcess(JobName("suite"), VerifyRun.Tests(TestSelection()))
        for
          graph <- ZIO.fromEither(mixed.projectTasksIn(TaskProjection.Together).verify(suite)(launcher, client))
          yaml  <- ZIO.fromEither(Workflow.render(graph, NpmLock.Absent))
        yield
          val jobs = workflowJobs(yaml)
          assertTrue(
            Workflow.requiredJobs(graph) == List("verify"),
            job(jobs, "verify").contains("      - run: \"./histos verify\""),
            !jobs.contains("  test:"),
          )
      },
      test("a test job installs Node before a Histos preflight can start the daemon") {
        val sona  = Publishing.fromEffect(_ => ZIO.fail(PublishFault.Rejected))
        val tools = mixed.runnerTools(
          RunnerTools.empty.copy(
            llvm = Some(ToolRevision("21.1.8")),
            jdk = Some(JdkFloor(25)),
            node = Some(NodeFloor(25)),
          )
        )
        val browser = module("browser", Platform.Js)(version)
        for
          graph <- ZIO.fromEither(
            tools
              .organization(organization"rocks.earlyeffect")
              .supplyChain(SupplyChain(snapshot = Snapshot.OnPushToDefault(JobName("dependency-snapshot"))))
              .verify(required)
              .projectTasksIn(TaskProjection.Together)(browser)
          )
          files <- ZIO.fromEither(Workflow.renderAll(graph, sona, NpmLock.Absent))
        yield
          val ci   = files.find(_.name == Workflow.fileName).map(_.body).getOrElse("")
          val test = job(workflowJobs(ci), "test")
          assertTrue(before(test, "node-version: \"25\"", "doctor --preflight test"))
      },
      test("the macOS client job installs the JDK floor before it links histos-client") {
        val sona = Publishing.fromEffect(_ => ZIO.fail(PublishFault.Rejected))
        for
          graph <- ZIO.fromEither(fixture)
          files <- ZIO.fromEither(Workflow.renderAll(graph, sona, NpmLock.Absent))
        yield
          val release = files.find(_.name == Workflow.releaseName).map(_.body).getOrElse("")
          val macos   = job(workflowJobs(release), "client-macos-aarch64")
          val kit     = job(workflowJobs(release), "client-kit")
          val publish = job(workflowJobs(release), "release-fixture")
          assertTrue(
            before(macos, "OpenJDK25U-jdk_aarch64_mac_hotspot_25.0.5.1_2.tar.gz", "toolchain client"),
            macos.exists(_.contains("JAVA_HOME=")),
            macos.exists(_.contains("java -Xmx4g --enable-native-access=ALL-UNNAMED -jar")),
            macos.contains("    needs: [client-kit]"),
            macos.exists(_.contains("client: \"false\"")),
            before(macos, "client: \"false\"", "LLVM-21.1.8-macOS-ARM64.tar.xz"),
            macos.exists(_.contains("SDKROOT=$(xcrun --show-sdk-path)")),
            before(macos, "SDKROOT=$(xcrun --show-sdk-path)", "toolchain client"),
            kit.exists(_.contains("./histos publish local fixture")),
            publish.contains("    needs: [client-linux-x86_64, client-linux-aarch64, client-macos-aarch64]"),
            before(publish, "needs: [client-linux-x86_64", "./histos publish release fixture"),
            release.contains("kit-$kit_sha.zip"),
            release.contains("histos-client-linux-x86_64"),
            macos.contains("    runs-on: macos-15"),
          )
      },
      test(
        "explicit replacement rejects splits, copy-index promotion, non-suite modules and a narrow terminal Tests check"
      ) {
        import CiFault.StockSuiteRequirement

        val replacement = mixed.projectTasksIn(TaskProjection.TogetherReplacingStockSuite).verify(required)
        val split       = replacement(Splits.of(Axis.Platform), launcher, client)
        val copyIndex   = replacement.promote(Promote.CopyIndex)(launcher, client)
        val noModules   = replacement()
        val verifyLane  = replacement(launcher, client.lane(TestLane.Verify))
        val narrow      = replacement
          .verify(VerifyTask.InProcess(JobName("suite"), VerifyRun.Tests(jvmTests)))(launcher, client)
        def rejected(requirement: StockSuiteRequirement) =
          Left(BuildError.Ci(CiFault.StockSuiteReplacement(requirement)))
        assertTrue(
          split == rejected(StockSuiteRequirement.UnsplitMatrix),
          copyIndex == rejected(StockSuiteRequirement.RebuildPromotion),
          noModules == rejected(StockSuiteRequirement.SuiteModules),
          verifyLane == rejected(StockSuiteRequirement.SuiteModules),
          narrow == rejected(StockSuiteRequirement.TerminalTests),
        )
      },
    )
    checks @@ TestAspect.tag("unit")
  end spec

  private val JobHeader = "  ([a-zA-Z0-9-]+):".r

  private def workflowJobs(yaml: String): List[String] =
    yaml.linesIterator.dropWhile(_ != "jobs:").drop(1).toList

  private def job(lines: List[String], name: String): List[String] =
    lines.dropWhile(_ != s"  $name:").drop(1).takeWhile(line => !JobHeader.matches(line))

  private def step(lines: List[String], header: String): List[String] =
    lines.dropWhile(_ != header).drop(1).takeWhile(!_.startsWith("      - "))

  private def when(lines: List[String]): String =
    lines.find(_.startsWith("    if: ")).getOrElse("")

  private def before(lines: List[String], earlier: String, later: String): Boolean =
    val from = lines.indexWhere(_.contains(earlier))
    from >= 0 && lines.indexWhere(_.contains(later)) > from

  private val version  = ScalaVersion("3.10.1")
  private val launcher = module("launcher", Platform.Jvm)(version).assembly(MainClass("example.Main"))
  private val client   =
    module("client", Platform.Native)(version).clang(ClangMajor(21)).main(MainClass("example.Client"))
  private val mixed =
    Projects.runnerTools(RunnerTools.empty.copy(llvm = Some(ToolRevision("21.1.8")), jdk = Some(JdkFloor(25))))
  private val jvmTests = TestSelection(platforms = PlatformSelection.only(Platform.Jvm))
  private val required = VerifyTask.InProcess(JobName("unit"), VerifyRun.RequiredTests(jvmTests, TagName("unit")))

  private def fixture =
    val ship      = Ship("fixture").next(0, 1, 0)(launcher).toolchain(launcher, client)
    val toolchain = ShipToolchain(ProjectName("launcher"), ProjectName("client"))
    mixed
      .organization(organization"rocks.earlyeffect")
      .supplyChain(SupplyChain(snapshot = Snapshot.OnPushToDefault(JobName("dependency-snapshot"))))
      .verify(required)
      .verify(VerifyTask.InProcess(JobName("prepare-toolchain"), VerifyRun.PrepareToolchain(toolchain)))
      .verify(VerifyTask.InProcess(JobName("integration"), VerifyRun.RequiredTests(jvmTests, TagName("integration"))))
      .projectTasksIn(TaskProjection.TogetherReplacingStockSuite)(ships(ship), launcher, client)
end RequiredWorkflowSpec
