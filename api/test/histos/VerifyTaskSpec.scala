package histos

import histos.plugin.{
  Contribution,
  Cron,
  DeclaredTask,
  HistosPlugin,
  JobCheck,
  JobName,
  PluginId,
  PluginOutput,
  PluginTaskId,
  RegisteredPlugin,
  RepoPath,
  RunRequest,
  Seal,
  Site,
  SiteJob,
  SitePublish,
  TaskJob,
  TaskName,
  Trigger,
  WorkflowFile,
}
import histos.suite.HistosSpec
import histos.supply.{Snapshot, SupplyChain}
import histos.version.Catalog

import zio.ZIO
import zio.test.*

object VerifyTaskSpec extends HistosSpec:
  private val host: VerifyRun.BuiltIn = VerifyRun.BuiltIn(TaskName("host"))

  private val api = module("api", Jvm)(scala"3.10.1")

  def spec = suite("verify tasks")(
    test("the defaults follow the catalog and doc check independently") {
      import VerifyCheck.*
      val catalog = ships(Ship("libs").next(0, 1, 0)(api))
      val base    = List(VerifyCheck.SupplyChain, Workflow)
      assertTrue(
        Projects(api).map(_.verifyChecks) == Right(base),
        Projects.docCheck(api).map(_.verifyChecks) == Right(base :+ Scaladoc),
        Projects(catalog, api).map(_.verifyChecks) == Right(
          List(VerifyCheck.SupplyChain, Versions, Workflow, SemverCheck)
        ),
        Projects
          .docCheck(catalog, api)
          .map(g => g.verifyChecks.collect { case check: VerifyCheck => check.name(g).value }) ==
          Right(List("supply-chain", "versions", "workflow", "semver-check", "scaladoc")),
      )
    },
    test("inline tasks append in order, omit selected defaults, and do not add jobs") {
      val first  = VerifyTask.InProcess(JobName("workflow"), host)
      val second = VerifyTask.InProcess(JobName("test"), VerifyRun.Tests(TestSelection()))
      val built  = Projects.withoutVerify(VerifyCheck.Workflow).verify(first).verify(second)(api)
      assertTrue(
        built.map(_.verifyChecks) == Right(List(VerifyCheck.SupplyChain, first, second)),
        built.map(g => JobCheck.generated(g).contains(first.name)) == Right(false),
        Projects.verify(first)(api).left.toOption.contains(BuildError.Ci(CiFault.DuplicateVerify(first.name))),
        Projects.withoutVerify(VerifyCheck.values*)(api).map(_.verifyChecks) == Right(Nil),
      )
    },
    test("the Together full-suite tail covers stock compile and test jobs while keeping contributed affected needs") {
      val test     = VerifyTask.InProcess(JobName("test"), VerifyRun.Tests(TestSelection()))
      val task     = TaskJob(JobName("report"), TaskName("pack"), needs = List(JobName("affected")))
      val together = Projects.scalafmt.verify(test).projectTasksIn(TaskProjection.Together)
      val stock    = together(api)
      val plugin   = together(Uses(List(registered(task).plugin)), api)
      val kept     = Set(JobName("verify"), JobName("merge-tree"), JobName("dependency-snapshot"))
      assertTrue(
        stock.flatMap(ProjectTaskPlan(_)).exists(_.tasks.map(_.id.value) == List("supply-chain", "workflow", "test")),
        stock.map(JobCheck.generated) == Right(kept),
        plugin.map(JobCheck.generated) == Right(kept + JobName("affected")),
      )
    },
    test("verify appends a task and does not add a publish job") {
      val task  = VerifyTask(JobName("client"), host, ClientLink.Native)
      val built = Projects.verify(task)(api)
      assertTrue(
        built.map(_.verify) == Right(List(task)),
        built.map { graph =>
          val names = JobCheck.generated(graph)
          names.contains(JobName("client")) && !names.contains(JobName("publish"))
        } == Right(true),
      )
    },
    test("a second verify call appends") {
      val first  = VerifyTask(JobName("client"), host, ClientLink.Native)
      val second = VerifyTask(JobName("bench"), host)
      val built  = Projects.verify(first).verify(second)(api)
      assertTrue(built.map(_.verify) == Right(List(first, second)))
    },
    test("the same verify job twice is rejected") {
      val task  = VerifyTask(JobName("client"), host)
      val built = Projects.verify(task).verify(task)(api)
      assertTrue(built == Left(BuildError.Ci(CiFault.DuplicateVerify(JobName("client")))))
    },
    test("a verify job cannot take the test job") {
      val built = Projects.verify(VerifyTask(JobName("test"), host))(api)
      assertTrue(built == Left(BuildError.Ci(CiFault.VerifyJobTaken(JobName("test")))))
    },
    test("stock task IDs are unique, while plugin job names have their own namespace") {
      val name   = JobName("security-check")
      val supply = SupplyChain(checkName = name)
      val verify = Projects.testLog.supplyChain(supply).verify(VerifyTask(name, host))(api)
      val plugin = Projects.testLog
        .supplyChain(supply)(api)
        .flatMap: graph =>
          JobCheck.arrange(graph.withPlugins(List(registered(TaskJob(name, TaskName("pack"))))))
      assertTrue(verify == Left(BuildError.Ci(CiFault.DuplicateVerify(name))), plugin.isRight)
    },
    test("project tasks share one plan for together, split, and mixed projections") {
      val first      = ProjectTaskId.named("first")
      val second     = ProjectTaskId.named("second")
      val third      = ProjectTaskId.named("third")
      val action     = ProjectAction.Check(host)
      val configured = Projects
        .withoutVerify(VerifyCheck.values*)
        .projectTask(ProjectTask(second, action, List(ProjectNeed(first, Some(TaskHandoff.Receipt)))))
        .projectTask(ProjectTask(first, action))
        .projectTask(ProjectTask(third, action, List(ProjectNeed(second, Some(TaskHandoff.Receipt)))))
      val together = configured(api).flatMap(ProjectTaskPlan(_))
      val split    = configured.projectTasksIn(TaskProjection.Split)(api).flatMap(ProjectTaskPlan(_))
      val mixed    = configured
        .projectTasksIn(TaskProjection.Mixed(List(TaskGroup(JobName("build-checks"), List(first, second)))))(api)
        .flatMap(ProjectTaskPlan(_))
      assertTrue(
        together.exists(p => p.together && p.tasks.map(_.id) == List(first, second, third) && p.transfers.isEmpty),
        split.exists(p =>
          p.jobs.map(_.name.value) == List("verify-first", "verify-second", "verify-third") && p.transfers.size == 2
        ),
        mixed.exists(p =>
          p.jobs.map(_.tasks.map(_.id)) == List(List(first, second), List(third)) &&
            p.jobs.last.needs == List(JobName("build-checks")) && p.transfers.size == 1
        ),
      )
    },
    test("missing declarations, task cycles, and cycles introduced by grouping are rejected") {
      val a      = ProjectTaskId.named("a")
      val b      = ProjectTaskId.named("b")
      val c      = ProjectTaskId.named("c")
      val off    = Projects.withoutVerify(VerifyCheck.values*)
      val check  = ProjectAction.Check(host)
      val first  = ProjectTask(a, check)
      val second = ProjectTask(b, check, List(ProjectNeed(a, Some(TaskHandoff.Receipt))))
      val third  = ProjectTask(c, check, List(ProjectNeed(b, Some(TaskHandoff.Receipt))))
      val ready  = off.projectTask(first).projectTask(second).projectTask(third)
      val badCut = off
        .projectTasksIn(TaskProjection.Split)
        .projectTask(first)
        .projectTask(second.copy(needs = List(ProjectNeed(a))))(api)
      val cycle        = off.projectTask(first.copy(needs = List(ProjectNeed(b)))).projectTask(second)(api)
      val groupedCycle = ready.projectTasksIn(TaskProjection.Mixed(List(TaskGroup(JobName("cycle"), List(a, c)))))(api)
      val disabled     = off.projectTask(first.copy(needs = List(ProjectNeed(ProjectTaskId.named("workflow")))))(api)
      val duplicate = ready.projectTasksIn(TaskProjection.Mixed(List(TaskGroup(JobName("duplicate"), List(a, a)))))(api)
      assertTrue(
        badCut.left.toOption.exists(_.message.contains("declare a receipt or product handoff")),
        cycle.left.toOption.exists(_.message.contains("task dependency cycle")),
        groupedCycle.left.toOption.exists(_.message.contains("verify job dependency cycle")),
        disabled.left.toOption.exists(_.message.contains("unknown or disabled task workflow")),
        duplicate.left.toOption.exists(_.message.contains("assigned to multiple verify groups")),
      )
    },
    test("stock job collisions are checked before collapsing IDs and ignore case") {
      val snapshot  = JobName("compile")
      val verify    = JobName("Verify")
      val collision = Projects.testLog.supplyChain(SupplyChain(snapshot = Snapshot.OnPushToDefault(snapshot)))(api)
      val alias     = Projects.testLog.supplyChain(SupplyChain(snapshot = Snapshot.OnPushToDefault(verify)))(api)
      assertTrue(
        collision.left.toOption.contains(BuildError.Ci(CiFault.RenderedJob(snapshot))),
        alias.left.toOption.contains(BuildError.Ci(CiFault.RenderedJob(verify))),
      )
    },
    test("a plugin gate named pages conflicts with automatic deploy but not with the manual file") {
      val pages = JobName("pages")
      val gate  = VerifyTask(pages, VerifyRun.PluginBeforeTests(PluginTaskId(PluginId("idle"), TaskName("pack"))))
      def arrange(publish: SitePublish) =
        val site = SiteJob(JobName("docs"), TaskName("pack"), Site(RepoPath("target/site"), publish))
        Projects.verify(gate)(Uses(List(registered(site).plugin)), api).flatMap(JobCheck.arrange)
      assertTrue(
        arrange(SitePublish.Automatic).left.toOption.contains(BuildError.Ci(CiFault.VerifyJobTaken(pages))),
        arrange(SitePublish.Manual).exists(_.map(_.file) == List(WorkflowFile.Ci, WorkflowFile.Pages)),
      )
    },
    test("verify and contributed IDs both reject case aliases in CI") {
      val name        = JobName("client")
      val alias       = JobName("Client")
      val verify      = Projects.verify(VerifyTask(name, host)).verify(VerifyTask(alias, host))(api)
      val jobs        = registered(TaskJob(name, TaskName("pack")), TaskJob(alias, TaskName("pack")))
      val contributed = Projects(Uses(List(jobs.plugin)), api)
      assertTrue(
        verify.left.toOption.contains(BuildError.Ci(CiFault.DuplicateVerify(alias))),
        contributed.left.toOption.contains(BuildError.PluginGraph(PluginGraphFault.DuplicateJob(alias))),
      )
    },
    test("only jobs in the same rendered file can satisfy needs") {
      val supply     = JobName("security-check")
      val verify     = JobName("verify")
      val first      = TaskJob(JobName("prepare"), TaskName("pack"), trigger = Trigger.Dispatch, needs = List(verify))
      val alias      = JobName("Prepare")
      val serial     = TaskJob(JobName("serial"), first.task, needs = List(alias))
      val cron       = TaskJob.nightly(JobName("nightly"), first.task, Cron("0 6 * * 1"))
      val split      = TaskJob(JobName("split"), first.task, trigger = Trigger.Paths(::("docs/**", Nil)))
      val configured = Projects.testLog.supplyChain(SupplyChain(checkName = supply))
      def arrange(jobs: TaskJob*) = configured(Uses(List(registered(jobs*).plugin)), api)
      val allowed                 = arrange(first, serial, cron.copy(name = first.name))
      val duplicate               = arrange(first, serial.copy(needs = List(first.name, alias)))
      val cronNeed                = arrange(cron.copy(needs = List(verify)))
      val splitNeed               = arrange(split.copy(needs = List(first.name)), first)
      val ciNeed                  = arrange(serial.copy(needs = List(cron.name)), cron)
      assertTrue(
        allowed.exists(_.supply.checkName == supply),
        duplicate.left.toOption.contains(BuildError.Ci(CiFault.DuplicateNeed(serial.name, alias))),
        cronNeed.left.toOption.contains(BuildError.Ci(CiFault.UnknownNeed(cron.name, verify))),
        splitNeed.left.toOption.contains(BuildError.Ci(CiFault.UnknownNeed(split.name, first.name))),
        ciNeed.left.toOption.contains(BuildError.Ci(CiFault.UnknownNeed(serial.name, cron.name))),
      )
    },
    test("a separate file can reuse a configured supply ID but not a static reserved name") {
      val supply     = JobName("security-check")
      val cron       = TaskJob.nightly(supply, TaskName("pack"), Cron("0 6 * * 1"))
      val configured = Projects.testLog.supplyChain(SupplyChain(checkName = supply))
      val reused     = configured(Uses(List(registered(cron).plugin)), api).flatMap(JobCheck.arrange)
      val reserved   = JobName("Compile")
      val blocked    = Projects(Uses(List(registered(cron.copy(name = reserved)).plugin)))
      assertTrue(
        reused.exists(_.map(_.file) == List(WorkflowFile.Named("histos-security-check.yml"))),
        blocked.left.toOption.contains(BuildError.PluginGraph(PluginGraphFault.ReservedJob(reserved))),
      )
    },
    test("verify cleans only when the build asks") {
      val off  = Projects.verify(VerifyTask.InProcess(JobName("test"), VerifyRun.Tests(TestSelection())))(api)
      val full = Projects.verifyClean(VerifyClean.Full)(api)
      assertTrue(
        off.map(_.verifyClean) == Right(VerifyClean.Off),
        full.map(_.verifyClean) == Right(VerifyClean.Full),
      )
    },
    test("a plugin job cannot reuse a verify task's job name") {
      val job   = registered(TaskJob(JobName("client"), TaskName("pack")))
      val graph = ProjectGraph.trusted(
        Nil,
        Splits.aggregate,
        Catalog.empty,
        None,
        Nil,
        List(job),
        verify = List(VerifyTask(JobName("client"), host)),
      )
      assertTrue(JobCheck.arrange(graph) == Left(BuildError.Ci(CiFault.RenderedJob(JobName("client")))))
    },
  )

  private def registered(jobs: histos.plugin.CiJob*): RegisteredPlugin =
    val tasks  = jobs.map(_.task).distinct.map(DeclaredTask(_, Seal.Hermetic, Set.empty, Nil, Nil, Nil)).toList
    val plugin = new HistosPlugin:
      val id                       = PluginId("idle")
      def contribute: Contribution = Contribution(tasks, Nil, jobs.toList)
      def run(request: RunRequest) = ZIO.succeed(PluginOutput("", Nil))
    RegisteredPlugin(plugin.id, plugin.contribute)(plugin)
end VerifyTaskSpec
