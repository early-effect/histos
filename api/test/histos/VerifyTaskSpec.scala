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
  private val host = VerifyRun.BuiltIn(TaskName("host"))

  private val api = module("api", Jvm)(scala"3.10.1")

  def spec = suite("verify tasks")(
    test("a build that does not ask has no verify task") {
      val built = Projects(api)
      assertTrue(
        built.map(_.verify) == Right(Nil),
        built.map(graph => JobCheck.generated(graph).contains(JobName("publish"))) == Right(false),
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
    test("neither a verify nor a contributed job can reuse the configured supply ID") {
      val name   = JobName("security-check")
      val supply = SupplyChain(checkName = name)
      val verify = Projects.testLog.supplyChain(supply).verify(VerifyTask(name, host))(api)
      val plugin = Projects.testLog
        .supplyChain(supply)(api)
        .flatMap: graph =>
          JobCheck.arrange(graph.withPlugins(List(registered(TaskJob(name, TaskName("pack"))))))
      assertTrue(
        verify == Left(BuildError.Ci(CiFault.VerifyJobTaken(name))),
        plugin == Left(BuildError.Ci(CiFault.RenderedJob(name))),
      )
    },
    test("the supply ID cannot take the ID of a stock job that is emitted") {
      val library       = ships(Ship("libs").next(0, 1, 0)(api))
      val workflow      = JobName("workflow")
      val versions      = JobName("versions")
      val compatibility = JobName("compatibility")
      val snapshot      = JobName("record-deps")
      val cases         = List(
        workflow      -> Projects.testLog.supplyChain(SupplyChain(checkName = workflow))(api),
        versions      -> Projects.testLog.supplyChain(SupplyChain(checkName = versions))(library, api),
        compatibility -> Projects.testLog.supplyChain(SupplyChain(checkName = compatibility))(library, api),
        snapshot      -> Projects.testLog.supplyChain(
          SupplyChain(checkName = snapshot, snapshot = Snapshot.OnPushToDefault(snapshot))
        )(api),
      )
      assertTrue(cases.forall((name, built) => built == Left(BuildError.Ci(CiFault.RenderedJob(name)))))
    },
    test("the supply ID can use names of stock jobs that are not emitted") {
      val absent = List(
        JobName("versions"),
        JobName("compatibility"),
        JobName("compile"),
        JobName("format"),
        JobName("dependency-snapshot"),
      )
      val suite = Projects.testLog.supplyChain(SupplyChain(checkName = JobName("test")))(api.lane(TestLane.Verify))
      assertTrue(
        absent.forall(name =>
          Projects.testLog.supplyChain(SupplyChain(checkName = name, snapshot = Snapshot.Off))().isRight
        ),
        suite.isRight,
      )
    },
    test("only an automatic Pages deploy collides with a supply job named pages in CI") {
      val pages                         = JobName("pages")
      val built                         = Projects.testLog.supplyChain(SupplyChain(checkName = pages))(api)
      def arrange(publish: SitePublish) = built.flatMap: graph =>
        val site = SiteJob(JobName("docs"), TaskName("pack"), Site(RepoPath("target/site"), publish))
        JobCheck.arrange(graph.withPlugins(List(registered(site))))
      assertTrue(
        arrange(SitePublish.Automatic) == Left(BuildError.Ci(CiFault.RenderedJob(pages))),
        arrange(SitePublish.Manual).isRight,
      )
    },
    test("stock job collisions are checked before collapsing IDs and ignore case") {
      val snapshot  = JobName("compile")
      val supply    = JobName("Workflow")
      val collision = Projects.testLog.supplyChain(SupplyChain(snapshot = Snapshot.OnPushToDefault(snapshot)))(api)
      val alias     = Projects.testLog.supplyChain(SupplyChain(checkName = supply))(api)
      assertTrue(
        collision.left.toOption.contains(BuildError.Ci(CiFault.RenderedJob(snapshot))),
        alias.left.toOption.contains(BuildError.Ci(CiFault.RenderedJob(supply))),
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
      val first      = TaskJob(JobName("prepare"), TaskName("pack"), trigger = Trigger.Dispatch, needs = List(supply))
      val alias      = JobName("Prepare")
      val serial     = TaskJob(JobName("serial"), first.task, needs = List(alias))
      val cron       = TaskJob.nightly(JobName("nightly"), first.task, Cron("0 6 * * 1"))
      val split      = TaskJob(JobName("split"), first.task, trigger = Trigger.Paths(::("docs/**", Nil)))
      val configured = Projects.testLog.supplyChain(SupplyChain(checkName = supply))
      def arrange(jobs: TaskJob*) = configured(Uses(List(registered(jobs*).plugin)), api)
      val allowed                 = arrange(first, serial, cron.copy(name = first.name))
      val duplicate               = arrange(first, serial.copy(needs = List(first.name, alias)))
      val cronNeed                = arrange(cron.copy(needs = List(supply)))
      val splitNeed               = arrange(split.copy(needs = List(first.name)), first)
      val ciNeed                  = arrange(serial.copy(needs = List(cron.name)), cron)
      assertTrue(
        allowed.exists(_.supply.checkName == supply),
        duplicate.left.toOption.contains(BuildError.Ci(CiFault.DuplicateNeed(serial.name, alias))),
        cronNeed.left.toOption.contains(BuildError.Ci(CiFault.UnknownNeed(cron.name, supply))),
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
