package histos

import histos.plugin.{
  Contribution,
  DeclaredTask,
  HistosPlugin,
  JobCheck,
  JobName,
  PluginId,
  PluginOutput,
  RegisteredPlugin,
  RepoPath,
  RunRequest,
  Seal,
  Site,
  SiteJob,
  SitePublish,
  TaskJob,
  TaskName,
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

  private def registered(job: histos.plugin.CiJob): RegisteredPlugin =
    val plugin = new HistosPlugin:
      val id                       = PluginId("idle")
      def contribute: Contribution = Contribution(Nil, Nil, Nil)
      def run(request: RunRequest) = ZIO.succeed(PluginOutput("", Nil))
    val task = DeclaredTask(job.task, Seal.Hermetic, Set.empty, Nil, Nil, Nil)
    RegisteredPlugin(plugin.id, Contribution(List(task), Nil, List(job)))(plugin)
end VerifyTaskSpec
