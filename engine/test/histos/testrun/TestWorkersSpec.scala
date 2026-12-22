package histos.testrun

import histos.*
import histos.build.{BuildNode, ExecutionError}
import histos.plugin.SourceSet
import histos.process.ChildRequest
import histos.resolve.ResolveError
import histos.suite.HistosSpec
import histos.workspace.Workspace

import java.nio.file.{Files, Path}

import zio.{ZIO, durationInt}
import zio.test.*

object TestWorkersSpec extends HistosSpec:
  private val version    = TestExecutionFixtures.version
  private val zioTest    = dep"dev.zio::zio-test:2.1.27"
  private val zioTestSbt = dep"dev.zio::zio-test-sbt:2.1.27"

  private val tests = suite("resident test workers")(
    test("the same classpath reuses one worker") {
      prepared: fixture =>
        ZIO.scoped:
          for
            workers <- TestWorkers.make(1)
            _       <- drain(workers, fixture.first, fixture.note)
            after   <- workers.resident
            _       <- drain(workers, fixture.first, fixture.note)
            again   <- workers.resident
          yield assertTrue(after == 1, again == 1)
    },
    test("a finished worker is evicted when a new classpath needs the only slot") {
      prepared: fixture =>
        ZIO.scoped:
          for
            workers <- TestWorkers.make(1)
            _       <- drain(workers, fixture.first, fixture.note)
            first   <- workers.resident
            _       <- drain(workers, fixture.second, fixture.note)
            second  <- workers.resident
          yield assertTrue(first == 1, second == 1)
    },
  )

  def spec =
    (tests @@ TestAspect.withLiveClock @@ TestAspect.timeout(5.minutes)).provideShared(histos.zinc.Compilers.owned)

  final private case class Prepared(first: ChildRequest, second: ChildRequest, note: ProviderNote)

  private def prepared[E, A](
      use: Prepared => ZIO[Any, E, A]
  ): ZIO[
    histos.zinc.Compilers,
    E | BuildError | ExecutionError | ModuleTestError | histos.workspace.IoFailure | histos.jdk.ToolchainError |
      ResolveError | histos.zinc.GraphCompileError,
    A,
  ] =
    val app = module("app", Jvm)(version).testDependencies(zioTest, zioTestSbt)
    ZIO
      .fromEither(Projects(app))
      .flatMap: graph =>
        TestExecutionFixtures.withGraph(graph): fixture =>
          val stage = CompilationStage(Cell(ProjectName("app"), version, Jvm), SourceSet.Test)
          for
            _ <- Workspace.writeString(
              fixture.repo.resolve("app/src/demo/Main.scala"),
              "package demo\nobject Main:\n  def value: Int = 1\n",
            )
            _ <- Workspace.writeString(
              fixture.repo.resolve("app/test/demo/DemoSpec.scala"),
              """package demo
                |import zio.test.*
                |object DemoSpec extends ZIOSpecDefault:
                |  def spec = suite("demo")(test("ok")(assertTrue(true)))
                |""".stripMargin,
            )
            products <- fixture.ensure(List(BuildNode.Compile(stage)))
            compiled <- ZIO.fromEither(products.require(stage))
            ready    <- setup(fixture, compiled.classpath)
            result   <- use(ready)
          yield result

  private def setup(
      fixture: TestExecutionFixtures.Fixture,
      classpath: List[Path],
  ): ZIO[TestExecutionFixtures.Env, ModuleTestError | histos.workspace.IoFailure, Prepared] =
    for
      runner <- ZIO.serviceWithZIO[ProviderInstall](
        _.classes(fixture.repo, ProjectName("app"), version, fixture.session.jdk, classpath)
      )
      other     <- Workspace.createDirectories(fixture.repo.resolve("other-classes"))
      inventory <- ZIO
        .attemptBlocking:
          val file = fixture.repo.resolve("suites.txt")
          Files.writeString(file, "")
          file
        .mapError(_ => histos.workspace.IoFailure(fixture.repo.resolve("suites.txt"), histos.workspace.IoFault.Write))
      firstWork  <- Workspace.createDirectories(fixture.repo.resolve("worker-a"))
      secondWork <- Workspace.createDirectories(fixture.repo.resolve("worker-b"))
      first = SuiteLaunch.request(
        fixture.repo,
        fixture.session.jdk,
        fixture.runtimes,
        runner,
        classpath,
        ProviderRunner.Worker,
        firstWork,
      )
      second = first.copy(
        classpath = first.classpath.copy(artifacts = classpath :+ other),
        work = secondWork,
      )
    yield Prepared(first, second, ProviderNote("zio.test.sbt.ZTestFramework", inventory, Nil))

  private def drain(
      workers: TestWorkers,
      request: ChildRequest,
      note: ProviderNote,
  ): ZIO[Any, histos.process.ChildError, Unit] =
    workers.run(request, note).runDrain
end TestWorkersSpec
