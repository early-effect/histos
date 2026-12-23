package histos.build

import histos.*
import histos.cache.ContentStore
import histos.jdk.{Machine, Toolchain}
import histos.plugin.SourceSet
import histos.resolve.{
  BuildResolvers,
  DependencyLock,
  LockedArtifact,
  LockedCell,
  LockedTool,
  Repositories,
  ResolutionService,
  Resolve,
  ResolveError,
  ResolvedArtifact,
}
import histos.schedule.{Parallelism, RemoteCache}
import histos.suite.HistosSpec
import histos.testrun.{ModuleTestError, SessionFeed, TestFeed, TestedCell, TestMode, TestRun, TestStatus}
import histos.toolchain.Runtimes
import histos.workspace.{IoFailure, IoFault, Workspace}
import histos.zinc.{CacheNote, CompileFeed, CompileMemo, CompileSession, CompilerRequests, CompilerStarts, Compilers}

import java.nio.file.{Files, Path}

import slayer.{Stubbed, any, stub, stubbed}
import zio.*
import zio.test.*

object JvmBuildSpec extends HistosSpec:
  private val version          = ScalaVersion("3.10.1")
  private val upstream         = ProjectName("upstream")
  private val consumer         = ProjectName("consumer")
  private val independent      = ProjectName("independent")
  private val consumerSuite    = TestMain("fixture.ConsumerCheck")
  private val independentSuite = TestMain("fixture.IndependentCheck")
  private val upstreamSource   = "upstream/src/scala/fixture/Upstream.scala"
  private val graph            =
    val library = module("upstream", Jvm)(version)
    Projects.locked(
      library,
      module("consumer", Jvm)(version).dependsOn(library).test(consumerSuite),
      module("independent", Jvm)(version).test(independentSuite),
    )

  def spec =
    val label = "live JVM build"
    val zinc  = zio.test.suite(label)(
      test("a deleted class file is compiled again instead of a disk hit") {
        ZIO.scoped:
          for
            compiler <- ZIO.service[CompilerInput]
            repo     <- Workspace.work("histos-live-jvm-missing")
            project  <- ZIO.fromEither(graph)
            machine  <- Machine.load(repo)
            jdk      <- Toolchain.resolve(machine)
            runtimes <- Runtimes.read(machine, None)
            _        <- writeSources(repo)
            cells = List(upstream, consumer, independent).map(LockedCell(_, version, Platform.Jvm, Nil, Nil, Nil))
            lock  = DependencyLock(cells, tools = List(compiler.tool))
            local = (stubbed[Resolve] >+> ResolutionService.pinned(lock)) ++ CompileMemo.live ++
              CompilerStarts.live ++ RemoteCache.off ++ ZLayer.succeed(ContentStore.in(repo.resolve("cas")))
            result <- missingProduct(CompileSession(repo, project, jdk, runtimes.native, lock), compiler)
              .provideSomeLayer[Scope & Compilers](local)
          yield result
      },
      test(
        "an upstream descriptor edit rebuilds its consumer, replays the edited product, and reruns only affected tests in quick mode"
      ) {
        ZIO.scoped:
          for
            compiler <- ZIO.service[CompilerInput]
            repo     <- Workspace.work("histos-live-jvm")
            project  <- ZIO.fromEither(graph)
            machine  <- Machine.load(repo)
            jdk      <- Toolchain.resolve(machine)
            runtimes <- Runtimes.read(machine, None)
            _        <- writeSources(repo)
            cells = List(upstream, consumer, independent).map(LockedCell(_, version, Platform.Jvm, Nil, Nil, Nil))
            lock  = DependencyLock(cells, tools = List(compiler.tool))
            asked = TestRun(repo, project, List(consumer, independent), jdk, runtimes, TestMode.Run)
            local = (stubbed[Resolve] >+> ResolutionService.pinned(lock)) ++ CompileMemo.live ++
              CompilerStarts.live ++ RemoteCache.off ++ ZLayer.succeed(ContentStore.in(repo.resolve("cas")))
            result <- check(CompileSession(repo, project, jdk, runtimes.native, lock), asked, compiler)
              .provideSomeLayer[Scope & Compilers](local)
          yield result
      },
    )
    val shared = zinc.provideShared(Compilers.owned, compilerInput)
    shared @@ suiteWall(label) @@ TestAspect.tag("integration") @@ TestAspect.withLiveClock @@ TestAspect.withLiveSystem

  private type RuntimeEnv = Resolve & ResolutionService & ContentStore & RemoteCache & CompileMemo & CompilerStarts &
    Compilers & Scope

  private def check(
      session: CompileSession,
      asked: TestRun,
      compiler: CompilerInput,
  ): ZIO[RuntimeEnv & Stubbed[Resolve], ExecutionError | ModuleTestError | IoFailure, TestResult] =
    val upstreamMain    = main(upstream)
    val consumerMain    = main(consumer)
    val independentMain = main(independent)
    val request         = ExecutionRequest(
      session,
      List(consumerMain, independentMain).map(stage => _root_.histos.build.BuildNode.Compile(stage)),
    )
    val consumerCached = TestFeed.Cached(consumer, version, Platform.Jvm, consumerSuite.value)
    val otherCached    = TestFeed.Cached(independent, version, Platform.Jvm, independentSuite.value)
    val otherPassed    = passed(independent, "independent:ok")
    for
      _           <- stub[Resolve](_.fetch(any[LockedArtifact]))(compiler.fetch)
      environment <- ZIO.environment[RuntimeEnv]
      starts      <- ZIO.service[CompilerStarts]
      runtime     <- BuildRuntime.open(None, parallelism = Parallelism(2)).provideEnvironment(environment)
      cold        <- runtime.ensure(request)
      beforeApi   <- ZIO.fromEither(cold.require(upstreamMain)).map(_.api)
      before      <- ZIO.fromEither(cold.require(consumerMain))
      full        <- suites(runtime, asked)
      fullStarts  <- starts.get
      warm        <- suites(runtime, asked.copy(mode = TestMode.Quick))
      warmStarts  <- starts.get
      _           <- Workspace.writeString(
        session.repo.resolve(upstreamSource),
        "package fixture\nobject Upstream { def value: Long = 4294967297L }\n",
      )
      edited       <- runtime.ensure(request)
      afterApi     <- ZIO.fromEither(edited.require(upstreamMain)).map(_.api)
      after        <- ZIO.fromEither(edited.require(consumerMain))
      editedStarts <- starts.get
      classfile = after.classes.resolve("fixture/Consumer$.class")
      bytes    <- product(classfile)
      _        <- Workspace.delete(after.classes) *> Workspace.delete(after.analysis)
      notes    <- Ref.make(Set.empty[CacheNote])
      replayed <- runtime.ensure(request.copy(report = {
        case CompileFeed.Cache(`consumer`, _, _, note) => notes.update(_ + note)
        case _                                         => ZIO.unit
      }))
      restored      <- ZIO.fromEither(replayed.require(consumerMain))
      restoredBytes <- product(restored.classes.resolve("fixture/Consumer$.class"))
      replayNotes   <- notes.get
      replayStarts  <- starts.get
      quick         <- suites(runtime, asked.copy(mode = TestMode.Quick))
      fullAgain     <- suites(runtime, asked)
      afterPassed = passed(consumer, "consumer:4294967297")
      rebuilt     = edited.stages.collect { case (stage, result) if result.compiled.changed => stage }.toSet
    yield assertTrue(
      cold.stages.keySet == Set(upstreamMain, consumerMain, independentMain),
      full == (passed(consumer, "consumer:7") ++ otherPassed),
      warm == Set(consumerCached, otherCached),
      warmStarts == fullStarts,
      beforeApi != afterApi,
      before.compiled.key != after.compiled.key,
      rebuilt == Set(upstreamMain, consumerMain),
      editedStarts == warmStarts + 2,
      replayStarts == editedStarts,
      replayNotes == Set(CacheNote.Store),
      restored.compiled.key == after.compiled.key,
      restored.classpath == after.classpath,
      restoredBytes == bytes,
      quick == (afterPassed + otherCached),
      fullAgain == (afterPassed ++ otherPassed),
    )

  private def missingProduct(
      session: CompileSession,
      compiler: CompilerInput,
  ): ZIO[RuntimeEnv & Stubbed[Resolve], ExecutionError | IoFailure, TestResult] =
    val independentMain = main(independent)
    val request         = ExecutionRequest(
      session,
      List(_root_.histos.build.BuildNode.Compile(independentMain)),
    )
    for
      _           <- stub[Resolve](_.fetch(any[LockedArtifact]))(compiler.fetch)
      environment <- ZIO.environment[RuntimeEnv]
      starts      <- ZIO.service[CompilerStarts]
      runtime     <- BuildRuntime.open(None, parallelism = Parallelism(1)).provideEnvironment(environment)
      cold        <- runtime.ensure(request)
      before      <- ZIO.fromEither(cold.require(independentMain))
      coldStarts  <- starts.get
      classfile = before.classes.resolve("other/Independent$.class")
      bytes   <- product(classfile)
      _       <- Workspace.delete(classfile)
      notes   <- Ref.make(Set.empty[CacheNote])
      rebuilt <- runtime.ensure(request.copy(report = {
        case CompileFeed.Cache(`independent`, _, _, note) => notes.update(_ + note)
        case _                                            => ZIO.unit
      }))
      after <- ZIO.fromEither(rebuilt.require(independentMain))
      restoredPath = after.classes.resolve("other/Independent$.class")
      restored     <- product(restoredPath)
      present      <- ZIO.succeed(Files.isRegularFile(restoredPath))
      rebuildNotes <- notes.get
    yield assertTrue(
      before.classes == after.classes,
      present,
      restored == bytes,
      coldStarts == 1,
      rebuildNotes != Set(CacheNote.Disk),
    )

  private def main(module: ProjectName): CompilationStage =
    CompilationStage(Cell(module, version, Platform.Jvm), SourceSet.Main)

  private def suites(runtime: BuildRuntime, asked: TestRun): IO[ModuleTestError, Set[TestFeed]] =
    runtime
      .tests(asked)
      .collect {
        case SessionFeed.Test(
              feed @ (TestFeed.Begin(_, _, _) | TestFeed.Out(_, _, _, _) | TestFeed.Done(_) |
              TestFeed.Cached(_, _, _, _))
            ) =>
          feed
      }
      .runCollect
      .map(_.toSet)

  private def passed(module: ProjectName, output: String): Set[TestFeed] =
    Set(
      TestFeed.Begin(module, version, Platform.Jvm),
      TestFeed.Out(module, version, Platform.Jvm, output),
      TestFeed.Done(TestedCell(module, version, Platform.Jvm, TestStatus.Passed)),
    )

  private def product(path: Path): IO[IoFailure, Chunk[Byte]] =
    ZIO.attemptBlocking(Chunk.fromArray(Files.readAllBytes(path))).mapError(IoFailure.causedBy(path, IoFault.Read))

  private def writeSources(repo: Path): IO[IoFailure, Unit] =
    ZIO.foreachDiscard(
      List(
        upstreamSource                              -> "package fixture\nobject Upstream { def value: Int = 7 }\n",
        "consumer/src/scala/fixture/Consumer.scala" ->
          "package fixture\nobject Consumer { def render: String = java.lang.String.valueOf(Upstream.value) }\n",
        "consumer/test/fixture/ConsumerCheck.scala" ->
          "package fixture\nobject ConsumerCheck { def main(args: Array[String]): Unit = println(\"consumer:\" + Consumer.render) }\n",
        "independent/src/scala/other/Independent.scala" ->
          "package other\nobject Independent { def render: String = \"independent:ok\" }\n",
        "independent/test/fixture/IndependentCheck.scala" ->
          "package fixture\nobject IndependentCheck { def main(args: Array[String]): Unit = println(other.Independent.render) }\n",
      )
    )((path, text) => Workspace.writeString(repo.resolve(path), text))

  private final case class CompilerInput(tool: LockedTool, files: Map[LockedArtifact, ResolvedArtifact]):
    def fetch(artifact: LockedArtifact): IO[ResolveError, ResolvedArtifact] =
      ZIO
        .fromOption(files.get(artifact))
        .orElseFail(ResolveError.NotFound(artifact.organization, artifact.name, artifact.revision))

  private val compilerInput = ZLayer.fromZIO:
    val request = CompilerRequests.compiler(version, Repositories.central)
    ZIO
      .serviceWithZIO[Resolve](_.resolveTool(request))
      .provideLayer(Resolve.offline(_root_.coursier.cache.CacheDefaults.location.toPath))
      .map: classpath =>
        val files = classpath.artifacts.map: file =>
          LockedArtifact(
            file.organization,
            file.name,
            file.revision,
            file.sha256,
            file.repository,
            file.classifier,
          ) -> file
        val tool = LockedTool(request.id, request.roots, BuildResolvers(Nil).all, files.map(_._1), classpath.evictions)
        CompilerInput(tool, files.toMap)
end JvmBuildSpec
