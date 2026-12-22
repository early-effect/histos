package histos.testrun

import histos.*
import histos.build.{
  BuildEnv,
  BuildExecution,
  BuildNode,
  ExecutionError,
  ExecutionLeaves,
  ExecutionProducts,
  ExecutionRequest,
}
import histos.cache.{ContentStore, LinkerStarts}
import histos.jdk.{Machine, ToolchainError}
import histos.resolve.{CachedResolve, LockedTools, ResolutionService, Resolve, ResolveError}
import histos.schedule.{ActionCache, Histos, Parallelism, Pool, RemoteCache}
import histos.toolchain.Runtimes
import histos.workspace.{IoFailure, IoFault, Workspace}
import histos.zinc.{CompileMemo, CompileSession, CompilerStarts, Compilers, GraphCompile, GraphCompileError}

import java.nio.file.Path

import zio.{Scope, System, ZIO, ZLayer}

private[histos] object TestExecutionFixtures:
  val version = ScalaVersion("3.10.1")
  val nightly = NativeVersion("0.5.13-20261122-fa4437d-SNAPSHOT")
  type Env = BuildEnv & LinkerStarts & LockedTools & ProviderInstall & TestWorkers & Pool

  final case class Fixture(
      repo: Path,
      session: CompileSession,
      runtimes: Runtimes,
      execution: BuildExecution[Env, ExecutionError],
      scheduler: Histos,
  ):
    def ensure(roots: List[BuildNode]): ZIO[Env & Scope, ExecutionError, ExecutionProducts] =
      execution.ensure(ExecutionRequest(session, roots))

    def ensureGenerated(roots: List[BuildNode])(
        generate: (ExecutionRequest, histos.plugin.PluginTaskId, ExecutionProducts) => ZIO[
          Env & Scope,
          ExecutionError,
          histos.build.GeneratedTask[ExecutionError],
        ]
    ): ZIO[Env & Scope, ExecutionError, ExecutionProducts] =
      val leaves = ExecutionLeaves[Env, ExecutionError](
        GraphCompile.stage,
        TestCompile.stage,
        generate,
        (_, cell, mode, _) => ZIO.fail(ExecutionError.Dependency(BuildNode.Link(cell, mode))),
      )
      new BuildExecution(leaves, scheduler).ensure(ExecutionRequest(session, roots))
  end Fixture

  def withGraph[E, A](
      graph: ProjectGraph,
      resolve: ZLayer[Any, Nothing, Resolve] = CachedResolve.layer,
  )(use: Fixture => ZIO[Env & Scope, E, A]): ZIO[
    Compilers,
    E | IoFailure | ToolchainError | ResolveError | GraphCompileError,
    A,
  ] =
    val effect = ZIO.scoped:
      for
        repo       <- Workspace.work("histos-test-execution")
        machine    <- Machine.load(repo)
        jdk        <- GraphCompile.jdk(machine)
        runtimes   <- Runtimes.read(machine, None)
        resolution <- ResolutionService.open(repo, graph)
        lock       <- resolution.current
        tools      <- LockedTools.make(lock, graph, resolution)
        store      <- Workspace.createDirectories(repo.resolve("cas"))
        provider   <- ProviderInstall.make
        workers    <- TestWorkers.make
        pool       <- Pool.make(Parallelism.default.width)
        scheduler  <- Histos.live.build.provideSomeLayer[Scope](ZLayer.succeed(pool)).map(_.get[Histos])
        leaves = ExecutionLeaves[Env, ExecutionError](
          GraphCompile.stage,
          TestCompile.stage,
          (_, task, _) => ZIO.fail(ExecutionError.Dependency(BuildNode.Generate(task))),
          (_, cell, mode, _) => ZIO.fail(ExecutionError.Dependency(BuildNode.Link(cell, mode))),
        )
        fixture = Fixture(
          repo,
          CompileSession(repo, graph, jdk, runtimes.native, lock),
          runtimes,
          new BuildExecution(leaves, scheduler),
          scheduler,
        )
        result <- use(fixture).provideSome[Resolve & Compilers & Scope](
          ZLayer.succeed(resolution),
          ZLayer.succeed(tools),
          ZLayer.succeed(provider),
          ZLayer.succeed(workers),
          ZLayer.succeed(pool),
          ZLayer.succeed(ContentStore.in(store)),
          ZLayer.succeed(ActionCache.miss),
          RemoteCache.off,
          CompilerStarts.live,
          CompileMemo.live,
          LinkerStarts.live,
        )
      yield result
    ZIO.withSystem(System.SystemLive)(effect).provideSomeLayer[Compilers](resolve)

  def checkout(relative: String): ZIO[Any, IoFailure, String] =
    val path = Path.of(relative)
    ZIO
      .attemptBlocking(Option(java.lang.System.getenv("HISTOS_REPO")))
      .mapError(_ => IoFailure(path, IoFault.Read))
      .flatMap:
        case Some(root) if root.nonEmpty => Workspace.readString(Path.of(root).resolve(relative))
        case _                           => ZIO.fail(IoFailure(path, IoFault.Read))
end TestExecutionFixtures
