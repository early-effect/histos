package histos.bench

import histos.cache.ContentStore
import histos.jdk.{JdkMajor, JdkRuntime, JdkVersion, Sha256Digest}
import histos.native.NativeOrigin
import histos.resolve.{ResolutionService, Resolve}
import histos.schedule.RemoteCache
import histos.toolchain.RuntimeIdentity
import histos.zinc.{CompileSession, CompiledCell, GraphCompile}
import histos.{dep, Platform, ProjectGraph, ProjectName, Projects, ScalaVersion}

import java.nio.file.Path

import zio.{Chunk, IO, ZIO, ZLayer}

final case class CompileRound(cells: List[CompiledCell]):
  def changed(module: String): Boolean =
    cells.exists(cell => cell.module.value == module && cell.changed)

  def unchanged(module: String): Boolean =
    cells.exists(cell => cell.module.value == module && !cell.changed)
end CompileRound

object EngineCompile:
  private val version = ScalaVersion("3.10.1")

  def graphJvm: IO[BenchError, ProjectGraph] =
    ZIO
      .fromEither(
        Projects(
          histos.module("core", Platform.Jvm)(version),
          histos.module("service", Platform.Jvm)(version).dependsOn(histos.module("core", Platform.Jvm)(version)),
          histos
            .module("app", Platform.Jvm)(version)
            .dependsOn(histos.module("service", Platform.Jvm)(version)),
          histos.module("idle", Platform.Jvm)(version),
        )
      )
      .mapError(err => BenchError.Usage(err.toString))

  def libZio: IO[BenchError, ProjectGraph] =
    ZIO
      .fromEither(
        Projects(
          histos.module("lib", Platform.Jvm)(version).libraryDependencies(dep"dev.zio::zio:2.1.27")
        )
      )
      .mapError(err => BenchError.Usage(err.toString))

  def pluginLab: IO[BenchError, ProjectGraph] =
    ZIO
      .fromEither(
        Projects(
          histos.module("echo", Platform.Jvm)(version),
          histos.module("app", Platform.Jvm)(version),
        )
      )
      .mapError(err => BenchError.Usage(err.toString))

  def run(repo: Path, graph: ProjectGraph, names: List[ProjectName]): IO[BenchError, CompileRound] =
    val cas = repo.resolve("cas")
    (for
      _          <- ZIO.attemptBlocking(java.nio.file.Files.createDirectories(cas))
      resolution <- ResolutionService.open(repo, graph)
      lock       <- resolution.current
      home  = Path.of(sys.props.getOrElse("java.home", "."))
      floor = JdkVersion.trusted("25", JdkMajor.trusted(25))
      jdk   = JdkRuntime(
        home,
        floor,
        RuntimeIdentity.Local(home, Sha256Digest.of(Chunk.fromArray(floor.value.getBytes))),
      )
      cells <- GraphCompile
        .run(CompileSession(repo, graph, jdk, NativeOrigin.Central, lock), names, Some(Platform.Jvm))
        .provideSome[Resolve](
          ZLayer.succeed(resolution),
          ZLayer.succeed(ContentStore.in(cas)),
          RemoteCache.off,
        )
    yield CompileRound(cells))
      .mapError(err => BenchError.Usage(err.toString))
      .provide(Resolve.coursier)
end EngineCompile
