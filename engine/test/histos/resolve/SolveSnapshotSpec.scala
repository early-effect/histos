package histos.resolve

import histos.jdk.Sha256
import histos.suite.HistosSpec
import histos.workspace.Workspace
import histos.{Dep, Platform, ProjectGraph, ProjectName, Resolution, ScalaVersion}

import java.nio.file.{Files, Path}

import zio.{Exit, IO, Ref, Scope, UIO, ZIO, ZLayer}
import zio.test.*

object SolveSnapshotSpec extends HistosSpec:
  private val old         = Sha256("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
  private val fresh       = Sha256("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
  private val snapshotDep = Dep("com.example:heddle:0.16.0-SNAPSHOT")
  private val releaseDep  = Dep("com.example:heddle:1.2.3")

  def spec = suite("solve snapshots")(
    test("a stale snapshot is solved once and then remembered") {
      ZIO.scoped:
        opened(snapshotDep, failRecorded = true).flatMap: harness =>
          for
            classpath <- harness.service.module(harness.cell)
            again     <- harness.service.module(harness.cell)
            report    <- text(ResolutionService.reportPath(harness.repo))
            solved    <- harness.resolves.get
            fetched   <- harness.fetches.get
          yield assertTrue(
            digest(classpath).contains(fresh),
            digest(again).contains(fresh),
            report.contains(fresh.value),
            !report.contains(old.value),
            solved == 1,
            fetched == 0,
          )
    },
    test("a reload does not restore a stale snapshot") {
      ZIO.scoped:
        opened(snapshotDep, failRecorded = true).flatMap: harness =>
          for
            _         <- harness.service.adopt(ProjectGraph.trusted(Nil))
            held      <- harness.service.current
            classpath <- harness.service.module(harness.cell)
            report    <- text(ResolutionService.reportPath(harness.repo))
          yield assertTrue(
            !holds(held, old),
            digest(classpath).contains(fresh),
            report.contains(fresh.value),
          )
    },
    test("a stable cell is fetched and not resolved") {
      ZIO.scoped:
        opened(releaseDep, failRecorded = false).flatMap: harness =>
          for
            classpath <- harness.service.module(harness.cell)
            report    <- text(ResolutionService.reportPath(harness.repo))
            solved    <- harness.resolves.get
            fetched   <- harness.fetches.get
          yield assertTrue(
            digest(classpath).contains(old),
            report.contains(old.value),
            !report.contains(fresh.value),
            solved == 0,
            fetched == 1,
          )
    },
    test("a checksum miss on a stable cell is solved") {
      ZIO.scoped:
        opened(releaseDep, failRecorded = true).flatMap: harness =>
          for
            classpath <- harness.service.module(harness.cell)
            report    <- text(ResolutionService.reportPath(harness.repo))
            solved    <- harness.resolves.get
          yield assertTrue(
            digest(classpath).contains(fresh),
            report.contains(fresh.value),
            solved == 1,
          )
    },
    test("a lock checksum miss is not solved") {
      ZIO.scoped:
        opened(releaseDep, failRecorded = true, resolution = Resolution.Lock).flatMap: harness =>
          for
            exit   <- harness.service.module(harness.cell).exit
            report <- ZIO.attemptBlocking(Files.isRegularFile(ResolutionService.reportPath(harness.repo))).orDie
            pinned <- text(Resolve.lockPath(harness.repo))
            solved <- harness.resolves.get
          yield assertTrue(
            checksum(exit),
            !report,
            pinned.contains(old.value),
            !pinned.contains(fresh.value),
            solved == 0,
          )
    },
  )

  private final class Opened(
      val repo: Path,
      val cell: ResolveCell,
      val service: ResolutionService,
      val resolves: Ref[Int],
      val fetches: Ref[Int],
  )

  private def opened(
      dependency: Dep,
      failRecorded: Boolean,
      resolution: Resolution = Resolution.Solve,
  ): ZIO[Scope, ResolveError, Opened] =
    temp.flatMap: repo =>
      val asked = cellOf(dependency)
      val jar   = repo.resolve("heddle.jar")
      for
        _ <- ZIO.attemptBlocking(Files.write(jar, Array[Byte](1))).orDie
        _ <- Resolve.write(
          ResolutionService.file(repo, resolution),
          DependencyLock(List(Resolve.lockCell(asked, recorded(dependency, old)))),
        )
        resolves <- Ref.make(0)
        fetches  <- Ref.make(0)
        scripted = Scripted(jar, solved(jar, dependency, fresh), if failRecorded then old else fresh, resolves, fetches)
        service <- ResolutionService.open(repo, resolution).provide(ZLayer.succeed[Resolve](scripted))
      yield new Opened(repo, asked, service, resolves, fetches)

  private def cellOf(dependency: Dep): ResolveCell =
    ResolveCell(
      ProjectName("app"),
      List(dependency),
      ScalaVersion("3.3.1"),
      Platform.Jvm,
      Repositories.central,
    )

  private def recorded(dependency: Dep, sha: Sha256): Classpath =
    Classpath(List(artifact(Path.of("missing.jar"), dependency, sha)), Nil)

  private def solved(jar: Path, dependency: Dep, sha: Sha256): Classpath =
    Classpath(List(artifact(jar, dependency, sha)), Nil)

  private def artifact(path: Path, dependency: Dep, sha: Sha256): ResolvedArtifact =
    ResolvedArtifact(
      dependency.organization,
      dependency.name,
      dependency.revision.value,
      path,
      sha,
      Repository.Central,
    )

  private def digest(classpath: Classpath): Option[Sha256] =
    classpath.artifacts match
      case artifact :: Nil => Some(artifact.sha256)
      case _               => None

  private def holds(lock: DependencyLock, sha: Sha256): Boolean =
    lock.cells.exists(_.artifacts.exists(_.sha256 == sha))

  private def checksum(exit: Exit[ResolveError, Classpath]): Boolean =
    exit match
      case Exit.Failure(cause) =>
        cause.failureOption match
          case Some(_: ResolveError.Checksum) => true
          case _                              => false
      case Exit.Success(_) => false

  private def text(path: Path): UIO[String] =
    ZIO.attemptBlocking(if Files.isRegularFile(path) then Files.readString(path) else "").orDie

  private def temp: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("histos-solve")).orDie): path =>
      ZIO.attemptBlocking(Workspace.deleteSync(path)).orDie

  private final class Scripted(
      jar: Path,
      solved: Classpath,
      reject: Sha256,
      resolves: Ref[Int],
      fetches: Ref[Int],
  ) extends Resolve:
    def resolveTool(request: ToolRequest): IO[ResolveError, Classpath] =
      ZIO.dieMessage("resolveTool")

    def resolve(cell: ResolveCell): IO[ResolveError, Classpath] =
      resolves.update(_ + 1).as(solved)

    def fetch(artifact: LockedArtifact): IO[ResolveError, ResolvedArtifact] =
      fetches.update(_ + 1) *>
        (if artifact.sha256 == reject then ZIO.fail(ResolveError.Checksum(jar, artifact.sha256, fresh))
         else
           ZIO.succeed(
             ResolvedArtifact(
               artifact.organization,
               artifact.name,
               artifact.revision,
               jar,
               artifact.sha256,
               artifact.repository,
               artifact.classifier,
             )
           ))

    def resolvePlugin(dependency: Dep, repositories: Repositories): IO[ResolveError, Classpath] =
      ZIO.dieMessage("resolvePlugin")

    def sources(
        organization: String,
        name: String,
        revision: String,
        repository: Repository,
    ): IO[ResolveError, ResolvedArtifact] =
      ZIO.dieMessage("sources")
  end Scripted
end SolveSnapshotSpec
