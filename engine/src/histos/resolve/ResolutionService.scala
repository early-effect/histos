package histos.resolve

import histos.plugin.{LinkStrategy, PluginLoadError, ScalaReleaseDep}
import histos.{Dep, ProjectGraph, Resolution}

import java.nio.file.{Files, Path}

import zio.{IO, Ref, Semaphore, UIO, ZIO, ZLayer}

/** The jars a loaded build fetches. The build file selects [[Resolution]]. Solve remembers a result until
  * [[ResolutionService.adopt]]. A `-SNAPSHOT` revision is solved again when its digest is not the one a solve would
  * fetch. Solve writes `.histos/resolution`. Lock reads the pin and does not solve.
  */
trait ResolutionService:
  def resolution: UIO[Resolution]
  def current: UIO[DependencyLock]
  def adopt(graph: ProjectGraph): IO[ResolveError, Unit]
  def module(cell: ResolveCell): IO[ResolveError, Classpath]
  def tool(request: ToolRequest): IO[ResolveError, Classpath]
  def plugin(
      dependency: Dep,
      link: LinkStrategy,
      repositories: Repositories,
  ): IO[ResolveError, Classpath]

object ResolutionService:
  def reportPath(repo: Path): Path =
    repo.resolve(".histos").resolve("resolution")

  def file(repo: Path, resolution: Resolution): Path =
    resolution match
      case Resolution.Solve => reportPath(repo)
      case Resolution.Lock  => Resolve.lockPath(repo)

  def open(repo: Path, resolution: Resolution): ZIO[Resolve, ResolveError, ResolutionService] =
    ZIO.serviceWithZIO[Resolve]: resolve =>
      load(repo, resolution, resolve, Nil)

  def layer(repo: Path, graph: ProjectGraph): ZLayer[Resolve, ResolveError, ResolutionService] =
    ZLayer.fromZIO(open(repo, graph))

  /** An in-memory pin. A miss fails. Nothing is written. */
  def pinned(lock: DependencyLock): ZLayer[Resolve, Nothing, ResolutionService] =
    ZLayer.fromZIO:
      ZIO.serviceWithZIO[Resolve]: resolve =>
        live(Path.of(""), Resolution.Lock, lock, resolve, persist = false, Nil)

  def open(repo: Path, graph: ProjectGraph): ZIO[Resolve, ResolveError, ResolutionService] =
    ZIO.serviceWithZIO[Resolve]: resolve =>
      load(repo, graph.resolution, resolve, ScalaRelease.of(graph))

  private def load(
      repo: Path,
      resolution: Resolution,
      resolve: Resolve,
      scalaRelease: List[ScalaReleaseDep],
  ): IO[ResolveError, ResolutionService] =
    Resolve
      .readStored(file(repo, resolution), resolution)
      .flatMap: lock =>
        live(repo, resolution, lock, resolve, persist = true, scalaRelease)

  private def live(
      repo: Path,
      resolution: Resolution,
      lock: DependencyLock,
      resolve: Resolve,
      persist: Boolean,
      scalaRelease: List[ScalaReleaseDep],
  ): UIO[ResolutionService] =
    for
      mode     <- Ref.make(resolution)
      state    <- Ref.make(lock)
      memory   <- Ref.make(Map.empty[String, Classpath])
      gate     <- Semaphore.make(1)
      release  <- Ref.make(scalaRelease)
      expected <- Resolve.revision(ResolutionService.file(repo, resolution)).orElseSucceed(None).flatMap(Ref.make(_))
    yield Live(repo, mode, state, memory, gate, resolve, persist, release, expected)

  private final class Live(
      repo: Path,
      mode: Ref[Resolution],
      state: Ref[DependencyLock],
      memory: Ref[Map[String, Classpath]],
      gate: Semaphore,
      resolve: Resolve,
      persist: Boolean,
      release: Ref[List[ScalaReleaseDep]],
      expected: Ref[Option[String]],
  ) extends ResolutionService:
    def resolution: UIO[Resolution] = mode.get

    def current: UIO[DependencyLock] = state.get

    def adopt(graph: ProjectGraph): IO[ResolveError, Unit] =
      if !persist then ZIO.unit
      else
        val selected = graph.resolution
        release.set(ScalaRelease.of(graph)) *> {
          selected match
            case Resolution.Solve =>
              for
                lock <- Resolve.readStored(file(repo, selected), selected)
                now  <- Resolve.revision(file(repo, selected))
                _    <- mode.set(selected)
                _    <- state.set(lock)
                _    <- memory.set(Map.empty)
                _    <- expected.set(now)
              yield ()
            case Resolution.Lock =>
              Resolve
                .readStored(file(repo, selected), selected)
                .flatMap: lock =>
                  mode.set(selected) *> state.set(lock) *> memory.set(Map.empty)
        }

    def module(cell: ResolveCell): IO[ResolveError, Classpath] =
      refresh *> release.get.flatMap: extra =>
        val asked = ScalaRelease.attach(cell, extra)
        val key   = moduleKey(asked)
        remembered(key).flatMap:
          case Some(classpath) => ZIO.succeed(classpath)
          case None            =>
            mode.get
              .zip(state.get)
              .flatMap: (selected, lock) =>
                Resolve.locate(asked, lock) match
                  case Right(held) if ScalaRelease.stale(held.artifacts, asked) && selected == Resolution.Lock =>
                    ZIO.fail(releaseDrift(asked, held))
                  case Right(held) if ScalaRelease.stale(held.artifacts, asked) =>
                    solveModule(asked, key)
                  case Right(held) if selected == Resolution.Solve && changing(held) =>
                    solveModule(asked, key)
                  case Right(held) =>
                    fetch(held.artifacts, held.evictions)
                      .flatMap(keep(key, _))
                      .catchSome:
                        case _: ResolveError.Checksum if selected == Resolution.Solve =>
                          solveModule(asked, key)
                  case Left(error) if selected == Resolution.Lock => ZIO.fail(error)
                  case Left(_)                                    => solveModule(asked, key)

    def tool(request: ToolRequest): IO[ResolveError, Classpath] =
      refresh *> {
        val key = toolKey(request)
        remembered(key).flatMap:
          case Some(classpath) => ZIO.succeed(classpath)
          case None            =>
            mode.get
              .zip(state.get)
              .flatMap: (selected, lock) =>
                lock.tools.find(_.id == request.id) match
                  case None if selected == Resolution.Lock => ZIO.fail(ResolveError.NoTool(request.id))
                  case None                                => solveTool(request, key)
                  case Some(held)                          =>
                    LockedTools.validate(request, held) match
                      case Left(error) if selected == Resolution.Lock                 => ZIO.fail(error)
                      case Left(_)                                                    => solveTool(request, key)
                      case Right(_) if selected == Resolution.Solve && changing(held) =>
                        solveTool(request, key)
                      case Right(_) =>
                        fetch(held.artifacts, held.evictions)
                          .flatMap(keep(key, _))
                          .catchSome:
                            case _: ResolveError.Checksum if selected == Resolution.Solve =>
                              solveTool(request, key)
      }

    def plugin(
        dependency: Dep,
        link: LinkStrategy,
        repositories: Repositories,
    ): IO[ResolveError, Classpath] =
      refresh *> {
        val key = pluginKey(dependency, link)
        remembered(key).flatMap:
          case Some(classpath) => ZIO.succeed(classpath)
          case None            =>
            mode.get
              .zip(state.get)
              .flatMap: (selected, lock) =>
                PluginCells.locate(lock, dependency) match
                  case Right(held) if held.link == link && sameFacts(held, dependency) =>
                    fetch(held.artifacts, Nil)
                      .flatMap(keep(key, _))
                      .catchSome:
                        case _: ResolveError.Checksum if selected == Resolution.Solve =>
                          solvePlugin(dependency, link, repositories, key)
                  case Left(error) if selected == Resolution.Lock =>
                    ZIO.fail(ResolveError.Plugin(error))
                  case Right(_) if selected == Resolution.Lock =>
                    ZIO.fail(
                      ResolveError.Plugin(
                        PluginLoadError.Unlocked(histos.plugin.PluginCoordinate.Published(dependency).render)
                      )
                    )
                  case _ => solvePlugin(dependency, link, repositories, key)
      }

    /** The locked direct is this dependency. A different kind, exclusion list, or series is a different solve. */
    private def sameFacts(held: LockedPlugin, dependency: Dep): Boolean =
      held.directs match
        case direct :: Nil =>
          direct.kind == dependency.kind && direct.exclusions == dependency.exclusions &&
          direct.sbtSeries == dependency.sbtSeries
        case _ => false

    private def solveModule(cell: ResolveCell, key: String): IO[ResolveError, Classpath] =
      gate.withPermit:
        remembered(key).flatMap:
          case Some(classpath) => ZIO.succeed(classpath)
          case None            =>
            mode.get
              .zip(state.get)
              .flatMap: (selected, lock) =>
                Resolve.locate(cell, lock) match
                  case Right(held) if ScalaRelease.stale(held.artifacts, cell) && selected == Resolution.Lock =>
                    ZIO.fail(releaseDrift(cell, held))
                  case Right(held) if ScalaRelease.stale(held.artifacts, cell) =>
                    replaceModule(cell, key, Some(held))
                  case Right(held) if selected == Resolution.Solve && changing(held) =>
                    replaceModule(cell, key, Some(held))
                  case Right(held) =>
                    fetch(held.artifacts, held.evictions)
                      .flatMap(keep(key, _))
                      .catchSome:
                        case _: ResolveError.Checksum if selected == Resolution.Solve =>
                          replaceModule(cell, key, Some(held))
                  case Left(error) if selected == Resolution.Lock => ZIO.fail(error)
                  case Left(_)                                    =>
                    replaceModule(cell, key, None)

    private def solveTool(request: ToolRequest, key: String): IO[ResolveError, Classpath] =
      gate.withPermit:
        remembered(key).flatMap:
          case Some(classpath) => ZIO.succeed(classpath)
          case None            =>
            mode.get
              .zip(state.get)
              .flatMap: (selected, lock) =>
                lock.tools.find(_.id == request.id) match
                  case Some(held)
                      if selected == Resolution.Solve && changing(held) &&
                        LockedTools.validate(request, held).isRight =>
                    replaceTool(request, key, Some(held))
                  case Some(held) if LockedTools.validate(request, held).isRight =>
                    fetch(held.artifacts, held.evictions)
                      .flatMap(keep(key, _))
                      .catchSome:
                        case _: ResolveError.Checksum if selected == Resolution.Solve =>
                          replaceTool(request, key, Some(held))
                  case None if selected == Resolution.Lock =>
                    ZIO.fail(ResolveError.NoTool(request.id))
                  case Some(held) if selected == Resolution.Lock =>
                    ZIO.fromEither(LockedTools.validate(request, held)) *>
                      fetch(held.artifacts, held.evictions).flatMap(keep(key, _))
                  case _ =>
                    replaceTool(request, key, None)

    private def solvePlugin(
        dependency: Dep,
        link: LinkStrategy,
        repositories: Repositories,
        key: String,
    ): IO[ResolveError, Classpath] =
      gate.withPermit:
        remembered(key).flatMap:
          case Some(classpath) => ZIO.succeed(classpath)
          case None            =>
            for
              classpath <- resolve.resolvePlugin(dependency, repositories)
              held      <- Resolve
                .lockPlugin(dependency, link, classpath)
                .provideLayer(zio.ZLayer.succeed(resolve))
              _ <- state.update(putPlugin(_, held))
              _ <- save
              _ <- memory.update(_.updated(key, classpath))
            yield classpath

    /** A floating snapshot is not a pin. A matching digest stays. A different one is written. */
    private def replaceModule(
        cell: ResolveCell,
        key: String,
        previous: Option[LockedCell],
    ): IO[ResolveError, Classpath] =
      for
        classpath <- resolve.resolve(cell)
        held = Resolve.lockCell(cell, classpath)
        _ <- ZIO
          .unless(previous.exists(prior => sameDigests(prior.artifacts, held.artifacts)))(
            state.update(putCell(_, held)) *> save
          )
          .unit
        _ <- memory.update(_.updated(key, classpath))
      yield classpath

    private def replaceTool(
        request: ToolRequest,
        key: String,
        previous: Option[LockedTool],
    ): IO[ResolveError, Classpath] =
      for
        classpath <- resolve.resolveTool(request)
        held = Resolve.lockTool(request, classpath)
        _ <- ZIO.fromEither(LockedTools.validate(request, held))
        _ <- ZIO
          .unless(previous.exists(prior => sameDigests(prior.artifacts, held.artifacts)))(
            state.update(putTool(_, held)) *> save
          )
          .unit
        _ <- memory.update(_.updated(key, classpath))
      yield classpath

    private def changing(cell: LockedCell): Boolean =
      cell.directs.exists(direct => snapshot(direct.revision)) ||
        cell.artifacts.exists(artifact => snapshot(artifact.revision))

    private def changing(tool: LockedTool): Boolean =
      tool.roots.exists(root => snapshot(root.revision)) ||
        tool.artifacts.exists(artifact => snapshot(artifact.revision))

    private def snapshot(revision: String): Boolean =
      revision.endsWith("-SNAPSHOT")

    private def sameDigests(held: List[LockedArtifact], next: List[LockedArtifact]): Boolean =
      held.map(_.sha256) == next.map(_.sha256)

    private def remembered(key: String): UIO[Option[Classpath]] =
      memory.get.flatMap: cached =>
        cached.get(key) match
          case None            => ZIO.succeed(None)
          case Some(classpath) =>
            present(classpath).flatMap: kept =>
              if kept then ZIO.succeed(Some(classpath))
              else memory.update(_.removed(key)).as(None)

    private def present(classpath: Classpath): UIO[Boolean] =
      ZIO
        .attemptBlocking(classpath.artifacts.forall(artifact => Files.isRegularFile(artifact.path)))
        .orElseSucceed(false)

    private def fetch(
        artifacts: List[LockedArtifact],
        evictions: List[Eviction],
    ): IO[ResolveError, Classpath] =
      ZIO.foreach(artifacts)(resolve.fetch).map(Classpath(_, evictions))

    private def keep(key: String, classpath: Classpath): UIO[Classpath] =
      memory.update(_.updated(key, classpath)).as(classpath)

    private def refresh: IO[ResolveError, Unit] =
      if !persist then ZIO.unit
      else
        mode.get.flatMap: selected =>
          val path = ResolutionService.file(repo, selected)
          for
            base <- expected.get
            now  <- Resolve.revision(path)
            _    <- ZIO.whenDiscard(now != base):
              Resolve
                .readStored(path, selected)
                .flatMap: stored =>
                  state.set(stored) *> memory.set(Map.empty) *> expected.set(now)
          yield ()

    private def save: IO[ResolveError, Unit] =
      mode.get.flatMap: selected =>
        if !persist || selected != Resolution.Solve then ZIO.unit
        else
          val path = reportPath(repo)
          for
            base <- expected.get
            lock <- state.get
            _    <- Resolve.commit(path, base, lock)
            next <- Resolve.revision(path)
            _    <- expected.set(next)
          yield ()

    private def releaseDrift(cell: ResolveCell, held: LockedCell): ResolveError =
      ResolveError.LockDrift(
        cell.module,
        cell.scalaVersion,
        cell.platform,
        cell.scope,
        ScalaRelease.moves(held.artifacts, cell),
      )
  end Live

  private def moduleKey(cell: ResolveCell): String =
    val directs = cell.dependencies
      .map(dep =>
        val excluded = dep.exclusions.map(item => s"${item.organization.value}:${item.artifact.value}").mkString(",")
        val series   = dep.sbtSeries.fold("")(value => s":sbt${value.value}")
        s"${dep.organization}:${dep.name}:${dep.revision.value}:${dep.kind}:[$excluded]$series"
      )
      .mkString(",")
    val forced = cell.scalaRelease
      .map(dep => s"${dep.organization.value}:${dep.artifact.value}")
      .sorted
      .mkString(",")
    val force = if forced.isEmpty then "" else s" force[$forced]"
    s"module ${cell.module.value} ${cell.scalaVersion.value} ${cell.platform.token} ${cell.scope.header} $directs$force"

  private def toolKey(request: ToolRequest): String =
    val roots = request.roots
      .map(root => s"${root.organization}:${root.name}:${root.revision}")
      .mkString(",")
    s"tool ${request.id.token} $roots"

  private def pluginKey(dependency: Dep, link: LinkStrategy): String =
    val excluded = dependency.exclusions.map(item => s"${item.organization.value}:${item.artifact.value}").mkString(",")
    val series   = dependency.sbtSeries.fold("")(value => s":sbt${value.value}")
    s"plugin ${dependency.organization}:${dependency.name}:${dependency.revision.value}:${link}:[$excluded]$series"

  private def putCell(lock: DependencyLock, cell: LockedCell): DependencyLock =
    val rest = lock.cells.filterNot: held =>
      held.module == cell.module &&
        held.scalaVersion == cell.scalaVersion &&
        held.platform == cell.platform &&
        held.scope == cell.scope
    lock.copy(cells = rest :+ cell)

  private def putTool(lock: DependencyLock, tool: LockedTool): DependencyLock =
    lock.copy(tools = lock.tools.filterNot(_.id == tool.id) :+ tool)

  private def putPlugin(lock: DependencyLock, plugin: LockedPlugin): DependencyLock =
    val rest = lock.plugins.filterNot: held =>
      held.organization == plugin.organization && held.name == plugin.name && held.revision == plugin.revision
    lock.copy(plugins = rest :+ plugin)
end ResolutionService
