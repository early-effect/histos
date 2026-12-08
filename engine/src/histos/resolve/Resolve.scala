package histos.resolve

import histos.jdk.Sha256
import histos.workspace.{IoFailure, IoFault, Workspace}
import histos.plugin.{LinkStrategy, PluginCoordinate, PluginLoadError}
import histos.{Aggregate, Dep, DepKind, LibraryRevision, Module, Platform, ProjectGraph, ProjectName, ScalaVersion}

import java.nio.file.{AtomicMoveNotSupportedException, Files, Path, StandardCopyOption}

import zio.{IO, ULayer, ZIO, ZLayer}

enum PluginUpdate:
  case Keep
  case Replace(cells: List[LockedPlugin])

trait Resolve:
  def resolveTool(request: ToolRequest): IO[ResolveError, Classpath]
  def resolve(cell: ResolveCell): IO[ResolveError, Classpath]

  /** Download one locked artifact from the repository the lock recorded. No transitive solve.
    */
  def fetch(artifact: LockedArtifact): IO[ResolveError, ResolvedArtifact]

  /** Resolve one plugin coordinate as a Scala 3 JVM binary. Plugins are not module cells.
    */
  def resolvePlugin(
      dependency: Dep,
      repositories: Repositories,
  ): IO[ResolveError, Classpath]

  /** Download the sources jar of one locked coordinate. The caller compares the checksum.
    */
  def sources(
      organization: String,
      name: String,
      revision: String,
      repository: Repository,
  ): IO[ResolveError, ResolvedArtifact]
end Resolve

object Resolve:
  def live(cache: Path): ULayer[Resolve] =
    CoursierResolve.layer(cache, CacheMode.Revalidate)

  /** A coordinate already in `cache` is not downloaded again. A missing one is.
    */
  def retained(cache: Path): ULayer[Resolve] =
    CoursierResolve.layer(cache, CacheMode.Retain)

  /** A coordinate is read from `cache`. Nothing is downloaded. */
  def offline(cache: Path): ULayer[Resolve] =
    CoursierResolve.layer(cache, CacheMode.Offline)

  /** Coursier's cache. A file already there is used. A missing coordinate is fetched into that cache.
    */
  def coursier: ULayer[Resolve] =
    CoursierResolve.layer(
      _root_.coursier.cache.CacheDefaults.location.toPath,
      CacheMode.Retain,
    )

  /** Same cache as [[coursier]]. A changing snapshot is resolved again, so a toolchain pack does not mix a new module
    * with a sibling snapshot cached from an earlier publish.
    */
  def recheck: ULayer[Resolve] =
    CoursierResolve.layer(
      _root_.coursier.cache.CacheDefaults.location.toPath,
      CacheMode.Recheck,
    )

  def lockPath(repo: Path): Path =
    repo.resolve("dependencies.lock")

  /** Aggregates have no cell. Order is graph order, then platform, then Scala version. A test cell follows its compile
    * cell.
    */
  def cells(
      graph: ProjectGraph,
      repositories: Repositories,
  ): List[ResolveCell] =
    val release = ScalaRelease.of(graph)
    graph.projects.flatMap:
      case Aggregate(_, _, _) => Nil
      case module: Module     =>
        val name             = module.name
        val platforms        = module.platforms
        val versions         = module.versions
        val dependencies     = module.dependencies
        val testDependencies = module.testDependencies
        platforms.all.flatMap: platform =>
          versions.all.flatMap: version =>
            val compileDeps = Dep.select(dependencies, platform)
            val testDeps    = Dep.select(testDependencies, platform)
            val pinned      = ScalaRelease.forPlatform(release, platform)
            val compile     = ResolveCell(
              name,
              compileDeps,
              version,
              platform,
              repositories,
              ClasspathScope.Compile,
              pinned,
            )
            val tests =
              if testDeps.isEmpty then Nil
              else
                List(
                  ResolveCell(
                    name,
                    compileDeps ++ testDeps,
                    version,
                    platform,
                    repositories,
                    ClasspathScope.Test,
                    pinned,
                  )
                )
            compile :: tests

  def verify(
      repo: Path,
      graph: ProjectGraph,
      repositories: Repositories,
      native: histos.native.NativeOrigin = histos.native.NativeOrigin.Central,
  ): ZIO[Resolve, ResolveError, String] =
    for
      planned <- LockedTools.plan(repo, graph, native)
      modules = cells(graph, repositories)
      _     <- ZIO.foreachDiscard(modules)(prepare)
      lock  <- readLock(repo)
      view  <- LockedTools.make(lock, graph)
      _     <- ZIO.foreachDiscard(planned)(view.materialize)
      lines <- ZIO.foreach(modules)(cell => materialize(cell, lock).as(describe(cell)))
    yield lines.mkString("\n")

  def update(
      repo: Path,
      graph: ProjectGraph,
      repositories: Repositories,
      native: histos.native.NativeOrigin = histos.native.NativeOrigin.Central,
      plugins: PluginUpdate = PluginUpdate.Keep,
  ): ZIO[Resolve, ResolveError, String] =
    for
      planned <- LockedTools.plan(repo, graph, native)
      _       <- ZIO.foreachDiscard(cells(graph, repositories))(prepare)
      solved  <- ZIO.foreach(cells(graph, repositories))(cell =>
        ZIO.serviceWithZIO[Resolve](_.resolve(cell)).map(lockCell(cell, _))
      )
      tools <- ZIO.foreach(planned)(request =>
        ZIO
          .serviceWithZIO[Resolve](_.resolveTool(request))
          .flatMap(classpath =>
            val cell = lockTool(request, classpath)
            ZIO.fromEither(LockedTools.validate(request, cell)).as(cell)
          )
      )
      path = lockPath(repo)
      prior <- read(path).catchSome { case ResolveError.NoLock(_) =>
        ZIO.succeed(DependencyLock(Nil))
      }
      kept = plugins match
        case PluginUpdate.Keep           => prior.plugins
        case PluginUpdate.Replace(cells) => cells
      _ <- write(path, DependencyLock(solved, kept, tools))
    yield path.toString

  /** Solve this graph and write `.histos/resolution`. A solved build has no lock. Deps commands call this when the
    * report is missing, so CI can audit without compiling first.
    */
  def remember(
      repo: Path,
      graph: ProjectGraph,
      repositories: Repositories,
      native: histos.native.NativeOrigin = histos.native.NativeOrigin.Central,
  ): ZIO[Resolve, ResolveError, Unit] =
    for
      planned <- LockedTools.plan(repo, graph, native)
      _       <- ZIO.foreachDiscard(cells(graph, repositories))(prepare)
      solved  <- ZIO.foreach(cells(graph, repositories))(cell =>
        ZIO.serviceWithZIO[Resolve](_.resolve(cell)).map(lockCell(cell, _))
      )
      tools <- ZIO.foreach(planned)(request =>
        ZIO
          .serviceWithZIO[Resolve](_.resolveTool(request))
          .flatMap(classpath =>
            val cell = lockTool(request, classpath)
            ZIO.fromEither(LockedTools.validate(request, cell)).as(cell)
          )
      )
      _ <- write(ResolutionService.reportPath(repo), DependencyLock(solved, Nil, tools))
    yield ()

  private[resolve] def lockTool(request: ToolRequest, classpath: Classpath): LockedTool =
    LockedTool(
      request.id,
      request.roots,
      Repositories.ordered(request.repositories),
      classpath.artifacts.map(artifact =>
        LockedArtifact(
          artifact.organization,
          artifact.name,
          artifact.revision,
          artifact.sha256,
          artifact.repository,
          artifact.classifier,
        )
      ),
      classpath.evictions,
    )

  def verifyTools(
      repo: Path,
      graph: ProjectGraph,
      native: histos.native.NativeOrigin = histos.native.NativeOrigin.Central,
  ): ZIO[Resolve, ResolveError, Unit] =
    for
      planned <- LockedTools.plan(repo, graph, native)
      lock    <- readLock(repo)
      tools   <- LockedTools.make(lock, graph)
      _       <- ZIO.foreachDiscard(planned)(tools.materialize)
    yield ()

  def check(
      repo: Path,
      graph: ProjectGraph,
      repositories: Repositories,
      native: histos.native.NativeOrigin = histos.native.NativeOrigin.Central,
  ): ZIO[Resolve, ResolveError, String] =
    for
      planned <- LockedTools.plan(repo, graph, native)
      modules = cells(graph, repositories)
      _     <- ZIO.foreachDiscard(modules)(prepare)
      lock  <- readLock(repo)
      view  <- LockedTools.make(lock, graph)
      _     <- ZIO.foreachDiscard(planned)(view.materialize)
      lines <- ZIO.foreach(modules): cell =>
        for
          locked <- ZIO.fromEither(locate(cell, lock))
          fresh  <- ZIO.serviceWithZIO[Resolve](_.resolve(cell))
          _      <- ZIO.fromEither(agree(cell, fresh, locked))
        yield describe(cell)
    yield lines.mkString("\n")

  def planPlugins(
      requests: List[PluginRequest],
      repositories: Repositories,
  ): ZIO[Resolve, ResolveError, List[LockedPlugin]] =
    ZIO.foreach(requests.collect { case PluginRequest.Dep(dependency, link) =>
      (dependency, link)
    }): (dependency, link) =>
      ZIO
        .serviceWithZIO[Resolve](_.resolvePlugin(dependency, repositories))
        .flatMap(classpath => lockPlugin(dependency, link, classpath))

  /** Resolve each header coordinate and write those plugin cells, keeping module cells already there. The write happens
    * only after every coordinate resolves. A failure leaves the previous file.
    */
  def updatePlugins(
      repo: Path,
      requests: List[PluginRequest],
      repositories: Repositories,
  ): ZIO[Resolve, ResolveError, String] =
    val requested = requests.collect { case PluginRequest.Dep(dependency, link) =>
      (dependency, link)
    }
    if requested.isEmpty then ZIO.succeed("")
    else
      for
        solved <- ZIO.foreach(requested): (dependency, link) =>
          ZIO
            .serviceWithZIO[Resolve](_.resolvePlugin(dependency, repositories))
            .flatMap: classpath =>
              lockPlugin(dependency, link, classpath)
        path = lockPath(repo)
        prior <- read(path).foldZIO(
          {
            case ResolveError.NoLock(_) => ZIO.succeed(DependencyLock(Nil))
            case other                  => ZIO.fail(other)
          },
          ZIO.succeed,
        )
        _ <- write(path, DependencyLock(prior.cells, solved, prior.tools))
      yield path.toString

  /** A published pin with no lock cell is `Unlocked` and does not compile.
    */
  def requirePlugins(
      repo: Path,
      requests: List[PluginRequest],
  ): ZIO[Resolve, ResolveError, Unit] =
    val dependencies = requests.collect { case PluginRequest.Dep(dependency, _) =>
      dependency
    }
    if dependencies.isEmpty then ZIO.unit
    else
      val path = lockPath(repo)
      read(path).foldZIO(
        {
          case ResolveError.NoLock(_) =>
            dependencies match
              case head :: _ =>
                ZIO.fail(
                  ResolveError.Plugin(
                    PluginLoadError.Unlocked(
                      PluginCoordinate.Published(head).render
                    )
                  )
                )
              case Nil => ZIO.fail(ResolveError.NoLock(path))
          case other => ZIO.fail(other)
        },
        lock =>
          ZIO.foreachDiscard(dependencies): dependency =>
            ZIO
              .fromEither(PluginCells.locate(lock, dependency))
              .mapError(error => ResolveError.Plugin(error)),
      )

  /** Re-resolve plugin cells and fail when the fresh classpath disagrees with the lock.
    */
  def checkPlugins(
      repo: Path,
      requests: List[PluginRequest],
      repositories: Repositories,
  ): ZIO[Resolve, ResolveError, Unit] =
    val dependencies = requests.collect { case PluginRequest.Dep(dependency, _) =>
      dependency
    }
    if dependencies.isEmpty then ZIO.unit
    else
      for
        lock          <- read(lockPath(repo))
        pluginVersion <- pluginScala
        _             <- ZIO.foreachDiscard(dependencies): dependency =>
          lock.plugins.find(plugin =>
            plugin.organization == dependency.organization &&
              plugin.name == dependency.name &&
              plugin.revision == dependency.revision.value
          ) match
            case None =>
              ZIO.fail(
                ResolveError.NotFound(
                  dependency.organization,
                  ArtifactName.of(dependency, pluginVersion, Platform.Jvm),
                  dependency.revision.value,
                )
              )
            case Some(locked) =>
              for
                fresh <- ZIO.serviceWithZIO[Resolve](
                  _.resolvePlugin(dependency, repositories)
                )
                _ <- ZIO.fromEither(agreePlugin(dependency, fresh, locked))
                _ <- checkSource(locked)
              yield ()
      yield ()

  /** Compare directs, then download each locked jar. Does not re-solve. */
  def materialize(
      cell: ResolveCell,
      lock: DependencyLock,
  ): ZIO[Resolve, ResolveError, Classpath] =
    for
      _         <- prepare(cell)
      locked    <- ZIO.fromEither(locate(cell, lock))
      artifacts <- ZIO.foreach(locked.artifacts)(artifact => ZIO.serviceWithZIO[Resolve](_.fetch(artifact)))
    yield Classpath(artifacts, locked.evictions)

  private[resolve] def prepare(cell: ResolveCell): IO[ResolveError, Unit] =
    cell.platform match
      case Platform.Jvm | Platform.Js | Platform.Native =>
        cell.dependencies.find(ranged) match
          case Some(dependency) => ZIO.fail(ResolveError.Range(dependency))
          case None             => ZIO.unit

  private[resolve] def locate(
      cell: ResolveCell,
      lock: DependencyLock,
  ): Either[ResolveError, LockedCell] =
    lock.cells.find(same(cell)) match
      case None                                            => Left(drifted(cell, Nil))
      case Some(locked) if locked.directs != directs(cell) =>
        Left(drifted(cell, moved(locked.directs.map(directToken), directs(cell).map(directToken))))
      case Some(locked) => Right(locked)

  private def agree(
      cell: ResolveCell,
      fresh: Classpath,
      locked: LockedCell,
  ): Either[ResolveError, Unit] =
    val got = fresh.artifacts.map(artifact =>
      (
        artifact.organization,
        artifact.name,
        artifact.revision,
        artifact.repository,
      )
    )
    val want = locked.artifacts.map(artifact =>
      (
        artifact.organization,
        artifact.name,
        artifact.revision,
        artifact.repository,
      )
    )
    val freshTokens =
      fresh.artifacts.map(artifact => s"${artifact.organization}:${artifact.name}:${artifact.revision}")
    val lockedTokens =
      locked.artifacts.map(artifact => s"${artifact.organization}:${artifact.name}:${artifact.revision}")
    val freshEvict = fresh.evictions.map(eviction =>
      s"${eviction.organization}:${eviction.name}:${eviction.requested}->${eviction.selected}"
    )
    val lockedEvict = locked.evictions.map(eviction =>
      s"${eviction.organization}:${eviction.name}:${eviction.requested}->${eviction.selected}"
    )
    if got != want || fresh.evictions != locked.evictions then
      Left(drifted(cell, moved(lockedTokens ++ lockedEvict, freshTokens ++ freshEvict)))
    else
      fresh.artifacts
        .zip(locked.artifacts)
        .collectFirst:
          case (artifact, lockedArtifact) if artifact.sha256 != lockedArtifact.sha256 =>
            ResolveError.Checksum(
              artifact.path,
              lockedArtifact.sha256,
              artifact.sha256,
            )
      match
        case Some(error) => Left(error)
        case None        => Right(())

  private[resolve] def lockCell(cell: ResolveCell, classpath: Classpath): LockedCell =
    LockedCell(
      cell.module,
      cell.scalaVersion,
      cell.platform,
      directs(cell),
      classpath.artifacts.map(artifact =>
        LockedArtifact(
          artifact.organization,
          artifact.name,
          artifact.revision,
          artifact.sha256,
          artifact.repository,
          artifact.classifier,
        )
      ),
      classpath.evictions,
      cell.scope,
    )

  private def directs(cell: ResolveCell): List[LockedDirect] =
    cell.dependencies.map(dependency =>
      LockedDirect(
        dependency.organization,
        dependency.name,
        dependency.revision.value,
        dependency.kind,
        dependency.exclusions,
        dependency.sbtSeries,
      )
    )

  private def same(cell: ResolveCell)(locked: LockedCell): Boolean =
    locked.module == cell.module &&
      locked.scalaVersion == cell.scalaVersion &&
      locked.platform == cell.platform &&
      locked.scope == cell.scope

  private def drifted(cell: ResolveCell, changed: List[String]): ResolveError =
    ResolveError.LockDrift(
      cell.module,
      cell.scalaVersion,
      cell.platform,
      cell.scope,
      changed,
    )

  private def directToken(direct: LockedDirect): String =
    val separator = direct.kind match
      case DepKind.Java   => ":"
      case DepKind.Binary => "::"
      case DepKind.Full   => ":::"
    val excluded = direct.exclusions
      .map(item => s"-${item.organization.value}:${item.artifact.value}")
      .mkString
    val series = direct.sbtSeries.fold("")(value => s" sbt${value.value}")
    s"${direct.organization}$separator${direct.name}:${direct.revision}$excluded$series"

  /** `lock` lines are in the file. `graph` lines are what this resolve computed. */
  private def moved(locked: List[String], fresh: List[String]): List[String] =
    val gone  = locked.toSet -- fresh.toSet
    val added = fresh.toSet -- locked.toSet
    gone.toList.sorted.map(item => s"lock $item") ++ added.toList.sorted.map(item => s"graph $item")

  private def describe(cell: ResolveCell): String =
    val base =
      s"${cell.module.value} ${cell.scalaVersion.value} ${PlatformToken.render(cell.platform)}"
    cell.scope match
      case ClasspathScope.Compile => base
      case ClasspathScope.Test    => s"$base test"

  /** The one reader of `dependencies.lock`. */
  private[histos] def readLock(repo: Path): IO[ResolveError, DependencyLock] =
    read(lockPath(repo))

  /** Solve treats a missing or empty report as no cells. Lock requires the pin.
    */
  private[resolve] def readStored(
      path: Path,
      resolution: histos.Resolution,
  ): IO[ResolveError, DependencyLock] =
    resolution match
      case histos.Resolution.Lock  => read(path)
      case histos.Resolution.Solve =>
        read(path).catchSome:
          case ResolveError.NoLock(_)             => ZIO.succeed(DependencyLock(Nil))
          case ResolveError.Lock(LockError.Empty) => ZIO.succeed(DependencyLock(Nil))

  private def read(path: Path): IO[ResolveError, DependencyLock] =
    Workspace
      .readIfPresent(path)
      .mapError(failure => ResolveError.Io(failure))
      .flatMap:
        case None       => ZIO.fail(ResolveError.NoLock(path))
        case Some(text) =>
          ZIO.fromEither(
            DependencyLock.parse(text).left.map(ResolveError.Lock(_))
          )

  private[resolve] def lockPlugin(
      dependency: Dep,
      link: LinkStrategy,
      classpath: Classpath,
  ): ZIO[Resolve, ResolveError, LockedPlugin] =
    sourceOf(dependency, link, classpath).map: source =>
      LockedPlugin(
        dependency.organization,
        dependency.name,
        dependency.revision.value,
        link,
        List(
          LockedDirect(
            dependency.organization,
            dependency.name,
            dependency.revision.value,
            dependency.kind,
            dependency.exclusions,
            dependency.sbtSeries,
          )
        ),
        classpath.artifacts.map(artifact =>
          LockedArtifact(
            artifact.organization,
            artifact.name,
            artifact.revision,
            artifact.sha256,
            artifact.repository,
            artifact.classifier,
          )
        ),
        source,
      )

  /** `Source` and `BinaryOrSource` record the sources classifier. `ExactBinary` omits the line.
    */
  private def sourceOf(
      dependency: Dep,
      link: LinkStrategy,
      classpath: Classpath,
  ): ZIO[Resolve, ResolveError, Option[LockedArtifact]] =
    link match
      case LinkStrategy.Source | LinkStrategy.BinaryOrSource =>
        pluginScala.flatMap: pluginVersion =>
          val published =
            ArtifactName.of(dependency, pluginVersion, Platform.Jvm)
          classpath.artifacts.find(artifact =>
            artifact.organization == dependency.organization &&
              artifact.name == published &&
              artifact.revision == dependency.revision.value
          ) match
            case None =>
              ZIO.fail(
                ResolveError.NotFound(
                  dependency.organization,
                  published,
                  dependency.revision.value,
                )
              )
            case Some(direct) =>
              ZIO
                .serviceWithZIO[Resolve](
                  _.sources(
                    direct.organization,
                    direct.name,
                    direct.revision,
                    direct.repository,
                  )
                )
                .map: fetched =>
                  Some(
                    LockedArtifact(
                      fetched.organization,
                      fetched.name,
                      fetched.revision,
                      fetched.sha256,
                      fetched.repository,
                    )
                  )
      case LinkStrategy.ExactBinary | LinkStrategy.Api => ZIO.succeed(None)

  /** Re-fetch a recorded sources line. A cell with no line does not touch the network.
    */
  private def checkSource(
      locked: LockedPlugin
  ): ZIO[Resolve, ResolveError, Unit] =
    locked.source match
      case None         => ZIO.unit
      case Some(source) =>
        ZIO
          .serviceWithZIO[Resolve](
            _.sources(
              source.organization,
              source.name,
              source.revision,
              source.repository,
            )
          )
          .flatMap: fetched =>
            if fetched.sha256 == source.sha256 then ZIO.unit
            else
              ZIO.fail(
                ResolveError
                  .Checksum(fetched.path, source.sha256, fetched.sha256)
              )

  private def agreePlugin(
      dependency: Dep,
      fresh: Classpath,
      locked: LockedPlugin,
  ): Either[ResolveError, Unit] =
    val got = fresh.artifacts.map(artifact =>
      (
        artifact.organization,
        artifact.name,
        artifact.revision,
        artifact.repository,
        artifact.classifier,
      )
    )
    val want = locked.artifacts.map(artifact =>
      (
        artifact.organization,
        artifact.name,
        artifact.revision,
        artifact.repository,
        artifact.classifier,
      )
    )
    if got != want then
      val freshTokens =
        fresh.artifacts.map(artifact => s"${artifact.organization}:${artifact.name}:${artifact.revision}")
      val lockedTokens =
        locked.artifacts.map(artifact => s"${artifact.organization}:${artifact.name}:${artifact.revision}")
      Left(ResolveError.PluginDrift(dependency, moved(lockedTokens, freshTokens)))
    else
      fresh.artifacts
        .zip(locked.artifacts)
        .collectFirst:
          case (artifact, lockedArtifact) if artifact.sha256 != lockedArtifact.sha256 =>
            ResolveError.Checksum(
              artifact.path,
              lockedArtifact.sha256,
              artifact.sha256,
            )
      match
        case Some(error) => Left(error)
        case None        => Right(())

  private[resolve] def pluginScala: IO[ResolveError, ScalaVersion] =
    histos.toolchain.BuildCompiler.version

  private[histos] def ranged(dependency: Dep): Boolean =
    LibraryRevision.isRange(dependency.revision.value)

  private[resolve] def write(path: Path, lock: DependencyLock): IO[ResolveError, Unit] =
    Option(path.getParent) match
      case None         => ZIO.fail(ResolveError.Io(IoFailure(path, IoFault.Write)))
      case Some(parent) =>
        ZIO
          .attemptBlocking(replace(parent, path, DependencyLock.render(lock)))
          .mapError(_ => ResolveError.Io(IoFailure(path, IoFault.Write)))

  private def replace(parent: Path, path: Path, text: String): Unit =
    Files.createDirectories(parent)
    val name =
      Option(path.getFileName).map(_.toString).getOrElse("dependencies.lock")
    val temp = Files.createTempFile(parent, s".$name.", ".tmp")
    try
      Files.writeString(temp, text)
      try
        Files.move(
          temp,
          path,
          StandardCopyOption.ATOMIC_MOVE,
          StandardCopyOption.REPLACE_EXISTING,
        )
      catch
        case _: AtomicMoveNotSupportedException =>
          Files.move(temp, path, StandardCopyOption.REPLACE_EXISTING)
    finally Files.deleteIfExists(temp)
end Resolve
