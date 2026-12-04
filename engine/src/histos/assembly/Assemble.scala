package histos.assembly

import histos.jdk.{JdkRuntime, Sha256Digest}
import histos.publish.PublishedShim
import histos.load.BuildClasspath
import histos.native.NativeOrigin
import histos.pack.{Assembly, AssemblyFile, Assembled, ClassJar, MainClass as BinaryName}
import histos.resolve.{
  BuildResolvers,
  ClasspathScope,
  LockedTools,
  ResolutionService,
  Repositories,
  Resolve,
  ResolveCell,
}
import histos.schedule.CacheConfig
import histos.toolchain.HostCompilerPackage
import histos.workspace.{ManagedRoots, Workspace}
import histos.zinc.{
  CompileError,
  CompileFeed,
  CompiledCell,
  GraphCompile,
  GraphCompileError,
  JvmCompile,
  UpstreamCell,
  UpstreamCells,
}
import histos.version.ShipNumber
import histos.{Dep, Module, Platform, ProjectGraph, ProjectName, Publication, ScalaVersion, ToolchainIdentity}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}

import zio.json.*
import zio.{Chunk, IO, Scope, UIO, ZIO, ZLayer}

object Assemble:
  val ApiEntry: String = BuildClasspath.Entry

  /** Compile `name` and the modules it depends on, and write that assembly. A launcher also embeds the ship's library
    * members and, when this checkout has a commit, `META-INF/histos/toolchain.json`.
    */
  def run(
      repo: Path,
      graph: ProjectGraph,
      jdk: JdkRuntime,
      native: NativeOrigin,
      name: ProjectName,
      destination: Path,
      report: CompileFeed => UIO[Unit],
  ): ZIO[Resolve & histos.cache.ContentStore & ResolutionService, AssembleError, Assembled] =
    ZIO.scoped:
      for
        target  <- ZIO.fromEither(require(graph, name))
        main    <- ZIO.fromEither(mainOf(target))
        libs    <- ZIO.fromEither(libraries(graph, target.name))
        process <- CacheConfig.processEnv
        remote  <- CacheConfig
          .open(process)
          .mapError(error => AssembleError.Toolchain(CompileError.Remote(error)))
        ordered  <- ZIO.fromEither(closure(target, index(graph)))
        resolved <- ZIO.service[ResolutionService]
        lock     <- resolved.current
        compiled <- GraphCompile
          .run(
            histos.zinc.CompileSession(repo, graph, jdk, native, lock),
            List(target.name),
            None,
            report,
          )
          .provideSomeLayer(ZLayer.succeed(remote))
          .mapError(AssembleError.Compile(_))
        version = target.versions.first
        tools   = zio.ZLayer.fromZIO(LockedTools.make(lock, graph, resolved))
        upstream <- UpstreamCells
          .read(
            target,
            Module.chain(target, graph.projects.collect { case found: Module => found }, Platform.Jvm),
            version,
            Platform.Jvm,
            UpstreamCells.compiled(compiled),
          )
          .mapError(AssembleError.Compile(_))
          .provideSome[Resolve](tools)
        cells <- ZIO.fromEither(placed(target, ordered, upstream, compiled, version))
        classes = cells.map(_.classes)
        jars    <- artifacts(cells, BuildResolvers(graph.resolvers))
        runtime <- JvmCompile
          .runtime(version)
          .mapError(error => AssembleError.Toolchain(error))
          .provideSome[Resolve](tools)
        dirs <- ZIO.fromEither(directories(libs, cells))
        launcher = isLauncher(graph, target.name)
        extra     <- embedded(repo, dirs, launcherNumber(graph, target.name))
        compiler  <- hostCompiler(launcher, version, jdk, tools)
        assembled <- pack(
          classes,
          runtime ++ jars.filterNot(runtime.contains),
          main,
          extra ++ compiler,
          destination,
        )
      yield assembled

  private def require(graph: ProjectGraph, name: ProjectName): Either[AssembleError, Module] =
    graph.get(name) match
      case Some(found: Module) => Right(found)
      case _                   => Left(AssembleError.NoModule(name.value))

  private def mainOf(module: Module): Either[AssembleError, BinaryName] =
    module.publication match
      case Publication.Assembly(main) => Right(BinaryName.trusted(main.value))
      case _                          => Left(AssembleError.NotAssembly(module.name))

  /** Library members of the ship that names `launcher`, and that no other member depends on. That is the api nested at
    * `bootstrap/histos-api.jar`. Engine and the other libraries are shaded, not nested. Empty when `launcher` is not a
    * launcher.
    */
  private def libraries(graph: ProjectGraph, launcher: ProjectName): Either[AssembleError, List[Module]] =
    graph.catalog.ships.find(_.toolchain.exists(_.launcher == launcher)) match
      case None       => Right(Nil)
      case Some(ship) =>
        val members = ship.members.toList.filterNot(_ == launcher).toSet
        ship.members.toList
          .filterNot(_ == launcher)
          .foldLeft[Either[AssembleError, List[Module]]](Right(Nil)): (acc, name) =>
            acc.flatMap: seen =>
              graph.get(name) match
                case Some(module: Module) =>
                  module.publication match
                    case Publication.Library if !dependsOnMember(module, members) => Right(seen :+ module)
                    case _                                                        => Right(seen)
                case _ => Left(AssembleError.NoModule(name.value))

  private def dependsOnMember(module: Module, members: Set[ProjectName]): Boolean =
    module.platforms.all.exists(platform => module.upstream(platform).exists(members.contains))

  private def index(graph: ProjectGraph): Map[ProjectName, Module] =
    graph.projects.collect { case found: Module => found.name -> found }.toMap

  private def closure(
      module: Module,
      modules: Map[ProjectName, Module],
  ): Either[AssembleError, List[Module]] =
    module
      .upstream(Platform.Jvm)
      .foldLeft[Either[AssembleError, List[Module]]](Right(Nil)): (acc, name) =>
        acc.flatMap: seen =>
          modules.get(name) match
            case None       => Left(AssembleError.NoModule(name.value))
            case Some(next) =>
              closure(next, modules).map(deeper => seen ++ deeper)
      .map(dependencies => (module :: dependencies).distinctBy(_.name))

  /** The assembly's own cell, then each module it depends on, in `ordered` order. */
  private def placed(
      root: Module,
      ordered: List[Module],
      upstream: List[UpstreamCell],
      compiled: List[CompiledCell],
      version: ScalaVersion,
  ): Either[AssembleError, List[UpstreamCell]] =
    ordered.foldLeft[Either[AssembleError, List[UpstreamCell]]](Right(Nil)): (acc, module) =>
      acc.flatMap: cells =>
        val found =
          if module.name == root.name then
            compiled
              .find(cell => cell.module == root.name && cell.version == version && cell.platform == Platform.Jvm)
              .map(cell => UpstreamCell(root, version, cell.classes))
          else upstream.find(_.module.name == module.name)
        found match
          case Some(cell) => Right(cells :+ cell)
          case None       => Left(AssembleError.NoClasses(module.name, version))

  /** Each library member's own cell. The launcher's Scala version is not the member's. */
  private def directories(libs: List[Module], cells: List[UpstreamCell]): Either[AssembleError, List[Path]] =
    libs.foldLeft[Either[AssembleError, List[Path]]](Right(Nil)): (acc, module) =>
      acc.flatMap: seen =>
        cells.find(_.module.name == module.name) match
          case Some(cell) => Right(seen :+ cell.classes)
          case None       => Left(AssembleError.NoClasses(module.name, module.versions.first))

  private def artifacts(
      cells: List[UpstreamCell],
      repositories: Repositories,
  ): ZIO[Resolve & ResolutionService, AssembleError, List[Path]] =
    ZIO.foldLeft(cells)(List.empty[Path]): (acc, placed) =>
      val cell = ResolveCell(
        placed.module.name,
        Dep.runtime(placed.module.dependencies, Platform.Jvm),
        placed.version,
        Platform.Jvm,
        repositories,
        ClasspathScope.Compile,
      )
      ZIO
        .serviceWithZIO[ResolutionService](_.module(cell))
        .mapBoth(
          AssembleError.Resolve(_),
          classpath =>
            val fresh = classpath.artifacts.map(_.path).filterNot(acc.contains)
            acc ++ fresh,
        )

  /** The lock generation `GraphCompile` just used. A plugin-library snapshot stays empty: its compiler list is a
    * publication input, and it has digests without coordinates.
    */
  private def hostCompiler(
      launcher: Boolean,
      version: ScalaVersion,
      jdk: JdkRuntime,
      tools: ZLayer[Resolve, Nothing, LockedTools],
  ): ZIO[Resolve & Scope, AssembleError, List[AssemblyFile]] =
    if !launcher then ZIO.succeed(Nil)
    else
      ZIO
        .serviceWithZIO[LockedTools](_.compiler(version))
        .mapError(AssembleError.Resolve(_))
        .flatMap: classpath =>
          HostCompilerPackage
            .files(version, jdk.version, classpath.artifacts)
            .mapError(AssembleError.Host(_))
        .provideSome[Resolve & Scope](tools)

  /** The bootstrap jar of library classes. A launcher also carries the identity resource when git names a commit. */
  private def embedded(
      repo: Path,
      dirs: List[Path],
      launcher: Option[ShipNumber],
  ): ZIO[Scope, AssembleError, List[AssemblyFile]] =
    for
      nested  <- nested(repo, dirs)
      shipped <- launcher match
        case Some(number) => identityFiles(repo, number)
        case None         => ZIO.succeed(Nil)
    yield nested.toList ++ shipped

  private def isLauncher(graph: ProjectGraph, name: ProjectName): Boolean =
    launcherNumber(graph, name).isDefined

  /** The next release of the ship whose launcher is `name`. */
  private def launcherNumber(graph: ProjectGraph, name: ProjectName): Option[ShipNumber] =
    graph.catalog.ships.collectFirst:
      case ship if ship.toolchain.exists(_.launcher == name) => ship.release

  private def nested(repo: Path, dirs: List[Path]): ZIO[Scope, AssembleError, Option[AssemblyFile]] =
    dirs match
      case Nil        => ZIO.succeed(None)
      case one :: Nil =>
        for
          dir <- temp("histos-api")
          jar = dir.resolve("libraries.jar")
          written <- ClassJar.write(one, jar).mapError(AssembleError.Jar(_))
        yield Some(AssemblyFile(ApiEntry, written.path))
      case many =>
        for
          dir <- temp("histos-api")
          merged = dir.resolve("classes")
          roots <- ManagedRoots.project(repo, Set.empty, many.toSet).mapError(error => AssembleError.Io(error.path))
          _     <- ZIO.foreachDiscard(many)(copyTree(roots, _, merged))
          jar = dir.resolve("libraries.jar")
          written <- ClassJar.write(merged, jar).mapError(AssembleError.Jar(_))
        yield Some(AssemblyFile(ApiEntry, written.path))

  private def identityFiles(repo: Path, number: ShipNumber): ZIO[Scope, AssembleError, List[AssemblyFile]] =
    for
      ident <- identityFile(repo, number)
      shim  <- shimFile(repo)
    yield ident.toList ++ shim.toList

  /** The digest of `install/histos` when this checkout has that file. */
  private def shimFile(repo: Path): ZIO[Scope, AssembleError, Option[AssemblyFile]] =
    val source = repo.resolve(PublishedShim.fileName)
    ZIO.attemptBlocking(Files.isRegularFile(source)).orElseSucceed(false).flatMap {
      case false => ZIO.succeed(None)
      case true  =>
        for
          dir <- temp("histos-shim")
          path = dir.resolve("shim.sha256")
          _ <- ZIO
            .attemptBlocking {
              val digest = Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(source)))
              Files.writeString(path, digest.value + "\n", StandardCharsets.UTF_8)
            }
            .mapError(_ => AssembleError.Io(source))
        yield Some(AssemblyFile(PublishedShim.entry, path))
    }

  private def identityFile(repo: Path, number: ShipNumber): ZIO[Scope, AssembleError, Option[AssemblyFile]] =
    ToolchainIdentity
      .discover(repo, number)
      .flatMap:
        case None           => ZIO.succeed(None)
        case Some(identity) =>
          for
            dir <- temp("histos-identity")
            path = dir.resolve("toolchain.json")
            _ <- ZIO
              .attemptBlocking(Files.writeString(path, identity.toJson, StandardCharsets.UTF_8))
              .mapError(_ => AssembleError.Io(path))
          yield Some(AssemblyFile(ToolchainIdentity.entry, path))

  private def copyTree(roots: ManagedRoots, from: Path, into: Path): IO[AssembleError, Unit] =
    for
      managed <- ZIO.fromEither(roots.at(from)).mapError(_ => AssembleError.Io(from))
      entries <- managed.walk().mapError(_ => AssembleError.Io(from))
      _       <- ZIO.fail(AssembleError.Io(from)).unless(entries.headOption.exists(_.attributes.isDirectory))
      _       <- ZIO
        .attemptBlocking:
          entries.foreach: entry =>
            val dest = into.resolve(managed.path.relativize(entry.path))
            if entry.attributes.isDirectory then Files.createDirectories(dest)
            else if entry.attributes.isRegularFile then
              Option(dest.getParent).foreach(parent => Files.createDirectories(parent))
              Files.copy(entry.path, dest, StandardCopyOption.REPLACE_EXISTING)
        .mapError(_ => AssembleError.Io(from))
    yield ()

  private def pack(
      classes: List[Path],
      jars: List[Path],
      main: BinaryName,
      extra: List[AssemblyFile],
      destination: Path,
  ): IO[AssembleError, Assembled] =
    Assembly
      .write(classes, jars, main, destination, extra)
      .mapError(AssembleError.Pack(_))

  private def temp(name: String): ZIO[Scope, AssembleError, Path] =
    Workspace
      .work(name)
      .mapError(failure => AssembleError.Io(failure.path))
end Assemble
