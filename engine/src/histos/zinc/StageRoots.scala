package histos.zinc

import histos.pack.Resources
import histos.plugin.{ArtifactPath, OutputKind, OutputName, PluginTaskId, RepoPath, SourceSet}
import histos.workspace.{IoFailure, IoFault, ManagedRoots}
import histos.{AssetError, BuildError, CompilationStage, GeneratedAsset, Module, ProjectGraph, ResourceName, RootKind}

import java.nio.file.Path

import zio.{IO, ZIO}

enum StageLayout:
  case Main, Test, TestSibling, Exact

enum StageOrigin:
  case Conventional(fallback: Option[RepoPath])
  case Declared
  case Unmanaged
  case Generated(task: PluginTaskId, output: OutputName)

enum StageRoot:
  case Sources(path: RepoPath, layout: StageLayout, origin: StageOrigin)
  case Resources(path: RepoPath, layout: StageLayout, origin: StageOrigin)
  case SourceFile(path: RepoPath, entry: ArtifactPath, origin: StageOrigin)
  case ResourceFile(path: RepoPath, name: ResourceName, origin: StageOrigin)

  def path: RepoPath
  def origin: StageOrigin

  def kind: RootKind = this match
    case Sources(_, _, _) | SourceFile(_, _, _)     => RootKind.Sources
    case Resources(_, _, _) | ResourceFile(_, _, _) => RootKind.Resources

  def extent: OutputKind = this match
    case SourceFile(_, _, _) | ResourceFile(_, _, _) => OutputKind.File
    case Sources(_, _, _) | Resources(_, _, _)       => OutputKind.Directory
end StageRoot

final case class GeneratedRootId(task: PluginTaskId, output: OutputName)
final case class GeneratedLocation(id: GeneratedRootId, kind: OutputKind, path: Path)

enum GeneratedRoots:
  case Existing
  case Provided(locations: List[GeneratedLocation])

  /** An editor listing. A root with no location uses the declared path, and a missing file is absent. */
  case Listed(locations: List[GeneratedLocation])
end GeneratedRoots

final case class StageFiles(
    sources: List[PackagedSource],
    resources: List[(ResourceName, Path)],
    assets: List[GeneratedAsset.Text],
    origins: Map[Path, StageOrigin] = Map.empty,
):
  def compileInputs(repo: Path): Either[StageRootError, List[CompileSource]] = CompileSources.of(repo, this)

  def generatedPaths: Set[Path] = origins.collect { case (path, StageOrigin.Generated(_, _) | StageOrigin.Unmanaged) =>
    path.toAbsolutePath.normalize
  }.toSet
end StageFiles

enum StageRootError:
  case UnknownStage(stage: CompilationStage)
  case Contract(error: BuildError)
  case InvalidPath(raw: String)
  case Missing(path: Path, kind: OutputKind)
  case Link(path: Path)
  case Escaped(path: Path)
  case MissingGenerated(id: GeneratedRootId)
  case DuplicateGenerated(id: GeneratedRootId)
  case OutputKindMismatch(id: GeneratedRootId, expected: OutputKind, actual: OutputKind)
  case Io(error: IoFailure)
  case Source(error: CompileError)
  case Resource(error: AssetError)
  case SourceCollision(entry: String, paths: List[Path])
  case ResourceCollision(name: ResourceName, paths: List[Path])

/** One physical-input inventory for compilation, packaging, and root projections. */
final class StageRoots private (graph: ProjectGraph):
  private val modules = graph.projects.collect { case module: Module => module }

  def inventory(stage: CompilationStage): Either[StageRootError, List[StageRoot]] =
    modules.find(_.name == stage.cell.module) match
      case None => Left(StageRootError.UnknownStage(stage))
      case Some(module)
          if !module.versions.all.contains(stage.cell.version) ||
            !module.platforms.all.contains(stage.cell.platform) =>
        Left(StageRootError.UnknownStage(stage))
      case Some(module) =>
        val layout = stage.scope match
          case SourceSet.Main => StageLayout.Main
          case SourceSet.Test => StageLayout.Test
        for
          primary  <- path(s"${module.baseDirectory}/src")
          fallback <- optionalPath("src")
          conventional = StageOrigin.Conventional(fallback)
          extras <- sequence(
            module.sources.map(root => path(root.value).map(StageRoot.Sources(_, layout, StageOrigin.Declared)))
          )
          sibling <- stage.scope match
            case SourceSet.Main => Right(Nil)
            case SourceSet.Test =>
              for
                root     <- path(s"${module.baseDirectory}/test")
                fallback <- optionalPath("test")
              yield List(
                StageRoot.Sources(root, StageLayout.TestSibling, StageOrigin.Conventional(fallback)),
                StageRoot.Resources(root, StageLayout.TestSibling, StageOrigin.Conventional(fallback)),
              )
          unmanaged <- path(s"target/unmanaged/${module.name.value}/src")
          emitted   <- Emitted.roots(graph, stage).left.map(StageRootError.Contract(_))
        yield
          val scoped = module.roots.filter(_.applies(stage.scope, stage.cell.platform)).map { root =>
            root.kind match
              case RootKind.Sources   => StageRoot.Sources(root.path, StageLayout.Exact, StageOrigin.Declared)
              case RootKind.Resources => StageRoot.Resources(root.path, StageLayout.Exact, StageOrigin.Declared)
          }
          val assetFiles = stage.scope match
            case SourceSet.Main =>
              module.resources.collect { case GeneratedAsset.File(name, path) =>
                StageRoot.ResourceFile(path, name, StageOrigin.Unmanaged)
              }
            case SourceSet.Test => Nil
          (List(StageRoot.Sources(primary, layout, conventional), StageRoot.Resources(primary, layout, conventional)) ++
            extras ++ sibling ++ scoped ++ emitted ++ assetFiles :+ StageRoot.Sources(
              unmanaged,
              layout,
              StageOrigin.Unmanaged,
            )).distinct

  def roots(stage: CompilationStage): Either[StageRootError, List[StageRoot]] = inventory(stage)

  def read(repo: Path, stage: CompilationStage): IO[StageRootError, StageFiles] =
    read(repo, stage, GeneratedRoots.Existing)

  /** `Provided` locations are committed generations under the producer's read lease. `Listed` keeps a missing
    * generation out of the inventory.
    */
  def read(repo: Path, stage: CompilationStage, generated: GeneratedRoots): IO[StageRootError, StageFiles] =
    ZIO.fromEither(inventory(stage)).flatMap(collect(repo, stage, generated, _))

  /** Source roots only. A resource path is not part of an editor source list. */
  def readSources(
      repo: Path,
      stage: CompilationStage,
      generated: GeneratedRoots,
  ): IO[StageRootError, StageFiles] =
    ZIO
      .fromEither(inventory(stage))
      .flatMap: found =>
        collect(repo, stage, generated, found.filter(_.kind == RootKind.Sources))

  private def collect(
      repo: Path,
      stage: CompilationStage,
      generated: GeneratedRoots,
      roots: List[StageRoot],
  ): IO[StageRootError, StageFiles] =
    for
      resolved <- ZIO.foreach(roots)(resolve(repo, _, generated))
      (files, directories) = roots.zip(resolved).partition(_._1.extent == OutputKind.File)
      managed  <- ManagedRoots.project(repo, files.map(_._2).toSet, directories.map(_._2).toSet).mapError(managedError)
      selected <- ZIO.foreach(roots.zip(resolved))((root, path) => readRoot(stage, root, path, managed, generated))
      replacements = roots
        .zip(selected)
        .collect { case (root, files) if root.origin == StageOrigin.Unmanaged => files.sources }
        .flatten
      replaced  = replacements.map(_.entry).toSet
      committed = roots
        .zip(selected)
        .collect { case (root, files) if root.origin != StageOrigin.Unmanaged => files.sources }
        .flatten
      sources      = (committed.filterNot(source => replaced.contains(source.entry)) ++ replacements).distinct
      resourceRows = roots.zip(selected).flatMap { (root, files) =>
        files.resources.map(resource => root.origin -> resource)
      }
      assetResources = resourceRows.collect { case (StageOrigin.Unmanaged, resource) => resource }.distinct
      assets         = modules.find(_.name == stage.cell.module).toList.flatMap { module =>
        stage.scope match
          case SourceSet.Main => module.resources.collect { case text: GeneratedAsset.Text => text }
          case SourceSet.Test => Nil
      }
      _ <- ZIO.foreachDiscard(assets)(asset =>
        ZIO
          .fromEither(Resources.validate(asset.resource, Path.of(asset.resource.value)))
          .mapError(StageRootError.Resource(_))
      )
      overlaid     = (assetResources.map(_._1) ++ assets.map(_.resource)).toSet
      ordinaryRows = resourceRows.collect {
        case row @ (StageOrigin.Conventional(_) | StageOrigin.Declared | StageOrigin.Generated(_, _), resource)
            if !overlaid.contains(resource._1) =>
          row
      }.distinct
      _ <- ZIO.fromEither(
        ordinaryRows
          .collect { case row @ (StageOrigin.Generated(_, _), _) => row }
          .groupBy(_._2._1)
          .toList
          .sortBy(_._1.value)
          .collectFirst {
            case (name, providers) if providers.size > 1 =>
              StageRootError.ResourceCollision(name, providers.map(_._2._2))
          }
          .toLeft(())
      )
      resources = ordinaryRows.map(_._2).distinct ++ assetResources
      _ <- ZIO.fromEither(sourceCollisions(sources))
      _ <- ZIO.fromEither(resourceCollisions(resources, assets))
      retained = (sources.map(_.path) ++ resources.map(_._2)).toSet
      origins  = roots
        .zip(selected)
        .flatMap { (root, files) =>
          (files.sources.map(_.path) ++ files.resources.map(_._2)).filter(retained.contains).map(_ -> root.origin)
        }
        .toMap
    yield StageFiles(sources.sortBy(_.entry), resources.sortBy(_._1.value), assets, origins)

  private def path(raw: String): Either[StageRootError, RepoPath] =
    RepoPath.from(raw).left.map(_ => StageRootError.InvalidPath(raw))

  private def optionalPath(raw: String): Either[StageRootError, Option[RepoPath]] =
    if modules.size == 1 then path(raw).map(Some(_)) else Right(None)

  private def sequence[A](values: List[Either[StageRootError, A]]): Either[StageRootError, List[A]] =
    values.foldRight[Either[StageRootError, List[A]]](Right(Nil))((value, rest) =>
      value.flatMap(item => rest.map(item :: _))
    )

  private def resolve(repo: Path, root: StageRoot, generated: GeneratedRoots): IO[StageRootError, Path] =
    root.origin match
      case StageOrigin.Generated(task, output) =>
        generated match
          case GeneratedRoots.Existing            => ZIO.succeed(repo.resolve(root.path.value))
          case GeneratedRoots.Provided(locations) => located(repo, root, task, output, locations, generated)
          case GeneratedRoots.Listed(locations)   => located(repo, root, task, output, locations, generated)
      case StageOrigin.Conventional(_) | StageOrigin.Declared | StageOrigin.Unmanaged => ordinary(repo, root)

  private def located(
      repo: Path,
      root: StageRoot,
      task: histos.plugin.PluginTaskId,
      output: histos.plugin.OutputName,
      locations: List[GeneratedLocation],
      mode: GeneratedRoots,
  ): IO[StageRootError, Path] =
    val id = GeneratedRootId(task, output)
    locations.filter(_.id == id) match
      case Nil =>
        mode match
          case GeneratedRoots.Listed(_)                             => ZIO.succeed(repo.resolve(root.path.value))
          case GeneratedRoots.Existing | GeneratedRoots.Provided(_) =>
            ZIO.fail(StageRootError.MissingGenerated(id))
      case location :: Nil =>
        if location.kind == root.extent then ZIO.succeed(location.path)
        else ZIO.fail(StageRootError.OutputKindMismatch(id, root.extent, location.kind))
      case _ :: _ :: _ => ZIO.fail(StageRootError.DuplicateGenerated(id))

  private def ordinary(repo: Path, root: StageRoot): IO[StageRootError, Path] =
    val primary = repo.resolve(root.path.value)
    root.origin match
      case StageOrigin.Conventional(Some(fallback)) =>
        (for
          roots <- ManagedRoots.project(repo, Set.empty, Set(primary))
          path  <- ZIO.fromEither(roots.at(primary))
          entry <- path.stat
        yield if entry.exists(_.attributes.isDirectory) then primary else repo.resolve(fallback.value))
          .mapError(managedError)
      case StageOrigin.Conventional(None) | StageOrigin.Declared | StageOrigin.Unmanaged |
          StageOrigin.Generated(_, _) =>
        ZIO.succeed(primary)

  private def readEntries(
      root: StageRoot,
      resolved: Path,
      managed: ManagedRoots,
      generated: GeneratedRoots,
  ): IO[StageRootError, List[Path]] =
    (for
      path    <- ZIO.fromEither(managed.at(resolved))
      entries <- root.extent match
        case OutputKind.File      => path.stat.map(_.toList)
        case OutputKind.Directory => path.walk()
    yield (path, entries))
      .mapError(managedError)
      .flatMap: (path, entries) =>
        val present = entries.headOption.exists: entry =>
          root.extent match
            case OutputKind.File      => entry.attributes.isRegularFile
            case OutputKind.Directory => entry.attributes.isDirectory
        entries.find(_.attributes.isSymbolicLink) match
          case Some(link)      => ZIO.fail(StageRootError.Link(link.path))
          case None if present =>
            ZIO.succeed(
              entries
                .collect {
                  case entry if entry.attributes.isRegularFile =>
                    resolved.resolve(path.path.relativize(entry.path))
                }
                .sortBy(_.toString)
            )
          case None =>
            val absent  = ZIO.succeed(Nil)
            def missing = ZIO.fail(StageRootError.Missing(resolved.toAbsolutePath.normalize, root.extent))
            root.origin match
              case StageOrigin.Conventional(_) => absent
              case StageOrigin.Unmanaged       => if root.extent == OutputKind.Directory then absent else missing
              case StageOrigin.Declared        =>
                root match
                  case StageRoot.Sources(_, StageLayout.Main | StageLayout.Test, _) => absent
                  case _                                                            => missing
              case StageOrigin.Generated(_, _) =>
                generated match
                  case GeneratedRoots.Listed(_)                             => absent
                  case GeneratedRoots.Existing | GeneratedRoots.Provided(_) => missing

  private def managedError(failure: IoFailure): StageRootError = failure.fault match
    case IoFault.Link    => StageRootError.Link(failure.path)
    case IoFault.Refused => StageRootError.Escaped(failure.path)
    case _               => StageRootError.Io(failure)

  private def readRoot(
      stage: CompilationStage,
      root: StageRoot,
      resolved: Path,
      managed: ManagedRoots,
      generated: GeneratedRoots,
  ): IO[StageRootError, StageFiles] =
    for
      entries <- readEntries(root, resolved, managed, generated)
      files   <- root match
        case StageRoot.SourceFile(_, entry, _) =>
          val packaged =
            if entries.isEmpty then Nil else List(PackagedSource(entry.value, resolved))
          ZIO.succeed(StageFiles(packaged, Nil, Nil))
        case StageRoot.ResourceFile(_, name, _) =>
          if entries.isEmpty then ZIO.succeed(StageFiles(Nil, Nil, Nil))
          else
            ZIO
              .fromEither(Resources.validate(name, resolved))
              .mapError(StageRootError.Resource(_))
              .map(valid => StageFiles(Nil, List(valid -> resolved), Nil))
        case StageRoot.Sources(_, layout, _) =>
          val sources = Sources.declared(resolved, entries, layout, stage.cell.version, stage.cell.platform)
          ZIO.succeed(StageFiles(sources, Nil, Nil))
        case StageRoot.Resources(_, layout, _) =>
          val selected = layout match
            case StageLayout.Exact                          => Resources.filesAt(resolved, entries)
            case StageLayout.Main | StageLayout.TestSibling =>
              Resources.selected(resolved, entries, stage.cell.version, stage.cell.platform, SourceSet.Main)
            case StageLayout.Test =>
              Resources.selected(resolved, entries, stage.cell.version, stage.cell.platform, SourceSet.Test)
          selected.mapError(StageRootError.Resource(_)).map(StageFiles(Nil, _, Nil))
    yield files

  private def sourceCollisions(sources: List[PackagedSource]): Either[StageRootError, Unit] =
    sources
      .groupBy(_.entry)
      .toList
      .sortBy(_._1)
      .collectFirst {
        case (entry, files) if files.map(_.path).distinct.size > 1 =>
          StageRootError.SourceCollision(entry, files.map(_.path))
      }
      .toLeft(())

  private def resourceCollisions(
      resources: List[(ResourceName, Path)],
      assets: List[GeneratedAsset],
  ): Either[StageRootError, Unit] =
    val duplicates = resources.groupBy(_._1).toList.sortBy(_._1.value).collectFirst {
      case (name, files) if files.map(_._2).distinct.size > 1 => StageRootError.ResourceCollision(name, files.map(_._2))
    }
    val generated  = assets.map(_.resource)
    val collisions = generated
      .find(name => resources.exists(_._1 == name) || generated.count(_ == name) > 1)
      .map(name => StageRootError.ResourceCollision(name, resources.filter(_._1 == name).map(_._2)))
    duplicates.orElse(collisions).toLeft(())
end StageRoots

object StageRoots:
  def of(graph: ProjectGraph): StageRoots = new StageRoots(graph)
