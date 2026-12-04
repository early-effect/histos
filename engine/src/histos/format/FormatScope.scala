package histos.format

import histos.select.Selection
import histos.workspace.ManagedRoots
import histos.{Module, ProjectGraph}

import java.nio.file.{Files, Path}

import zio.{IO, ZIO}

/** The files a [[FormatTargets]] names. A module's trees are `<module>/src` and `<module>/test`, and the repository's
  * `src` and `test` when the graph has one module, the same roots compile and test read.
  */
object FormatScope:
  val buildFile: Path = Path.of("histos.scala")

  def select(repo: Path, graph: ProjectGraph, targets: FormatTargets): IO[FormatError, FormatSelection] =
    val modules = graph.projects.collect { case module: Module => module }
    targets match
      case FormatTargets.Build =>
        for
          trees <- sources(repo, roots(modules, modules))
          build <- ZIO.attemptBlocking(Files.isRegularFile(repo.resolve(buildFile))).orElseSucceed(false)
        yield FormatSelection(trees ++ Option.when(build)(buildFile).toList, GitFilter.Tracked)
      case FormatTargets.Projects(names) =>
        ZIO
          .fromEither(Selection.select(graph, names.toList))
          .mapError(FormatError.Selected(_))
          .flatMap(selected => sources(repo, roots(selected.modules, modules)))
          .map(FormatSelection(_, GitFilter.Tracked))
      case FormatTargets.Files(paths) =>
        ZIO.succeed(FormatSelection(paths.toList.map(_.normalize).distinct, GitFilter.Named))

  private def roots(chosen: List[Module], all: List[Module]): List[Path] =
    val shared = if all.length == 1 then List(Path.of("src"), Path.of("test")) else Nil
    (chosen.flatMap(module => List(Path.of(module.baseDirectory, "src"), Path.of(module.baseDirectory, "test"))) ++
      shared).distinct

  private def sources(repo: Path, roots: List[Path]): IO[FormatError, List[Path]] =
    (for
      managed <- ManagedRoots.project(repo, Set.empty, roots.map(repo.resolve(_)).toSet)
      files   <- ZIO.foreach(roots): root =>
        for
          directory <- ZIO.fromEither(managed.at(repo.resolve(root)))
          entries   <- directory.walk()
        yield entries.collect {
          case entry
              if entry.path != directory.path && entry.attributes.isRegularFile &&
                entry.path.getFileName.toString.endsWith(".scala") =>
            root.resolve(directory.path.relativize(entry.path))
        }
    yield files.flatten.distinct.sortBy(_.toString)).mapError(FormatError.Io(_))
end FormatScope
