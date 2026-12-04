package histos.pack

import histos.workspace.ManagedRoots
import histos.workspace.ManagedRoots.{ManagedPath, Origin}
import histos.{AssetError, ResourceName}

import java.nio.file.Path

import scala.jdk.CollectionConverters.*

import zio.{IO, ZIO}

/** Files under a resource directory. Entry names are the path relative to that directory. Sync copies them into the
  * class directory, so run, test, and package read one tree.
  */
object Resources:
  def files(sourceBase: Path): IO[JarError, List[(String, Path)]] =
    val root = sourceBase.resolve("main").resolve("resources")
    ManagedRoots
      .ownedDirectories(Set(sourceBase))
      .flatMap(roots => ZIO.fromEither(roots.at(root)))
      .mapError(_ => AssetError.Unreadable(root))
      .flatMap(managed => paths(root, managed))
      .flatMap(filesAt(root, _))
      .mapBoth(
        {
          case AssetError.Escaped(raw)         => JarError.Escaped(raw)
          case AssetError.Duplicate(name)      => JarError.Duplicate(name.value)
          case AssetError.Collides(name)       => JarError.Duplicate(name.value)
          case AssetError.Missing(path)        => JarError.Io(JarIo.Read(path))
          case AssetError.Unreadable(path)     => JarError.Io(JarIo.Read(path))
          case AssetError.CommittedEntry(path) => JarError.Io(JarIo.Read(path))
        },
        _.map((name, path) => name.value -> path),
      )

  /** Conventional resources use the same scope, platform, and Scala-prefix rules as sources. */
  private[histos] def selected(
      root: Path,
      files: List[Path],
      version: histos.ScalaVersion,
      platform: histos.Platform,
      scope: histos.plugin.SourceSet,
  ): IO[AssetError, List[(ResourceName, Path)]] =
    val entries = files.flatMap { path =>
      histos.zinc.Sources.resourceEntry(root, path, version, platform, scope).map(_ -> path)
    }
    ZIO.foreach(entries)((entry, path) => ZIO.fromEither(named(entry, path)).map(_ -> path))

  /** Regular files under `root`. A missing directory is empty. A name that leaves the directory is refused. */
  def filesAt(root: Path): IO[AssetError, List[(ResourceName, Path)]] =
    ManagedRoots
      .directoryIO(Origin.ProjectInputs, root)
      .mapError(_ => AssetError.Unreadable(root))
      .flatMap(managed => paths(root, managed))
      .flatMap(filesAt(root, _))

  private[histos] def filesAt(root: Path, files: List[Path]): IO[AssetError, List[(ResourceName, Path)]] =
    val base = root.toAbsolutePath.normalize
    ZIO.foreach(files): file =>
      val absolute = file.toAbsolutePath.normalize
      if !absolute.startsWith(base) then ZIO.fail(AssetError.Escaped(file.toString))
      else
        val name = base.relativize(absolute).iterator.asScala.mkString("/")
        ZIO.fromEither(named(name, file)).map(_ -> file)

  private def named(raw: String, path: Path): Either[AssetError, ResourceName] =
    ResourceName
      .from(raw)
      .left
      .map(_ => AssetError.Escaped(raw))
      .flatMap(validate(_, path))

  private[histos] def validate(name: ResourceName, path: Path): Either[AssetError, ResourceName] =
    if name.value == AssetError.refusedName then Left(AssetError.CommittedEntry(path)) else Right(name)

  private def paths(root: Path, managed: ManagedPath): IO[AssetError, List[Path]] =
    managed
      .walk()
      .mapError(_ => AssetError.Unreadable(root))
      .map: entries =>
        entries
          .collect {
            case entry if entry.attributes.isRegularFile && entry.path != managed.path =>
              root.resolve(managed.path.relativize(entry.path))
          }
          .sortBy(_.toString)
end Resources
