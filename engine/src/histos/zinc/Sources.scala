package histos.zinc

import histos.workspace.{IoFailure, IoFault, ManagedRoots}
import histos.workspace.ManagedRoots.Origin
import histos.{Platform, ScalaVersion}

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import zio.{IO, NonEmptyChunk, ZIO}

/** The binary series of a full Scala version. `3.10.0` is Scala 3. `2.13.18` is Scala 2.13. */
enum ScalaSeries:
  case Scala3
  case Scala2(minor: Int)

object ScalaSeries:
  def of(version: ScalaVersion): Option[ScalaSeries] =
    version.value.split("\\.", 3) match
      case Array("3", _, _)     => Some(ScalaSeries.Scala3)
      case Array("2", minor, _) => minor.toIntOption.map(ScalaSeries.Scala2(_))
      case _                    => None

  private def directory(series: ScalaSeries): String =
    series match
      case ScalaSeries.Scala3        => "scala-3"
      case ScalaSeries.Scala2(minor) => s"scala-2.$minor"

  def fromDirectory(name: String): Option[ScalaSeries] =
    val prefix = "scala-2."
    if name == directory(ScalaSeries.Scala3) then Some(ScalaSeries.Scala3)
    else if name.startsWith(prefix) then name.drop(prefix.length).toIntOption.map(ScalaSeries.Scala2(_))
    else None
end ScalaSeries

/** A directory name that filters sources. A package directory with the same name does not. */
enum SourceFilter:
  case PlatformDir(required: NonEmptyChunk[Platform])
  case SeriesDir(series: ScalaSeries)
  case ExactDir(version: ScalaVersion)

object SourceFilter:
  def parse(name: String): Option[SourceFilter] =
    platform(name).orElse(scalaDir(name))

  private def platform(name: String): Option[SourceFilter] =
    name match
      case "jvm" | "scalajvm"       => Some(SourceFilter.PlatformDir(NonEmptyChunk(Platform.Jvm)))
      case "js" | "scalajs"         => Some(SourceFilter.PlatformDir(NonEmptyChunk(Platform.Js)))
      case "native" | "scalanative" => Some(SourceFilter.PlatformDir(NonEmptyChunk(Platform.Native)))
      case "scalajvmnative"         => Some(SourceFilter.PlatformDir(NonEmptyChunk(Platform.Jvm, Platform.Native)))
      case _                        => None

  private def scalaDir(name: String): Option[SourceFilter] =
    val prefix = "scala-"
    if !name.startsWith(prefix) then None
    else
      ScalaVersion.from(name.drop(prefix.length)) match
        case Right(version) => Some(SourceFilter.ExactDir(version))
        case Left(_)        => ScalaSeries.fromDirectory(name).map(SourceFilter.SeriesDir(_))

  def allows(filter: SourceFilter, version: ScalaVersion, platform: Platform): Boolean =
    filter match
      case PlatformDir(required) => required.contains(platform)
      case ExactDir(required)    => required == version
      case SeriesDir(required)   => ScalaSeries.of(version).contains(required)
end SourceFilter

/** One main source and the name it takes inside a sources jar. */
final case class PackagedSource(entry: String, path: Path)

object Sources:
  /** The module directory, then each extra root the module named. A missing directory is absent, not an error. */
  def roots(repo: Path, primary: Path, module: histos.Module): List[Path] =
    val extra = module.sources.map(root => repo.resolve(root.value))
    (primary :: extra).distinct

  /** Main sources. `src/test` is not main. `.scala`, and `.java` on the JVM, whose path filters match. */
  def select(root: Path, version: ScalaVersion, platform: Platform): IO[CompileError, List[Path]] =
    collect(root, version, platform, Tree.Main)

  /** Main sources named for a sources jar. The entry is the package path. */
  def packaged(root: Path, version: ScalaVersion, platform: Platform): IO[CompileError, List[PackagedSource]] =
    select(root, version, platform).map: paths =>
      paths.map: path =>
        PackagedSource(entryName(root, path), path)

  private[zinc] def declared(
      root: Path,
      files: List[Path],
      layout: StageLayout,
      version: ScalaVersion,
      platform: Platform,
  ): List[PackagedSource] =
    files
      .filter(source(_, platform))
      .flatMap: path =>
        layout match
          case StageLayout.Exact => Some(PackagedSource(root.relativize(path).iterator.asScala.mkString("/"), path))
          case StageLayout.Main | StageLayout.TestSibling =>
            Option.when(allows(root, path, version, platform, Tree.Main))(PackagedSource(entryName(root, path), path))
          case StageLayout.Test =>
            Option.when(allows(root, path, version, platform, Tree.Test))(PackagedSource(testEntry(root, path), path))

  private[histos] def resourceEntry(
      root: Path,
      path: Path,
      version: ScalaVersion,
      platform: Platform,
      scope: histos.plugin.SourceSet,
  ): Option[String] =
    val parts           = root.relativize(path).iterator.asScala.map(_.toString).toList
    val (before, after) = parts.span(_ != "resources")
    val tree            = scope match
      case histos.plugin.SourceSet.Main => Tree.Main
      case histos.plugin.SourceSet.Test => Tree.Test
    val conventional =
      before.forall(name => layout.contains(name) || name == "test" || SourceFilter.parse(name).isDefined)
    if !conventional then None
    else
      after match
        case "resources" :: entries if entries.nonEmpty =>
          prefix(before, tree, seenTest = false)
            .filter(_.forall(filter => SourceFilter.allows(filter, version, platform)))
            .map(_ => entries.mkString("/"))
        case _ => None

  /** Committed main sources, with [[prefer]] applied to unmanaged generated replacements. */
  def published(
      committedRoot: Path,
      unmanagedRoot: Path,
      version: ScalaVersion,
      platform: Platform,
  ): IO[CompileError, List[PackagedSource]] =
    for
      committed <- select(committedRoot, version, platform)
      unmanaged <- collect(unmanagedRoot, version, platform, Tree.Main, Origin.BuildProducts)
    yield prefer(committedRoot, committed, unmanagedRoot, unmanaged).map: path =>
      val root = if under(unmanagedRoot, path) then unmanagedRoot else committedRoot
      PackagedSource(entryName(root, path), path)

  /** `src/test` for this platform. A package named `test` under `scala` is main code, so it is absent here. */
  def tests(root: Path, version: ScalaVersion, platform: Platform): IO[CompileError, List[Path]] =
    collect(root, version, platform, Tree.Test)

  /** Generated sources for one module. `target/` is gitignored. A file here replaces the committed source of the same
    * entry.
    */
  def unmanagedRoot(repo: Path, module: String): Path =
    repo.resolve("target").resolve("unmanaged").resolve(module).resolve("src")

  /** Unmanaged wins on the sources-jar entry. An empty unmanaged list leaves the committed list in its original order.
    */
  def prefer(
      committedRoot: Path,
      committed: List[Path],
      unmanagedRoot: Path,
      unmanaged: List[Path],
  ): List[Path] =
    if unmanaged.isEmpty then committed
    else
      val replaced = unmanaged.map(path => entryName(unmanagedRoot, path)).toSet
      val kept     = committed.filterNot(path => replaced.contains(entryName(committedRoot, path)))
      (kept ++ unmanaged).sortBy(_.toString)

  private def collect(root: Path, version: ScalaVersion, platform: Platform, tree: Tree): IO[CompileError, List[Path]] =
    collect(root, version, platform, tree, Origin.ProjectInputs)

  private def collect(
      root: Path,
      version: ScalaVersion,
      platform: Platform,
      tree: Tree,
      origin: Origin,
  ): IO[CompileError, List[Path]] =
    ZIO
      .attemptBlocking {
        if !Files.isDirectory(root) then Right(Nil)
        else
          ManagedRoots
            .directory(origin, root)
            .flatMap: managed =>
              managed
                .walkEntries()
                .map: entries =>
                  entries.iterator
                    .filter(_.attributes.isRegularFile)
                    .map(entry => root.resolve(managed.path.relativize(entry.path)))
                    .filter(path => source(path, platform) && allows(root, path, version, platform, tree))
                    .toList
                    .sortBy(_.toString)
      }
      .mapError(_ => CompileError.Io(IoFailure(root, IoFault.Walk)))
      .flatMap(result => ZIO.fromEither(result).mapError(CompileError.Io(_)))

  private def source(path: Path, platform: Platform): Boolean =
    Option(path.getFileName).map(_.toString) match
      case Some(name) if name.endsWith(".scala") => true
      case Some(name) if name.endsWith(".java")  => platform == Platform.Jvm
      case _                                     => false

  /** Filters apply before the first package directory. `src` and `main` are layout, not packages. */
  private def allows(root: Path, path: Path, version: ScalaVersion, platform: Platform, tree: Tree): Boolean =
    prefix(root.relativize(path).iterator.asScala.map(_.toString).toList.dropRight(1), tree, seenTest = false) match
      case None          => false
      case Some(filters) => filters.forall(filter => SourceFilter.allows(filter, version, platform))

  private val layout   = Set("src", "main")
  private val language = Set("scala", "java")

  private def under(root: Path, path: Path): Boolean =
    path.toAbsolutePath.normalize.startsWith(root.toAbsolutePath.normalize)

  private[histos] def testEntry(root: Path, path: Path): String =
    val parts  = root.relativize(path).iterator.asScala.map(_.toString).toList
    val before = parts.takeWhile(name => layout.contains(name) || SourceFilter.parse(name).isDefined)
    val rest   = parts.drop(before.size)
    rest match
      case "test" :: entries =>
        splitLast(entries) match
          case Some((dirs, file)) => (dropPrefix(dirs, seenLayout = true, seenLanguage = false) :+ file).mkString("/")
          case None               => entryName(root, path)
      case _ => entryName(root, path)

  private def entryName(root: Path, path: Path): String =
    val parts = root.relativize(path).iterator.asScala.map(_.toString).toList
    splitLast(parts) match
      case None =>
        Option(path.getFileName).map(_.toString).getOrElse("source")
      case Some((dirs, file)) =>
        (dropPrefix(dirs, seenLayout = false, seenLanguage = false) :+ file).mkString("/")

  private def splitLast(parts: List[String]): Option[(List[String], String)] =
    parts.reverse match
      case file :: dirs => Some((dirs.reverse, file))
      case Nil          => None

  /** `scala` and `java` are source roots only after `src` or `main`. A package with those names stays. A filter after
    * that source root is a package too.
    */
  private def dropPrefix(directories: List[String], seenLayout: Boolean, seenLanguage: Boolean): List[String] =
    directories match
      case name :: rest if !seenLanguage && layout.contains(name) =>
        dropPrefix(rest, seenLayout = true, seenLanguage)
      case name :: rest if !seenLanguage && SourceFilter.parse(name).isDefined =>
        dropPrefix(rest, seenLayout, seenLanguage)
      case name :: rest if !seenLanguage && seenLayout && language.contains(name) =>
        dropPrefix(rest, seenLayout, seenLanguage = true)
      case rest => rest

  private enum Tree:
    case Main, Test

  /** `test` ends main selection and starts the test tree. After a package directory it is just a package. */
  private def prefix(directories: List[String], tree: Tree, seenTest: Boolean): Option[List[SourceFilter]] =
    directories match
      case Nil =>
        tree match
          case Tree.Main => Some(Nil)
          case Tree.Test => if seenTest then Some(Nil) else None
      case "resources" :: _            => None
      case "test" :: rest if !seenTest =>
        tree match
          case Tree.Main => None
          case Tree.Test => prefix(rest, tree, seenTest = true)
      case name :: rest =>
        SourceFilter.parse(name) match
          case Some(filter) => prefix(rest, tree, seenTest).map(filter :: _)
          case None         =>
            if layout.contains(name) then prefix(rest, tree, seenTest)
            else
              tree match
                case Tree.Main => Some(Nil)
                case Tree.Test => if seenTest then Some(Nil) else None
end Sources
