package histos.workspace

import java.io.IOException
import java.nio.file.{FileAlreadyExistsException, Files, LinkOption, NoSuchFileException, Path}
import java.nio.file.attribute.{BasicFileAttributes, PosixFileAttributes, PosixFilePermissions}
import java.util.stream.Stream

import scala.util.control.NonFatal

import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*

import zio.{FiberRef, IO, Scope, Unsafe, ZIO}

/** Exact file grants and subtree grants, with paths checked against a canonical anchor before opening a directory. */
final class ManagedRoots private (private val grants: Set[ManagedRoots.Grant]):
  import ManagedRoots.*

  def ++(other: ManagedRoots): ManagedRoots = new ManagedRoots(grants ++ other.grants)

  def at(path: Path): Either[IoFailure, ManagedPath] =
    val absolute = path.toAbsolutePath.normalize
    grants.iterator
      .flatMap: grant =>
        List(grant.original, grant.canonical)
          .find(base => absolute == base || (grant.tree && absolute.startsWith(base)))
          .map(base =>
            new ManagedPath(
              grant.canonical.resolve(base.relativize(absolute)),
              grant.anchor,
              grant.tree,
              Some(absolute),
            )
          )
      .nextOption()
      .toRight(IoFailure(path, IoFault.Refused))
end ManagedRoots

object ManagedRoots:
  private final case class Grant(original: Path, canonical: Path, anchor: Path, tree: Boolean)

  private[histos] enum Origin:
    case ProjectInputs, BuildProducts, Cache, Toolchain, Temporary, Classpath, Publication, RepositoryMetadata,
      Fixture, ProcessDescriptors, Scaffold

  /** Admit a directory already resolved by its owner. Use `project` or `at` for descendants of a known enclosure. */
  private[histos] def directory(origin: Origin, path: Path): Either[IoFailure, ManagedPath] =
    val absolute = path.toAbsolutePath.normalize
    if absolute.getParent == null || (origin == Origin.ProcessDescriptors && absolute != Path.of("/dev/fd")) then
      Left(IoFailure(path, IoFault.Refused))
    else
      capture(path, IoFault.Stat):
        val parent = canonical(absolute.getParent)
        val target = parent.resolve(absolute.getFileName)
        if origin == Origin.ProcessDescriptors then
          val device = target.toRealPath()
          new ManagedPath(device, device, true, Some(path))
        else new ManagedPath(target, parent, true, Some(path))

  private[histos] def directoryIO(origin: Origin, path: Path): IO[IoFailure, ManagedPath] =
    ZIO.blocking(ZIO.suspendSucceed(ZIO.fromEither(directory(origin, path))))

  private[histos] def walkDirectory(origin: Origin, path: Path): Stream[Path] =
    stream(directory(origin, path).flatMap(_.walkPaths))

  private[histos] def listDirectory(origin: Origin, path: Path): Stream[Path] =
    stream(directory(origin, path).flatMap(_.listPaths))

  private def stream(result: Either[IoFailure, List[Path]]): Stream[Path] =
    result.fold(failure => throw new IOException(failure.message), _.asJava.stream())

  def project(repo: Path, files: Set[Path], directories: Set[Path]): IO[IoFailure, ManagedRoots] =
    val base  = repo.toAbsolutePath.normalize
    val paths = files ++ directories
    paths.find(path => !path.toAbsolutePath.normalize.startsWith(base) || path.toAbsolutePath.normalize == base) match
      case Some(path) => ZIO.fail(IoFailure(path, IoFault.Refused))
      case None       =>
        blocking(repo, IoFault.Stat):
          val anchor = canonical(base)
          new ManagedRoots(paths.map: path =>
            val original = path.toAbsolutePath.normalize
            Grant(original, anchor.resolve(base.relativize(original)), anchor, directories.contains(path)))

  /** Directories obtained from resolved configuration, code sources, or allocation by Histos. */
  def ownedDirectories(paths: Set[Path]): IO[IoFailure, ManagedRoots] =
    ZIO
      .foreach(paths): path =>
        blocking(path, IoFault.Stat):
          val original = path.toAbsolutePath.normalize
          val real     = canonical(original)
          Grant(original, real, real, true)
      .map(new ManagedRoots(_))

  private val scratch            = Unsafe.unsafe { implicit unsafe => FiberRef.unsafe.make(Option.empty[Path]) }
  private val privatePermissions = PosixFilePermissions.fromString("rwx------")
  private val privateAttributes  = PosixFilePermissions.asFileAttribute(privatePermissions)

  /** The daemon and its fibers share one lease. A new allocation re-establishes its root if it disappeared. */
  private[histos] def withDaemonScratch[R, E, A](home: Path)(run: Path => ZIO[R, E, A]): ZIO[R, E | IoFailure, A] =
    ZIO.scopedWith: scope =>
      for
        base <- scratchIo(home)(Files.createDirectories(home).toRealPath().resolve("scratch"))
        root <- scope.extend(ZIO.acquireRelease(allocate(Some(base), "daemon-"))(_.deleteTree.ignore))
        out  <- scratch.locally(Some(root.path))(ZIO.suspendSucceed(run(root.path)))
      yield out

  private[histos] def daemonScratch: IO[IoFailure, Option[Path]] =
    scratch.get.flatMap(ZIO.foreach(_): path =>
      scratchIo(path):
        val base = path.getParent
        if base.getParent.toRealPath() != base.getParent then
          throw new IOException(s"the Histos home moved: ${base.getParent}")
        val _ = ensurePrivate(base)
        ensurePrivate(path))

  def temporaryDirectory(prefix: String): IO[IoFailure, ManagedPath] =
    daemonScratch.flatMap(allocate(_, prefix))

  private def allocate(parent: Option[Path], prefix: String): IO[IoFailure, ManagedPath] =
    scratchIo(parent.fold(Path.of(prefix))(_.resolve(prefix))):
      val path = parent match
        case Some(dir) => Files.createTempDirectory(ensurePrivate(dir), prefix, privateAttributes)
        case None      => Files.createTempDirectory(prefix)
      try
        val real = path.toRealPath(LinkOption.NOFOLLOW_LINKS)
        new ManagedPath(real, real, true)
      catch
        case error: IOException =>
          Files.deleteIfExists(path)
          throw error

  private def ensurePrivate(path: Path): Path =
    try Files.createDirectory(path, privateAttributes)
    catch case _: FileAlreadyExistsException => ()
    val attrs = Files.readAttributes(path, classOf[PosixFileAttributes], LinkOption.NOFOLLOW_LINKS)
    if !attrs.isDirectory || !attrs.permissions().equals(privatePermissions) then
      throw new IOException(s"expected a private directory at $path")
    path

  private def scratchIo[A](path: Path)(run: => A): IO[IoFailure, A] =
    ZIO.attemptBlocking(run).mapError(IoFailure.causedBy(path, IoFault.Temp))

  private def canonical(path: Path): Path =
    try path.toRealPath()
    catch
      case _: NoSuchFileException if path.getParent != null && !Files.isSymbolicLink(path) =>
        canonical(path.getParent).resolve(path.getFileName)

  private def capture[A](path: Path, fault: IoFault)(run: => A): Either[IoFailure, A] =
    try Right(run)
    catch case NonFatal(_) => Left(IoFailure(path, fault))

  private def blocking[A](path: Path, fault: IoFault)(run: => A): IO[IoFailure, A] =
    ZIO.attemptBlocking(run).mapError(_ => IoFailure(path, fault))

  final case class Entry(path: Path, attributes: BasicFileAttributes)

  final class ManagedPath private[ManagedRoots] (
      canonicalPath: Path,
      anchor: Path,
      tree: Boolean,
      original: Option[Path] = None,
  ):
    val path: Path = original.getOrElse(canonicalPath)

    /** The caller's spelling of a path reached through the canonical anchor. */
    private def shown(part: Path): Path =
      if path == canonicalPath then part else path.resolve(canonicalPath.relativize(part))

    private def visible(entry: Entry): Entry =
      if path == canonicalPath then entry else entry.copy(path = shown(entry.path))

    def stat: IO[IoFailure, Option[Entry]] =
      blocking(path, IoFault.Stat)(checked.map(_.map(visible))).flatMap(ZIO.fromEither)

    def list: IO[IoFailure, List[Entry]] = ZIO.blocking(ZIO.suspendSucceed(ZIO.fromEither(listEntries)))

    def walk(skip: Path => Boolean = _ => false): IO[IoFailure, List[Entry]] =
      ZIO.blocking(ZIO.suspendSucceed(ZIO.fromEither(walkEntries(skip))))

    private[histos] def listEntries: Either[IoFailure, List[Entry]] =
      if !tree then Left(IoFailure(path, IoFault.Refused))
      else
        capture(path, IoFault.List):
          checked.flatMap:
            case Some(entry) if entry.attributes.isDirectory => Right(children(entry.path).map(visible))
            case Some(_)                                     => Left(IoFailure(path, IoFault.List))
            case None                                        => Right(Nil)
        .flatten

    private[histos] def walkEntries(skip: Path => Boolean = _ => false): Either[IoFailure, List[Entry]] =
      capture(path, IoFault.Walk):
        def scan(start: Entry): List[Entry] =
          val found                                             = List.newBuilder[Entry]
          @tailrec def visit(pending: List[Entry]): List[Entry] = pending match
            case Nil           => found.result()
            case entry :: rest =>
              val projected = visible(entry)
              if skip(projected.path) then visit(rest)
              else
                found += projected
                visit(if tree && entry.attributes.isDirectory then children(entry.path) ::: rest else rest)
          visit(List(start))
        checked.map(_.toList.flatMap(scan))
      .flatten

    private[histos] def walkPaths: Either[IoFailure, List[Path]] = walkEntries().map(_.map(_.path))
    private[histos] def listPaths: Either[IoFailure, List[Path]] = listEntries.map(_.map(_.path))

    private[histos] def nonEmptyDirectory: Either[IoFailure, Boolean] =
      if !tree then Left(IoFailure(path, IoFault.Refused))
      else
        capture(path, IoFault.List):
          checked.map(_.exists(entry => entry.attributes.isDirectory && withChildren(entry.path)(_.hasNext)))
        .flatten

    def deleteTree: IO[IoFailure, Unit] =
      walk().flatMap: entries =>
        blocking(path, IoFault.Delete)(entries.reverse.foreach(entry => Files.deleteIfExists(entry.path)))

    private def checked: Either[IoFailure, Option[Entry]] =
      val parents = anchor.relativize(canonicalPath).iterator.asScala.scanLeft(anchor)(_.resolve(_))
      parents.foldLeft[Either[IoFailure, Option[Entry]]](Right(None)): (previous, part) =>
        previous.flatMap: _ =>
          read(part) match
            case Some(entry) if entry.attributes.isSymbolicLink => Left(IoFailure(shown(part), IoFault.Link))
            case entry                                          => Right(entry)

    private def children(directory: Path): List[Entry] = withChildren(directory)(_.flatMap(read).toList)

    private def withChildren[A](directory: Path)(use: Iterator[Path] => A): A =
      val stream = Files.newDirectoryStream(directory)
      try use(stream.iterator.asScala)
      finally stream.close()

    private def read(path: Path): Option[Entry] =
      try Some(Entry(path, Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)))
      catch case _: NoSuchFileException => None
  end ManagedPath
end ManagedRoots

/** Discovery probes only the two known filenames in each ancestor. */
object ProjectRoot:
  val Marker: String = "histos.scala"
  val Pin: String    = "build.properties"

  enum Error:
    case NotFound(start: Path)
    case Unreadable(path: Path)

    def message: String = this match
      case NotFound(start)  => s"no histos project found from $start: expected $Marker or $Pin in an ancestor"
      case Unreadable(path) => s"could not resolve histos project location $path"
  end Error

  def require(cwd: Path): IO[Error, Path] = ZIO.blocking(ZIO.suspendSucceed(ZIO.fromEither(discover(cwd))))

  def discover(cwd: Path): Either[Error, Path] =
    try
      val requested                     = cwd.toAbsolutePath.normalize
      val start                         = requested.toRealPath()
      def asRequested(real: Path): Path =
        if requested == start then real else requested.resolve(start.relativize(real))
      Iterator
        .iterate(Option(start))(_.flatMap(path => Option(path.getParent)))
        .takeWhile(_.nonEmpty)
        .flatten
        .find(path =>
          Files.isRegularFile(path.resolve(Marker), LinkOption.NOFOLLOW_LINKS) ||
            Files.isRegularFile(path.resolve(Pin), LinkOption.NOFOLLOW_LINKS)
        )
        .map(asRequested)
        .toRight(Error.NotFound(asRequested(start)))
    catch case _: IOException | _: SecurityException => Left(Error.Unreadable(cwd))
end ProjectRoot
