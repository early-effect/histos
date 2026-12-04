package histos.workspace

import java.io.IOException
import java.nio.file.{Files, LinkOption, NoSuchFileException, Path}
import java.nio.file.attribute.BasicFileAttributes

import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*

import zio.{IO, ZIO}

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
          .map(base => new ManagedPath(grant.canonical.resolve(base.relativize(absolute)), grant.anchor, grant.tree))
      .nextOption()
      .toRight(IoFailure(path, IoFault.Refused))
end ManagedRoots

object ManagedRoots:
  private final case class Grant(original: Path, canonical: Path, anchor: Path, tree: Boolean)

  def project(repo: Path, files: Set[Path], directories: Set[Path]): IO[IoFailure, ManagedRoots] =
    val base  = repo.toAbsolutePath.normalize
    val paths = files ++ directories
    paths.find(path => !path.toAbsolutePath.normalize.startsWith(base) || path.toAbsolutePath.normalize == base) match
      case Some(path) => ZIO.fail(IoFailure(path, IoFault.Refused))
      case None       =>
        blocking(repo, IoFault.Stat):
          val anchor = base.toRealPath()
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

  def temporaryDirectory(prefix: String): IO[IoFailure, ManagedPath] =
    blocking(Path.of(prefix), IoFault.Temp):
      val path = Files.createTempDirectory(prefix)
      try
        val real = path.toRealPath()
        new ManagedPath(real, real, true)
      catch
        case error: IOException =>
          Files.deleteIfExists(path)
          throw error

  private def canonical(path: Path): Path =
    try path.toRealPath()
    catch
      case _: NoSuchFileException if path.getParent != null && !Files.isSymbolicLink(path) =>
        canonical(path.getParent).resolve(path.getFileName)

  private def blocking[A](path: Path, fault: IoFault)(run: => A): IO[IoFailure, A] =
    ZIO.attemptBlocking(run).mapError(_ => IoFailure(path, fault))

  final case class Entry(path: Path, attributes: BasicFileAttributes)

  final class ManagedPath private[ManagedRoots] (val path: Path, anchor: Path, tree: Boolean):
    def stat: IO[IoFailure, Option[Entry]] = blocking(path, IoFault.Stat)(checked).flatMap(ZIO.fromEither)

    def list: IO[IoFailure, List[Entry]] =
      if !tree then ZIO.fail(IoFailure(path, IoFault.Refused))
      else
        blocking(path, IoFault.List):
          checked.flatMap:
            case Some(entry) if entry.attributes.isDirectory => Right(children(entry.path))
            case Some(_)                                     => Left(IoFailure(path, IoFault.List))
            case None                                        => Right(Nil)
        .flatMap(ZIO.fromEither)

    def walk(skip: Path => Boolean = _ => false): IO[IoFailure, List[Entry]] =
      blocking(path, IoFault.Walk):
        def scan(start: Entry): List[Entry] =
          val found                                             = List.newBuilder[Entry]
          @tailrec def visit(pending: List[Entry]): List[Entry] = pending match
            case Nil           => found.result()
            case entry :: rest =>
              if skip(entry.path) then visit(rest)
              else
                found += entry
                visit(if tree && entry.attributes.isDirectory then children(entry.path) ::: rest else rest)
          visit(List(start))
        checked.map(_.toList.flatMap(scan))
      .flatMap(ZIO.fromEither)

    def deleteTree: IO[IoFailure, Unit] =
      walk().flatMap: entries =>
        blocking(path, IoFault.Delete)(entries.reverse.foreach(entry => Files.deleteIfExists(entry.path)))

    private def checked: Either[IoFailure, Option[Entry]] =
      val parents = anchor.relativize(path).iterator.asScala.scanLeft(anchor)(_.resolve(_))
      parents.foldLeft[Either[IoFailure, Option[Entry]]](Right(None)): (previous, part) =>
        previous.flatMap: _ =>
          read(part) match
            case Some(entry) if entry.attributes.isSymbolicLink => Left(IoFailure(part, IoFault.Link))
            case entry                                          => Right(entry)

    private def children(directory: Path): List[Entry] =
      val stream = Files.newDirectoryStream(directory)
      try stream.iterator.asScala.flatMap(read).toList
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
      val start = cwd.toRealPath()
      Iterator
        .iterate(Option(start))(_.flatMap(path => Option(path.getParent)))
        .takeWhile(_.nonEmpty)
        .flatten
        .find(path =>
          Files.isRegularFile(path.resolve(Marker), LinkOption.NOFOLLOW_LINKS) ||
            Files.isRegularFile(path.resolve(Pin), LinkOption.NOFOLLOW_LINKS)
        )
        .toRight(Error.NotFound(start))
    catch case _: IOException | _: SecurityException => Left(Error.Unreadable(cwd))
end ProjectRoot
