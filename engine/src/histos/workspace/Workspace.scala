package histos.workspace

import java.nio.file.{Files, LinkOption, Path}

import scala.jdk.CollectionConverters.*

import zio.{IO, Scope, ZIO}

/** Files the build owns: the dependency lock text, a tree delete, and a scoped work directory.
  */
object Workspace:
  def readString(path: Path): IO[IoFailure, String] =
    ZIO
      .attemptBlocking(Files.readString(path))
      .mapError(_ => IoFailure(path, IoFault.Read))

  def writeString(path: Path, text: String): IO[IoFailure, Unit] =
    ZIO
      .attemptBlocking:
        Option(path.getParent).foreach(parent => Files.createDirectories(parent))
        Files.writeString(path, text)
      .mapError(_ => IoFailure(path, IoFault.Write))
      .unit

  def recreate(path: Path): IO[IoFailure, Path] =
    delete(path) *> createDirectories(path).as(path)

  /** `None` when `path` is not a regular file. A failed read is `IoFault.Read`.
    */
  def readIfPresent(path: Path): IO[IoFailure, Option[String]] =
    ZIO
      .attemptBlocking {
        if Files.isRegularFile(path) then Some(Files.readString(path)) else None
      }
      .mapError(_ => IoFailure(path, IoFault.Read))

  def createDirectories(path: Path): IO[IoFailure, Path] =
    ZIO
      .attemptBlocking(Files.createDirectories(path))
      .mapError(_ => IoFailure(path, IoFault.Create))

  def delete(root: Path): IO[IoFailure, Unit] =
    ZIO
      .attemptBlocking(deleteSync(root))
      .mapError(_ => IoFailure(root, IoFault.Delete))

  /** The same walk `delete` runs. A caller already inside one blocking effect uses this.
    */
  def deleteSync(root: Path): Unit =
    if Files.isDirectory(root, LinkOption.NOFOLLOW_LINKS) then
      val walk = ManagedRoots.walkDirectory(ManagedRoots.Origin.BuildProducts, root)
      try walk.iterator.asScala.toList.sortBy(_.getNameCount).reverse.foreach(path => Files.deleteIfExists(path))
      finally walk.close()
    else
      Files.deleteIfExists(root)
      ()

  /** Removed when the scope closes, including on interrupt. */
  def work(prefix: String): ZIO[Scope, IoFailure, Path] =
    ZIO.acquireRelease(ManagedRoots.temporaryDirectory(prefix))(_.deleteTree.ignore).map(_.path)
end Workspace
