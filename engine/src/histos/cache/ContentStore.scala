package histos.cache

import histos.jdk.Sha256Digest
import histos.schedule.{ActionCache, CacheError, Digest}
import histos.workspace.{IoFailure, IoFault, ManagedRoots}

import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, Path, StandardCopyOption, StandardOpenOption}
import java.time.{Duration, Instant}

import zio.*

/** One project's keep set. The key is the sha256 of its absolute path, so the file name is safe. */
opaque type CacheProject = String

object CacheProject:
  def of(repo: Path): CacheProject =
    Sha256Digest.of(Chunk.fromArray(repo.toAbsolutePath.normalize.toString.getBytes(StandardCharsets.UTF_8))).value

  extension (project: CacheProject) def value: String = project
end CacheProject

final case class CacheEntry(digest: Digest, path: Path, bytes: Long, lastUsed: Instant)

/** Content-addressed bytes. Writes land under a temporary name and move after the bytes read back. */
trait ContentStore:
  def root: Path
  def put(digest: Digest, bytes: Chunk[Byte], at: Instant): IO[CacheError, Unit]
  def read(digest: Digest): IO[CacheError, Option[Chunk[Byte]]]

  /** Delete one blob. A missing blob is already gone. */
  def remove(digest: Digest): IO[CacheError, Unit]
  def list: IO[CacheError, List[CacheEntry]]

  /** Replace this project's keep set. Other projects are left alone. */
  def replace(project: CacheProject, digests: Set[Digest]): IO[CacheError, Unit]
  def retain(project: CacheProject, digests: Set[Digest]): IO[CacheError, Unit]
  def kept: IO[CacheError, Set[Digest]]
  def clean(now: Instant, retention: Duration, mode: CacheCleanMode): IO[CacheError, List[CacheEntry]]

  /** Drop this project's keep file, then delete `cas` and `plugins` entries no remaining keep set names. Age does not
    * matter. A temp stamped at `now` stays.
    */
  def forget(project: CacheProject, now: Instant): IO[CacheError, List[CacheEntry]]
end ContentStore

object ContentStore:
  val Retention: Duration = Duration.ofDays(30)

  def in(root: Path): ContentStore = DiskStore(root)

  /** Plugin manifests are UTF-8 blobs in this store. The stamp is the fiber's clock. */
  def actions(store: ContentStore): ActionCache = new ActionCache:
    def get(digest: Digest): IO[CacheError, Option[String]] =
      store.read(digest).map(_.map(bytes => new String(bytes.toArray, StandardCharsets.UTF_8)))

    override def put(digest: Digest, value: String): IO[CacheError, Unit] =
      val bytes = Chunk.fromArray(value.getBytes(StandardCharsets.UTF_8))
      Clock.instant.flatMap(at => store.put(digest, bytes, at))

  def home(xdgCache: Option[String], userHome: String): Path =
    xdgCache.filter(_.nonEmpty) match
      case Some(dir) => Path.of(dir, "histos")
      case None      => Path.of(userHome, ".cache", "histos")
end ContentStore

private final class DiskStore(val root: Path) extends ContentStore:
  /** One JVM can lock a file only once. Fibers take this first, then the file lock covers other processes. */
  private val gate = java.util.concurrent.locks.ReentrantLock()
  def put(digest: Digest, bytes: Chunk[Byte], at: Instant): IO[CacheError, Unit] =
    val dest = objectPath(digest)
    ZIO.scoped:
      ZIO
        .acquireRelease(tempFile)(delete(_).ignore)
        .flatMap: tmp =>
          for
            _ <- write(tmp, bytes)
            _ <- readBack(tmp, bytes, digest)
            _ <- move(tmp, dest)
            _ <- stamp(dest, at)
          yield ()

  def remove(digest: Digest): IO[CacheError, Unit] =
    delete(objectPath(digest))

  def read(digest: Digest): IO[CacheError, Option[Chunk[Byte]]] =
    val dest = objectPath(digest)
    ZIO
      .attemptBlocking:
        if Files.notExists(dest) then Right(None)
        else if !Files.isRegularFile(dest) then Left(CacheError.Io(IoFailure(dest, IoFault.Stat)))
        else Right(Some(Chunk.fromArray(Files.readAllBytes(dest))))
      .mapError(io(dest, IoFault.Read))
      .flatMap:
        case Left(error)   => ZIO.fail(error)
        case Right(result) => ZIO.succeed(result)

  def list: IO[CacheError, List[CacheEntry]] =
    for
      managed <- cacheRoot
      cas     <- casEntries(managed)
      plugins <- pluginEntries(managed)
    yield cas ++ plugins

  def replace(project: CacheProject, digests: Set[Digest]): IO[CacheError, Unit] =
    withKeep(IoFault.Write)(dir => writeKeep(dir, project, digests))

  def retain(project: CacheProject, digests: Set[Digest]): IO[CacheError, Unit] =
    withKeep(IoFault.Write): dir =>
      val file     = dir.resolve(project.value)
      val previous = if Files.isRegularFile(file) then linesOf(file).flatMap(Digest.from).toSet else Set.empty[Digest]
      writeKeep(dir, project, previous ++ digests)

  private def writeKeep(dir: Path, project: CacheProject, digests: Set[Digest]): Unit =
    val file  = dir.resolve(project.value)
    val tmp   = Files.createTempFile(dir, s".${project.value}.", ".tmp")
    val lines = digests.map(_.value).toList.sorted
    val text  = if lines.isEmpty then "" else lines.mkString("\n") + "\n"
    try
      Files.writeString(tmp, text)
      try Files.move(tmp, file, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      catch
        case _: java.nio.file.AtomicMoveNotSupportedException =>
          Files.move(tmp, file, StandardCopyOption.REPLACE_EXISTING)
    finally Files.deleteIfExists(tmp)
    ()

  def kept: IO[CacheError, Set[Digest]] =
    cachePath(root.resolve("keep")).flatMap: managed =>
      withKeep(IoFault.Read) { _ =>
        managed.listEntries.map: entries =>
          entries.iterator
            .filter(_.attributes.isRegularFile)
            .flatMap(entry => linesOf(entry.path))
            .flatMap(Digest.from)
            .toSet
      }.flatMap(result => ZIO.fromEither(result).mapError(CacheError.Io(_)))

  def clean(now: Instant, retention: Duration, mode: CacheCleanMode): IO[CacheError, List[CacheEntry]] =
    val cutoff = now.minus(retention)
    for
      entries <- list
      keep    <- kept
      stale = entries.filter(entry => entry.lastUsed.isBefore(cutoff) && !keep.contains(entry.digest))
      _ <- mode match
        case CacheCleanMode.DryRun => ZIO.unit
        case CacheCleanMode.Remove =>
          ZIO.foreachDiscard(stale)(entry => delete(entry.path)) *> sweepTemps(cutoff)
    yield stale

  def forget(project: CacheProject, now: Instant): IO[CacheError, List[CacheEntry]] =
    for
      _       <- dropKeep(project)
      entries <- list
      keep    <- kept
      gone = entries.filter(entry => !keep.contains(entry.digest))
      _ <- ZIO.foreachDiscard(gone)(entry => delete(entry.path))
      _ <- sweepTemps(now)
    yield gone

  private def dropKeep(project: CacheProject): IO[CacheError, Unit] =
    withKeep(IoFault.Delete): dir =>
      Files.deleteIfExists(dir.resolve(project.value))
      ()

  private def objectPath(digest: Digest): Path =
    val hex = digest.value
    root.resolve("cas").resolve(hex.take(2)).resolve(hex.drop(2))

  private def tempFile: IO[CacheError, Path] =
    ZIO
      .randomWith(_.nextUUID)
      .flatMap: id =>
        ZIO
          .attemptBlocking {
            val dir = root.resolve("tmp")
            Files.createDirectories(dir)
            dir.resolve(id.toString)
          }
          .mapError(io(root.resolve("tmp"), IoFault.Temp))

  private def write(path: Path, bytes: Chunk[Byte]): IO[CacheError, Unit] =
    ZIO.attemptBlocking(Files.write(path, bytes.toArray)).mapError(io(path, IoFault.Write)).unit

  private def readBack(path: Path, bytes: Chunk[Byte], digest: Digest): IO[CacheError, Unit] =
    ZIO
      .attemptBlocking(Chunk.fromArray(Files.readAllBytes(path)))
      .mapError(io(path, IoFault.Read))
      .flatMap: found =>
        if found == bytes then ZIO.unit
        else ZIO.fail(CacheError.Corrupt(digest))

  private def move(from: Path, to: Path): IO[CacheError, Unit] =
    ZIO
      .attemptBlocking {
        Files.createDirectories(to.getParent)
        try Files.move(from, to, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
        catch
          case _: java.nio.file.AtomicMoveNotSupportedException =>
            Files.move(from, to, StandardCopyOption.REPLACE_EXISTING)
      }
      .mapError(io(to, IoFault.Write))
      .unit

  private def stamp(path: Path, at: Instant): IO[CacheError, Unit] =
    ZIO
      .attemptBlocking(Files.setLastModifiedTime(path, java.nio.file.attribute.FileTime.from(at)))
      .mapError(io(path, IoFault.Write))
      .unit

  private def delete(path: Path): IO[CacheError, Unit] =
    for
      managed   <- cacheRoot
      file      <- at(managed, path)
      parent    <- at(managed, path.toAbsolutePath.normalize.resolve(".."))
      _         <- parent.stat.mapError(CacheError.Io(_))
      directory <- ZIO
        .attemptBlocking(Files.isDirectory(file.path, LinkOption.NOFOLLOW_LINKS))
        .mapError(io(path, IoFault.Stat))
      _ <-
        if directory then file.deleteTree.mapError(CacheError.Io(_))
        else ZIO.attemptBlocking(Files.deleteIfExists(file.path)).mapError(io(path, IoFault.Delete)).unit
    yield ()

  private def cacheRoot: IO[CacheError, ManagedRoots] =
    ManagedRoots.ownedDirectories(Set(root)).mapError(CacheError.Io(_))

  private def cachePath(path: Path): IO[CacheError, ManagedRoots.ManagedPath] =
    cacheRoot.flatMap(at(_, path))

  private def at(managed: ManagedRoots, path: Path): IO[CacheError, ManagedRoots.ManagedPath] =
    ZIO.fromEither(managed.at(path)).mapError(CacheError.Io(_))

  private def casEntries(managed: ManagedRoots): IO[CacheError, List[CacheEntry]] =
    for
      cas     <- at(managed, root.resolve("cas"))
      entries <- cas.walk().mapError(CacheError.Io(_))
    yield entries.filter(_.attributes.isRegularFile).flatMap(entryOf)

  /** A complete plugin class directory is named by its digest. */
  private def pluginEntries(managed: ManagedRoots): IO[CacheError, List[CacheEntry]] =
    for
      plugins <- at(managed, root.resolve("plugins"))
      entries <- plugins.list.mapError(CacheError.Io(_))
      found   <- ZIO.foreach(entries)(entry => pluginEntry(managed, entry))
    yield found.flatten

  private def pluginEntry(managed: ManagedRoots, entry: ManagedRoots.Entry): IO[CacheError, Option[CacheEntry]] =
    val digest = Option(entry.path.getFileName).flatMap(name => Digest.from(name.toString))
    digest.filter(_ => entry.attributes.isDirectory) match
      case None        => ZIO.none
      case Some(value) =>
        at(managed, entry.path).flatMap: directory =>
          directory
            .walk()
            .mapError(CacheError.Io(_))
            .map: entries =>
              val bytes = entries.iterator.filter(_.attributes.isRegularFile).map(_.attributes.size()).sum
              Some(CacheEntry(value, entry.path, bytes, entry.attributes.lastModifiedTime().toInstant))

  private def entryOf(entry: ManagedRoots.Entry): Option[CacheEntry] =
    val path   = entry.path
    val parent = Option(path.getParent).flatMap(dir => Option(dir.getFileName)).map(_.toString)
    val name   = Option(path.getFileName).map(_.toString)
    (parent, name) match
      case (Some(shard), Some(rest)) =>
        Digest
          .from(shard + rest)
          .map: digest =>
            CacheEntry(digest, path, entry.attributes.size(), entry.attributes.lastModifiedTime().toInstant)
      case _ => None

  /** Temps older than the cutoff are leftovers. A put that is still running stamped its file just now. */
  private def sweepTemps(cutoff: Instant): IO[CacheError, Unit] =
    for
      directory <- cachePath(root.resolve("tmp"))
      entries   <- directory.list.mapError(CacheError.Io(_))
      _         <- ZIO
        .attemptBlocking:
          entries.foreach: entry =>
            if entry.attributes.isRegularFile && entry.attributes.lastModifiedTime().toInstant.isBefore(cutoff) then
              Files.deleteIfExists(entry.path)
        .mapError(io(directory.path, IoFault.Delete))
    yield ()

  private def withKeep[A](fault: IoFault)(use: Path => A): IO[CacheError, A] =
    ZIO
      .attemptBlockingInterrupt {
        gate.lockInterruptibly()
        try
          Files.createDirectories(root)
          val channel = FileChannel.open(
            root.resolve("keep.lock"),
            StandardOpenOption.CREATE,
            StandardOpenOption.WRITE,
          )
          try
            val lock = channel.lock()
            try use(keepDir())
            finally lock.close()
          finally channel.close()
        finally gate.unlock()
      }
      .mapError(io(root.resolve("keep"), fault))

  /** `keep` used to be one file. A directory holds one file per project, and that old file becomes `legacy`. */
  private def keepDir(): Path =
    val path = root.resolve("keep")
    if Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS) then
      val text = Files.readString(path)
      Files.delete(path)
      Files.createDirectories(path)
      if text.nonEmpty then Files.writeString(path.resolve("legacy"), text)
      path
    else
      Files.createDirectories(path)
      path

  private def linesOf(path: Path): List[String] =
    Files.readString(path).split('\n').toList.map(_.trim).filter(_.nonEmpty)

  private def io(path: Path, fault: IoFault): Throwable => CacheError =
    _ => CacheError.Io(IoFailure(path, fault))
end DiskStore
