package histos.resolve

import histos.plugin.Digests

import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets
import java.nio.file.{AtomicMoveNotSupportedException, Files, Path, StandardCopyOption, StandardOpenOption}
import java.util.concurrent.Semaphore

import zio.{IO, UIO, ZIO}

/** Why a guarded replace did not become the file. */
enum GuardedFault:
  case Stale
  case AtomicUnavailable
  case Unreadable
  case Unwritable

/** Same-directory replace under an OS lock. Atomic failure is terminal. */
object GuardedCommit:
  def revision(path: Path): IO[GuardedFault, Option[String]] =
    read(path).map(_.map(text => Digests.sha256(text.getBytes(StandardCharsets.UTF_8))))

  /** Write `text` only when the file still matches `expected`. `None` is an absent file. */
  def commit(path: Path, expected: Option[String], text: String): IO[GuardedFault, Unit] =
    parent(path).flatMap: directory =>
      withGuard(directory, path):
        for
          observed <- revision(path)
          _        <- ZIO.when(observed != expected)(ZIO.fail(GuardedFault.Stale))
          _        <- replace(directory, path, text)
        yield ()

  /** Serialize writers. The previous bytes are not checked. */
  def replace(path: Path, text: String): IO[GuardedFault, Unit] =
    parent(path).flatMap: directory =>
      withGuard(directory, path)(replace(directory, path, text))

  private def parent(path: Path): IO[GuardedFault, Path] =
    ZIO.fromOption(Option(path.getParent)).orElseFail(GuardedFault.Unwritable)

  /** Same-JVM `FileChannel.lock` throws instead of waiting. This permit serializes those callers first. */
  private val process = Semaphore(1)

  private def withGuard[A](directory: Path, path: Path)(body: IO[GuardedFault, A]): IO[GuardedFault, A] =
    val guard = directory.resolve(s"${name(path)}.guard")
    ZIO.acquireReleaseWith(ZIO.attemptBlockingInterrupt(process.acquire()).orDie)(_ => ZIO.succeed(process.release())):
      _ =>
        ZIO.acquireReleaseWith(
          mkdir(directory) *> ZIO
            .attemptBlocking(FileChannel.open(guard, StandardOpenOption.CREATE, StandardOpenOption.WRITE))
            .mapError(_ => GuardedFault.Unwritable)
        )(channel => ZIO.attemptBlocking(channel.close()).ignore): channel =>
          ZIO.acquireReleaseWith(
            ZIO.attemptBlockingInterrupt(channel.lock()).mapError(_ => GuardedFault.Unwritable)
          )(held => ZIO.attemptBlocking(held.release()).ignore)(_ => body)

  private def replace(directory: Path, path: Path, text: String): IO[GuardedFault, Unit] =
    for
      temp <- writeTemp(directory, path, text)
      _    <- rename(temp, path).ensuring(delete(temp))
      _    <- sync(directory)
    yield ()

  private def writeTemp(directory: Path, path: Path, text: String): IO[GuardedFault, Path] =
    ZIO
      .attemptBlocking:
        Files.createDirectories(directory)
        val temp = Files.createTempFile(directory, s".${name(path)}.", ".tmp")
        Files.writeString(temp, text)
        temp
      .mapError(_ => GuardedFault.Unwritable)

  private def rename(temp: Path, path: Path): IO[GuardedFault, Unit] =
    ZIO
      .attemptBlocking:
        try
          Files.move(temp, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
          Right(())
        catch
          case _: AtomicMoveNotSupportedException => Left(GuardedFault.AtomicUnavailable)
          case _: java.io.IOException             => Left(GuardedFault.Unwritable)
      .mapError(_ => GuardedFault.Unwritable)
      .flatMap(ZIO.fromEither)

  private def read(path: Path): IO[GuardedFault, Option[String]] =
    ZIO
      .attemptBlocking:
        if Files.isRegularFile(path) then Some(Files.readString(path, StandardCharsets.UTF_8))
        else None
      .mapError(_ => GuardedFault.Unreadable)

  private def mkdir(directory: Path): IO[GuardedFault, Unit] =
    ZIO.attemptBlocking(Files.createDirectories(directory)).mapError(_ => GuardedFault.Unwritable).unit

  private def delete(path: Path): UIO[Unit] =
    ZIO.attemptBlocking(Files.deleteIfExists(path)).ignore.unit

  private def sync(directory: Path): IO[GuardedFault, Unit] =
    ZIO
      .attemptBlocking:
        val channel = FileChannel.open(directory, StandardOpenOption.READ)
        try channel.force(true)
        finally channel.close()
      .mapError(_ => GuardedFault.Unwritable)

  private def name(path: Path): String =
    Option(path.getFileName).map(_.toString).getOrElse("lock")
end GuardedCommit
