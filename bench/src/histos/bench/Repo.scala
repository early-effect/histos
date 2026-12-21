package histos.bench

import java.nio.file.{Files, Path}

import zio.{IO, ZIO}

object Repo:
  def root: IO[BenchError, Path] =
    ZIO
      .attemptBlocking(Path.of(sys.props.getOrElse("user.dir", ".")).toAbsolutePath.normalize)
      .mapError(err => BenchError.Io(Path.of("."), err.getClass.getName))
      .flatMap(find)

  def fixture(name: String): IO[BenchError, Path] =
    root.flatMap: repo =>
      val path = repo.resolve("bench").resolve("fixtures").resolve(name)
      exists(path).flatMap: found =>
        if found then ZIO.succeed(path)
        else ZIO.fail(BenchError.MissingFixture(path))

  private def find(start: Path): IO[BenchError, Path] =
    ZIO
      .attemptBlocking:
        LazyList
          .iterate(Option(start))(_.flatMap(dir => Option(dir.getParent)))
          .takeWhile(_.isDefined)
          .flatten
          .find(dir => Files.isRegularFile(dir.resolve("histos.scala")) && Files.isDirectory(dir.resolve("bench")))
      .mapError(err => BenchError.Io(start, err.getClass.getName))
      .flatMap:
        case Some(found) => ZIO.succeed(found)
        case None        => ZIO.fail(BenchError.MissingRepo(start))

  private def exists(path: Path): IO[BenchError, Boolean] =
    ZIO
      .attemptBlocking(Files.isDirectory(path))
      .mapError(err => BenchError.Io(path, err.getClass.getName))
end Repo
