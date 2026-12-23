package histos.bench

import histos.workspace.ManagedRoots

import java.nio.file.{Files, Path, StandardCopyOption}

import zio.{IO, ZIO}

object Copy:
  def tree(from: Path, to: Path): IO[BenchError, Unit] =
    ZIO
      .attemptBlocking:
        Files.createDirectories(to)
        val walk = ManagedRoots.walkDirectory(ManagedRoots.Origin.Fixture, from)
        try
          walk.forEach: source =>
            val relative = from.relativize(source)
            val target   = to.resolve(relative.toString)
            if Files.isDirectory(source) then Files.createDirectories(target)
            else if skip(relative.toString) then ()
            else
              Files.createDirectories(target.getParent)
              Files.copy(source, target, StandardCopyOption.REPLACE_EXISTING)
              ()
        finally walk.close()
      .mapError(err => BenchError.Io(from, err.getClass.getName))

  def write(path: Path, text: String): IO[BenchError, Unit] =
    ZIO
      .attemptBlocking:
        Files.createDirectories(path.getParent)
        Files.writeString(path, text)
        ()
      .mapError(err => BenchError.Io(path, err.getClass.getName))

  private def skip(relative: String): Boolean =
    relative.startsWith("target") ||
      relative.startsWith(".histos") ||
      relative.startsWith(".bsp") ||
      relative.startsWith("raw") ||
      relative.contains("/target/") ||
      relative.contains("/.histos/") ||
      relative.contains("/raw/")
end Copy
