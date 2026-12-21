package histos.server

import java.nio.file.{Files, Path}

/** `.histos/server.pid`. The native client reads this from a signal handler, so the file is one decimal pid. */
object ServerPid:
  def file(repo: Path): Path =
    repo.resolve(".histos").resolve("server.pid")

  def parse(text: String): Option[Int] =
    val trimmed = text.trim
    if trimmed.isEmpty then None
    else trimmed.toIntOption.filter(_ > 1)

  def read(repo: Path): Option[Int] =
    val path = file(repo)
    if Files.isRegularFile(path) then parse(Files.readString(path)) else None
end ServerPid
