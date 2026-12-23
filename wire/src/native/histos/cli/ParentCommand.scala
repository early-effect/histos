package histos.cli

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.scalanative.posix.unistd
import scala.util.control.NonFatal

/** The parent process command. Scala Native has no `ProcessHandle`. */
object ParentCommand:
  def current: Option[String] =
    val pid = unistd.getppid()
    proc(pid).orElse(ps(pid))

  private def proc(pid: Int): Option[String] =
    val path = Path.of(s"/proc/$pid/comm")
    if !Files.isRegularFile(path) then None
    else
      try Option(Files.readString(path)).map(_.trim).filter(_.nonEmpty)
      catch case NonFatal(_) => None

  private def ps(pid: Int): Option[String] =
    try
      val process = new ProcessBuilder("ps", "-p", pid.toString, "-o", "comm=")
        .redirectError(ProcessBuilder.Redirect.DISCARD)
        .start()
      val text = String(process.getInputStream.readAllBytes, StandardCharsets.UTF_8).trim
      if process.waitFor() == 0 && text.nonEmpty then Some(text) else None
    catch case NonFatal(_) => None
end ParentCommand
