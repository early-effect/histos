package histos.publish

import histos.jdk.Sha256
import histos.workspace.{IoFailure, IoFault}

import java.nio.file.{Files, Path}

import zio.{IO, ZIO}

/** `histos` in a checkout. It refuses a JDK older than [[histos.jdk.Toolchain.Floor]], installs `shim-<sha256>` when
  * the user shim is missing or its bytes are not that pin, and execs that shim. The shim chooses the toolchain and sets
  * `HISTOS_VERSION`.
  */
object LauncherScript:
  def check(repo: Path, sha: Sha256): IO[ScriptError, Unit] =
    agree(repo.resolve("histos"), posix(sha))

  def update(repo: Path, sha: Sha256): IO[ScriptError, Unit] =
    write(repo.resolve("histos"), posix(sha), executable = true)

  def posix(sha: Sha256): String =
    histos.scaffold.Wrapper.posix(sha)

  private def agree(path: Path, body: String): IO[ScriptError, Unit] =
    ZIO
      .attemptBlocking {
        if !Files.isRegularFile(path) then Left(ScriptError.Missing(path))
        else if Files.readString(path) == body then Right(())
        else Left(ScriptError.Drift(path))
      }
      .mapError(_ => ScriptError.Io(IoFailure(path, IoFault.Read)))
      .flatMap(ZIO.fromEither)

  private def write(
      path: Path,
      body: String,
      executable: Boolean,
  ): IO[ScriptError, Unit] =
    ZIO
      .attemptBlocking {
        val same = Files.isRegularFile(path) && Files.readString(path) == body
        if !same then Files.writeString(path, body)
        if executable then path.toFile.setExecutable(true)
      }
      .mapError(_ => ScriptError.Io(IoFailure(path, IoFault.Write)))
end LauncherScript
