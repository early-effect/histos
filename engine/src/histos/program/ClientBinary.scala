package histos.program

import java.nio.file.Path

/** The native client binary, `histos-client`. `Program.install` copies it to `dist/histos-client`. A release uploads
  * that binary for Linux x86_64, Linux aarch64, and macOS aarch64. Other machines link it from the kit with
  * `toolchain client`.
  */
object ClientBinary:
  val moduleName: String = "client"
  val fileName: String   = "histos-client"

  def destination(repo: Path): Path =
    repo.resolve("dist").resolve(fileName)
end ClientBinary
