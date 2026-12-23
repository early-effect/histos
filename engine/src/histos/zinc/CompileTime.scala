package histos.zinc

import histos.{Module, Platform, ScalaVersion}

import java.io.IOException
import java.nio.file.{Files, Path}

import zio.{IO, ZIO}

/** A cell whose sources, or an upstream cell's sources, evaluate code at compile time. Those cells key upstream class
  * bytes. Ordinary cells key the public signature, so a comment does not rebuild dependents.
  */
object CompileTime:
  private val Token = """\b(inline|macro)\b|scala\.quoted|scala\.compiletime""".r

  def sensitive(paths: List[Path]): Boolean =
    paths.exists(mentions)

  def cone(
      repo: Path,
      module: Module,
      chain: List[Module],
      version: ScalaVersion,
      platform: Platform,
      sources: List[Path],
  ): IO[CompileError, Boolean] =
    if sensitive(sources) then ZIO.succeed(true)
    else
      ZIO
        .foreach(chain)(upstream =>
          Sources.select(repo.resolve(upstream.baseDirectory).resolve("src"), version, platform)
        )
        .map(found => found.exists(sensitive))

  private def mentions(path: Path): Boolean =
    try Token.findFirstIn(Files.readString(path)).isDefined
    catch case _: IOException => true
end CompileTime
