package histos.load

import histos.jdk.Sha256Digest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import zio.{Chunk, UIO, ZIO}

/** A plugin task's output hashes. The basis is the cell and link fingerprints already in memory. A match does not hash
  * the task's files again.
  */
private[load] object TaskFreshness:
  private val Format = "task/1"

  def matches(dir: Path, basis: String): UIO[Option[List[String]]] =
    read(dir).map:
      case Some(stored) if stored.basis == digest(basis) => Some(stored.lines)
      case _                                             => None

  def record(dir: Path, basis: String, lines: List[String]): UIO[Unit] =
    val text = (Format :: s"basis\t${digest(basis)}" :: "lines" :: lines) :+ "."
    ZIO.attemptBlocking {
      Files.createDirectories(dir)
      Files.writeString(dir.resolve("freshness"), text.mkString("\n") + "\n")
    }.ignore

  private def digest(basis: String): String =
    Sha256Digest.of(Chunk.fromArray(basis.getBytes(StandardCharsets.UTF_8))).value

  private final case class Stored(basis: String, lines: List[String])

  private def read(dir: Path): UIO[Option[Stored]] =
    ZIO
      .attemptBlocking {
        val path = dir.resolve("freshness")
        if Files.isRegularFile(path) then Some(Files.readString(path)) else None
      }
      .orElseSucceed(None)
      .map(_.flatMap(parse))

  private def parse(text: String): Option[Stored] =
    text.split("\n", -1).toList match
      case Format :: basis :: "lines" :: rest =>
        basis.split("\t", 2).toList match
          case "basis" :: value :: Nil =>
            val index = rest.indexOf(".")
            if index < 0 then None else Some(Stored(value, rest.take(index)))
          case _ => None
      case _ => None
end TaskFreshness
