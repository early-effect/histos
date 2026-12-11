package histos.load

import histos.jdk.Sha256Digest
import histos.workspace.{IoFailure, IoFault}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, Path}
import java.nio.file.attribute.BasicFileAttributes

import zio.{Chunk, UIO, ZIO}

/** One rebuilt plugin, stored in the project. A later load stats this record and returns the classes.
  *
  * The jar's size and modified time gate its content sha. A match does not extract the recipe or start the compiler.
  */
private[load] object PluginRebuild:
  private val Format = "plugin/1"

  final case class Header(coordinate: String, api: String, scala: String, jdk: String)

  def classes(repo: Path, jar: Path): Path =
    root(repo, jar).resolve("classes")

  def analysis(repo: Path, jar: Path): Path =
    root(repo, jar).resolve("analysis")

  def matches(repo: Path, jar: Path, header: Header): UIO[Option[Path]] =
    val directory = classes(repo, jar)
    read(root(repo, jar)).flatMap:
      case None         => ZIO.none
      case Some(stored) =>
        if stored.header != header then ZIO.none
        else
          ZIO
            .attemptBlocking(Files.isDirectory(directory))
            .orElseSucceed(false)
            .flatMap: present =>
              if !present then ZIO.none
              else
                sameJar(jar, stored).map:
                  case false => None
                  case true  => Some(directory)

  def record(repo: Path, jar: Path, header: Header): UIO[Unit] =
    measured(jar).flatMap {
      case None        => ZIO.unit
      case Some(stamp) =>
        write(root(repo, jar), render(header, stamp)).ignore
    }

  private def root(repo: Path, jar: Path): Path =
    repo.resolve(".histos").resolve("plugins").resolve(slug(jar))

  private def slug(jar: Path): String =
    val name    = Option(jar.getFileName).map(_.toString).getOrElse("plugin")
    val cleaned = name.map { char =>
      if char.isLetterOrDigit || char == '.' || char == '-' || char == '_' then char else '_'
    }
    if cleaned.isEmpty then "plugin" else cleaned

  private def sameJar(jar: Path, stored: Stored): UIO[Boolean] =
    stamped(jar).flatMap {
      case Some(size, mtime) if size == stored.size && mtime == stored.mtime => ZIO.succeed(true)
      case Some(_, _)                                                        => hashed(jar).map(_.contains(stored.sha))
      case None                                                              => ZIO.succeed(false)
    }

  private def stamped(jar: Path): UIO[Option[(Long, Long)]] =
    ZIO
      .attemptBlocking {
        if Files.isSymbolicLink(jar) || !Files.isRegularFile(jar) then None
        else
          val attrs = Files.readAttributes(jar, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
          if attrs.isRegularFile then Some((attrs.size, attrs.lastModifiedTime.toMillis)) else None
      }
      .orElseSucceed(None)

  private def hashed(jar: Path): UIO[Option[String]] =
    ZIO
      .attemptBlocking(Some(Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(jar))).value))
      .orElseSucceed(None)

  private final case class Stamp(size: Long, mtime: Long, sha: String)

  private def measured(jar: Path): UIO[Option[Stamp]] =
    ZIO
      .attemptBlocking {
        if Files.isSymbolicLink(jar) || !Files.isRegularFile(jar) then None
        else
          val attrs = Files.readAttributes(jar, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
          if !attrs.isRegularFile then None
          else
            val sha = Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(jar))).value
            Some(Stamp(attrs.size, attrs.lastModifiedTime.toMillis, sha))
      }
      .orElseSucceed(None)

  private final case class Stored(header: Header, size: Long, mtime: Long, sha: String)

  private def read(dir: Path): UIO[Option[Stored]] =
    ZIO
      .attemptBlocking {
        val path = dir.resolve("record")
        if Files.isRegularFile(path) then Some(Files.readString(path)) else None
      }
      .orElseSucceed(None)
      .map(_.flatMap(parse))

  private def write(dir: Path, text: String): ZIO[Any, IoFailure, Unit] =
    val path = dir.resolve("record")
    ZIO
      .attemptBlocking {
        Files.createDirectories(dir)
        Files.writeString(path, text)
      }
      .mapError(_ => IoFailure(path, IoFault.Write))
      .unit

  private def render(header: Header, stamp: Stamp): String =
    List(
      Format,
      field("coordinate", header.coordinate),
      field("recipe", stamp.sha),
      field("api", header.api),
      field("scala", header.scala),
      field("jdk", header.jdk),
      field("size", stamp.size.toString),
      field("mtime", stamp.mtime.toString),
    ).mkString("\n") + "\n"

  private def field(name: String, value: String): String = s"$name\t$value"

  private def parse(text: String): Option[Stored] =
    val lines = text.split("\n", -1).toList
    lines match
      case Format :: rest =>
        for
          coordinate <- take(rest, "coordinate")
          recipe     <- take(coordinate._2, "recipe")
          api        <- take(recipe._2, "api")
          scala      <- take(api._2, "scala")
          jdk        <- take(scala._2, "jdk")
          size       <- take(jdk._2, "size")
          mtime      <- take(size._2, "mtime")
          bytes      <- size._1.toLongOption
          stamp      <- mtime._1.toLongOption
        yield Stored(Header(coordinate._1, api._1, scala._1, jdk._1), bytes, stamp, recipe._1)
      case _ => None

  private def take(lines: List[String], name: String): Option[(String, List[String])] =
    lines match
      case head :: tail =>
        head.split("\t", 2).toList match
          case label :: value :: Nil if label == name => Some((value, tail))
          case _                                      => None
      case Nil => None
end PluginRebuild
