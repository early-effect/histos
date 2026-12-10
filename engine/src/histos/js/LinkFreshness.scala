package histos.js

import histos.jdk.{Sha256, Sha256Digest}
import histos.toolchain.Runtimes
import histos.workspace.{IoFailure, IoFault}
import histos.zinc.ProductDigest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, Path}
import java.nio.file.attribute.BasicFileAttributes

import zio.{Chunk, IO, UIO, ZIO}

/** A link's inputs, checked before the classpath is copied or hashed.
  *
  * A class directory contributes `product.sha256`. A jar contributes the sha256 already stored when its size and
  * modified time still match. A match returns the script already on disk.
  */
private[js] object LinkFreshness:
  val FileName: String = "freshness"

  private val Format = "link/1"

  final case class Hit(script: Path, key: Sha256)

  def matches(
      request: JsLinkRequest,
      linker: histos.JsVersion,
      libraries: List[Path],
      tools: List[Sha256],
  ): UIO[Option[Hit]] =
    read(request.work).flatMap:
      case None         => ZIO.none
      case Some(stored) =>
        if stored.header != header(request, linker, tools) then ZIO.none
        else prove(request, libraries, stored)

  def record(
      request: JsLinkRequest,
      linker: histos.JsVersion,
      libraries: List[Path],
      tools: List[Sha256],
      script: Path,
      key: Sha256,
  ): IO[JsLinkError, Unit] =
    val entries = (request.classpath ++ libraries).map(_.toAbsolutePath.normalize)
    ZIO.foreach(entries)(describe).flatMap { rows =>
      if rows.exists(_.isEmpty) then ZIO.unit
      else
        val present = rows.collect { case Some(row) => row }
        write(request.work, render(header(request, linker, tools), key, present))
    }

  private def prove(request: JsLinkRequest, libraries: List[Path], stored: Stored): UIO[Option[Hit]] =
    val entries = (request.classpath ++ libraries).map(_.toAbsolutePath.normalize.toString)
    val script  = request.work.resolve(s"${request.optimize.token}-${stored.key.value}")
    if entries != stored.rows.map(_.location) then ZIO.none
    else
      ZIO
        .attemptBlocking(Files.isRegularFile(script))
        .orElseSucceed(false)
        .flatMap: present =>
          if !present then ZIO.none
          else
            agree(stored.rows).map:
              case false => None
              case true  => Some(Hit(script, stored.key))

  private def agree(rows: List[Row]): UIO[Boolean] =
    ZIO
      .foreach(rows)(holds)
      .map(_.forall(identity))
      .orElseSucceed(false)

  private def holds(row: Row): IO[JsLinkError, Boolean] =
    row match
      case Row.Product(sha, path) =>
        productFile(Path.of(path)) match
          case None       => ZIO.succeed(false)
          case Some(file) =>
            readText(file).map(text => text.trim == sha)
      case Row.File(size, mtime, sha, path) =>
        stat(Path.of(path)).flatMap { (liveSize, liveTime) =>
          if liveSize == size && liveTime == mtime then ZIO.succeed(true)
          else hash(Path.of(path)).map(_ == sha)
        }

  private def describe(path: Path): IO[JsLinkError, Option[Row]] =
    productFile(path) match
      case Some(file) =>
        ZIO.attemptBlocking(Files.isRegularFile(file)).mapError(io(file, IoFault.Stat)).flatMap { present =>
          if present then readText(file).map(text => Some(Row.Product(text.trim, path.toString)))
          else fileRow(path)
        }
      case None =>
        fileRow(path)

  private def fileRow(path: Path): IO[JsLinkError, Option[Row]] =
    ZIO.attemptBlocking(Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS)).mapError(io(path, IoFault.Stat)).flatMap {
      present =>
        if !present then ZIO.none
        else
          for
            stamp <- stat(path)
            sha   <- hash(path)
          yield Some(Row.File(stamp._1, stamp._2, sha, path.toString))
    }

  private def productFile(path: Path): Option[Path] =
    val absolute = path.toAbsolutePath.normalize
    for
      version <- Option(absolute.getParent)
      module  <- Option(version.getParent)
      classes <- Option(module.getParent)
      root    <- Option(classes.getParent)
      if Option(classes.getFileName).exists(_.toString == "classes")
      if Option(root.getFileName).exists(_.toString == ".histos")
      platform    <- Option(absolute.getFileName)
      moduleName  <- Option(module.getFileName)
      versionName <- Option(version.getFileName)
    yield root
      .resolve("analysis")
      .resolve(moduleName)
      .resolve(versionName)
      .resolve(platform)
      .resolve(ProductDigest.fileName)

  private def header(request: JsLinkRequest, linker: histos.JsVersion, tools: List[Sha256]): Header =
    Header(
      request.version.value,
      linker.value,
      request.kind.token,
      request.main.binary,
      request.initialize.toString,
      request.optimize.token,
      Runtimes.identityToken(request.jdk.identity),
      Sha256Digest.of(Chunk.fromArray(JsKey.encoded(request.arguments).getBytes(StandardCharsets.UTF_8))).value,
      Sha256Digest.of(Chunk.fromArray(tools.map(_.value).mkString("\n").getBytes(StandardCharsets.UTF_8))).value,
    )

  private def stat(path: Path): IO[JsLinkError, (Long, Long)] =
    ZIO
      .attemptBlocking {
        if Files.isSymbolicLink(path) then None
        else
          val attrs = Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
          if attrs.isRegularFile then Some((attrs.size, attrs.lastModifiedTime.toMillis)) else None
      }
      .mapError(io(path, IoFault.Stat))
      .flatMap:
        case Some(stamp) => ZIO.succeed(stamp)
        case None        => ZIO.fail(JsLinkError.Io(IoFailure(path, IoFault.Stat)))

  private def hash(path: Path): IO[JsLinkError, String] =
    ZIO
      .attemptBlocking(Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(path))).value)
      .mapError(io(path, IoFault.Read))

  private def readText(path: Path): IO[JsLinkError, String] =
    ZIO.attemptBlocking(Files.readString(path)).mapError(io(path, IoFault.Read))

  private def io(path: Path, fault: IoFault)(error: Throwable): JsLinkError =
    JsLinkError.Io(IoFailure(path, fault))

  private final case class Header(
      version: String,
      linker: String,
      kind: String,
      main: String,
      initialize: String,
      optimize: String,
      jdk: String,
      arguments: String,
      tools: String,
  )

  private enum Row:
    case Product(sha: String, path: String)
    case File(size: Long, mtime: Long, sha: String, path: String)

    def location: String = this match
      case Product(_, path)    => path
      case File(_, _, _, path) => path
  end Row

  private final case class Stored(header: Header, key: Sha256, rows: List[Row])

  private def read(work: Path): UIO[Option[Stored]] =
    ZIO
      .attemptBlocking {
        val path = work.resolve(FileName)
        if Files.isRegularFile(path) then Some(Files.readString(path)) else None
      }
      .orElseSucceed(None)
      .map(_.flatMap(parse))

  private def write(work: Path, text: String): IO[JsLinkError, Unit] =
    val path = work.resolve(FileName)
    ZIO
      .attemptBlocking {
        Files.createDirectories(work)
        Files.writeString(path, text)
      }
      .mapError(io(path, IoFault.Write))
      .unit

  private def render(header: Header, key: Sha256, rows: List[Row]): String =
    val lines = List(
      Format,
      field("version", header.version),
      field("linker", header.linker),
      field("kind", header.kind),
      field("main", header.main),
      field("initialize", header.initialize),
      field("optimize", header.optimize),
      field("jdk", header.jdk),
      field("arguments", header.arguments),
      field("tools", header.tools),
      field("key", key.value),
      "entries",
    ) ++ rows.map(line) ++ List(".")
    lines.mkString("\n") + "\n"

  private def field(name: String, value: String): String = s"$name\t$value"

  private def line(row: Row): String =
    row match
      case Row.Product(sha, path)           => s"p\t$sha\t$path"
      case Row.File(size, mtime, sha, path) => s"f\t$size\t$mtime\t$sha\t$path"

  private def parse(text: String): Option[Stored] =
    val lines = text.split("\n", -1).toList
    lines match
      case Format :: rest =>
        for
          version    <- take(rest, "version")
          linker     <- take(version._2, "linker")
          kind       <- take(linker._2, "kind")
          main       <- take(kind._2, "main")
          initialize <- take(main._2, "initialize")
          optimize   <- take(initialize._2, "optimize")
          jdk        <- take(optimize._2, "jdk")
          arguments  <- take(jdk._2, "arguments")
          tools      <- take(arguments._2, "tools")
          key        <- take(tools._2, "key")
          entries    <- block(key._2, "entries")
          parsed     <- Sha256.from(key._1).toOption
          rows       <- rowsOf(entries._1)
        yield Stored(
          Header(
            version._1,
            linker._1,
            kind._1,
            main._1,
            initialize._1,
            optimize._1,
            jdk._1,
            arguments._1,
            tools._1,
          ),
          parsed,
          rows,
        )
      case _ => None

  private def take(lines: List[String], name: String): Option[(String, List[String])] =
    lines match
      case head :: tail =>
        head.split("\t", 2).toList match
          case label :: value :: Nil if label == name => Some((value, tail))
          case _                                      => None
      case Nil => None

  private def block(lines: List[String], name: String): Option[(List[String], List[String])] =
    lines match
      case head :: tail if head == name =>
        val index = tail.indexOf(".")
        if index < 0 then None else Some((tail.take(index), tail.drop(index + 1)))
      case _ => None

  private def rowsOf(lines: List[String]): Option[List[Row]] =
    lines.foldRight[Option[List[Row]]](Some(Nil)): (line, rest) =>
      rest.flatMap: acc =>
        line.split("\t", -1).toList match
          case "p" :: sha :: path :: Nil =>
            Sha256.from(sha).toOption.map(_ => Row.Product(sha, path) :: acc)
          case "f" :: size :: mtime :: sha :: path :: Nil =>
            for
              bytes <- size.toLongOption
              stamp <- mtime.toLongOption
              _     <- Sha256.from(sha).toOption
            yield Row.File(bytes, stamp, sha, path) :: acc
          case _ => None
end LinkFreshness
