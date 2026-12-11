package histos.zinc

import histos.jdk.{Sha256, Sha256Digest}
import histos.workspace.{IoFailure, IoFault}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, Path}
import java.nio.file.attribute.BasicFileAttributes

import zio.{Chunk, IO, UIO, ZIO}

/** A cell's inputs, small enough to stat. A match does not read jars, class files, or `inc.zip`.
  *
  * A source, resource, or host jar whose size and modified time match the record contributes the sha256 already stored.
  * A file that differs is hashed. The same bytes are still a match, and the record takes the new stamp so the next
  * check does not read them. Jars from the lock are the checksums the lock already stored.
  */
private[histos] object CellFreshness:
  val FileName: String = "freshness"

  private val Format = "fresh/1"

  final case class Header(lock: String, scala: String, platform: String, jdk: String, flags: String)

  final case class Hit(
      key: Option[Sha256],
      classFiles: Int,
      sources: SourceCount,
      implementation: Sha256,
  )

  final case class UpstreamPin(module: String, version: String, platform: String, analysis: Path)

  enum Input:
    case File(kind: String, id: String, path: Path)
    case Text(id: String, text: String)

  final case class Draft(
      analysis: Path,
      classes: Path,
      checkout: Path,
      header: Header,
      jars: List[Sha256],
      upstream: List[UpstreamPin],
      inputs: List[Input],
      host: List[Path],
  )

  def matches(draft: Draft): UIO[Option[Hit]] =
    read(draft.analysis).flatMap:
      case None         => ZIO.none
      case Some(stored) =>
        if stored.header != draft.header || stored.jars != draft.jars.map(_.value) then ZIO.none
        else
          agree(draft, stored).map:
            case None      => None
            case Some(hit) => Some(hit)

  /** Writes this cell's product digest. The freshness file is written only when every upstream digest can be read. An
    * imported cell has classes and no digest, and that absence is not a failed compile.
    */
  def record(draft: Draft, cell: CompiledCell, implementation: Sha256): IO[CompileError, Unit] =
    for
      pinned <- pins(draft.upstream).map(Some(_)).orElseSucceed(None)
      _      <- ZIO.fromEither(ProductDigest.write(draft.analysis, draft.classes, draft.checkout))
      _      <- ZIO.foreachDiscard(pinned) { upstream =>
        for
          files <- ZIO.foreach(draft.inputs)(measure)
          host  <- ZIO.foreach(draft.host)(measureHost)
          _     <- write(draft.analysis, render(draft.header, draft.jars, upstream, files, host, cell, implementation))
        yield ()
      }
    yield ()

  private def agree(draft: Draft, stored: Stored): UIO[Option[Hit]] =
    val classes = draft.classes
    ZIO
      .attemptBlocking(Files.isDirectory(classes))
      .orElseSucceed(false)
      .flatMap: present =>
        if !present then ZIO.none
        else
          for
            upstream <- pins(draft.upstream).orElseSucceed(Nil)
            files    <- ZIO.foreach(draft.inputs)(input => liveFile(input, stored.files)).orElseSucceed(Nil)
            host     <- ZIO.foreach(draft.host)(path => liveHost(path, stored.host)).orElseSucceed(Nil)
            keptFiles    = stored.files.sortBy(row => (row.kind, row.id))
            keptHost     = stored.host.sortBy(_.path)
            liveFiles    = files.sortBy(row => (row.kind, row.id))
            liveHost     = host.sortBy(_.path)
            liveUpstream = upstream.sortBy(row => (row.module, row.version, row.platform))
            keptUpstream = stored.upstream.sortBy(row => (row.module, row.version, row.platform))
            same         = liveUpstream == keptUpstream && liveFiles.map(fileId) == keptFiles.map(fileId) &&
              liveHost.map(hostId) == keptHost.map(hostId) &&
              liveFiles.corresponds(keptFiles)(sameBytes) &&
              liveHost.corresponds(keptHost)(sameHost)
            drifted = liveFiles.zip(keptFiles).exists((live, kept) => !sameStamp(live, kept)) ||
              liveHost.zip(keptHost).exists((live, kept) => !sameHostStamp(live, kept))
            _ <- ZIO.when(same && drifted)(
              write(draft.analysis, render(draft.header, draft.jars, upstream, liveFiles, liveHost, stored)).ignore
            )
          yield if same then Some(stored.hit) else None

  private def fileId(row: FileRow): (String, String) = (row.kind, row.id)

  private def hostId(row: HostRow): String = row.path

  private def sameBytes(live: FileRow, kept: FileRow): Boolean =
    live.kind == kept.kind && live.id == kept.id && live.sha == kept.sha

  private def sameStamp(live: FileRow, kept: FileRow): Boolean =
    live.size == kept.size && live.mtime == kept.mtime

  private def sameHost(live: HostRow, kept: HostRow): Boolean =
    live.path == kept.path && live.sha == kept.sha

  private def sameHostStamp(live: HostRow, kept: HostRow): Boolean =
    live.size == kept.size && live.mtime == kept.mtime

  private def pins(upstream: List[UpstreamPin]): IO[CompileError, List[UpstreamRow]] =
    ZIO.foreach(upstream): pin =>
      ZIO.fromEither(ProductDigest.read(pin.analysis)).map { sha =>
        UpstreamRow(pin.module, pin.version, pin.platform, sha.value)
      }

  private def measure(input: Input): IO[CompileError, FileRow] =
    input match
      case Input.Text(id, text) =>
        ZIO.succeed(textRow(id, text))
      case Input.File(kind, id, path) =>
        stat(path).flatMap { (size, mtime) =>
          hashed(path).map(sha => FileRow(kind, id, size, mtime, sha))
        }

  /** A matching size and modified time keeps the stored sha. The bytes are read only when the stamp differs. */
  private def liveFile(input: Input, stored: List[FileRow]): IO[CompileError, FileRow] =
    input match
      case Input.Text(id, text) =>
        ZIO.succeed(textRow(id, text))
      case Input.File(kind, id, path) =>
        stat(path).flatMap { (size, mtime) =>
          stored.find(row => row.kind == kind && row.id == id && row.size == size && row.mtime == mtime) match
            case Some(row) => ZIO.succeed(row)
            case None      => hashed(path).map(sha => FileRow(kind, id, size, mtime, sha))
        }

  private def textRow(id: String, text: String): FileRow =
    val bytes = text.getBytes(StandardCharsets.UTF_8)
    FileRow("t", id, bytes.length.toLong, 0L, Sha256Digest.of(Chunk.fromArray(bytes)).value)

  private def measureHost(path: Path): IO[CompileError, HostRow] =
    stat(path).flatMap { (size, mtime) =>
      hashed(path).map(sha => HostRow(path.toString, size, mtime, sha))
    }

  private def liveHost(path: Path, stored: List[HostRow]): IO[CompileError, HostRow] =
    stat(path).flatMap { (size, mtime) =>
      stored.find(row => row.path == path.toString && row.size == size && row.mtime == mtime) match
        case Some(row) => ZIO.succeed(row)
        case None      => hashed(path).map(sha => HostRow(path.toString, size, mtime, sha))
    }

  private def stat(path: Path): IO[CompileError, (Long, Long)] =
    ZIO
      .attemptBlocking(statOf(path))
      .mapError(_ => CompileError.Io(IoFailure(path, IoFault.Stat)))
      .flatMap(result => ZIO.fromEither(result))

  private def statOf(path: Path): Either[CompileError, (Long, Long)] =
    if Files.isSymbolicLink(path) then Left(CompileError.Io(IoFailure(path, IoFault.Link)))
    else
      try
        val attrs = Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
        if !attrs.isRegularFile then Left(CompileError.Io(IoFailure(path, IoFault.Stat)))
        else Right((attrs.size, attrs.lastModifiedTime.toMillis))
      catch case _: java.io.IOException => Left(CompileError.Io(IoFailure(path, IoFault.Stat)))

  private def hashed(path: Path): IO[CompileError, String] =
    ZIO
      .attemptBlocking(Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(path))).value)
      .mapError(_ => CompileError.Io(IoFailure(path, IoFault.Read)))

  private final case class Stored(
      header: Header,
      jars: List[String],
      upstream: List[UpstreamRow],
      files: List[FileRow],
      host: List[HostRow],
      hit: Hit,
  )

  private final case class UpstreamRow(module: String, version: String, platform: String, sha: String)

  private final case class FileRow(kind: String, id: String, size: Long, mtime: Long, sha: String)

  private final case class HostRow(path: String, size: Long, mtime: Long, sha: String)

  private def read(analysis: Path): UIO[Option[Stored]] =
    ZIO
      .attemptBlocking {
        val path = analysis.resolve(FileName)
        if Files.isRegularFile(path) then Some(Files.readString(path)) else None
      }
      .orElseSucceed(None)
      .map(_.flatMap(parse))

  private def write(analysis: Path, text: String): IO[CompileError, Unit] =
    val path = analysis.resolve(FileName)
    ZIO
      .attemptBlocking {
        Files.createDirectories(analysis)
        Files.writeString(path, text)
      }
      .mapError(_ => CompileError.Io(IoFailure(path, IoFault.Write)))
      .unit

  private def render(
      header: Header,
      jars: List[Sha256],
      upstream: List[UpstreamRow],
      files: List[FileRow],
      host: List[HostRow],
      cell: CompiledCell,
      implementation: Sha256,
  ): String =
    render(header, jars, upstream, files, host, storedOf(cell, implementation))

  private def render(
      header: Header,
      jars: List[Sha256],
      upstream: List[UpstreamRow],
      files: List[FileRow],
      host: List[HostRow],
      stored: Stored,
  ): String =
    val key  = stored.hit.key.fold("-")(_.value)
    val body = List(
      Format,
      field("lock", header.lock),
      field("scala", header.scala),
      field("platform", header.platform),
      field("jdk", header.jdk),
      field("flags", header.flags),
      field("key", key),
      field("classFiles", stored.hit.classFiles.toString),
      field("compiled", stored.hit.sources.compiled.toString),
      field("skipped", stored.hit.sources.skipped.toString),
      field("implementation", stored.hit.implementation.value),
      "jars",
    ) ++ jars.map(_.value) ++ List(".") ++ List("upstream") ++
      upstream.map(row => s"${row.module}\t${row.version}\t${row.platform}\t${row.sha}") ++ List(".") ++
      List("files") ++ files.map(fileLine) ++ List(".") ++ List("host") ++ host.map(hostLine) ++ List(".")
    body.mkString("\n") + "\n"

  private def storedOf(cell: CompiledCell, implementation: Sha256): Stored =
    Stored(
      Header("", "", "", "", ""),
      Nil,
      Nil,
      Nil,
      Nil,
      Hit(
        cell.key,
        cell.classFiles,
        cell.sources.getOrElse(SourceCount(0, 0)),
        implementation,
      ),
    )

  private def field(name: String, value: String): String = s"$name\t$value"

  private def fileLine(row: FileRow): String =
    s"${row.kind}\t${row.size}\t${row.mtime}\t${row.sha}\t${row.id}"

  private def hostLine(row: HostRow): String =
    s"${row.size}\t${row.mtime}\t${row.sha}\t${row.path}"

  private def parse(text: String): Option[Stored] =
    val lines = text.split("\n", -1).toList
    lines match
      case Format :: rest =>
        for
          lock           <- take(rest, "lock")
          scala          <- take(lock._2, "scala")
          platform       <- take(scala._2, "platform")
          jdk            <- take(platform._2, "jdk")
          flags          <- take(jdk._2, "flags")
          key            <- take(flags._2, "key")
          classFiles     <- take(key._2, "classFiles")
          compiled       <- take(classFiles._2, "compiled")
          skipped        <- take(compiled._2, "skipped")
          implementation <- take(skipped._2, "implementation")
          jars           <- block(implementation._2, "jars")
          upstream       <- block(jars._2, "upstream")
          files          <- block(upstream._2, "files")
          host           <- block(files._2, "host")
          count          <- classFiles._1.toIntOption
          compiledCount  <- compiled._1.toIntOption
          skippedCount   <- skipped._1.toIntOption
          impl           <- Sha256.from(implementation._1).toOption
          parsedKey      <- keyOf(key._1)
          jarValues = jars._1
          upstreamRows <- upstreamRows(upstream._1)
          fileRows     <- fileRows(files._1)
          hostRows     <- hostRows(host._1)
        yield Stored(
          Header(lock._1, scala._1, platform._1, jdk._1, flags._1),
          jarValues,
          upstreamRows,
          fileRows,
          hostRows,
          Hit(parsedKey, count, SourceCount(compiledCount, skippedCount), impl),
        )
      case _ => None

  private def keyOf(raw: String): Option[Option[Sha256]] =
    if raw == "-" then Some(None)
    else Sha256.from(raw).toOption.map(Some(_))

  private def take(lines: List[String], name: String): Option[(String, List[String])] =
    lines match
      case head :: tail =>
        val parts = head.split("\t", 2).toList
        parts match
          case label :: value :: Nil if label == name => Some((value, tail))
          case _                                      => None
      case Nil => None

  private def block(lines: List[String], name: String): Option[(List[String], List[String])] =
    lines match
      case head :: tail if head == name =>
        val index = tail.indexOf(".")
        if index < 0 then None
        else Some((tail.take(index), tail.drop(index + 1)))
      case _ => None

  private def upstreamRows(lines: List[String]): Option[List[UpstreamRow]] =
    lines.foldRight[Option[List[UpstreamRow]]](Some(Nil)): (line, rest) =>
      rest.flatMap: acc =>
        line.split("\t", 4).toList match
          case module :: version :: platform :: sha :: Nil =>
            Sha256.from(sha).toOption.map(_ => UpstreamRow(module, version, platform, sha) :: acc)
          case _ => None

  private def fileRows(lines: List[String]): Option[List[FileRow]] =
    lines.foldRight[Option[List[FileRow]]](Some(Nil)): (line, rest) =>
      rest.flatMap: acc =>
        line.split("\t", 5).toList match
          case kind :: size :: mtime :: sha :: id :: Nil =>
            for
              bytes <- size.toLongOption
              stamp <- mtime.toLongOption
              _     <- Sha256.from(sha).toOption
            yield FileRow(kind, id, bytes, stamp, sha) :: acc
          case _ => None

  private def hostRows(lines: List[String]): Option[List[HostRow]] =
    lines.foldRight[Option[List[HostRow]]](Some(Nil)): (line, rest) =>
      rest.flatMap: acc =>
        line.split("\t", 4).toList match
          case size :: mtime :: sha :: path :: Nil =>
            for
              bytes <- size.toLongOption
              stamp <- mtime.toLongOption
              _     <- Sha256.from(sha).toOption
            yield HostRow(path, bytes, stamp, sha) :: acc
          case _ => None
end CellFreshness
