package histos.zinc

import histos.cache.ContentStore
import histos.jdk.Sha256
import histos.schedule.{CacheError, Digest}
import histos.workspace.{IoFailure, IoFault, ManagedRoots, Workspace}
import histos.workspace.ManagedRoots.Origin

import java.io.{
  ByteArrayInputStream,
  ByteArrayOutputStream,
  DataInputStream,
  DataOutputStream,
  IOException,
  UncheckedIOException,
}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, Path}

import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.control.NonFatal

import sbt.internal.inc.FileAnalysisStore

import zio.{Chunk, IO, Ref, UIO, URIO, ZIO, ZLayer}

/** Starts of the Scala compiler. A hit does not tick. The ref is shared across the fibers a compile forks. */
final case class CompilerStarts(count: Ref[Int]):
  def tick: UIO[Unit] = count.update(_ + 1)
  def get: UIO[Int]   = count.get

object CompilerStarts:
  val live: ZLayer[Any, Nothing, CompilerStarts] =
    ZLayer.fromZIO(Ref.make(0).map(CompilerStarts(_)))

  def tick: URIO[CompilerStarts, Unit] =
    ZIO.serviceWithZIO[CompilerStarts](_.tick)
end CompilerStarts

/** Analysis and class files stored under the compile key. `a/inc.zip` is the analysis. `c/` is one file from the
  * classes directory. The prefix keeps one from being read as the other.
  */
object CompileReplay:
  private val Magic = "HC2\n".getBytes(StandardCharsets.US_ASCII)

  /** An archive from before the stamp check. A miss, not a corrupt store: its classes are not tied to its key. */
  private val Former                = "HC1\n".getBytes(StandardCharsets.US_ASCII)
  private val AnalysisName          = "inc.zip"
  private[histos] val Marker        = "replay.key"
  private[histos] val ToolchainFile = "replay.toolchain"

  /** Jars a compile loaded. A later hit reads this instead of resolving the compiler again. */
  private[histos] final case class RecordedToolchain(runtime: List[Path], compiler: List[Path], bridge: Path)

  /** Absent when the file is missing or not the record a compile wrote. An empty list stays empty. */
  private[histos] def recordedToolchain(analysis: Path): Option[RecordedToolchain] =
    val file = analysis.resolve(ToolchainFile)
    try
      if !Files.isRegularFile(file) then None
      else parseToolchain(Files.readString(file))
    catch case _: IOException | _: UncheckedIOException => None

  /** Class files in a stored archive. A bad archive is corrupt. */
  private[histos] def classBytes(
      id: Digest,
      bytes: Chunk[Byte],
  ): Either[CacheError, List[(String, Array[Byte])]] =
    decode(bytes).left.map(_ => CacheError.Corrupt(id)).map(_.classes)

  /** A store that dies with this process. A layer that took `Scope` would change every resolver input. */
  def processStore: ZLayer[Any, Nothing, ContentStore] =
    ZLayer.fromZIO(
      ManagedRoots.temporaryDirectory("histos-compile-cas").orDieWith(error => new IOException(error.message)).map {
        lease =>
          Runtime.getRuntime.addShutdownHook(new Thread(() => discard(lease.path)))
          ContentStore.in(lease.path)
      }
    )

  /** One call, one store. A later call of the same key misses, so Zinc still sees the analysis on disk. */
  def isolated[R, E, A](
      effect: ZIO[R & ContentStore & CompilerStarts, E, A]
  ): ZIO[R, E, A] =
    ZIO.scoped:
      for
        dir    <- Workspace.work("histos-compile-cas").orDieWith(error => new IOException(error.message))
        starts <- Ref.make(0)
        out    <- effect.provideSomeLayer(
          ZLayer.succeed(ContentStore.in(dir)) ++ ZLayer.succeed(CompilerStarts(starts))
        )
      yield out

  /** Products already written for `key`, when the analysis still stamps these sources and those products are still on
    * disk. Does not read the store. A stamp mismatch or a missing product drops the marker so the caller compiles.
    */
  def recall(request: CompileRequest, key: Sha256): IO[CompileError, Option[CompileOutput]] =
    ZIO
      .attemptBlocking(installed(request, key))
      .mapError(_ => CompileError.Io(IoFailure(request.analysis, IoFault.Stat)))
      .flatMap:
        case None         => ZIO.none
        case Some(output) =>
          SourceStale
            .current(request)
            .flatMap:
              case false => dropMarker(request).as(None)
              case true  =>
                ZIO.fromEither(TastyProducts.orphans(request.classes)).flatMap {
                  case Nil => recalled(request, key, output)
                  case _   => dropMarker(request).as(None)
                }

  private def recalled(
      request: CompileRequest,
      key: Sha256,
      output: CompileOutput,
  ): IO[CompileError, Option[CompileOutput]] =
    if request.toolchain.platform != histos.Platform.Native then ZIO.some(output)
    else
      Digest.from(key.value) match
        case None     => ZIO.some(output)
        case Some(id) =>
          readAnalysis(request.analysis, id) match
            case Left(_)         => ZIO.some(output)
            case Right(analysis) =>
              NirGuard.missing(request, analysis) match
                case None    => ZIO.some(output)
                case Some(_) => dropMarker(request).as(None)

  def load(
      store: ContentStore,
      key: Sha256,
      request: CompileRequest,
      runtime: List[Path],
      compiler: List[Path],
      bridge: Path,
  ): IO[CompileError, Either[CacheLookup, CompileOutput]] =
    keyed(key).flatMap: id =>
      store
        .read(id)
        .mapError(CompileError.Stored(_))
        .flatMap:
          case None        => ZIO.left(CacheLookup.NoBlob)
          case Some(bytes) =>
            decode(bytes) match
              case Left(ArchiveFault.Former) =>
                store.remove(id).mapError(CompileError.Stored(_)).as(Left(CacheLookup.Former))
              case Left(_) =>
                ZIO.fail(CompileError.Stored(CacheError.Corrupt(id)))
              case Right(decoded) =>
                accept(store, id, decoded, key, request, runtime, compiler, bridge)

  def save(
      store: ContentStore,
      key: Sha256,
      request: CompileRequest,
      runtime: List[Path],
      compiler: List[Path],
      bridge: Path,
  ): IO[CompileError, Unit] =
    for
      id    <- keyed(key)
      bytes <- ZIO.fromEither(archive(request))
      now   <- ZIO.clockWith(_.instant)
      _     <- store.put(id, bytes, now).mapError(CompileError.Stored(_))
      _     <- stamp(request, key, runtime, compiler, bridge)
    yield ()

  /** A restored Native product with class files and no NIR is not a hit. The blob and the on-disk marker go, so the
    * caller compiles again instead of linking the empty product until `cleanFull`.
    */
  private def withoutNir(
      store: ContentStore,
      id: Digest,
      request: CompileRequest,
  ): IO[CompileError, Boolean] =
    if request.toolchain.platform != histos.Platform.Native then ZIO.succeed(false)
    else
      ZIO
        .fromEither(readAnalysis(request.analysis, id))
        .foldZIO(
          _ => ZIO.succeed(false),
          analysis =>
            NirGuard.missing(request, analysis) match
              case None    => ZIO.succeed(false)
              case Some(_) =>
                store.remove(id).mapError(CompileError.Stored(_)) *> dropMarker(request).as(true),
        )

  private def dropMarker(request: CompileRequest): IO[CompileError, Unit] =
    ZIO
      .attemptBlocking {
        Files.deleteIfExists(request.analysis.resolve(Marker))
        Files.deleteIfExists(request.analysis.resolve(ToolchainFile))
        Files.deleteIfExists(request.analysis.resolve(AnalysisName))
        ()
      }
      .mapError(_ => CompileError.Io(IoFailure(request.analysis, IoFault.Delete)))

  private def installed(request: CompileRequest, key: Sha256): Option[CompileOutput] =
    val marker = request.analysis.resolve(Marker)
    val zip    = request.analysis.resolve(AnalysisName)
    if !Files.isRegularFile(marker) || !Files.isRegularFile(zip) || !occupied(request.classes) then None
    else if Files.readString(marker).trim != key.value then None
    else if !productsKept(request, key) then None
    else
      recordedToolchain(request.analysis) match
        case None        => None
        case Some(tools) =>
          countProducts(request.classes).toOption.map: count =>
            CompileOutput(
              request.classes,
              count,
              key,
              changed = false,
              sources = Some(SourceCount(0, request.sources.size)),
              classesWritten = Some(0),
              miss = None,
              tools.runtime,
              tools.compiler,
              tools.bridge,
              CacheNote.Disk,
            )

  /** The recorded class digest still matches, and every class, NIR, TASTy, and sjsir product the analysis names is a
    * file. A cell that lost products after the compile is not a hit.
    */
  private def productsKept(request: CompileRequest, key: Sha256): Boolean =
    ProductDigest.kept(request.analysis, request.classes, request.checkout, None) &&
      Digest
        .from(key.value)
        .exists: id =>
          readAnalysis(request.analysis, id).exists(analysis => namedProducts(analysis))

  private def namedProducts(analysis: sbt.internal.inc.Analysis): Boolean =
    analysis.relations.allSources.iterator.forall: source =>
      analysis.relations
        .products(source)
        .iterator
        .forall: product =>
          val id = product.id
          if id.endsWith(".class") || id.endsWith(".nir") || id.endsWith(".tasty") || id.endsWith(".sjsir") then
            productFile(id)
          else true

  private def productFile(id: String): Boolean =
    try Files.isRegularFile(Path.of(id))
    catch case _: java.nio.file.InvalidPathException => false

  /** One directory entry proves the cell is occupied. The product count is a separate walk: a hit that reports zero
    * class files is an empty cell, and a test run treats that as no suite.
    */
  private def occupied(classes: Path): Boolean =
    ManagedRoots.directory(Origin.BuildProducts, classes).flatMap(_.nonEmptyDirectory).getOrElse(false)

  private def stamp(
      request: CompileRequest,
      key: Sha256,
      runtime: List[Path],
      compiler: List[Path],
      bridge: Path,
  ): IO[CompileError, Unit] =
    ZIO
      .attemptBlocking {
        Files.createDirectories(request.analysis)
        Files.writeString(request.analysis.resolve(ToolchainFile), renderToolchain(runtime, compiler, bridge))
        Files.writeString(request.analysis.resolve(Marker), key.value + "\n")
      }
      .mapError(_ => CompileError.Io(IoFailure(request.analysis, IoFault.Write)))
      .unit

  private def renderToolchain(runtime: List[Path], compiler: List[Path], bridge: Path): String =
    val lines =
      "runtime" :: runtime.length.toString :: runtime.map(show) :::
        "compiler" :: compiler.length.toString :: compiler.map(show) :::
        List("bridge", show(bridge))
    lines.mkString("\n") + "\n"

  private def placed(text: String): Boolean =
    text.nonEmpty && !text.startsWith("sha256:")

  private def show(path: Path): String =
    val text = path.toAbsolutePath.normalize.toString
    if text.contains("histos-host-compiler") then digestOf(path) else text

  /** A toolchain lease is a new directory every load. The record stores the jar digest so a later classpath hash of a
    * rebuilt directory does not move with that path.
    */
  private def digestOf(path: Path): String =
    "sha256:" + histos.jdk.Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(path))).value

  private def parseToolchain(text: String): Option[RecordedToolchain] =
    val lines = text.split("\n", -1).toList.map(_.trim).filter(_.nonEmpty)
    lines match
      case "runtime" :: rest =>
        section(rest).flatMap: (runtime, afterRuntime) =>
          afterRuntime match
            case "compiler" :: more =>
              section(more).flatMap: (compiler, afterCompiler) =>
                afterCompiler match
                  case "bridge" :: path :: Nil
                      if path.nonEmpty && !path.startsWith("sha256:") &&
                        runtime.forall(placed) && compiler.forall(placed) =>
                    Some(RecordedToolchain(runtime.map(Path.of(_)), compiler.map(Path.of(_)), Path.of(path)))
                  case _ => None
            case _ => None
      case _ => None

  private def section(lines: List[String]): Option[(List[String], List[String])] =
    lines match
      case raw :: rest =>
        raw.toIntOption.filter(_ >= 0) match
          case None        => None
          case Some(count) =>
            val (taken, left) = rest.splitAt(count)
            if taken.length == count && taken.forall(_.nonEmpty) then Some((taken, left))
            else None
      case Nil => None

  private def keyed(key: Sha256): IO[CompileError, Digest] =
    Digest.from(key.value) match
      case Some(found) => ZIO.succeed(found)
      case None        => ZIO.fail(CompileError.Io(IoFailure(Path.of(key.value), IoFault.Read)))

  private def discard(dir: Path): Unit =
    try Workspace.deleteSync(dir)
    catch case NonFatal(_) => ()

  private enum ArchiveFault:
    case Magic, Former, Truncated, Path, Prefix, Duplicate, Missing

  private enum StoredKind:
    case Analysis(bytes: Array[Byte])
    case Classes(relative: String, bytes: Array[Byte])

  private final case class Decoded(analysis: Array[Byte], classes: List[(String, Array[Byte])])

  /** Installs a decoded archive, then keeps it only when the analysis stamps the request's sources. A mismatch drops
    * the blob and the marker. The caller compiles.
    */
  private def accept(
      store: ContentStore,
      id: Digest,
      decoded: Decoded,
      key: Sha256,
      request: CompileRequest,
      runtime: List[Path],
      compiler: List[Path],
      bridge: Path,
  ): IO[CompileError, Either[CacheLookup, CompileOutput]] =
    for
      _        <- ZIO.fromEither(install(request, decoded))
      output   <- ZIO.fromEither(finish(id, key, request, runtime, compiler, bridge))
      fresh    <- SourceStale.current(request)
      orphaned <- ZIO.fromEither(TastyProducts.orphans(request.classes))
      kept     <-
        if !fresh then
          store.remove(id).mapError(CompileError.Stored(_)) *> dropMarker(request).as(Left(CacheLookup.Stamps))
        else if orphaned.nonEmpty then
          store.remove(id).mapError(CompileError.Stored(_)) *> dropMarker(request).as(Left(CacheLookup.Orphans))
        else
          withoutNir(store, id, request).flatMap:
            case true  => ZIO.left(CacheLookup.Nir)
            case false => stamp(request, key, runtime, compiler, bridge).as(Right(output))
    yield kept

  private def archive(request: CompileRequest): Either[CompileError, Chunk[Byte]] =
    val zip = request.analysis.resolve(AnalysisName)
    try
      if !Files.isRegularFile(zip) then Left(CompileError.Io(IoFailure(zip, IoFault.Read)))
      else
        filesOf(request.classes).flatMap: paths =>
          val rows =
            (s"a/$AnalysisName", Files.readAllBytes(zip)) :: paths.map: path =>
              val relative = request.classes.toAbsolutePath.normalize
                .relativize(path.toAbsolutePath.normalize)
                .iterator
                .asScala
                .map(_.toString)
                .mkString("/")
              (s"c/$relative", Files.readAllBytes(path))
          encode(rows).left.map(_ => CompileError.Io(IoFailure(zip, IoFault.Read)))
    catch
      case _: IOException | _: UncheckedIOException => Left(CompileError.Io(IoFailure(request.classes, IoFault.Read)))

  private def encode(entries: List[(String, Array[Byte])]): Either[ArchiveFault, Chunk[Byte]] =
    val out  = new ByteArrayOutputStream
    val data = new DataOutputStream(out)
    data.write(Magic)
    entries
      .foldLeft[Either[ArchiveFault, Unit]](Right(())):
        case (Left(fault), _)         => Left(fault)
        case (Right(_), (path, body)) =>
          val raw = path.getBytes(StandardCharsets.UTF_8)
          if raw.length == 0 || raw.length > 65535 then Left(ArchiveFault.Path)
          else
            data.writeShort(raw.length)
            data.write(raw)
            data.writeInt(body.length)
            data.write(body)
            Right(())
      .map: _ =>
        data.flush()
        Chunk.fromArray(out.toByteArray)

  private def decode(bytes: Chunk[Byte]): Either[ArchiveFault, Decoded] =
    val in = new DataInputStream(new ByteArrayInputStream(bytes.toArray))
    magic(in).flatMap: _ =>
      readRest(in, Nil, None, Set.empty).map: (analysis, classes) =>
        Decoded(analysis, classes)

  private def magic(in: DataInputStream): Either[ArchiveFault, Unit] =
    try
      val found = new Array[Byte](Magic.length)
      in.readFully(found)
      if java.util.Arrays.equals(found, Magic) then Right(())
      else if java.util.Arrays.equals(found, Former) then Left(ArchiveFault.Former)
      else Left(ArchiveFault.Magic)
    catch case _: IOException => Left(ArchiveFault.Truncated)

  @tailrec
  private def readRest(
      in: DataInputStream,
      classes: List[(String, Array[Byte])],
      analysis: Option[Array[Byte]],
      seen: Set[String],
  ): Either[ArchiveFault, (Array[Byte], List[(String, Array[Byte])])] =
    if in.available() == 0 then
      analysis match
        case Some(bytes) => Right((bytes, classes.reverse))
        case None        => Left(ArchiveFault.Missing)
    else
      readOne(in) match
        case Left(fault)         => Left(fault)
        case Right((path, body)) =>
          if seen.contains(path) then Left(ArchiveFault.Duplicate)
          else
            classify(path, body) match
              case Left(fault)                       => Left(fault)
              case Right(StoredKind.Analysis(bytes)) =>
                analysis match
                  case Some(_) => Left(ArchiveFault.Duplicate)
                  case None    => readRest(in, classes, Some(bytes), seen + path)
              case Right(StoredKind.Classes(relative, bytes)) =>
                readRest(in, (relative, bytes) :: classes, analysis, seen + path)

  private def readOne(in: DataInputStream): Either[ArchiveFault, (String, Array[Byte])] =
    try
      val length = in.readUnsignedShort()
      if length == 0 then Left(ArchiveFault.Path)
      else
        val raw = new Array[Byte](length)
        in.readFully(raw)
        val size = in.readInt()
        if size < 0 || size > in.available() then Left(ArchiveFault.Truncated)
        else
          val body = new Array[Byte](size)
          in.readFully(body)
          Right((new String(raw, StandardCharsets.UTF_8), body))
    catch case _: IOException => Left(ArchiveFault.Truncated)

  private def classify(path: String, body: Array[Byte]): Either[ArchiveFault, StoredKind] =
    if path == s"a/$AnalysisName" then Right(StoredKind.Analysis(body))
    else if path.startsWith("c/") && safe(path.drop(2)) then Right(StoredKind.Classes(path.drop(2), body))
    else if path.startsWith("c/") then Left(ArchiveFault.Path)
    else Left(ArchiveFault.Prefix)

  private def safe(relative: String): Boolean =
    val parts = relative.split("/", -1).toList
    parts.nonEmpty && parts.forall(part => part.nonEmpty && part != "." && part != "..")

  private def install(request: CompileRequest, decoded: Decoded): Either[CompileError, Unit] =
    clear(request.analysis, Origin.Cache).flatMap: _ =>
      clear(request.classes, Origin.BuildProducts).flatMap: _ =>
        writeFile(request.analysis.resolve(AnalysisName), decoded.analysis).flatMap: _ =>
          decoded.classes.foldLeft[Either[CompileError, Unit]](Right(())):
            case (Left(error), _)             => Left(error)
            case (Right(_), (relative, body)) =>
              place(request.classes, relative) match
                case None       => Left(CompileError.Io(IoFailure(request.classes, IoFault.Write)))
                case Some(path) => writeFile(path, body)

  private def finish(
      id: Digest,
      key: Sha256,
      request: CompileRequest,
      runtime: List[Path],
      compiler: List[Path],
      bridge: Path,
  ): Either[CompileError, CompileOutput] =
    readAnalysis(request.analysis, id).flatMap: analysis =>
      ApiDigest
        .write(request.analysis, analysis)
        .flatMap: _ =>
          ProductDigest
            .write(request.analysis, request.classes, request.checkout)
            .flatMap: _ =>
              countProducts(request.classes).map: count =>
                CompileOutput(
                  request.classes,
                  count,
                  key,
                  changed = false,
                  sources = Some(SourceCount(0, request.sources.size)),
                  classesWritten = Some(0),
                  miss = None,
                  runtime,
                  compiler,
                  bridge,
                  CacheNote.Store,
                )

  private def readAnalysis(
      dir: Path,
      id: Digest,
  ): Either[CompileError, sbt.internal.inc.Analysis] =
    val zip = dir.resolve(AnalysisName)
    try
      FileAnalysisStore.binary(zip.toFile).get().toScala match
        case Some(contents) =>
          contents.getAnalysis match
            case found: sbt.internal.inc.Analysis => Right(found)
            case _                                => Left(CompileError.Stored(CacheError.Corrupt(id)))
        case None => Left(CompileError.Stored(CacheError.Corrupt(id)))
    catch case NonFatal(_) => Left(CompileError.Stored(CacheError.Corrupt(id)))

  private def countProducts(root: Path): Either[CompileError, Int] =
    filesOf(root).map: paths =>
      paths.count: path =>
        Option(path.getFileName).exists: name =>
          val text = name.toString
          text.endsWith(".class") || text.endsWith(".sjsir") || text.endsWith(".nir")

  private def filesOf(root: Path): Either[CompileError, List[Path]] =
    if !Files.isDirectory(root) then Left(CompileError.Io(IoFailure(root, IoFault.Stat)))
    else
      ManagedRoots
        .directory(Origin.BuildProducts, root)
        .left
        .map(CompileError.Io(_))
        .flatMap: managed =>
          managed
            .walkEntries()
            .left
            .map(CompileError.Io(_))
            .map: entries =>
              entries
                .collect {
                  case entry if entry.attributes.isRegularFile => root.resolve(managed.path.relativize(entry.path))
                }
                .sortBy(_.toString)

  private def clear(root: Path, origin: Origin): Either[CompileError, Unit] =
    try
      if Files.exists(root, LinkOption.NOFOLLOW_LINKS) && !Files.isDirectory(root, LinkOption.NOFOLLOW_LINKS) then
        Left(CompileError.Io(IoFailure(root, IoFault.Stat)))
      else
        ManagedRoots
          .directory(origin, root)
          .left
          .map(CompileError.Io(_))
          .flatMap: managed =>
            managed.walkPaths.left
              .map(CompileError.Io(_))
              .map: paths =>
                Files.createDirectories(managed.path)
                paths.filter(_ != managed.path).reverse.foreach(path => Files.deleteIfExists(path))
    catch
      case _: IOException | _: UncheckedIOException =>
        Left(CompileError.Io(IoFailure(root, IoFault.Write)))

  private def place(root: Path, relative: String): Option[Path] =
    if !safe(relative) then None
    else
      val dest = relative.split("/", -1).foldLeft(root)(_.resolve(_)).toAbsolutePath.normalize
      val base = root.toAbsolutePath.normalize
      val back = base.relativize(dest).iterator.asScala.exists(_.toString == "..")
      if back || dest == base then None else Some(dest)

  private def writeFile(path: Path, body: Array[Byte]): Either[CompileError, Unit] =
    try
      Option(path.getParent).foreach(dir => Files.createDirectories(dir))
      Files.write(path, body)
      Right(())
    catch
      case _: IOException | _: UncheckedIOException =>
        Left(CompileError.Io(IoFailure(path, IoFault.Write)))
end CompileReplay
