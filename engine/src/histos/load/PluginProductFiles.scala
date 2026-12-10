package histos.load

import histos.jdk.Sha256Digest
import histos.plugin.*
import histos.workspace.{IoFailure, IoFault, ManagedRoots}
import java.nio.file.{Files, LinkOption, Path, StandardCopyOption}
import java.nio.charset.StandardCharsets.UTF_8
import scala.jdk.CollectionConverters.*
import zio.*

private[load] object PluginProductFiles:
  val NoLinks: LinkOption = LinkOption.NOFOLLOW_LINKS

  /** Filesystem calls finish before scoped cleanup can remove their paths. */
  def io[A](path: Path, fault: IoFault)(body: => A): IO[ProductError, A] =
    ZIO.attemptBlocking(body).mapError(_ => ProductError.Io(IoFailure(path, fault))).uninterruptible

  def ancestors(base: Path, path: Path): IO[ProductError, Unit] =
    if !path.startsWith(base) then ZIO.fail(ProductError.UnsafePath(path))
    else
      ZIO.foreachDiscard((0 to base.relativize(path).getNameCount).toList): count =>
        val relative = base.relativize(path)
        val part     = if count == 0 then base else base.resolve(relative.subpath(0, count))
        io(part, IoFault.Stat)(Files.isSymbolicLink(part)).flatMap:
          case true  => ZIO.fail(ProductError.Link(part))
          case false => ZIO.unit

  def unlinkFile(path: Path): IO[ProductError, Unit] =
    io(path, IoFault.Delete):
      if Files.notExists(path, NoLinks) then Right(())
      else if Files.isSymbolicLink(path) || Files.isRegularFile(path, NoLinks) then
        Files.deleteIfExists(path)
        Right(())
      else Left(ProductError.Kind(path, OutputKind.File))
    .flatMap(ZIO.fromEither(_))

  def delete(base: Path, path: Path): IO[ProductError, Unit] =
    val checkedParent = Option(path.getParent)
      .fold[IO[ProductError, Unit]](ZIO.fail(ProductError.UnsafePath(path)))(ancestors(base, _))
    checkedParent *>
      io(path, IoFault.Stat)(Files.isSymbolicLink(path)).flatMap:
        case true  => io(path, IoFault.Delete)(Files.deleteIfExists(path)).unit
        case false =>
          paths(base, path).flatMap: entries =>
            ZIO.foreachDiscard(entries.reverse): entry =>
              io(entry, IoFault.Delete)(Files.deleteIfExists(entry)).unit

  def release(base: Path, path: Path): ZIO[Any, Nothing, Unit] =
    delete(base, path).catchAll(error => ZIO.logWarning(error.message))

  def paths(base: Path, path: Path): IO[ProductError, List[Path]] =
    (for
      managed <- ManagedRoots.project(base, Set.empty, Set(path))
      target  <- ZIO.fromEither(managed.at(path))
      entries <- target.walk()
    yield entries.map(entry => path.resolve(target.path.relativize(entry.path))))
      .mapError: failure =>
        if failure.fault == IoFault.Link then ProductError.Link(failure.path)
        else ProductError.Io(failure)
      .uninterruptible

  def scan(base: Path, output: DeclaredOutput, root: Path): IO[ProductError, NamedProduct] =
    for
      entries <- paths(base, root)
      _       <- ZIO.fail(ProductError.Missing(root)).when(entries.isEmpty)
      items   <- ZIO.foreach(entries.sortBy(path => root.relativize(path).toString)): path =>
        for
          link <- io(path, IoFault.Stat)(Files.isSymbolicLink(path))
          _    <- ZIO.fail(ProductError.Link(path)).when(link)
          dir  <- io(path, IoFault.Stat)(Files.isDirectory(path, NoLinks))
          file <- io(path, IoFault.Stat)(Files.isRegularFile(path, NoLinks))
          _    <- ZIO.fail(ProductError.Kind(path, output.kind)).unless(dir || file)
          _    <- ZIO
            .fail(ProductError.Kind(path, output.kind))
            .when(path == root && (dir != (output.kind == OutputKind.Directory)))
          relative <-
            if path == root then ZIO.none
            else
              ZIO
                .fromEither(
                  ProductEntryPath
                    .from(root.relativize(path).iterator.asScala.map(_.toString).mkString("/"))
                    .left
                    .map(_ => ProductError.InvalidEntry(path.toString))
                )
                .asSome
          entry <-
            if dir then ZIO.succeed(relative.fold[ProductEntry](ProductEntry.RootDirectory)(ProductEntry.Directory(_)))
            else
              io(path, IoFault.Read)(Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(path)))).map: hash =>
                relative.fold[ProductEntry](ProductEntry.RootFile(hash))(ProductEntry.File(_, hash))
        yield entry
    yield NamedProduct(output, items)

  def anchor(repo: Path, task: DeclaredTask): Path =
    val identity = task.outputs
      .sortBy(_.name.value)
      .map(output => s"${output.name.value} ${output.kind} ${output.path.value}")
      .mkString("\n")
    val key = Sha256Digest.of(Chunk.fromArray(identity.getBytes(UTF_8))).value
    repo.toAbsolutePath.normalize.resolve(".histos/products").resolve(key)

  /** The current generation is one absolute path in `current`. A leftover symlink is still read so the next commit can
    * replace it.
    */
  def readPointer(home: Path): IO[ProductError, Option[Path]] =
    val current     = home.resolve("current")
    val generations = home.resolve("generations")
    io(current, IoFault.Stat):
      if Files.notExists(current, NoLinks) then Right(Option.empty[Path])
      else if Files.isSymbolicLink(current) then Right(Some(Files.readSymbolicLink(current)))
      else if Files.isRegularFile(current, NoLinks) then
        val text = new String(Files.readAllBytes(current), UTF_8).trim
        if text.isEmpty then Left(ProductError.UnsafePath(current))
        else Right(Some(Path.of(text)))
      else Left(ProductError.UnsafePath(current))
    .flatMap(ZIO.fromEither(_))
      .flatMap:
        case None      => ZIO.succeed(None)
        case Some(raw) =>
          val root       = generations.toAbsolutePath.normalize
          val generation = if raw.isAbsolute then raw.normalize else raw
          io(current, IoFault.Stat):
            val parent = Option(generation.getParent)
            if raw.isAbsolute && parent.contains(root) &&
              (Files.isDirectory(generation, NoLinks) || Files.notExists(generation, NoLinks))
            then Right(generation)
            else Left(ProductError.UnsafePath(current))
          .flatMap(parsed => ZIO.fromEither(parsed).map(Some(_)))

  def writePointer(temporary: Path, current: Path, generation: Path): IO[ProductError, Unit] =
    io(temporary, IoFault.Write)(
      Files.write(temporary, (generation.toAbsolutePath.normalize.toString + "\n").getBytes(UTF_8))
    ) *>
      io(current, IoFault.Write)(
        Files.move(temporary, current, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      ).unit

  /** The real generation file for an output. A declared symlink is accepted only when it is the legacy pointer. */
  def published(repo: Path, task: DeclaredTask, output: DeclaredOutput): IO[ProductError, Path] =
    val base    = repo.toAbsolutePath.normalize
    val home    = anchor(base, task)
    val logical = base.resolve(output.path.value)
    val current = home.resolve("current")
    for
      _    <- ancestors(base, logical.getParent) *> ancestors(base, home.resolve("generations"))
      link <- io(logical, IoFault.Stat)(Files.isSymbolicLink(logical))
      _    <- ZIO.whenDiscard(link):
        io(logical, IoFault.Read)(Files.readSymbolicLink(logical)).flatMap: alias =>
          if alias == destination(current.resolve("outputs"), output) then ZIO.unit
          else ZIO.fail(ProductError.Unmanaged(logical))
      generation <- readPointer(home).flatMap:
        case Some(path) => ZIO.succeed(path)
        case None       => ZIO.fail(ProductError.Missing(current))
    yield destination(generation.resolve("outputs"), output)

  /** Preserve declared File names for suffix-sensitive tools. */
  def destination(root: Path, output: DeclaredOutput): Path =
    val namespace = Sha256Digest.of(Chunk.fromArray(output.name.value.getBytes(UTF_8))).value
    val named     = root.resolve(namespace)
    output.kind match
      case OutputKind.File      => named.resolve(Path.of(output.path.value).getFileName)
      case OutputKind.Directory => named

  def destinations(root: Path, outputs: List[DeclaredOutput]): OutputDestinations =
    OutputDestinations(outputs.map: output =>
      output.kind match
        case OutputKind.File      => OutputDestination.File(output.name, destination(root, output))
        case OutputKind.Directory => OutputDestination.Directory(output.name, destination(root, output)))
end PluginProductFiles
