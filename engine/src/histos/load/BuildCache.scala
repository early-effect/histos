package histos.load

import histos.cache.ContentStore
import histos.jdk.Sha256Digest
import histos.plugin.BootstrapError
import histos.schedule.{Digest, RemoteCache}
import histos.workspace.{IoFailure, IoFault, ManagedRoots, Workspace}
import histos.zinc.{CompilerStarts, Compilers}
import histos.ScalacFlags

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.file.{Files, LinkOption, Path, StandardCopyOption}
import java.util.zip.{ZipEntry, ZipInputStream, ZipOutputStream}

import zio.{Chunk, Clock, Scope, ZIO, ZLayer}

/** Content-addressed build-file compile. A repeated key unpacks and does not start the compiler. */
private[histos] object BuildCache:
  type Env = ContentStore & CompilerStarts & Compilers & RemoteCache & PluginFlights

  def ephemeral: ZLayer[Scope, Nothing, Env] =
    ZLayer.makeSome[Scope, Env](
      ZLayer.scoped(
        Workspace
          .work("histos-build-cache")
          .foldZIO(failure => ZIO.dieMessage(failure.message), path => ZIO.succeed(ContentStore.in(path)))
      ),
      CompilerStarts.live,
      Compilers.live,
      RemoteCache.off,
      PluginFlights.live,
    )

  /** A store that stays at `root` after this process exits. */
  def at(root: Path): ZLayer[Scope, Nothing, Env] =
    ZLayer.makeSome[Scope, Env](
      ZLayer.succeed(ContentStore.in(root)),
      CompilerStarts.live,
      Compilers.live,
      RemoteCache.off,
      PluginFlights.live,
    )

  /** `~/.histos/build-cache`, or `build-cache` under `HISTOS_HOME`. */
  def durable: ZLayer[Any, Nothing, Env] =
    ZLayer.scopedEnvironment[Any](
      for
        base <- histos.server.SocketPath.home
        root <- ZIO.attemptBlocking(Files.createDirectories(base.resolve("build-cache"))).orDie
        env  <- at(root).build
      yield env
    )

  def compile(
      sources: List[Path],
      classpath: List[Path],
      out: Path,
      extra: String,
  ): ZIO[ContentStore & CompilerStarts, LoadError, Unit] =
    compile(sources, classpath, out, extra, BuildScalac.bootstrapFlags)

  def compile(
      sources: List[Path],
      classpath: List[Path],
      out: Path,
      extra: String,
      flags: ScalacFlags,
  ): ZIO[ContentStore & CompilerStarts, LoadError, Unit] =
    for
      key   <- identity(sources, classpath, extra, flags)
      store <- ZIO.service[ContentStore]
      hit   <- store.read(Digest.trusted(key)).mapError(failed(out, _))
      _     <- hit match
        case Some(bytes) =>
          unpack(out, bytes)
        case None =>
          sayCompiling(sources) *>
            CompilerStarts.tick *>
            BuildFile.compileSources(sources, classpath, out, flags).catchAll(late) *>
            storeZip(store, key, out)
    yield ()

  /** One flushed line per source file. A hit, and an empty list, print nothing. */
  private def sayCompiling(sources: List[Path]): zio.UIO[Unit] =
    ZIO.foreachDiscard(names(sources)): name =>
      zio.Console.printLineError(s"compiling $name").ignore *>
        ZIO.attempt(java.lang.System.err.flush()).ignore

  private def names(sources: List[Path]): List[String] =
    sources.flatMap(source => Option(source.getFileName).map(_.toString))

  private def late(error: LoadError): ZIO[Any, LoadError, Unit] =
    error match
      case LoadError.CompileFailed(messages)
          if messages.exists(message =>
            message.text.contains("withPluginLoading") && message.text.contains("is not a member")
          ) =>
        ZIO.fail(LoadError.Bootstrap(BootstrapError.LateLoading))
      case other =>
        ZIO.fail(other)

  private def identity(
      sources: List[Path],
      classpath: List[Path],
      extra: String,
      flags: ScalacFlags,
  ): ZIO[Any, LoadError, String] =
    for
      files <- ZIO.foreach(sources)(hashFile(ManagedRoots.Origin.ProjectInputs, _))
      jars  <- ZIO.foreach(classpath)(hashFile(ManagedRoots.Origin.Classpath, _))
      lines = files ++ jars ++ List(s"flags:${flags.canonical}", s"extra:$extra")
    yield Sha256Digest
      .of(Chunk.fromArray(lines.mkString("\n").getBytes(java.nio.charset.StandardCharsets.UTF_8)))
      .value

  private def hashFile(origin: ManagedRoots.Origin, path: Path): ZIO[Any, LoadError, String] =
    ZIO
      .attemptBlocking(hashNow(origin, path))
      .mapError(_ => LoadError.Io(IoFailure(path, IoFault.Read)))
      .flatMap(result => ZIO.fromEither(result.left.map(LoadError.Io(_))))

  private def hashNow(origin: ManagedRoots.Origin, path: Path): Either[IoFailure, String] =
    if Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS) then
      for
        directory <- ManagedRoots.directory(origin, path)
        entries   <- directory.walkEntries()
      yield
        val lines = entries
          .filter(_.attributes.isRegularFile)
          .sortBy(_.path.toString)
          .map: entry =>
            val name = directory.path.relativize(entry.path).toString.replace('\\', '/')
            s"$name:${Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(entry.path))).value}"
        Sha256Digest.of(Chunk.fromArray(lines.mkString("\n").getBytes(java.nio.charset.StandardCharsets.UTF_8))).value
    else if Files.isSymbolicLink(path) then Left(IoFailure(path, IoFault.Link))
    else Right(Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(path))).value)

  private def storeZip(store: ContentStore, key: String, out: Path): ZIO[Any, LoadError, Unit] =
    for
      bytes <- zip(out)
      now   <- Clock.instant
      _     <- store.put(Digest.trusted(key), bytes, now).mapError(failed(out, _))
    yield ()

  private def zip(root: Path): ZIO[Any, LoadError, Chunk[Byte]] =
    managedOutput(root).flatMap: directory =>
      directory
        .walk()
        .mapError(LoadError.Io(_))
        .flatMap: entries =>
          ZIO
            .attemptBlocking:
              val buffer = new ByteArrayOutputStream
              val zip    = new ZipOutputStream(buffer)
              try
                entries
                  .filter(entry => entry.path != directory.path && entry.attributes.isRegularFile)
                  .foreach: entry =>
                    val name = directory.path.relativize(entry.path).toString.replace('\\', '/')
                    if safe(name) then
                      zip.putNextEntry(new ZipEntry(name))
                      zip.write(Files.readAllBytes(entry.path))
                      zip.closeEntry()
              finally zip.close()
              Chunk.fromArray(buffer.toByteArray)
            .mapError(_ => LoadError.Io(IoFailure(root, IoFault.Read)))

  private def unpack(root: Path, bytes: Chunk[Byte]): ZIO[Any, LoadError, Unit] =
    managedOutput(root).flatMap: directory =>
      directory
        .walk()
        .mapError(LoadError.Io(_))
        .flatMap: entries =>
          ZIO
            .attemptBlocking:
              entries.reverseIterator
                .filter(_.path != directory.path)
                .foreach(entry => Files.deleteIfExists(entry.path))
              unpackNow(directory.path, bytes)
            .mapError(_ => LoadError.Io(IoFailure(root, IoFault.Write)))

  private def managedOutput(root: Path): ZIO[Any, LoadError, ManagedRoots.ManagedPath] =
    ManagedRoots.directoryIO(ManagedRoots.Origin.BuildProducts, root).mapError(LoadError.Io(_))

  private def unpackNow(base: Path, bytes: Chunk[Byte]): Unit =
    Files.createDirectories(base)

    val zip = new ZipInputStream(new ByteArrayInputStream(bytes.toArray))
    try
      var entry = Option(zip.getNextEntry)
      while entry.nonEmpty do
        entry.foreach: found =>
          val name = found.getName
          if safe(name) && !found.isDirectory then
            val dest = base.resolve(name).normalize
            if dest.startsWith(base) then
              Option(dest.getParent).foreach(parent => Files.createDirectories(parent))
              Files.copy(zip, dest, StandardCopyOption.REPLACE_EXISTING)
          zip.closeEntry()
        entry = Option(zip.getNextEntry)
    finally zip.close()
  end unpackNow

  private def safe(name: String): Boolean =
    name.nonEmpty && !name.startsWith("/") && !name.contains("..") && !name.contains('\\')

  private def failed(path: Path, error: histos.schedule.CacheError): LoadError =
    error match
      case _ => LoadError.Io(IoFailure(path, IoFault.Write))
end BuildCache
