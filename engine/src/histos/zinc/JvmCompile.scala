package histos.zinc

import histos.cache.{ContentStore, ProductCache}
import histos.jdk.JdkRuntime
import histos.jdk.{Sha256, Sha256Digest}
import histos.schedule.{CacheError, RemoteCache, RemoteError}
import histos.workspace.{IoFailure, IoFault, ManagedRoots}
import histos.workspace.ManagedRoots.Origin
import histos.{Platform, ScalaVersion}
import histos.resolve.LockedTools

import java.io.{IOException, UncheckedIOException}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.Optional
import java.util.zip.ZipFile

import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

import sbt.internal.inc.{Analysis, FileAnalysisStore, IncrementalCompilerImpl, Locate, MappedFileConverter, Stamps}
import sbt.internal.inc.consistent.{ConsistentAnalysisFormat, ParallelGzipOutputStream, SerializerFactory}
import sbt.util.Logger
import xsbti.compile.analysis.ReadWriteMappers
import xsbti.compile.{
  AnalysisContents,
  AuxiliaryClassFiles,
  CompileAnalysis,
  CompileOrder,
  CompileProgress,
  IncOptions,
  PerClasspathEntryLookup,
  PreviousResult,
}

import zio.{Chunk, IO, UIO, ZIO}

export histos.ScalacFlag
export histos.ScalacFlags

final case class CompileToolchain(
    version: ScalaVersion,
    platform: Platform,
    jdk: JdkRuntime,
    flags: ScalacFlags,
)

final case class CompileRequest(
    toolchain: CompileToolchain,
    sources: List[Path],
    classpath: List[Path],
    classes: Path,
    analysis: Path,
    artifactHashes: List[Sha256],
    upstreamApis: List[Sha256],
    compilationTools: List[histos.resolve.ToolInput] = Nil,
    compilerPlugins: List[histos.resolve.ToolInput] = Nil,
    /** The host api jar, when a compile-only edge asked for it. A resolved second copy is not in this list. */
    permitted: List[Path] = Nil,
    /** Present only for a coverage compile. The path is baked into the class file, so it is part of the key. */
    coverage: Option[String] = None,
    /** Scala 2 coverage jars on the compiler classloader. They are not part of the compile-cache key. */
    coverageTools: List[histos.resolve.ToolInput] = Nil,
    semanticdb: histos.SemanticDbMode = histos.SemanticDbMode.On,
    /** The tree the source row is relative to. The path itself is not a key input. */
    checkout: Path,
    /** SHA-256 of each substituted host API jar, in order. Empty when this compile does not substitute one. */
    apiBytes: List[Sha256] = Nil,
    /** One signature per class the upstream analyses define. Empty when this compile names no upstream. */
    upstream: List[ClassSignature] = Nil,
    /** Stable identities with current leased readers. Empty retains legacy checkout-relative inputs. */
    sourceInputs: List[CompileSource] = Nil,
)

final case class CompileOutput(
    classes: Path,
    classFiles: Int,
    key: Sha256,
    changed: Boolean,
    sources: Option[SourceCount],
    classesWritten: Option[Int],
    miss: Option[KeyMiss],
    /** Library jars this compile put on the classpath. Not the project's dependencies. */
    runtime: List[Path],
    /** Compiler classpath, without the bridge jar. */
    compiler: List[Path],
    bridge: Path,
    /** `cached` replaces the vacant placeholder a fresh compile carries. A hit sets disk or store. */
    note: CacheNote,
):
  def facts: CompileFacts =
    CompileFacts(changed, sources, classesWritten)

object ZincProblem:
  def text(message: String): CompileProblem =
    CompileProblem(
      message,
      None,
      CompileSeverity.Error,
      None,
      None,
      None,
      None,
      PositionBase.Zinc,
    )

  def fromZinc(problem: xsbti.Problem): CompileProblem =
    val position = problem.position
    CompileProblem(
      problem.message,
      position.sourcePath.toScala.map(Path.of(_)),
      severity(problem.severity),
      opt(position.startLine),
      opt(position.startColumn),
      opt(position.endLine),
      opt(position.endColumn),
      PositionBase.Zinc,
    )

  private def severity(level: xsbti.Severity): CompileSeverity =
    level match
      case xsbti.Severity.Error => CompileSeverity.Error
      case xsbti.Severity.Warn  => CompileSeverity.Warn
      case xsbti.Severity.Info  => CompileSeverity.Info

  private def opt(value: java.util.Optional[Integer]): Option[Int] =
    value.toScala.map(_.intValue)
end ZincProblem

/** SemanticDB flags beside `ScalacFlags.argv`. They are not flag cases: `-sourceroot` carries a path.
  */
object SemanticDb:
  def plugin(version: ScalaVersion): ZIO[LockedTools, CompileError, Path] =
    ZIO.serviceWithZIO[LockedTools]: tools =>
      val request =
        histos.zinc.CompilerRequests.semanticdb(
          version,
          tools.catalog,
          tools.repositories,
        )
      tools
        .materialize(request)
        .mapError(CompileError.Resolved(_))
        .flatMap: classpath =>
          classpath.artifacts.find(artifact =>
            request.roots.exists(root => root.organization == artifact.organization && root.name == artifact.name)
          ) match
            case Some(artifact) => ZIO.succeed(artifact.path)
            case None           =>
              ZIO.fail(CompileError.Toolchain(ToolchainMiss.Plugin(version)))

  def argv(repo: Path, version: ScalaVersion): List[String] =
    val root = repo.toAbsolutePath.normalize.toString
    ScalaSeries.of(version) match
      case Some(ScalaSeries.Scala3)    => List("-Xsemanticdb", "-sourceroot", root)
      case Some(ScalaSeries.Scala2(_)) =>
        List("-Yrangepos", s"-P:semanticdb:sourceroot:$root")
      case None => Nil
end SemanticDb

object CompileKey:
  /** Compiler-jar fingerprints. The named `compiler` row records the same list. */
  def withTools(key: Sha256, hashes: List[Sha256]): Sha256 =
    Sha256Digest.of(
      Chunk.fromArray(
        (key.value + "\n" + hashes.map(_.value).mkString("\n"))
          .getBytes(StandardCharsets.UTF_8)
      )
    )

  /** Identity of a compile, excluding compiler jars. An upstream classes directory contributes its API digest, not its
    * class bytes. The digest is named `apis`, so it cannot collide with a jar checksum. Artifact checksums are the
    * jars. The sources digest names logical identities and content. Legacy inputs use checkout-relative paths. The
    * checkout path is not an input.
    */
  def of(request: CompileRequest, sources: Sha256): Sha256 =
    Sha256Digest.of(
      Chunk.fromArray("logical-sources-owned-tasty-v1\n".getBytes(StandardCharsets.UTF_8)) ++
        CompileInputs.encode(CompileInputs.declared(request, sources))
    )
end CompileKey

object JvmCompile:

  /** The sources row. Each source contributes its path relative to `checkout`, then its bytes. The checkout path is not
    * hashed. A source that is not inside `checkout` is [[CompileError.Outside]].
    */
  def sourceDigest(checkout: Path, sources: List[Path]): IO[CompileError, Sha256] =
    hashSources(checkout, sources)

  /** Explicit inputs hash logical identity and current bytes. Legacy requests retain the original sources row. */
  def sourceDigest(request: CompileRequest): IO[CompileError, Sha256] =
    if request.sourceInputs.isEmpty then sourceDigest(request.checkout, request.sources)
    else CompileSources.digest(request.sourceInputs)

  def compile(
      request: CompileRequest,
      extra: List[String] = Nil,
      hear: CompileProblem => Unit = _ => (),
      onPulse: CompilePulse => Unit = _ => (),
  ): ZIO[LockedTools, CompileError, CompileOutput] =
    val tool = request.toolchain
    if tool.platform != Platform.Jvm then ZIO.fail(CompileError.UnsupportedPlatform(tool.platform))
    else if !supported(tool.version) then ZIO.fail(CompileError.UnsupportedScala(tool.version))
    else
      CompileReplay.isolated(
        compilePrepared(request, CellPlatform.Jvm, Nil, extra, hear, onPulse)
          .provideSomeLayer[LockedTools & ContentStore & CompilerStarts](RemoteCache.off)
      )

  /** Uses the compiler service and the content store in the environment. The service keeps the pool. */
  private[histos] def compilePooled(
      request: CompileRequest,
      extra: List[String],
      hear: CompileProblem => Unit,
      admitted: UIO[Unit],
      onPulse: CompilePulse => Unit,
  ): ZIO[LockedTools & ContentStore & CompilerStarts & Compilers & RemoteCache, CompileError, CompileOutput] =
    val tool = request.toolchain
    if tool.platform != Platform.Jvm then ZIO.fail(CompileError.UnsupportedPlatform(tool.platform))
    else if !supported(tool.version) then ZIO.fail(CompileError.UnsupportedScala(tool.version))
    else if request.sources.isEmpty then ZIO.fail(CompileError.NoSources)
    else
      ZIO.foreachDiscard(request.classpath)(rejectBanned(request)) *>
        invoke(request, CellPlatform.Jvm, extra, hear, None, admitted, onPulse)

  /** Compile with the Scala compiler the request names. Plugins are not user dependencies. `hear` is called on the
    * compiler thread for each diagnostic.
    */
  private[histos] def compilePrepared(
      request: CompileRequest,
      platform: CellPlatform,
      plugins: List[Path],
      extra: List[String] = Nil,
      hear: CompileProblem => Unit = _ => (),
      onPulse: CompilePulse => Unit = _ => (),
  ): ZIO[LockedTools & ContentStore & CompilerStarts & RemoteCache, CompileError, CompileOutput] =
    ZIO.scoped(prepared(request, platform, plugins, extra, hear, onPulse).provideSomeLayer(Compilers.live(1)))

  private def prepared(
      request: CompileRequest,
      platform: CellPlatform,
      plugins: List[Path],
      extra: List[String],
      hear: CompileProblem => Unit,
      onPulse: CompilePulse => Unit,
  ): ZIO[LockedTools & ContentStore & CompilerStarts & Compilers & RemoteCache, CompileError, CompileOutput] =
    ZIO.foreachDiscard(request.classpath)(rejectBanned(request)) *>
      (if request.sources.isEmpty then ZIO.fail(CompileError.NoSources)
       else invoke(request, platform, plugins.map(pluginArg) ++ extra, hear, None, ZIO.unit, onPulse))

  private def pluginArg(plugin: Path): String =
    s"-Xplugin:${plugin.toAbsolutePath}"

  private def rejectBanned(request: CompileRequest)(path: Path): IO[CompileError, Unit] =
    ban(path).flatMap:
      case Some(ClasspathBan.Histos) if permitted(request, path) => ZIO.unit
      case Some(reason)                                          => ZIO.fail(CompileError.Banned(path, reason))
      case None                                                  => ZIO.unit

  /** A compile-only coordinate may be the packaged build API. A published dependency may not. */
  private def permitted(request: CompileRequest, path: Path): Boolean =
    val normal = path.toAbsolutePath.normalize
    request.permitted.exists(_.toAbsolutePath.normalize == normal)

  private def ban(path: Path): IO[CompileError, Option[ClasspathBan]] =
    ZIO
      .attemptBlocking {
        if Files.isDirectory(path) then directoryBan(path)
        else if Files.isRegularFile(path) then jarBan(path)
        else None
      }
      .mapError(_ => CompileError.Io(IoFailure(path, IoFault.Stat)))

  /** A classes directory is a `dependsOn` output. It may contain the build trait. A compiler jar is a declared library.
    */
  private def directoryBan(path: Path): Option[ClasspathBan] =
    ClassMarker.userBans
      .collectFirst:
        case marker
            if marker != ClassMarker.HistosBuild && Files.isRegularFile(
              marker.under(path)
            ) =>
          marker.classpathBan
      .flatten

  /** The packaged build API is not a resolved module dependency. The host's own api jar is named in `permitted`.
    */
  private def jarBan(path: Path): Option[ClasspathBan] =
    val zip = new ZipFile(path.toFile)
    try
      if ClassMarker.HistosBuild.present(zip) then Some(ClasspathBan.Histos)
      else None
    finally zip.close()

  private final case class HashedSource(relative: String, bytes: Chunk[Byte])

  /** Recall and compile both call this. The row is the relative path, a zero byte, then the file bytes, in relative
    * path order. Sorting by the absolute path would put the checkout back into the key.
    */
  private def hashSources(checkout: Path, sources: List[Path]): IO[CompileError, Sha256] =
    val root = checkout.toAbsolutePath.normalize
    ZIO
      .foreach(sources)(sourceRow(root, _))
      .map: rows =>
        Sha256Digest.of(rows.sortBy(_.relative).foldLeft(Chunk.empty[Byte])((acc, row) => acc ++ row.bytes))

  private def sourceRow(root: Path, path: Path): IO[CompileError, HashedSource] =
    val file = path.toAbsolutePath.normalize
    relativeTo(root, file) match
      case None           => ZIO.fail(CompileError.Outside(file, root))
      case Some(relative) =>
        ZIO
          .attemptBlocking(Files.readAllBytes(file))
          .mapBoth(
            _ => CompileError.Io(IoFailure(file, IoFault.Read)),
            body =>
              HashedSource(
                relative,
                Chunk.fromArray(relative.getBytes(StandardCharsets.UTF_8)) ++
                  Chunk.single(0.toByte) ++
                  Chunk.fromArray(body),
              ),
          )

  /** Names under `root`, separated by `/`. Absent when `file` is not strictly inside `root`. */
  private def relativeTo(root: Path, file: Path): Option[String] =
    if file == root || !file.startsWith(root) then None
    else
      val parts = root.relativize(file).iterator.asScala.map(_.toString).toList
      if parts.isEmpty || parts.exists(part => part.isEmpty || part == "." || part == "..") then None
      else Some(parts.mkString("/"))

  /** Compiler jars plus the library they linked against. BSP names this Scala version with these jars.
    */
  private[histos] def scalaJars(
      version: ScalaVersion
  ): ZIO[LockedTools, CompileError, List[Path]] =
    ScalaSeries.of(version) match
      case Some(ScalaSeries.Scala3) =>
        Scala3
          .jars(version)
          .map(toolchain => (toolchain.compilerClasspath ++ toolchain.runtime).distinct)
      case Some(ScalaSeries.Scala2(13)) =>
        Scala213
          .jars(version)
          .map(toolchain => (toolchain.compilerClasspath ++ toolchain.runtime).distinct)
      case _ =>
        ZIO.fail(CompileError.UnsupportedScala(version))

  /** The standard library the compiler linked against. A test run puts it ahead of locked jars.
    */
  private[histos] def runtime(
      version: ScalaVersion
  ): ZIO[LockedTools, CompileError, List[Path]] =
    ScalaSeries.of(version) match
      case Some(ScalaSeries.Scala3)     => Scala3.jars(version).map(_.runtime)
      case Some(ScalaSeries.Scala2(13)) =>
        Scala213.jars(version).map(jars => List(jars.library))
      case _ => ZIO.fail(CompileError.UnsupportedScala(version))

  /** A locked `scala-library` or `scala3-library` is a second copy. The compiler already puts `runtime` on the
    * classpath, and two versions make `scala.caps` both an object and a package.
    */
  private[histos] def isStandardLibrary(path: Path): Boolean =
    Option(path.getFileName)
      .map(_.toString)
      .exists(name => name.startsWith("scala-library-") || name.startsWith("scala3-library_"))

  /** Scala 3, any patch. Scala 2.13, any patch. Nothing older. */
  private def supported(version: ScalaVersion): Boolean =
    ScalaSeries.of(version) match
      case Some(ScalaSeries.Scala3)     => true
      case Some(ScalaSeries.Scala2(13)) => true
      case _                            => false

  /** Compile with `stdlib` on the user classpath instead of the JVM standard library. The compiler loader is unchanged.
    */
  private[histos] def compileWith(
      request: CompileRequest,
      platform: CellPlatform,
      stdlib: List[Path],
      plugins: List[Path],
      extra: List[String],
      hear: CompileProblem => Unit = _ => (),
      onPulse: CompilePulse => Unit = _ => (),
  ): ZIO[LockedTools & ContentStore & CompilerStarts & Compilers & RemoteCache, CompileError, CompileOutput] =
    if !supported(request.toolchain.version) then ZIO.fail(CompileError.UnsupportedScala(request.toolchain.version))
    else
      ZIO.foreachDiscard(request.classpath ++ plugins)(rejectBanned(request)) *>
        (if request.sources.isEmpty then ZIO.fail(CompileError.NoSources)
         else invoke(request, platform, plugins.map(pluginArg) ++ extra, hear, Some(stdlib), ZIO.unit, onPulse))

  /** The key is [[CellTools.compile]]'s, the one recall checks. The request the compiler sees is that key's request. */
  private def invoke(
      request: CompileRequest,
      platform: CellPlatform,
      extra: List[String],
      hear: CompileProblem => Unit,
      stdlib: Option[List[Path]],
      admitted: UIO[Unit],
      onPulse: CompilePulse => Unit,
  ): ZIO[LockedTools & ContentStore & CompilerStarts & Compilers & RemoteCache, CompileError, CompileOutput] =
    sourceDigest(request)
      .flatMap(digest => CellTools.compile(platform, request, digest))
      .flatMap((cell, keyed) => drive(cell, keyed, extra, hear, stdlib, admitted, onPulse))

  private def drive(
      cell: CellTools,
      keyed: KeyedRequest,
      extra: List[String],
      hear: CompileProblem => Unit,
      stdlib: Option[List[Path]],
      admitted: UIO[Unit],
      onPulse: CompilePulse => Unit,
  ): ZIO[LockedTools & ContentStore & CompilerStarts & Compilers & RemoteCache, CompileError, CompileOutput] =
    val request = keyed.request
    val version = request.toolchain.version
    cell.series match
      case SeriesTools.Scala3 =>
        Scala3
          .jars(version)
          .flatMap: toolchain =>
            cached(
              request,
              CompilerArtifacts(
                stdlib.getOrElse(toolchain.runtime),
                toolchain.compilerClasspath,
                toolchain.bridgeJar,
                cell.compiler :: request.compilerPlugins ++ request.compilationTools,
                toolchain.loaderJars,
                toolchain.boundary,
              ),
              extra,
              hear,
              keyed.rows,
              keyed.key,
              admitted,
              onPulse,
            )
      case SeriesTools.Scala213(semanticdb) =>
        request.semanticdb match
          case histos.SemanticDbMode.Off =>
            Scala213
              .jars(version)
              .flatMap: jars =>
                cached(
                  request,
                  CompilerArtifacts(
                    jars.runtime,
                    jars.compilerClasspath,
                    jars.bridgeJar,
                    List(cell.compiler) ++ request.compilerPlugins ++ request.compilationTools ++
                      request.coverageTools,
                    jars.loaderJars,
                    jars.boundary,
                  ),
                  extra,
                  hear,
                  keyed.rows,
                  keyed.key,
                  admitted,
                  onPulse,
                )
          case histos.SemanticDbMode.On =>
            for
              jars     <- Scala213.jars(version)
              plugin   <- SemanticDb.plugin(version)
              compiled <- cached(
                request,
                CompilerArtifacts(
                  jars.runtime,
                  jars.compilerClasspath,
                  jars.bridgeJar,
                  List(cell.compiler, semanticdb) ++ request.compilerPlugins ++ request.compilationTools ++
                    request.coverageTools,
                  jars.loaderJars,
                  jars.boundary,
                ),
                s"-Xplugin:${plugin.toAbsolutePath.normalize}" :: extra,
                hear,
                keyed.rows,
                keyed.key,
                admitted,
                onPulse,
              )
            yield compiled

  /** A stored key is restored before the pool opens a compiler. A miss ticks, compiles, then stores when the sources
    * still match the key. A source change that writes no class file is compiled again with no previous analysis, and
    * that result is what gets stored. A remote hit is installed first. A timeout is a miss. A download that does not
    * match its digest fails.
    */
  private def cached(
      request: CompileRequest,
      artifacts: CompilerArtifacts,
      extra: List[String],
      hear: CompileProblem => Unit,
      rows: List[CompileRow],
      key: Sha256,
      admitted: UIO[Unit],
      onPulse: CompilePulse => Unit,
  ): ZIO[ContentStore & CompilerStarts & Compilers & RemoteCache, CompileError, CompileOutput] =
    val compileOnce =
      CompilerStarts.tick *>
        ZIO
          .serviceWithZIO[Compilers](
            _.compile(request, artifacts, extra, hear, onPulse, key, admitted)
          )
          .tapError(_ => forgetPrevious(request))
    for
      store  <- ZIO.service[ContentStore]
      remote <- ZIO.service[RemoteCache]
      _      <- ProductCache.stage(remote, store, key).mapError(carried)
      found  <- CompileReplay.load(
        store,
        key,
        request,
        artifacts.runtime,
        artifacts.compiler,
        artifacts.bridge,
      )
      output <- found match
        case Right(hit) =>
          CompileInputs.remember(store, key, rows).as(hit)
        case Left(lookup) =>
          for
            change   <- CompileInputs.explain(store, key, rows)
            _        <- ZIO.fromEither(TastyProducts.prune(request.classes))
            written  <- compileOnce
            keep     <- stable(request, rows)
            stamped  <- stamps(request, keep)
            produced <-
              if keep && reject(change, written, stamped) then forgetPrevious(request) *> compileOnce
              else ZIO.succeed(written)
            keepNow    <- stable(request, rows)
            stampedNow <- stamps(request, keepNow)
            saved = saveOf(keepNow, change, produced, stampedNow)
            _ <- ZIO.when(saved == CacheSave.Stored)(
              CompileReplay.save(
                store,
                produced.key,
                request,
                produced.runtime,
                produced.compiler,
                produced.bridge,
              ) *>
                ProductCache.publish(remote, store, produced.key).mapError(carried) *>
                CompileInputs.remember(store, key, rows)
            )
          yield produced.copy(miss = Some(change), note = CacheNote.Miss(lookup, change, saved))
    yield output

  /** The same gate as the save. Unstable sources win, then a stamp mismatch, then an unproved write. */
  private def saveOf(keepNow: Boolean, change: KeyMiss, written: CompileOutput, stamped: Boolean): CacheSave =
    if !keepNow then CacheSave.Unsaved(CacheSkip.Unstable)
    else if !stamped then CacheSave.Unsaved(CacheSkip.Stamps)
    else if sourceMoved(change) && !proved(written) then CacheSave.Unsaved(CacheSkip.Unproved)
    else CacheSave.Stored

  private def stamps(request: CompileRequest, keep: Boolean): IO[CompileError, Boolean] =
    if keep then SourceStale.current(request)
    else ZIO.succeed(false)

  /** A source change, or a compile with no remembered inputs, is stored only when this run wrote class files it can
    * name and the analysis stamps those sources. Otherwise the bytes belong to the previous compile.
    */
  private def reject(change: KeyMiss, written: CompileOutput, stamped: Boolean): Boolean =
    !stamped || (sourceMoved(change) && !proved(written))

  private def sourceMoved(change: KeyMiss): Boolean =
    change match
      case KeyMiss.NoPrior        => true
      case KeyMiss.Changed(names) => names.contains(CompileInput.Sources)

  /** `None` is an unknown write or an unattributed compilation. Neither is proof. */
  private def proved(written: CompileOutput): Boolean =
    written.classesWritten.exists(_ > 0) && written.sources.isDefined

  /** Drop the analysis and the class files so the next compile has no previous result and must write its products. */
  private def forgetPrevious(request: CompileRequest): IO[CompileError, Unit] =
    deleteFiles(request.analysis, Origin.Cache)(_ => true) *>
      deleteFiles(request.classes, Origin.BuildProducts)(produced)

  private def deleteFiles(root: Path, origin: Origin)(include: Path => Boolean): IO[CompileError, Unit] =
    ZIO
      .attemptBlocking(deleteMatching(root, origin)(include))
      .mapError(_ => CompileError.Io(IoFailure(root, IoFault.Delete)))
      .flatMap(result => ZIO.fromEither(result).mapError(CompileError.Io(_)))

  private def deleteMatching(root: Path, origin: Origin)(include: Path => Boolean): Either[IoFailure, Unit] =
    ManagedRoots
      .directory(origin, root)
      .flatMap(_.walkEntries())
      .map: entries =>
        entries.foreach: entry =>
          if entry.attributes.isRegularFile && entry.path != root && include(entry.path) then
            Files.deleteIfExists(entry.path)

  /** The sources row, hashed again after the compiler returns. A missing row or a different digest is not stored. */
  private def stable(request: CompileRequest, rows: List[CompileRow]): IO[CompileError, Boolean] =
    rows.collectFirst { case CompileRow(CompileInput.Sources, value) => value } match
      case None           => ZIO.succeed(false)
      case Some(recorded) =>
        sourceDigest(request).map(_.value == recorded)

  /** Compile with jars the caller already checked. This does not ask the project lock for a compiler or a bridge. */
  private[histos] def compileSupplied(
      request: CompileRequest,
      runtime: List[Path],
      compiler: List[Path],
      bridge: Path,
      support: List[Path],
      rows: List[CompileRow],
      key: Sha256,
  ): ZIO[ContentStore & CompilerStarts & Compilers & RemoteCache, CompileError, CompileOutput] =
    val compilerJars = compiler ++ support
    cached(
      request,
      CompilerArtifacts(
        runtime,
        compilerJars,
        bridge,
        Nil,
        (compilerJars ++ runtime).distinct,
        LoaderBoundary.Engine,
      ),
      Nil,
      _ => (),
      rows,
      key,
      ZIO.unit,
      _ => (),
    )

  /** Swoval extracts its native library once. Initialize Zinc's file tree while the private scratch root exists. */
  private[histos] def prepareDaemonFileTree(scratch: Path): IO[IoFailure, Unit] =
    ZIO
      .attemptBlocking {
        val _ = java.lang.System.setProperty("swoval.tmpdir", scratch.toString)
        val _ = sbt.nio.file.FileTreeView.default
      }
      .mapError(IoFailure.causedBy(scratch, IoFault.Temp))

  /** Scala reads logical virtual names. Java keeps a physical reader for javac. */
  private def checkoutSources(request: CompileRequest): Array[xsbti.VirtualFile] =
    SourceRef.files(request).toArray

  private final class CheckoutFiles(request: CompileRequest) extends xsbti.FileConverter:
    private val root    = request.checkout.toAbsolutePath.normalize
    private val other   = MappedFileConverter.empty
    private val sources = SourceRef
      .files(request)
      .zip(
        if request.sourceInputs.isEmpty then request.sources else request.sourceInputs.map(_.path)
      )
      .map((file, path) => (file, path.toAbsolutePath.normalize))
    private val byId   = sources.map((file, path) => file.id -> path).toMap
    private val byPath = sources.map((file, path) => path -> file).toMap

    def toPath(ref: xsbti.VirtualFileRef): Path =
      byId.get(ref.id) match
        case Some(path) => path
        case None       =>
          ref match
            case path: xsbti.PathBasedFile => path.toPath
            case named                     =>
              val resolved = root.resolve(named.id).normalize
              if resolved.startsWith(root) then resolved else other.toPath(ref)

    def toVirtualFile(path: Path): xsbti.VirtualFile =
      val absolute = path.toAbsolutePath.normalize
      byPath.get(absolute) match
        case Some(file) => file
        case None       => SourceRef.file(root, absolute)
  end CheckoutFiles

  private def carried(error: RemoteError | CacheError): CompileError =
    error match
      case found: RemoteError => CompileError.Remote(found)
      case found: CacheError  => CompileError.Stored(found)

  /** One compile against a pooled compiler. The analysis file is the previous result and the next one.
    */
  private[zinc] def once(
      request: CompileRequest,
      prepared: Prepared,
      extra: List[String],
      hear: CompileProblem => Unit,
      key: Sha256,
      known: Map[Path, Remembered],
      onPulse: CompilePulse => Unit,
  ): Either[CompileError, (CompileOutput, Option[Remembered])] =
    val zinc      = new IncrementalCompilerImpl
    val converter = new CheckoutFiles(request)
    val reporter  = CollectingReporter(hear)
    val watching  = CellPulse(request.checkout, onPulse)
    val progress  = new CompileProgress:
      override def startUnit(phase: String, unitPath: String): Unit =
        watching.start(phase, unitPath)

      override def advance(current: Int, total: Int, prevPhase: String, nextPhase: String): Boolean =
        watching.finish(nextPhase)
        true
    val ownClasses  = request.classes.toAbsolutePath.normalize
    val ownAnalysis = request.analysis.toAbsolutePath.normalize
    val lookup      = new PerClasspathEntryLookup:
      def analysis(entry: xsbti.VirtualFile) =
        classpathAnalysis(converter.toPath(entry), ownClasses, ownAnalysis, known)
      def definesClass(entry: xsbti.VirtualFile) = Locate.definesClass(entry)
    Files.createDirectories(request.classes)
    Files.createDirectories(request.analysis)
    val (loaded, knownPrior) = priorResult(zinc, request.analysis, known)
    val stored               = UpstreamApis.read(request.analysis)
    val change               = UpstreamApis.decide(
      stored,
      request.upstream,
      externalUses(knownPrior),
      request.upstream.map(_.name).toSet,
    )
    val (previous, prior) =
      change match
        case UpstreamChange.Same    => (loaded, knownPrior)
        case UpstreamChange.Precise =>
          stored.foreach(table => invalidateExternal(converter, request.analysis, knownPrior, table, request.upstream))
          (loaded, knownPrior)
        case UpstreamChange.Unproven =>
          forgetStored(request)
          (zinc.emptyPreviousResult, Prior.Absent)
    val setup = zinc.setup(
      lookup,
      false,
      request.analysis,
      prepared.cache,
      IncOptions.of().withAuxiliaryClassFiles(Array(ProductSiblings)),
      reporter,
      Some(progress),
      None,
      Array(new xsbti.T2[String, String]:
        def get1(): String = "histos.toolchain"
        def get2(): String =
          prepared.toolFingerprint + "\n" + request.compilationTools
            .map(_.fingerprint.value)
            .mkString("\n")),
    )
    val classpath = (request.classes :: prepared.runtime ++ request.classpath)
      .map(converter.toVirtualFile)
      .toArray
    val sources = checkoutSources(request)
    val inputs  = zinc.inputs(
      classpath,
      sources,
      request.classes,
      None,
      (request.toolchain.flags.argv(Some(request.toolchain.version)) ++ extra).toArray,
      Array.empty[String],
      100,
      Array.empty,
      CompileOrder.Mixed,
      prepared.compilers,
      setup,
      previous,
      Optional.empty,
      converter,
      Stamps.timeWrapBinaryStamps(converter),
    )
    val before = classMarks(request.classes)
    val zip    = request.analysis.resolve("inc.zip")
    try
      val result = zinc.compile(inputs, Logger.Null)
      writeAnalysis(zip, result)
      if reporter.hasErrors then Left(CompileError.Failed(reporter.diagnostics))
      else
        val recorded = result.analysis() match
          case found: sbt.internal.inc.Analysis =>
            NirGuard.missing(request, found) match
              case Some(source) =>
                Files.deleteIfExists(zip)
                Left(CompileError.NoNir(source))
              case None =>
                ApiDigest
                  .write(request.analysis, found)
                  .flatMap(_ => UpstreamApis.store(request.analysis, request.upstream))
                  .flatMap: _ =>
                    ProductDigest
                      .write(request.analysis, request.classes, request.checkout)
                      .map(_ => sourceCount(prior, found))
          case _ => Right(None)
        recorded.map: files =>
          (
            CompileOutput(
              request.classes,
              countClasses(request.classes),
              key,
              result.hasModified,
              files,
              writtenClasses(before, request.classes),
              None,
              prepared.runtime,
              prepared.compilerJars,
              prepared.bridge,
              CacheNote.Vacant,
            ),
            fingerprint(zip).map(Remembered(_, result)),
          )
    catch
      case _: xsbti.CompileFailed =>
        Left(CompileError.Failed(reporter.diagnostics))
  end once

  /** Analysis of a `.histos/classes` classpath entry. A directory stamp does not change when a class file inside it
    * does, so the analysis is how a public descriptor change invalidates this compile. This compile's own classes
    * directory is its previous result.
    */
  private def classpathAnalysis(
      entry: Path,
      ownClasses: Path,
      ownAnalysis: Path,
      known: Map[Path, Remembered],
  ): Optional[CompileAnalysis] =
    val path = entry.toAbsolutePath.normalize
    if path == ownClasses || !Files.isDirectory(path) then Optional.empty
    else
      GraphCompile.analysisDirOf(path) match
        case Some(dir) if dir.toAbsolutePath.normalize != ownAnalysis =>
          val normal = dir.toAbsolutePath.normalize
          current(normal, known) match
            case Some(contents) => analysisOf(contents)
            case None           =>
              val zip = normal.resolve("inc.zip")
              if Files.isRegularFile(zip) then storedAnalysis(zip)
              else Optional.empty
        case _ => Optional.empty

  /** The pool's analysis of `dir` while its `inc.zip` still holds the bytes that compile wrote. A store restore puts
    * another analysis under the same path, and Zinc would diff an upstream against itself.
    */
  private def current(dir: Path, known: Map[Path, Remembered]): Option[AnalysisContents] =
    known.get(dir).filter(entry => fingerprint(dir.resolve("inc.zip")).contains(entry.bytes)).map(_.contents)

  private def fingerprint(zip: Path): Option[Sha256] =
    try
      if Files.isRegularFile(zip) then Some(Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(zip))))
      else None
    catch case _: IOException | _: UncheckedIOException => None

  private def analysisOf(contents: AnalysisContents): Optional[CompileAnalysis] =
    contents.getAnalysis match
      case analysis: sbt.internal.inc.Analysis => Optional.of(analysis)
      case _                                   => Optional.empty

  /** Keep Zinc's binary format and stage beside the analysis so its replacement is atomic on the same filesystem. */
  private def writeAnalysis(zip: Path, contents: AnalysisContents): Unit =
    val temporary = Files.createTempFile(zip.getParent, ".analysis-", ".tmp")
    try
      scala.util.Using.resource(Files.newOutputStream(temporary)): out =>
        scala.util.Using.resource(new ParallelGzipOutputStream(out, Runtime.getRuntime.availableProcessors())): gzip =>
          val format = new ConsistentAnalysisFormat(ReadWriteMappers.getEmptyMappers(), true)
          format.write(SerializerFactory.binary.serializerFor(gzip), contents.getAnalysis, contents.getMiniSetup)
      val _ = Files.move(temporary, zip, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
    finally
      val _ = Files.deleteIfExists(temporary)

  private def storedAnalysis(zip: Path): Optional[CompileAnalysis] =
    FileAnalysisStore.binary(zip.toFile).get().toScala match
      case Some(contents) =>
        contents.getAnalysis match
          case analysis: sbt.internal.inc.Analysis => Optional.of(analysis)
          case _                                   => Optional.empty
      case None => Optional.empty

  /** Drop the products of every source that uses a changed upstream class, and drop their stamps. Zinc recompiles a
    * source whose product is gone. A stamp left behind points at a file that is no longer there, and Zinc then
    * recompiles every source. The other sources keep their products and their stamps.
    */
  private def invalidateExternal(
      converter: xsbti.FileConverter,
      dir: Path,
      prior: Prior,
      stored: List[ClassSignature],
      now: List[ClassSignature],
  ): Unit =
    prior match
      case Prior.Known(found: Analysis) =>
        val analysis  = found
        val relations = analysis.relations
        val changed   = UpstreamApis.changedNames(stored, now)
        val used      = changed.flatMap(name => name.forms.flatMap(form => relations.usesExternal(form.value)))
        val sources   = used.flatMap(relations.definesClass)
        val products  = sources.flatMap(relations.products).toSet
        val stamps    = analysis.stamps.filter(product => !products.contains(product), Nil, _ => true)
        val next      = analysis.copy(stamps = stamps)
        products.foreach: product =>
          Files.deleteIfExists(converter.toPath(product))
        val zip   = dir.resolve("inc.zip")
        val store = FileAnalysisStore.binary(zip.toFile)
        store
          .get()
          .toScala
          .foreach: contents =>
            writeAnalysis(zip, AnalysisContents.create(next, contents.getMiniSetup))
      case Prior.Absent | Prior.Unreadable => ()

  /** Whether the previous analysis recorded a member-reference use of this binary name. An absent analysis used
    * nothing. Inheritance and macro uses are not on the public relation, so a change there is
    * [[UpstreamChange.Unproven]] and the cell compiles again.
    */
  private def externalUses(prior: Prior): BinaryName => Boolean =
    prior match
      case Prior.Known(analysis) =>
        val relations = analysis.relations
        name => name.forms.exists(form => relations.usesExternal(form.value).nonEmpty)
      case Prior.Absent | Prior.Unreadable => _ => false

  /** Drop the previous result so the compile that follows has nothing to reuse. A missing directory is already clean.
    */
  private def forgetStored(request: CompileRequest): Unit =
    deleteMatching(request.analysis, Origin.Cache)(_ => true).fold(failedDeletion, identity)
    deleteMatching(request.classes, Origin.BuildProducts)(produced).fold(failedDeletion, identity)
    Files.createDirectories(request.classes)
    Files.createDirectories(request.analysis)

  private def failedDeletion(failure: IoFailure): Nothing = throw new IOException(failure.message)

  /** The previous analysis, when the store has one. An unreadable analysis is not "no previous compile": that would
    * count every source as compiled.
    */
  private enum Prior:
    case Absent
    case Known(analysis: sbt.internal.inc.Analysis)
    case Unreadable

  private def priorResult(
      zinc: IncrementalCompilerImpl,
      dir: Path,
      known: Map[Path, Remembered],
  ): (PreviousResult, Prior) =
    current(dir.toAbsolutePath.normalize, known) match
      case Some(contents) => remembered(zinc, contents)
      case None           =>
        val got = FileAnalysisStore.binary(dir.resolve("inc.zip").toFile).get()
        got.toScala match
          case None           => (zinc.emptyPreviousResult, Prior.Absent)
          case Some(contents) => remembered(zinc, contents)

  private def remembered(
      zinc: IncrementalCompilerImpl,
      contents: AnalysisContents,
  ): (PreviousResult, Prior) =
    val prior = contents.getAnalysis match
      case analysis: sbt.internal.inc.Analysis => Prior.Known(analysis)
      case _                                   => Prior.Unreadable
    (zinc.previousResult(contents), prior)

  /** Sources attributed to compilations that were not in the previous analysis. None when a new cycle exists and no
    * source can be named.
    */
  private def sourceCount(
      prior: Prior,
      current: sbt.internal.inc.Analysis,
  ): Option[SourceCount] =
    prior match
      case Prior.Unreadable      => None
      case Prior.Absent          => counted(Set.empty, 0, current)
      case Prior.Known(previous) =>
        counted(
          previous.compilations.allCompilations.map(_.getStartTime).toSet,
          previous.compilations.allCompilations.size,
          current,
        )

  private def counted(
      earlier: Set[Long],
      earlierCount: Int,
      current: sbt.internal.inc.Analysis,
  ): Option[SourceCount] =
    val runs   = current.compilations.allCompilations
    val suffix =
      if runs.size > earlierCount then runs.drop(earlierCount)
      else Seq.empty
    val fresh = runs
      .map(_.getStartTime)
      .filterNot(earlier.contains)
      .toSet ++ suffix.map(_.getStartTime)
    val tracked = current.relations.allSources
    if fresh.isEmpty then Some(SourceCount(0, tracked.size))
    else
      val compiled = tracked.count: src =>
        current.relations
          .classNames(src)
          .exists: name =>
            fresh.contains(
              current.apis.internalAPI(name).compilationTimestamp()
            )
      if compiled == 0 then None
      else Some(SourceCount(compiled, tracked.size - compiled))

  private[zinc] final case class ClassMark(
      modified: java.nio.file.attribute.FileTime,
      bytes: Long,
  )

  private[zinc] enum ClassStamp:
    case Skip
    case Failed
    case Read(mark: ClassMark)

  /** One failed stamp makes the write count unknown. Unknown is not zero and is not the directory census. A new or
    * changed mark counts. An unchanged mark does not.
    */
  private[zinc] def foldWritten(
      before: Option[Map[Path, ClassMark]],
      stamps: Option[List[(Path, ClassStamp)]],
  ): Option[Int] =
    before.flatMap: prior =>
      stamps
        .flatMap(accumulate)
        .map: now =>
          now.count: (path, mark) =>
            prior.get(path) match
              case Some(old) => old != mark
              case None      => true

  private def accumulate(
      stamps: List[(Path, ClassStamp)]
  ): Option[Map[Path, ClassMark]] =
    stamps.foldLeft(Option(Map.empty[Path, ClassMark])):
      case (None, _)                                   => None
      case (Some(have), (_, ClassStamp.Skip))          => Some(have)
      case (Some(_), (_, ClassStamp.Failed))           => None
      case (Some(have), (path, ClassStamp.Read(mark))) =>
        Some(have.updated(path, mark))

  private def writtenClasses(
      before: Option[Map[Path, ClassMark]],
      root: Path,
  ): Option[Int] =
    before.flatMap: _ =>
      foldWritten(before, readStamps(root))

  private def classMarks(root: Path): Option[Map[Path, ClassMark]] =
    readStamps(root).flatMap(accumulate)

  private def readStamps(root: Path): Option[List[(Path, ClassStamp)]] =
    listed(root).map(paths => paths.map(path => path -> stamp(path)))

  private def stamp(path: Path): ClassStamp =
    if produced(path) then
      try
        ClassStamp.Read(
          ClassMark(Files.getLastModifiedTime(path), Files.size(path))
        )
      catch case _: IOException | _: UncheckedIOException => ClassStamp.Failed
    else ClassStamp.Skip

  private def produced(path: Path): Boolean =
    Option(path.getFileName).exists(name => producedName(name.toString))

  private def producedName(name: String): Boolean =
    name.endsWith(".class") || name.endsWith(".sjsir") || name.endsWith(".nir")

  /** Zero when the directory cannot be listed. That is not a write count. */
  private def countClasses(root: Path): Int =
    listed(root) match
      case Some(paths) => paths.count(produced)
      case None        => 0

  private def listed(root: Path): Option[List[Path]] =
    if !Files.isDirectory(root) then Some(Nil)
    else
      ManagedRoots
        .directory(Origin.BuildProducts, root)
        .flatMap(_.walkEntries())
        .toOption
        .map:
          _.collect { case entry if entry.attributes.isRegularFile => entry.path }

  /** Zinc deletes a `.class` and asks this for the rest of that source's product. Scala 3 reads `.tasty`, Native reads
    * `.nir`, and Scala.js reads `.sjsir`. A sibling that is not there is left alone.
    */
  private object ProductSiblings extends AuxiliaryClassFiles:
    def associatedFiles(classFile: Path): Array[Path] =
      val name = Option(classFile.getFileName).fold("")(_.toString)
      if !name.endsWith(".class") then Array.empty
      else
        val stem  = name.stripSuffix(".class")
        val found = List(".tasty", ".nir", ".sjsir").flatMap: ext =>
          val sibling = classFile.resolveSibling(stem + ext)
          if Files.isRegularFile(sibling) then List(sibling) else Nil
        found.toArray
end JvmCompile

private final class CollectingReporter(hear: CompileProblem => Unit) extends xsbti.Reporter:
  private val found =
    new java.util.concurrent.ConcurrentLinkedQueue[xsbti.Problem]

  /** Each error as `path:line:column: error: message`. Warnings print as they happen and are not the failure, unless
    * the compiler reported no error at all.
    */
  def diagnostics: List[CompileDiagnostic] =
    val problems = found.iterator.asScala.toList.map(ZincProblem.fromZinc)
    val errors   = problems.filter(_.severity == CompileSeverity.Error)
    (if errors.isEmpty then problems else errors).map(problem =>
      CompileDiagnostic.fromCompiler(histos.cli.Lines.located(problem))
    )

  def reset(): Unit      = found.clear()
  def hasErrors: Boolean =
    found.iterator.asScala.exists(_.severity == xsbti.Severity.Error)
  def hasWarnings: Boolean =
    found.iterator.asScala.exists(_.severity == xsbti.Severity.Warn)
  def printSummary(): Unit              = ()
  def problems(): Array[xsbti.Problem]  = found.iterator.asScala.toArray
  def log(problem: xsbti.Problem): Unit =
    found.add(problem)
    hear(ZincProblem.fromZinc(problem))
  def comment(position: xsbti.Position, message: String): Unit = ()
end CollectingReporter
