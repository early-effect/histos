package histos.load

import dotty.tools.dotc.reporting.StoreReporter
import histos.cache.{CacheProject, ContentStore}
import histos.jdk.Sha256
import histos.plugin.{
  ApiDigest,
  EntryName,
  HistosPlugin,
  LinkStrategy,
  PluginCoordinate,
  PluginLinked,
  PluginLoadError,
  RegisteredPlugin,
}
import histos.resolve.{
  ArtifactName,
  DependencyLock,
  LockedPlugin,
  PluginCells,
  PluginRequest,
  Resolve,
  ResolveError,
  ResolvedArtifact,
}
import histos.workspace.{IoFailure, IoFault, ManagedRoots, Workspace}
import histos.zinc.{CompileProblem, CompileSeverity, Dotty, PositionBase}
import histos.{Dep, HistosBuild, Platform, ProjectPath, ScalaVersion, ScalacFlags}

import java.nio.file.{Files, Path}

import zio.{Chunk, IO, Scope, UIO, ZIO}

/** Diagnostics from compiling `histos.scala`. Positions are 0-based dotty positions.
  */
private[load] object BuildFile:
  private[load] def tempDir(prefix: String): ZIO[Scope, LoadError, Path] =
    Workspace.work(prefix).mapError(LoadError.Io(_))

  private[load] def writeTemp(text: String): ZIO[Scope, LoadError, Path] =
    ZIO.acquireRelease(
      ZIO
        .attemptBlocking {
          val path = Files.createTempFile("histos-build", ".scala")
          Files.writeString(path, text)
          path
        }
        .mapError(_ => LoadError.Io(IoFailure(Path.of("histos-build.scala"), IoFault.Temp)))
    )(path => ZIO.attemptBlocking(Files.deleteIfExists(path)).ignore)

  /** Each path is rewritten to its label in a diagnostic, which is `label:line:column: error: message` when the
    * compiler placed it. The build file compiles from a temp copy.
    */
  private[load] def compileLabeled(
      labeled: List[(Path, String)],
      classpath: List[Path],
      out: Path,
  ): IO[LoadError, Unit] =
    compileLabeled(labeled, classpath, out, BuildScalac.bootstrapFlags)

  private[load] def compileLabeled(
      labeled: List[(Path, String)],
      classpath: List[Path],
      out: Path,
      flags: ScalacFlags,
  ): IO[LoadError, Unit] =
    drive(labeled.map(_._1), classpath, out, flags).flatMap: reporter =>
      if reporter.hasErrors then
        ZIO.fail(LoadError.CompileFailed(reporter.allErrors.map(error => labeledMessage(error, labeled))))
      else ZIO.unit

  private def labeledMessage(
      error: dotty.tools.dotc.reporting.Diagnostic,
      labeled: List[(Path, String)],
  ): CompilerMessage =
    val text = rewriteAll(error.message, labeled)
    val file = Option.when(error.pos.exists)(error.pos.source.file.path)
    labeled.collectFirst { case (path, label) if file.exists(found => named(path, found)) => (path, label) } match
      case None                => CompilerMessage.fromCompiler(text)
      case Some((path, label)) =>
        val problem = noted(error, Path.of(label), path, label).copy(message = text)
        CompilerMessage.fromCompiler(histos.cli.Lines.located(problem))

  private def named(path: Path, compiled: String): Boolean =
    compiled == path.toString || compiled == path.toAbsolutePath.toString

  /** Sources already live in the repo, so a placed diagnostic is `path:line:column: error: message` with the path the
    * compiler read.
    */
  private[load] def compileSources(
      sources: List[Path],
      classpath: List[Path],
      out: Path,
  ): IO[LoadError, Unit] =
    compileSources(sources, classpath, out, BuildScalac.bootstrapFlags)

  private[load] def compileSources(
      sources: List[Path],
      classpath: List[Path],
      out: Path,
      flags: ScalacFlags,
  ): IO[LoadError, Unit] =
    drive(sources, classpath, out, flags).flatMap: reporter =>
      if reporter.hasErrors then
        ZIO.fail(LoadError.CompileFailed(reporter.allErrors.map(error => labeledMessage(error, sources.map(own)))))
      else ZIO.unit

  private def own(source: Path): (Path, String) =
    (source, source.toString)

  private[load] def drive(
      sources: List[Path],
      classpath: List[Path],
      out: Path,
  ): IO[LoadError, StoreReporter] =
    drive(sources, classpath, out, BuildScalac.bootstrapFlags)

  private[load] def drive(
      sources: List[Path],
      classpath: List[Path],
      out: Path,
      flags: ScalacFlags,
  ): IO[LoadError, StoreReporter] =
    Dotty
      .process(
        List(
          "-classpath",
          classpath.map(_.toString).mkString(java.io.File.pathSeparator),
          "-d",
          out.toString,
          "-color:never",
        ) ++ flags.argv ++ sources.map(_.toString)
      )
      .mapError(_ => LoadError.Io(IoFailure(out, IoFault.Write)))

  private[load] def notesOf(
      reporter: StoreReporter,
      display: Path,
      temp: Path,
  ): BuildNotes =
    val problems = reporter.allErrors.map(error => noted(error, display, temp, "histos.scala"))
    BuildNotes(reporter.hasErrors, problems)

  private[load] def noted(
      diagnostic: dotty.tools.dotc.reporting.Diagnostic,
      display: Path,
      temp: Path,
      label: String,
  ): CompileProblem =
    val pos      = diagnostic.pos
    val severity = diagnostic.level match
      case 2 => CompileSeverity.Error
      case 1 => CompileSeverity.Warn
      case _ => CompileSeverity.Info
    val placed = pos.exists
    CompileProblem(
      rewrite(diagnostic.message, temp, label),
      if placed then Some(display) else None,
      severity,
      if placed then Some(pos.startLine) else None,
      if placed then Some(pos.startColumn) else None,
      if placed then Some(pos.endLine) else None,
      if placed then Some(pos.endColumn) else None,
      PositionBase.Dotty,
    )

  private def rewriteAll(message: String, labeled: List[(Path, String)]): String =
    labeled.foldLeft(message): (text, item) =>
      val (path, label) = item
      rewrite(text, path, label)

  private[load] def rewrite(message: String, temp: Path, label: String = "histos.scala"): String =
    List(temp.toString, temp.toAbsolutePath.toString).distinct
      .foldLeft(message)((text, from) => text.replace(from, label))

  private[load] def open(
      classes: Path,
      jars: List[Path],
  ): IO[LoadError, Opened] =
    ZIO
      .attemptBlocking {
        val host = Option(classOf[HistosBuild].getClassLoader).getOrElse(
          ClassLoader.getPlatformClassLoader
        )
        val parent = new ApiBoundary(host)
        val build  =
          new BuildLoader((classes :: jars).map(_.toUri.toURL).toArray, parent)
        Opened(build)
      }
      .mapError(failed(classes, IoFault.Read))

  private[load] def close(opened: Opened): UIO[Unit] =
    ZIO.attemptBlocking(opened.build.close()).ignore

  private[load] def entries(
      out: Path,
      loader: ClassLoader,
  ): IO[LoadError, List[HistosBuild]] =
    classFiles(out).flatMap: files =>
      ZIO.foreach(files)(loadOne(loader, out, _)).map(_.flatten)

  private[load] def classFiles(out: Path): IO[LoadError, List[Path]] =
    ManagedRoots
      .directoryIO(ManagedRoots.Origin.BuildProducts, out)
      .flatMap: directory =>
        directory
          .walk()
          .map(_.collect {
            case entry if entry.attributes.isRegularFile && isClass(entry.path) =>
              out.resolve(directory.path.relativize(entry.path))
          })
      .mapError(LoadError.Io(_))

  private[load] def isClass(path: Path): Boolean =
    Option(path.getFileName).map(_.toString) match
      case Some(name) => name.endsWith(".class") && !name.contains("$anon")
      case None       => false

  private[load] def loadOne(
      loader: ClassLoader,
      out: Path,
      file: Path,
  ): IO[LoadError, Option[HistosBuild]] =
    ZIO
      .attemptBlocking(module(loader.loadClass(className(out, file))))
      .mapError(failed(file, IoFault.Read))

  private[load] def className(out: Path, file: Path): String =
    val relative = out.relativize(file).toString
    relative.stripSuffix(".class").replace(java.io.File.separatorChar, '.')

  private[load] def module(cls: Class[?]): Option[HistosBuild] =
    cls.getDeclaredFields.find(_.getName == "MODULE$") match
      case None        => None
      case Some(field) =>
        try
          field.setAccessible(true)
          field.get(null) match
            case build: HistosBuild => Some(build)
            case _                  => None
        catch
          case _: IllegalAccessException | _: java.lang.reflect.InaccessibleObjectException =>
            None

  private[load] def select(
      builds: List[HistosBuild]
  ): IO[LoadError, HistosBuild] =
    builds match
      case build :: Nil => ZIO.succeed(build)
      case Nil          => ZIO.fail(LoadError.NoEntry)
      case many         =>
        ZIO.fail(
          LoadError.AmbiguousEntry(
            many.map(build => BinaryName.fromClass(build.getClass))
          )
        )

  private[load] def failed(path: Path, fault: IoFault): Throwable => LoadError =
    _ => LoadError.Io(IoFailure(path, fault))

end BuildFile

/** The class loader `open` returns. `close` closes it. */
private[load] final case class Opened(build: BuildLoader)
