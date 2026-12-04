package histos.format

import histos.jdk.Sha256
import histos.workspace.Workspace

import java.nio.charset.StandardCharsets
import java.nio.file.Path

import scala.jdk.CollectionConverters.*

import zio.{IO, Ref, Scope, UIO, ZIO, ZLayer}

/** Formats a selection with the locked scalafmt. One scalafmt-dynamic stays loaded for the jars it was opened with, so
  * a second call in the same server pays no class loading. Resolution happens before this service.
  */
trait Formatters:
  def format(request: FormatRequest): IO[FormatError, FormatReport]

  /** Formats `code` as `file` under `config`. The ledger is not consulted: the caller holds the text. */
  def formatText(repo: Path, config: Path, file: Path, code: String, jars: FormatterJars): IO[FormatError, String]

  /** How many times a scalafmt-dynamic was loaded. */
  def openings: UIO[Int]
end Formatters

object Formatters:
  def format(request: FormatRequest): ZIO[Formatters, FormatError, FormatReport] =
    ZIO.serviceWithZIO[Formatters](_.format(request))

  def formatText(
      repo: Path,
      config: Path,
      file: Path,
      code: String,
      jars: FormatterJars,
  ): ZIO[Formatters, FormatError, String] =
    ZIO.serviceWithZIO[Formatters](_.formatText(repo, config, file, code, jars))

  /** The loaded scalafmt is released when `Scope` closes. */
  val make: ZIO[Scope, Nothing, Formatters] =
    for
      held   <- Ref.Synchronized.make(Option.empty[(Sha256, ScalafmtEngine)])
      opened <- Ref.make(0)
      _      <- ZIO.addFinalizer(held.get.flatMap(current => ZIO.foreachDiscard(current)(_._2.release)))
    yield FormattersLive(held, opened)

  val live: ZLayer[Any, Nothing, Formatters] = ZLayer.scoped(make)
end Formatters

private final class FormattersLive(
    held: Ref.Synchronized[Option[(Sha256, ScalafmtEngine)]],
    opened: Ref[Int],
) extends Formatters:
  def openings: UIO[Int] = opened.get

  def formatText(repo: Path, config: Path, file: Path, code: String, jars: FormatterJars): IO[FormatError, String] =
    for
      engine  <- engineFor(jars)
      session <- engine.session(repo, config)
      text    <- session.format(file, code).mapError(fault => FormatError.Config(file, FormattersLive.shown(fault)))
    yield text

  def format(request: FormatRequest): IO[FormatError, FormatReport] =
    val FormatRequest(root, config, selection, mode, jars) = request
    val repo                                               = root.toAbsolutePath.normalize
    for
      text     <- Workspace.readString(repo.resolve(config)).mapError(FormatError.Io(_))
      engine   <- engineFor(jars)
      session  <- engine.session(repo, config)
      narrowed <- candidates(repo, session, selection)
      filtered <- ZIO.foreach(narrowed)(file => session.included(file).either.map(file -> _))
      kept    = filtered.collect { case (file, Right(true)) => file }
      refused = filtered.collect { case (_, Left(fault)) => fault }
      key     = FormatLedger.key(jars, text)
      ledger   <- FormatLedger.read(repo, key).mapError(FormatError.Io(_))
      width    <- ZIO.succeed(java.lang.Runtime.getRuntime.availableProcessors.max(1))
      outcomes <- ZIO.foreachPar(kept)(file => one(repo, session, ledger, mode, file)).withParallelism(width)
      proved = outcomes.flatMap(_.proved).toMap
      _ <- FormatLedger.write(repo, ledger.after(kept.toSet, proved)).mapError(FormatError.Io(_))
    yield FormatReport(
      mode,
      outcomes.collect { case Outcome.Changed(file) => file },
      outcomes.count { case Outcome.Unchanged(_, _) => true; case _ => false },
      outcomes.count { case Outcome.Skipped(_, _) => true; case _ => false },
      selection.files.length - kept.length - refused.length,
      refused ++ outcomes.collect { case Outcome.Faulted(fault) => fault },
    )

  /** The downloader inside an engine holds the roots, so they are part of its key. */
  private def engineFor(jars: FormatterJars): IO[FormatError, ScalafmtEngine] =
    val key = FormatLedger.digest(
      (jars.dynamic.fingerprint.value :: jars.core.fingerprint.value :: jars.roots.map(_.shown)).mkString("\n")
    )
    held.modifyZIO:
      case Some((current, engine)) if current == key => ZIO.succeed((engine, Some((current, engine))))
      case prior                                     =>
        ZIO.foreachDiscard(prior)(_._2.release) *>
          ScalafmtEngine.open(jars).tap(_ => opened.update(_ + 1)).map(engine => (engine, Some((key, engine))))

  private def candidates(repo: Path, session: FormatSession, selection: FormatSelection): IO[FormatError, List[Path]] =
    selection.git match
      case GitFilter.Named   => ZIO.succeed(selection.files)
      case GitFilter.Tracked =>
        session.gitOnly.flatMap: only =>
          if only then tracked(repo, selection.files)
          else ZIO.succeed(selection.files)

  private def tracked(repo: Path, files: List[Path]): IO[FormatError, List[Path]] =
    files.find(path =>
      path.isAbsolute || path.normalize != path || path.toString.isEmpty || path.startsWith("..")
    ) match
      case Some(path) => ZIO.fail(FormatError.Tracked(s"'$path' is not a repository-relative file"))
      case None       =>
        // Bound the argument list while keeping every pathspec literal and scoped to a selected file.
        ZIO.foreach(files.grouped(32).toList)(batch => trackedBatch(repo, batch)).map(_.flatten)

  private def trackedBatch(repo: Path, batch: List[Path]): IO[FormatError, List[Path]] =
    def name(file: Path): String = file.iterator.asScala.mkString("/")
    val command = List("git", "--literal-pathspecs", "-C", repo.toString, "ls-files", "-z", "--cached", "--")
    val start   = ZIO
      .attemptBlocking:
        ProcessBuilder((command ++ batch.map(name))*).redirectError(ProcessBuilder.Redirect.DISCARD).start()
      .mapError(error => FormatError.Tracked(ScalafmtEngine.text(error)))

    def stop(process: Process): UIO[Unit] = ZIO.attemptBlocking(process.destroyForcibly()).ignore

    ZIO.acquireReleaseWith(start)(stop): process =>
      ZIO
        .attemptBlockingCancelable {
          val input = process.getInputStream
          val text  =
            try String(input.readAllBytes(), StandardCharsets.UTF_8)
            finally input.close()
          (process.waitFor(), text)
        }(stop(process))
        .mapError(error => FormatError.Tracked(ScalafmtEngine.text(error)))
        .flatMap: (status, text) =>
          if status == 0 then
            val tracked = text.split('\u0000').toSet
            ZIO.succeed(batch.filter(file => tracked.contains(name(file))))
          else ZIO.fail(FormatError.Tracked(s"git ls-files exited with status $status"))
  end trackedBatch

  private def one(
      repo: Path,
      session: FormatSession,
      ledger: FormatLedger,
      mode: FormatMode,
      file: Path,
  ): UIO[Outcome] =
    val formatted =
      for
        code <- Workspace.readString(repo.resolve(file)).mapError(FormatFault.Read(_))
        digest = FormatLedger.digest(code)
        outcome <-
          if ledger.holds(file, digest) then ZIO.succeed(Outcome.Skipped(file, digest))
          else
            session
              .format(file, code)
              .flatMap: out =>
                if out == code then ZIO.succeed(Outcome.Unchanged(file, digest))
                else
                  mode match
                    case FormatMode.Check => ZIO.succeed(Outcome.Changed(file))
                    case FormatMode.Write =>
                      Workspace
                        .writeString(repo.resolve(file), out)
                        .mapBoth(FormatFault.Write(_), _ => Outcome.Changed(file))
      yield outcome
    formatted.fold(Outcome.Faulted(_), identity)
end FormattersLive

private object FormattersLive:
  def shown(fault: FormatFault): String =
    fault match
      case FormatFault.Parse(_, line, column, reason) => s"$line:$column: $reason"
      case FormatFault.Failed(_, reason)              => reason
      case FormatFault.Read(failure)                  => failure.message
      case FormatFault.Write(failure)                 => failure.message

/** One file's verdict. `proved` is what the ledger may record as formatted. A file this run wrote is not proved:
  * scalafmt is not idempotent on every input, so only a later run that leaves the bytes alone proves it.
  */
private enum Outcome:
  case Skipped(file: Path, digest: Sha256)
  case Unchanged(file: Path, digest: Sha256)
  case Changed(file: Path)
  case Faulted(fault: FormatFault)

  def proved: Option[(Path, Sha256)] = this match
    case Skipped(file, digest)   => Some(file -> digest)
    case Unchanged(file, digest) => Some(file -> digest)
    case Changed(_)              => None
    case Faulted(_)              => None
end Outcome
