package histos.client

import histos.cache.CacheCleanMode
import histos.format.{FormatMode, FormatTargets}
import histos.plugin.JobName
import histos.schedule.CacheNamespace
import histos.server.{
  BumpAsk,
  Call,
  CleanExtent,
  CoverageAsk,
  DepsAsk,
  DoctorAsk,
  ForgetTarget,
  ResolveAction,
  SetupAsk,
}
import histos.task.RunId
import histos.version.{BumpPart, ShipName}
import histos.workflow.WorkflowAction
import histos.{CoverageFloors, FloorInput, ScalaSelection}

import java.nio.file.Path

import zio.NonEmptyChunk

/** Cache, format, resolve, workflow, clean, and the commands that used to run in process. */
private[client] object BatchRest:
  def parse(args: List[String], refresh: Option[List[String]]): Either[String, Call] =
    args match
      case "graph" :: Nil               => Right(Call.Graph)
      case "observe" :: Nil             => Right(Call.Observe)
      case "scalafix" :: rest           => scalafix(rest)
      case "affected" :: rest           => affected(rest)
      case "coverage" :: rest           => coverage(rest)
      case "doctor" :: rest             => doctor(rest)
      case "deps" :: rest               => deps(rest)
      case "setup" :: rest              => setup(rest)
      case "bump" :: rest               => bump(rest)
      case "clean" :: rest              => clean(rest, preview = false)
      case "preview" :: "clean" :: rest => clean(rest, preview = true)
      case "assembly" :: rest           => Right(Call.Assembly(rest))
      case "fmt" :: rest                => fmt(rest)
      case "resolve" :: rest            => resolve(rest, refresh)
      case "workflow" :: rest           => workflow(rest)
      case "verify" :: rest             => verify(rest)
      case "cancel" :: id :: Nil        => RunId.from(id).left.map(_.message).map(Call.Cancel(_))
      case "cache" :: rest              => cache(rest)
      case "preview" :: "compile" :: _  => BatchCompile.compile(args, preview = true)
      case "preview" :: "test" :: rest  => BatchTest.parse(rest, preview = true)
      case "preview" :: "publish" :: _  => BatchPublish.parse(args, preview = true)
      case "compile" :: _               => BatchCompile.compile(args, preview = false)
      case "test" :: rest               => BatchTest.parse(rest, preview = false)
      case "publish" :: _               => BatchPublish.parse(args, preview = false)
      case other                        => Left(s"'${other.headOption.getOrElse("")}' is not a command")

  private def scalafix(args: List[String]): Either[String, Call] =
    val (check, rest) = BatchWords.flag(args, "--check")
    BatchWords.unknown(rest).map(_ => Call.Scalafix(check))

  private def affected(args: List[String]): Either[String, Call] =
    BatchWords
      .option(args, "--base")
      .flatMap: (base, rest) =>
        BatchWords.unknown(rest).map(_ => Call.Affected(base))

  private def coverage(args: List[String]): Either[String, Call] =
    for
      classlikes <- BatchWords.repeated(args, "--exclude-class")
      files      <- BatchWords.repeated(classlikes._2, "--exclude-file")
      platforms  <- BatchWords.option(files._2, "--platform")
      scalas     <- BatchWords.option(platforms._2, "--scala")
      stmt       <- BatchWords.integers(scalas._2, "--min-stmt")
      branch     <- BatchWords.integers(stmt._2, "--min-branch")
      stmtFile   <- BatchWords.integers(branch._2, "--min-stmt-file")
      branchFile <- BatchWords.integers(stmtFile._2, "--min-branch-file")
      stmtPkg    <- BatchWords.integers(branchFile._2, "--min-stmt-package")
      branchPkg  <- BatchWords.integers(stmtPkg._2, "--min-branch-package")
      names      <- BatchWords.projects(branchPkg._2)
      floors     <- CoverageFloors
        .parse(
          FloorInput(
            stmt._1.map(BigInt(_)),
            branch._1.map(BigInt(_)),
            stmtFile._1.map(BigInt(_)),
            branchFile._1.map(BigInt(_)),
            stmtPkg._1.map(BigInt(_)),
            branchPkg._1.map(BigInt(_)),
          )
        )
        .left
        .map(_.message)
      versions <- scalas._1 match
        case None      => Right(ScalaSelection.All)
        case Some(raw) => ScalaSelection.from(List(raw)).left.map(_.message)
      _ <- platforms._1 match
        case None        => Right(())
        case Some("jvm") => Right(())
        case Some(_)     => Left("coverage measures the JVM only")
    yield Call.Coverage(CoverageAsk(names, floors, classlikes._1, files._1, versions))

  private def doctor(args: List[String]): Either[String, Call] =
    for
      area      <- BatchWords.option(args, "--area")
      preflight <- BatchWords.option(area._2, "--preflight")
      (json, a)    = BatchWords.flag(preflight._2, "--json")
      (fix, b)     = BatchWords.flag(a, "--fix")
      (yes, c)     = BatchWords.flag(b, "--yes")
      (verbose, d) = BatchWords.flag(c, "--verbose")
      names <- BatchWords.projects(d)
      job   <- preflight._1 match
        case None      => Right(None)
        case Some(raw) => JobName.from(raw).left.map(_.message).map(Some(_))
    yield Call.Doctor(DoctorAsk(area._1, json, job, fix, yes, verbose, names))

  private def deps(args: List[String]): Either[String, Call] =
    args match
      case "check" :: Nil   => Right(Call.Deps(DepsAsk.Check))
      case "update" :: rest =>
        val (yes, a)      = BatchWords.flag(rest, "--yes")
        val (security, b) = BatchWords.flag(a, "--security")
        BatchWords.unknown(b).map(_ => Call.Deps(DepsAsk.Update(yes, security)))
      case "audit" :: rest =>
        val (report, left) = BatchWords.flag(rest, "--report")
        BatchWords.unknown(left).map(_ => Call.Deps(DepsAsk.Audit(report)))
      case "pr" :: rest =>
        val (security, a) = BatchWords.flag(rest, "--security")
        val (open, b)     = BatchWords.flag(a, "--open")
        BatchWords.unknown(b).map(_ => Call.Deps(DepsAsk.Pr(security, open)))
      case "alert" :: Nil     => Right(Call.Deps(DepsAsk.Alert))
      case "snapshot" :: rest =>
        val (submit, left) = BatchWords.flag(rest, "--submit")
        BatchWords.unknown(left).map(_ => Call.Deps(DepsAsk.Snapshot(submit)))
      case _ => Left("deps needs check, update, audit, pr, alert, or snapshot")

  private def setup(args: List[String]): Either[String, Call] =
    args match
      case "supply-chain" :: rest =>
        for
          from <- BatchWords.option(rest, "--from")
          (fix, a) = BatchWords.flag(from._2, "--fix")
          (yes, b) = BatchWords.flag(a, "--yes")
          _ <- BatchWords.unknown(b)
        yield Call.Setup(SetupAsk(from._1, fix, yes))
      case _ => Left("setup needs supply-chain")

  private def bump(args: List[String]): Either[String, Call] =
    val (major, a) = BatchWords.flag(args, "--major")
    val (minor, b) = BatchWords.flag(a, "--minor")
    val (patch, c) = BatchWords.flag(b, "--patch")
    val part       =
      (major, minor, patch) match
        case (true, false, false)  => Right(BumpPart.Major)
        case (false, true, false)  => Right(BumpPart.Minor)
        case (false, false, true)  => Right(BumpPart.Patch)
        case (false, false, false) => Right(BumpPart.Patch)
        case _                     => Left("bump takes one of --major, --minor, or --patch")
    part.flatMap: chosen =>
      BatchWords
        .unknown(c)
        .flatMap: _ =>
          c.foldLeft[Either[String, List[ShipName]]](Right(Nil)): (acc, raw) =>
            acc.flatMap(have => ShipName.from(raw).left.map(_.message).map(name => have :+ name))
          .map(ships => Call.Bump(BumpAsk(chosen, ships)))

  private def clean(args: List[String], preview: Boolean): Either[String, Call] =
    val (full, rest) = BatchWords.flag(args, "--full")
    val extent       = if full then CleanExtent.Full else CleanExtent.Products
    BatchWords
      .projects(rest)
      .flatMap: names =>
        if full && names.nonEmpty then Left("clean --full does not take a project")
        else if preview then Right(Call.PreviewClean(names, extent))
        else Right(Call.Clean(names, extent))

  private def fmt(args: List[String]): Either[String, Call] =
    val (check, a) = BatchWords.flag(args, "--check")
    val (files, b) = BatchWords.flag(a, "--file")
    val mode       = if check then FormatMode.Check else FormatMode.Write
    b.find(_.startsWith("-")) match
      case Some(flag)    => Left(s"'$flag' is not a flag this command takes")
      case None if files =>
        b.foldLeft[Either[String, List[Path]]](Right(Nil)): (acc, raw) =>
          acc.flatMap: have =>
            val path = Path.of(raw)
            if path.isAbsolute then Left(s"'$raw' is not a relative file")
            else Right(have :+ path)
        .flatMap: paths =>
            NonEmptyChunk.fromIterableOption(paths) match
              case None        => Left("fmt --file needs a file")
              case Some(found) => Right(Call.Format(FormatTargets.Files(found), mode))
      case None =>
        BatchWords
          .projects(b)
          .map: names =>
            val targets = NonEmptyChunk.fromIterableOption(names).fold(FormatTargets.Build)(FormatTargets.Projects(_))
            Call.Format(targets, mode)

  private def resolve(args: List[String], refresh: Option[List[String]]): Either[String, Call] =
    refresh match
      case Some(raw) =>
        if args.contains("--update") || args.contains("--check") then
          Left("resolve --refresh cannot be combined with --update or --check")
        else BatchWords.projects(raw).map(names => Call.Resolve(ResolveAction.Refresh(names)))
      case None =>
        val (update, a) = BatchWords.flag(args, "--update")
        val (check, b)  = BatchWords.flag(a, "--check")
        (update, check) match
          case (true, true)   => Left("resolve takes one of --update or --check")
          case (true, false)  => BatchWords.unknown(b).map(_ => Call.Resolve(ResolveAction.Update))
          case (false, true)  => BatchWords.unknown(b).map(_ => Call.Resolve(ResolveAction.Check))
          case (false, false) => BatchWords.unknown(b).map(_ => Call.Resolve(ResolveAction.Verify))

  private def workflow(args: List[String]): Either[String, Call] =
    val (check, a)  = BatchWords.flag(args, "--check")
    val (update, b) = BatchWords.flag(a, "--update")
    if check && update then Left("workflow takes one of --check or --update")
    else
      BatchWords
        .unknown(b)
        .map: _ =>
          Call.Workflow(if update then WorkflowAction.Update else WorkflowAction.Check)

  private def verify(args: List[String]): Either[String, Call] =
    BatchWords
      .option(args, "--job")
      .flatMap: (job, rest) =>
        BatchWords
          .unknown(rest)
          .flatMap: _ =>
            job match
              case None      => Right(Call.Verify(None))
              case Some(raw) => JobName.from(raw).left.map(_.message).map(found => Call.Verify(Some(found)))

  private def cache(args: List[String]): Either[String, Call] =
    args match
      case "path" :: Nil   => Right(Call.CachePath)
      case "list" :: Nil   => Right(Call.CacheList)
      case "clean" :: rest =>
        val (dry, left) = BatchWords.flag(rest, "--dry-run")
        BatchWords.unknown(left).map(_ => Call.CacheClean(if dry then CacheCleanMode.DryRun else CacheCleanMode.Remove))
      case "promote" :: rest =>
        for
          from   <- BatchWords.option(rest, "--from")
          to     <- BatchWords.option(from._2, "--to")
          _      <- BatchWords.unknown(to._2)
          source <- from._1 match
            case None      => Left("cache promote needs --from")
            case Some(raw) => CacheNamespace.from(raw).left.map(_.message)
          dest <- to._1 match
            case None      => Left("cache promote needs --to")
            case Some(raw) => CacheNamespace.from(raw).left.map(_.message)
        yield Call.CachePromote(source, dest)
      case "forget" :: target :: Nil =>
        ForgetTarget
          .from(target)
          .left
          .map:
            case histos.server.ForgetFault.Namespace(error) => error.message
            case histos.server.ForgetFault.Project(error)   => error.message
          .map(Call.CacheForget(_))
      case "verify" :: rest =>
        BatchWords.projects(rest).map(Call.CacheVerify(_))
      case _ => Left("cache needs path, list, clean, promote, forget, or verify")
end BatchRest
