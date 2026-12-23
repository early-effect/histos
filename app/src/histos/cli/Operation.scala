package histos.cli

import histos.plugin.PluginArgs
import histos.process.Shells
import histos.server.{BumpAsk, Call, CleanExtent, CoverageAsk, DepsAsk, DoctorAsk, ProofAsk, SetupAsk, WatchPolicy}
import histos.task.TaskId

import zio.{UIO, ZIO}

/** The call a command sends. `mcp`, `bsp`, `server`, `portal`, and `observe` are not operations. Neither is `reboot`:
  * it replaces the server a watch runs on, and its call names the identity of the process that sends it.
  */
object Operation:
  enum Pending:
    case Ready(call: Call)
    case Program(
        id: String,
        platform: Option[histos.PlatformSelection],
        args: List[String],
        main: Option[histos.MainClass],
        versions: Option[histos.ScalaSelection],
    )

  def call(command: Command): ZIO[Any, CliParseError, Call] =
    command match
      case Command.Watch(inner, args) =>
        ZIO
          .fromEither(operation(inner))
          .flatMap(pending => seal(pending).map(call => Call.Watch(call, policyOf(args))))
      case other =>
        ZIO.fromEither(operation(other)).flatMap(seal)

  /** Fill a program call from this process. A parsed call is already complete. */
  def seal(pending: Pending): UIO[Call] =
    pending match
      case Pending.Ready(call)                                 => ZIO.succeed(call)
      case Pending.Program(id, platform, args, main, versions) =>
        Shells.capture.map(launch => Call.Run(id, platform, launch, args, main, versions))

  /** A watch payload is already a call. A nested watch or `bsp` is usage. `--restart` repeats a program. */
  def underWatch(inner: Call, policy: WatchPolicy): Either[CliParseError, Call] =
    (inner, policy) match
      case (Call.Watch(_, _), _) =>
        Left(CliParseError.WatchCommand("watch does not nest"))
      case (Call.Bsp, _)                                     => Left(CliParseError.Rejected)
      case (Call.Run(_, _, _, _, _, _), WatchPolicy.Restart) => Right(inner)
      case (_, WatchPolicy.Restart)                          =>
        Left(CliParseError.WatchCommand("--restart watches a program"))
      case (other, WatchPolicy.After) => Right(other)

  private def policyOf(args: List[String]): WatchPolicy =
    if args.headOption.contains("--restart") then WatchPolicy.Restart else WatchPolicy.After

  /** The command under `~`. A nested watch is not an operation. */
  def operation(command: Command): Either[CliParseError, Pending] =
    command match
      case Command.Run(id, platform, args, main, versions) =>
        if id.builtIn && args.nonEmpty then
          Left(CliParseError.Pattern(s"'${id.value}' does not take program arguments"))
        else if id.builtIn then Right(Pending.Ready(Call.Task(id.value, PluginArgs.empty)))
        else Right(Pending.Program(id.value, platform, args, main, versions))
      case other => plain(other).map(Pending.Ready.apply)

  def plainCall(command: Command): Either[CliParseError, Call] =
    plain(command)

  /** Every command except a module run. A module run is [[Pending.Program]] so the caller fills the shell. */
  private def plain(command: Command): Either[CliParseError, Call] =
    command match
      case Command.Watch(_, _) =>
        Left(CliParseError.WatchCommand("watch does not nest"))
      case Command.Run(_, _, _, _, _) =>
        Left(CliParseError.Rejected)
      case Command.Mcp | Command.Bsp | Command.Server | Command.Portal | Command.Reboot | Command.Stop |
          Command.New(_, _, _, _) | Command.Init(_, _, _) | Command.Explain(_) | Command.Help(_) |
          Command.ToolchainClient | Command.Completion(_) | Command.Complete(_) | Command.Verify(_) |
          Command.Update(_, _) =>
        Left(CliParseError.Rejected)
      case Command.Observe =>
        Right(Call.Observe)
      case asked: Command.Coverage =>
        Right(
          Call.Coverage(
            CoverageAsk(
              asked.projects,
              asked.floors,
              asked.excludes.classlikes,
              asked.excludes.files,
              asked.scala,
            )
          )
        )
      case Command.Affected(base) =>
        Right(Call.Affected(base))
      case Command.Scalafix(check) =>
        Right(Call.Scalafix(check))
      case asked: Command.Doctor =>
        val (fix, yes) = asked.fix match
          case histos.doctor.FixMode.Print        => (false, false)
          case histos.doctor.FixMode.Apply(kinds) =>
            (true, !kinds.contains(histos.doctor.FixKind.GitHubSetting))
        Right(
          Call.Doctor(
            DoctorAsk(
              asked.area.map(_.token),
              asked.form == ReportForm.Json,
              asked.preflight,
              fix,
              yes,
              asked.detail == DoctorDetail.Verbose,
              asked.projects,
            )
          )
        )
      case Command.Deps(action) =>
        Right(Call.Deps(depsAsk(action)))
      case Command.Setup(from, write, confirm) =>
        Right(
          Call.Setup(
            SetupAsk(
              from.map:
                case histos.supply.SetupSource.Zipx           => "zipx"
                case histos.supply.SetupSource.Directory(raw) => raw
              ,
              write == histos.supply.PolicyWrite.Write,
              confirm == histos.supply.ZipxConfirm.Delete,
            )
          )
        )
      case Command.Bump(part, ships) =>
        Right(Call.Bump(BumpAsk(part, ships)))
      case Command.Version          => Right(Call.Version)
      case Command.Graph            => Right(Call.Graph)
      case Command.Plugin(id, args) => Right(Call.Task(id.render, args))
      case Command.Test(projects, affected, mode, patterns, filter, platforms, versions) =>
        Right(Call.Test(AffectedChoice.selection(projects, affected, platforms, versions), patterns, mode, filter))
      case Command.Compile(projects, platforms, versions, sources) =>
        Right(Call.Compile(projects, platforms, versions, sources))
      case Command.Clean(projects, extent) =>
        if extent == CleanExtent.Full && projects.nonEmpty then
          Left(CliParseError.Pattern("clean --full does not take a project"))
        else Right(Call.Clean(projects, extent))
      case Command.Assembly(modules) =>
        Right(Call.Assembly(modules))
      case Command.PublishCheck(tokens, _) =>
        Right(Call.PublishCheck(tokens, ProofAsk.all))
      case Command.PublishLocal(tokens, _) =>
        Right(Call.PublishLocal(tokens, ProofAsk.all))
      case Command.PublishWithdraw =>
        Right(Call.PublishWithdraw)
      case Command.PublishSnapshots(tokens) =>
        Right(Call.PublishSnapshots(tokens))
      case Command.PublishGithub(tokens) =>
        Right(Call.PublishGithub(tokens))
      case Command.PublishRelease(automatic, tokens) =>
        Right(Call.PublishRelease(tokens, automatic))
      case Command.PublishPromote(id) =>
        Right(Call.PublishPromote(id))
      case Command.PublishDrop(id) =>
        Right(Call.PublishDrop(id))
      case Command.PublishAssets(tokens) =>
        Right(Call.PublishAssets(tokens))
      case Command.CachePath                                     => Right(Call.CachePath)
      case Command.CacheList                                     => Right(Call.CacheList)
      case Command.CacheClean(mode)                              => Right(Call.CacheClean(mode))
      case Command.CachePromote(from, to)                        => Right(Call.CachePromote(from, to))
      case Command.CacheForget(target)                           => Right(Call.CacheForget(target))
      case Command.CacheVerify(projects)                         => Right(Call.CacheVerify(projects))
      case Command.Resolve(action)                               => Right(Call.Resolve(action))
      case Command.Workflow(action)                              => Right(Call.Workflow(action))
      case Command.Fmt(targets, mode)                            => Right(Call.Format(targets, mode))
      case Command.Reload                                        => Right(Call.Reload)
      case Command.Cancel(id)                                    => Right(Call.Cancel(id))
      case Command.PreviewCompile(projects, platforms, versions) =>
        Right(Call.PreviewCompile(projects, platforms, versions))
      case Command.PreviewTest(projects, affected, mode, patterns, filter, platforms, versions) =>
        Right(
          Call.PreviewTest(AffectedChoice.selection(projects, affected, platforms, versions), patterns, mode, filter)
        )
      case Command.PreviewPublishLocal(tokens) =>
        Right(Call.PreviewPublishLocal(tokens))
      case Command.PreviewPublishSnapshots(tokens) =>
        Right(Call.PreviewPublishSnapshots(tokens))
      case Command.PreviewClean(projects, extent) =>
        if extent == CleanExtent.Full && projects.nonEmpty then
          Left(CliParseError.Pattern("preview clean --full does not take a project"))
        else Right(Call.PreviewClean(projects, extent))
      case Command.PreviewRun(id, platform, main, versions) =>
        Right(Call.PreviewRun(id.value, platform, main, versions))
      case Command.PreviewPlugin(id) =>
        Right(Call.PreviewRun(id.render, None))

  private def depsAsk(action: DepsAction): DepsAsk =
    action match
      case DepsAction.Check                 => DepsAsk.Check
      case DepsAction.Update(yes, security) => DepsAsk.Update(yes, security)
      case DepsAction.Audit(report)         => DepsAsk.Audit(report)
      case DepsAction.Pr(security, open)    => DepsAsk.Pr(security, open)
      case DepsAction.Alert                 => DepsAsk.Alert
      case DepsAction.Snapshot(submit)      => DepsAsk.Snapshot(submit)
end Operation
