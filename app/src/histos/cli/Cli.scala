package histos.cli

import heddle.LinePipe
import histos.ApiClock
import histos.doctor.FaultText
import histos.bsp.{Bsp, Connection, Frame, FrameQueue}
import histos.central.{PortalServer, ReleaseFeed}
import histos.client.CallerFacts
import histos.build.{Beat, Build, BuildEvent}
import histos.lock.ExecutionKind
import histos.load.LoadedBuild
import histos.server.{
  Attach,
  Call,
  Calls,
  CatalogQuery,
  ConsentDesk,
  ForgetTarget,
  Client,
  BootNotice,
  Daemon,
  Decision,
  Feed,
  Message,
  LockDisposition,
  BumpAsk,
  Perform,
  ProofAsk,
  ResolveAction,
  Say,
  ServerError,
  SessionClaim,
  ServerIo,
  WatchPolicy,
  Watching,
}
import histos.load.BuildClasspath
import histos.cache.{CacheCleanMode, ContentStore}
import histos.schedule.{CacheConfig, CacheNamespace, NamespaceError, Parallelism}
import histos.jdk.{HostSupport, Machine, Os, Toolchain, ToolchainError}
import histos.load.{LoadError, Loader}
import histos.plugin.{FlagNameError, PluginArgs, PluginTaskError, PluginTaskId}
import histos.preview.{Plan, PreviewError}
import histos.program.ProgramError
import histos.publish.{IvyRoot, LauncherError, LauncherPin, PinForm, UpgradeNotice}
import histos.scaffold.{ImportSource, Provision, ProvisionError, ScaffoldKind, Skeleton}
import histos.report.{BuildFault, CallResult, Rejection, Report, Severity}
import histos.toolchain.Runtimes
import histos.mcp.HistosMcp
import histos.resolve.{Resolve, ResolveError}
import histos.task.{RunId, TaskError, TaskId}
import histos.workflow.{Affected, DiffBase, WorkflowAction}
import histos.testrun.{
  ModuleTestError,
  SuitePattern,
  SuitePatternError,
  TagNameError,
  TestFilter,
  TestMode,
  TestStatus,
  TestTermError,
}
import histos.workspace.{IoFailure, IoFault, ManagedRoots, ProjectRoot}
import histos.zinc.{GraphCompile, GraphCompileError, JvmCompile}
import histos.{Platform, PlatformError, ProjectName, ProjectNameError}

import java.nio.file.{Files, Path}

import zio.*
import zio.json.*

enum Command:
  case Version
  case Update(form: PinForm, stable: Boolean)
  case ToolchainClient
  case Graph
  case Run(
      id: TaskId,
      platform: Option[histos.PlatformSelection],
      args: List[String],
      main: Option[histos.MainClass] = None,
      scala: Option[histos.ScalaSelection] = None,
  )
  case Plugin(id: PluginTaskId, args: PluginArgs)
  case Test(
      projects: List[ProjectName],
      affected: AffectedChoice,
      mode: TestMode,
      patterns: List[SuitePattern],
      filter: TestFilter,
      platforms: histos.PlatformSelection = histos.PlatformSelection.All,
      scala: histos.ScalaSelection = histos.ScalaSelection.All,
  )
  case Coverage(
      projects: List[ProjectName],
      floors: histos.CoverageFloors,
      excludes: histos.coverage.Excludes,
      scala: histos.ScalaSelection = histos.ScalaSelection.All,
  )
  case Affected(base: Option[String])
  case Watch(command: Command, args: List[String])
  case Compile(
      projects: List[ProjectName],
      platforms: histos.PlatformSelection = histos.PlatformSelection.All,
      scala: histos.ScalaSelection = histos.ScalaSelection.All,
      sources: histos.CompileExtent = histos.CompileExtent.Main,
  )
  case Clean(projects: List[ProjectName], extent: histos.server.CleanExtent)
  case Assembly(modules: List[String])
  case PublishCheck(tokens: List[histos.publish.PublishToken], base: Option[String])
  case PublishLocal(tokens: List[histos.publish.PublishToken], base: Option[String])
  case PublishWithdraw
  case PublishSnapshots(tokens: List[String])
  case PublishGithub(tokens: List[String])
  case PublishRelease(automatic: Boolean, tokens: List[String])
  case PublishPromote(id: histos.central.DeploymentId)
  case PublishDrop(id: histos.central.DeploymentId)
  case PublishAssets(tokens: List[String])
  case Mcp
  case Bsp
  case Server
  case Portal
  case CachePath
  case CacheList
  case CacheClean(mode: CacheCleanMode)
  case CachePromote(from: CacheNamespace, to: CacheNamespace)
  case CacheForget(target: ForgetTarget)
  case CacheVerify(projects: List[ProjectName])
  case Resolve(action: ResolveAction)
  case Workflow(action: WorkflowAction)
  case Verify(job: Option[histos.plugin.JobName])
  case Fmt(targets: histos.format.FormatTargets, mode: histos.format.FormatMode)
  case Scalafix(check: Boolean)
  case Reload
  case Reboot
  case Stop
  case Cancel(id: RunId)
  case PreviewCompile(
      projects: List[ProjectName],
      platforms: histos.PlatformSelection = histos.PlatformSelection.All,
      scala: histos.ScalaSelection = histos.ScalaSelection.All,
  )
  case PreviewTest(
      projects: List[ProjectName],
      affected: AffectedChoice,
      mode: TestMode,
      patterns: List[SuitePattern],
      filter: TestFilter,
      platforms: histos.PlatformSelection = histos.PlatformSelection.All,
      scala: histos.ScalaSelection = histos.ScalaSelection.All,
  )
  case PreviewPublishLocal(tokens: List[histos.publish.PublishToken])
  case PreviewPublishSnapshots(tokens: List[String])
  case PreviewClean(projects: List[ProjectName], extent: histos.server.CleanExtent)
  case PreviewRun(
      id: TaskId,
      platform: Option[histos.PlatformSelection],
      main: Option[histos.MainClass] = None,
      scala: Option[histos.ScalaSelection] = None,
  )
  case PreviewPlugin(id: PluginTaskId)
  case Observe
  case New(name: String, choice: ScaffoldChoice, branch: Option[String], plugin: Boolean = false)
  case Init(
      choice: ScaffoldChoice,
      source: Option[ImportSource],
      branch: Option[String],
  )
  case Doctor(
      area: Option[DoctorScope],
      form: ReportForm,
      preflight: Option[histos.plugin.JobName],
      fix: histos.doctor.FixMode,
      detail: DoctorDetail,
      projects: List[ProjectName],
  )
  case Explain(id: String)
  case Deps(action: DepsAction)
  case Setup(
      from: Option[histos.supply.SetupSource],
      write: histos.supply.PolicyWrite,
      confirm: histos.supply.ZipxConfirm,
  )
  case Bump(part: histos.version.BumpPart, ships: List[histos.version.ShipName])
  case Help(words: List[String])
  case Completion(request: CompletionRequest)
  case Complete(query: CatalogQuery)

/** Why `histos fmt` arguments are not a format request. */
enum FmtUsage:
  case NoFiles
  case Flag(raw: String)
  case Absolute(raw: String)
  case BadPath(raw: String)

  def message: String = this match
    case NoFiles       => "fmt --file names at least one file"
    case Flag(raw)     => s"fmt does not take $raw\nhistos help fmt"
    case Absolute(raw) => s"fmt --file takes a path relative to the repository, not $raw"
    case BadPath(raw)  => s"'$raw' is not a path"
end FmtUsage

enum DepsAction:
  case Check
  case Update(yes: Boolean, security: Boolean)
  case Audit(report: Boolean)
  case Pr(security: Boolean, open: Boolean)
  case Alert
  case Snapshot(submit: Boolean)

enum CliParseError:
  case Help
  case UnknownCommand(token: String, near: List[String])
  case UnknownRoot(token: String)
  case MissingArgument
  case UnexpectedArguments
  case BadTaskId
  case BadPluginTask(error: PluginTaskError)
  case BadPlatform(error: PlatformError)
  case Selection(error: histos.SelectionError)
  case TextList(error: histos.TextListError)
  case MainClass(error: histos.MainClassError)
  case TaskPlatform(name: String)
  case TaskScala(name: String)
  case Retired(word: String, use: String)
  case Pattern(detail: String)
  case ProjectName(error: ProjectNameError)
  case SuitePattern(error: SuitePatternError)
  case TestTerm(error: TestTermError)
  case TagName(error: TagNameError)
  case RunId(error: TaskError)
  case Flag(error: FlagNameError)
  case Namespace(error: NamespaceError)
  case WatchCommand(detail: String)
  case PublishForm
  case Rejected
  case Fmt(usage: FmtUsage)
  case Lock(fault: histos.lock.PrecedenceFault)

  def message: String = this match
    case Help                        => histos.cli.Help.grouped
    case UnknownCommand(token, near) =>
      histos.cli.Help.unknown(token, if near.isEmpty then histos.cli.Help.names else near)
    case UnknownRoot(token)   => histos.cli.Help.unknown(token, histos.cli.Help.names)
    case MissingArgument      => "run needs one name"
    case UnexpectedArguments  => "unexpected arguments\nhistos help"
    case BadTaskId            => "a task id is not empty"
    case BadPluginTask(error) => error.message
    case BadPlatform(error)   => error.message
    case Selection(error)     => SelectionText.message(error)
    case TextList(error)      => SelectionText.text(error)
    case MainClass(error)     => error.message
    case TaskPlatform(name)   => s"run $name does not take a platform"
    case TaskScala(name)      => s"run $name does not take a Scala version"
    case Retired(word, use)   => s"$word was removed\nuse $use"
    case Pattern(detail)      => detail
    case ProjectName(error)   => error.message
    case SuitePattern(error)  => error.message
    case TestTerm(error)      => error.message
    case TagName(error)       => error.message
    case RunId(error)         => error.message
    case Flag(error)          => error.message
    case Namespace(error)     => error.message
    case WatchCommand(detail) => detail
    case PublishForm          =>
      "publish is check, local, snapshots, github, release, assets, promote, or drop"
    case Rejected    => "usage: histos help"
    case Fmt(usage)  => usage.message
    case Lock(fault) => fault.message

  def diagnose: histos.doctor.Diagnostic = this match
    case Help =>
      histos.doctor.Noted.error(
        "cli.help",
        "histos help",
        histos.cli.Help.grouped,
        histos.doctor.Noted.command("histos help"),
      )
    case UnknownCommand(token, near) =>
      val summary = if token.isEmpty then "unknown command" else s"unknown command '$token'"
      val explain = near match
        case Nil        => "histos help lists the commands.\nhistos help <command> prints one."
        case one :: Nil => s"did you mean $one?\nhistos help\nhistos help $one"
        case many       => s"did you mean ${many.mkString(" or ")}?\nhistos help"
      val fix = near.headOption match
        case Some(name) => histos.doctor.Noted.command(s"histos help $name")
        case None       => histos.doctor.Noted.command("histos help")
      histos.doctor.Noted.error("cli.unknown-command", summary, explain, fix)
    case UnknownRoot(token) =>
      histos.doctor.Noted.error(
        "cli.unknown-command",
        if token.isEmpty then "unknown command" else s"unknown command '$token'",
        histos.cli.Help.unknown(token, histos.cli.Help.names),
        histos.doctor.Noted.command("histos help"),
      )
    case Rejected =>
      histos.doctor.Noted.carry("cli.usage", message, "histos help lists the commands.", "histos help")
    case other =>
      histos.doctor.Noted.carry("cli.usage", other.message, other.message, "histos help")
end CliParseError

/** Heard text is already on the console. Held text is printed by finish. */
enum Playback:
  case Heard
  case Held

final case class Completed(
    exit: CliExit,
    out: String,
    err: String,
    playback: Playback,
)

object Cli:
  /** The version this process runs, as `histos version` prints it. The shim passes the toolchain it resolved in
    * `HISTOS_VERSION`, and the native client compares the server record with that same text, so a server and a command
    * under one `-SNAPSHOT` pin agree. Without it, the pin line. A pin that does not parse still fails.
    */
  def versionText(repo: Path): IO[LauncherError, String] =
    LauncherPin
      .read(repo)
      .flatMap: pin =>
        zio.System
          .env("HISTOS_VERSION")
          .orElseSucceed(None)
          .map:
            case Some(passed) if passed.trim.nonEmpty => passed.trim
            case _                                    => s"histos ${pin.version}"

  /** The pin file changes only when [[histos.publish.PinUpdate]] says so. A floating pointer is left. */
  private def refreshPin(repo: Path, form: PinForm, stable: Boolean): UIO[Completed] =
    LauncherPin
      .update(repo, form, stable)
      .foldZIO(
        error => ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held)),
        _ => ZIO.succeed(Completed(CliExit.Success, "", "", Playback.Heard)),
      )

  /** A missing file is no run version. A bad line fails. */
  private def versionOf(repo: Path): IO[LauncherError, Option[String]] =
    versionText(repo)
      .map(Some(_))
      .catchSome:
        case LauncherError.Absent(_) => ZIO.succeed(None)

  val usageText: String =
    "usage: histos (version | graph | verify | run <name> [--platform <jvm|js|native>] [--scala <2.13|3|version>] [--main <class>] | test [project ...] [--platform <jvm,js,native>] [--scala <2.13|3|version>] [--suite <json>] [--affected <json>] [--quick] [--only <patterns>] [--test <terms>] [--tag <names>] [--ignore-tag <names>] | coverage [--scala <2.13|3|version>] [--platform jvm] [--min-stmt <n>] [--min-branch <n>] [--min-stmt-file <n>] [--min-branch-file <n>] [--min-stmt-package <n>] [--min-branch-package <n>] [--exclude-class <regex>] [--exclude-file <regex>] [project ...] | affected [--base <sha|all>] | ~ <command> | compile [project ...] [--platform <jvm,js,native>] [--scala <2.13|3|version>] [--tests] | clean [project ...] [--full] | assembly <module> ... | publish check [--base <sha|all>] [token ...] | publish local [--base <sha|all>] [token ...] | publish snapshots [token ...] | publish github [token ...] | publish release [token ...] [--automatic] | publish assets [token ...] | publish promote <deployment> | publish drop <deployment> | observe | mcp | bsp | server | portal | reload | reboot | cancel <id> | new [--bare] [--yes] [--branch <name>] <name> | init [--bare] [--yes] [--from sbt|zipx] [--branch <name>] | cache path | cache list | cache clean [--dry-run] | cache promote --from <namespace> --to <namespace> | cache forget <namespace|module> | cache verify [module ...] | resolve [--update | --check | --refresh [module ...]] [--lock=offer|update|local|frozen] | workflow [--check | --update] | --explain <check-id> | doctor [project ...] [--area <area>] [--json] [--preflight <job>] [--verbose] [--fix] [--yes] | deps (check | update [--yes] [--security] | audit [--report] | pr [--security] [--open] | alert | snapshot [--submit]) | setup supply-chain [--from zipx] [--fix] [--yes] | preview compile [project ...] [--platform <jvm,js,native>] [--scala <2.13|3|version>] | preview test [project ...] [--platform <jvm,js,native>] [--scala <2.13|3|version>] [--suite <json>] [--affected <json>] [--quick] [--only <patterns>] [--test <terms>] [--tag <names>] [--ignore-tag <names>] | preview publish local [token ...] | preview publish snapshots [token ...] | preview clean [project ...] [--full] | preview run <name> [--platform <jvm|js|native>] [--scala <2.13|3|version>] [--main <class>] | completion [install] [zsh|bash])"

  def parse(args: List[String]): IO[CliParseError, Command] =
    Grammar.parse(args)

  def parseLine(args: List[String]): IO[CliParseError, InvocationLine] =
    Grammar.parseLine(args)

  def execute(
      args: List[String],
      repo: Path,
      apiJar: Path,
  ): URIO[Loader & Scope & ContentStore & Machine & Resolve & IvyRoot & Stdio, Completed] =
    val peeled = ColorFlag.peel(args)
    appearance(peeled.color, peeled.truecolor, peeled.log).flatMap { view =>
      given Appearance = view
      ZIO.whenDiscard(!peeled.args.headOption.contains("affected"))(Connection.ensure(repo).ignore) *>
        parseLine(peeled.args).foldZIO(
          {
            case CliParseError.UnknownRoot(_) =>
              Grammar
                .pluginLine(peeled.args)
                .foldZIO(
                  detail => ZIO.succeed(Completed(CliExit.Usage, "", FaultText.show(detail.diagnose), Playback.Held)),
                  (tokens, lock) =>
                    given LockChoice = LockChoice(lock)
                    contributed(tokens, repo, apiJar),
                )
            case detail =>
              ZIO.succeed(
                Completed(CliExit.Usage, "", FaultText.show(detail.diagnose), Playback.Held)
              )
          },
          line => perform(peeled.args, repo, apiJar, noted(peeled.log, line)),
        )
    }

  /** `new` and `init` write a project. They do not talk to the server. Full also loads the graph it just wrote. */
  private[histos] def fresh(
      parent: Path,
      apiJar: Path,
      name: Option[String],
      choice: ScaffoldChoice,
      source: Option[ImportSource],
      branch: Option[String],
      runner: ULayer[histos.supply.CommandRunner] = histos.supply.CommandRunner.attached,
      plugin: Boolean = false,
  ): URIO[Loader & ContentStore & Machine & Resolve & Stdio, Completed] =
    ZIO.environmentWithZIO[Machine & Stdio]: services =>
      val machine = services.get[Machine]
      val stdio   = services.get[Stdio]
      kindOf(stdio, choice).flatMap: kind =>
        System.envs
          .orElseSucceed(Map.empty)
          .flatMap: env =>
            System
              .env("HISTOS_VERSION")
              .orElseSucceed(None)
              .flatMap: raw =>
                val request = Provision.Request(kind, source, branch, askBranch(stdio, choice, branch), env, plugin)
                val written =
                  ZIO.fromEither(Skeleton.versionOf(raw)).mapError(ProvisionError.Files(_)).flatMap { version =>
                    name match
                      case Some(project) => Provision.create(parent, project, version, apiJar, machine, request)
                      case None          => Provision.init(parent, version, apiJar, machine, request)
                  }
                written
                  .provideSomeLayer[Loader & Resolve & Stdio](histos.supply.DoctorSurface.reads ++ runner)
                  .fold(
                    error => Completed(CliExit.Usage, "", error.message, Playback.Held),
                    report => Completed(CliExit.Success, report.out, "", Playback.Held),
                  )

  /** A prompt reads `Console` only when a person is there to answer. An unreadable answer is the default. */
  private[cli] def kindOf(stdio: Stdio, choice: ScaffoldChoice): UIO[ScaffoldKind] =
    choice match
      case ScaffoldChoice.Bare      => ZIO.succeed(ScaffoldKind.Bare)
      case ScaffoldChoice.Confirmed => ZIO.succeed(ScaffoldKind.Full)
      case ScaffoldChoice.Prompt    =>
        stdio match
          case Stdio(Attached.Terminal, Attached.Terminal) =>
            Console
              .readLine("Write CI, a lock, .gitignore, and ./histos? [Y/n] ")
              .orElseSucceed("")
              .map: answer =>
                answer.trim.toLowerCase match
                  case "n" | "no" | "bare" => ScaffoldKind.Bare
                  case _                   => ScaffoldKind.Full
          case _ => ZIO.succeed(ScaffoldKind.Full)

  private[cli] def askBranch(stdio: Stdio, choice: ScaffoldChoice, branch: Option[String]): UIO[String] =
    (branch, choice, stdio) match
      case (Some(name), _, _)                  => ZIO.succeed(name)
      case (None, ScaffoldChoice.Confirmed, _) =>
        ZIO.succeed(Provision.DefaultBranch)
      case (None, _, Stdio(Attached.Terminal, Attached.Terminal)) =>
        Console
          .readLine(s"CI branch [${Provision.DefaultBranch}]: ")
          .orElseSucceed("")
          .map(answer => if answer.trim.isEmpty then Provision.DefaultBranch else answer.trim)
      case (None, _, _) => ZIO.succeed(Provision.DefaultBranch)

  private[histos] def explain(raw: String): Completed =
    histos.doctor.ToolchainExplain.text(raw) match
      case Some(body) => Completed(CliExit.Success, body, "", Playback.Held)
      case None       =>
        Completed(
          CliExit.Usage,
          "",
          s"no explanation for '$raw'. Known checks: ${histos.doctor.ToolchainExplain.known}.",
          Playback.Held,
        )

  private def stamped: UIO[Long] =
    Clock.currentTime(java.util.concurrent.TimeUnit.MILLISECONDS)

  private[histos] def cover(
      repo: Path,
      apiJar: Path,
      machine: histos.jdk.Machine,
      asked: Command.Coverage,
      at: Long,
      lines: histos.coverage.CoverageLines = histos.coverage.CoverageLines(
        out = line => Console.printLine(line).ignore,
        err = line => Console.printLineError(line).ignore,
      ),
  )(using choice: LockChoice): URIO[Loader & Scope & ContentStore & Resolve, Completed] =
    choice.mode match
      case Some(mode) =>
        ZIO.succeed(held("", CallResult.Fault(BuildFault.Resolve(LockDisposition.refused(mode)))))
      case None =>
        coverMeasured(repo, apiJar, machine, asked, at, lines)

  private def coverMeasured(
      repo: Path,
      apiJar: Path,
      machine: histos.jdk.Machine,
      asked: Command.Coverage,
      at: Long,
      lines: histos.coverage.CoverageLines,
  ): URIO[Loader & Scope & ContentStore & Resolve, Completed] =
    ZIO
      .serviceWithZIO[Loader](_.load(repo, apiJar))
      .either
      .flatMap:
        case Left(error) =>
          ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held))
        case Right(loaded) =>
          histos.zinc.GraphCompile
            .jdk(machine)
            .either
            .flatMap:
              case Left(error) =>
                ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held))
              case Right(jdk) =>
                histos.toolchain.Runtimes
                  .read(machine, loaded.graph.runnerTools.nodePath)
                  .flatMap: runtimes =>
                    coverageArgs(loaded.graph, asked.floors, asked.excludes) match
                      case Left(error) =>
                        ZIO.succeed(Completed(CliExit.Usage, "", error.message, Playback.Held))
                      case Right(floors, excludes) =>
                        histos.coverage.Run
                          .execute(
                            histos.coverage.CoverageRequest(
                              repo,
                              loaded.graph,
                              asked.projects,
                              jdk,
                              runtimes,
                              floors,
                              excludes,
                              at,
                              asked.scala,
                            ),
                            lines,
                            Some(loaded.plugins),
                          )
                          .fold(
                            failure => Completed(coverageExit(failure), "", failure.message, Playback.Held),
                            {
                              case histos.coverage.CoverageResult.Met(text) =>
                                Completed(CliExit.Success, text, "", Playback.Held)
                              case histos.coverage.CoverageResult.Missed(text) =>
                                Completed(CliExit.Failed, text, "", Playback.Held)
                            },
                          )

  /** Build floors fill the flags this run omitted. Build excludes come first, then this run's regexes. */
  private[histos] def coverageArgs(
      graph: histos.ProjectGraph,
      floors: histos.CoverageFloors,
      excludes: histos.coverage.Excludes,
  ): Either[histos.coverage.CoverageError, (histos.CoverageFloors, histos.coverage.Excludes)] =
    val (chosen, raw) =
      graph.coverageRequest(floors, histos.CoverageExcludes(excludes.classlikes, excludes.files))
    histos.coverage.Excludes.check(raw.classlikes, raw.files).map(checked => (chosen, checked))

  private def coverageExit(failure: histos.coverage.CoverageFailure): CliExit =
    failure match
      case histos.coverage.CoverageFailure.Selected(_) => CliExit.Usage
      case histos.coverage.CoverageFailure.Resolved(_) | histos.coverage.CoverageFailure.Compiled(_) |
          histos.coverage.CoverageFailure.Test(_) | histos.coverage.CoverageFailure.Reported(_) |
          histos.coverage.CoverageFailure.Instrument(_) | histos.coverage.CoverageFailure.Io(_) =>
        CliExit.Failed

  /** Rewrite `.next` past the newest stable. The pin in `build.properties` stays. A formatting build then formats the
    * file.
    */
  private[histos] def bump(
      repo: Path,
      apiJar: Path,
      part: histos.version.BumpPart,
      ships: List[histos.version.ShipName],
  ): URIO[Loader & Scope & Resolve, Completed] =
    ZIO
      .serviceWithZIO[Loader](_.load(repo, apiJar))
      .foldZIO(
        error => ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held)),
        loaded =>
          rewrite(repo.resolve("histos.scala")): text =>
            histos.version.ShipBumpRun
              .run(
                loaded.graph,
                part,
                ships,
                text,
                module => histos.version.CoursierStables.list(module, loaded.graph.resolvers),
              )
              .flatMap: report =>
                ZIO
                  .foreach(report.source)(dress(repo, loaded.graph, _))
                  .map(formatted => report.copy(source = formatted)),
      )

  /** Read `source`, edit its text, and write the text the edit returns. A read and a write each name their fault. */
  private[cli] def rewrite(
      source: Path
  )(
      edit: String => ZIO[Resolve & Scope, histos.version.BumpFault, histos.version.ShipBumpRun.Report]
  ): URIO[Resolve & Scope, Completed] =
    val edited: ZIO[Resolve & Scope, IoFailure | histos.version.BumpFault, String] =
      for
        text   <- ZIO.attemptBlocking(Files.readString(source)).orElseFail(IoFailure(source, IoFault.Read))
        report <- edit(text)
        _      <- ZIO.foreachDiscard(report.source): next =>
          ZIO.attemptBlocking(Files.writeString(source, next)).orElseFail(IoFailure(source, IoFault.Write))
      yield report.text
    edited.fold(
      {
        case fault: IoFailure                => Completed(CliExit.Failed, "", fault.message, Playback.Held)
        case fault: histos.version.BumpFault => Completed(bumpExit(fault), "", fault.message, Playback.Held)
      },
      text => Completed(CliExit.Success, text, "", Playback.Held),
    )

  /** The build's formatter, when the build asked for one. The spliced text is already the rewrite. */
  private def dress(
      repo: Path,
      graph: histos.ProjectGraph,
      raw: String,
  ): ZIO[Resolve & Scope, histos.version.BumpFault, String] =
    graph.formatting match
      case histos.Formatting.Off         => ZIO.succeed(raw)
      case histos.Formatting.Scalafmt(_) =>
        histos.resolve.ResolutionService
          .open(repo, graph)
          .mapError(histos.version.BumpFault.Unresolved(_))
          .flatMap: service =>
            histos.format.FormatRun
              .text(repo, graph, Path.of("histos.scala"), raw)
              .provideSomeLayer(zio.ZLayer.succeed(service) ++ histos.format.Formatters.live)
              .mapError(histos.version.BumpFault.Formatted(_))

  private def bumpExit(fault: histos.version.BumpFault): CliExit =
    fault match
      case histos.version.BumpFault.MissingShip(_) => CliExit.Usage
      case histos.version.BumpFault.Unanswered(_) | histos.version.BumpFault.Rewrite(_) |
          histos.version.BumpFault.Formatted(_) | histos.version.BumpFault.Unresolved(_) =>
        CliExit.Failed

  private def doctor(
      repo: Path,
      apiJar: Path,
      asked: Command.Doctor,
      machine: histos.jdk.Machine,
  )(using Appearance): URIO[Loader & Scope & ContentStore & Resolve & Stdio, Completed] =
    val (fix, yes) = FixFlags(asked.fix)
    val area       = asked.area.map(_.token)
    val json       = asked.form == ReportForm.Json
    val verbose    = asked.detail == DoctorDetail.Verbose
    val preflight  = asked.preflight.map(_.value)
    val projects   = asked.projects
    doctorRun(repo, apiJar, area, json, preflight, fix, yes, verbose, projects, machine)

  private def doctorRun(
      repo: Path,
      apiJar: Path,
      area: Option[String],
      json: Boolean,
      preflight: Option[String],
      fix: Boolean,
      yes: Boolean,
      verbose: Boolean,
      projects: List[ProjectName],
      machine: histos.jdk.Machine,
  )(using appearance: Appearance): URIO[Loader & Scope & ContentStore & Resolve & Stdio, Completed] =
    ZIO
      .serviceWithZIO[Loader](_.load(repo, apiJar))
      .either
      .flatMap:
        case Left(error) =>
          ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held))
        case Right(loaded) =>
          histos.doctor.DoctorLaunch.modules(loaded.graph, projects) match
            case Left(error) =>
              ZIO.succeed(Completed(CliExit.Usage, "", FaultText.show(error.diagnose), Playback.Held))
            case Right(launch) =>
              histos.supply.DoctorSurface
                .run(
                  repo,
                  loaded.graph,
                  histos.supply.DoctorSurface.Request(area, json, preflight, fix, yes, launch, verbose),
                  machine,
                  appearance,
                )
                .provideSomeLayer[Stdio](histos.supply.DoctorSurface.reads ++ histos.supply.CommandRunner.attached)
                .map: (code, text) =>
                  val exit = if code == 0 then CliExit.Success else CliExit.Failed
                  Completed(exit, text, "", Playback.Held)

  private[histos] def deps(
      repo: Path,
      apiJar: Path,
      action: DepsAction,
  )(using Appearance): URIO[Loader & Scope & ContentStore & Resolve & Stdio, Completed] =
    ZIO
      .serviceWithZIO[Loader](_.load(repo, apiJar))
      .either
      .flatMap:
        case Left(error) =>
          ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held))
        case Right(loaded) => depsLoaded(repo, loaded.graph, action)

  private[cli] def depsLoaded(
      repo: Path,
      graph: histos.ProjectGraph,
      action: DepsAction,
  )(using appearance: Appearance): URIO[Scope & Resolve & Stdio, Completed] =
    val policy     = graph.supply
    val resolution = graph.resolution
    val net        = histos.supply.Net.live
    val remembered =
      resolution match
        case histos.Resolution.Lock  => ZIO.unit
        case histos.Resolution.Solve =>
          val path = histos.resolve.ResolutionService.reportPath(repo)
          ZIO.attemptBlocking(java.nio.file.Files.isRegularFile(path)).orDie.flatMap { present =>
            if present then ZIO.unit
            else Resolve.remember(repo, graph, histos.resolve.BuildResolvers(graph.resolvers))
          }
    val theme  = graph.theme.orElse(histos.theme.Theme.standard)
    val effect = action match
      case DepsAction.Check =>
        histos.supply.DepsSurface.check(repo, resolution, policy, net, theme, appearance)
      case DepsAction.Update(yes, security) =>
        updateChoice(yes, theme, appearance).flatMap: choice =>
          histos.supply.DepsSurface.update(repo, resolution, policy, net, security, theme, appearance, choice)
      case DepsAction.Audit(report) =>
        histos.supply.DepsSurface.audit(repo, resolution, report, net)
      case DepsAction.Pr(security, open) =>
        histos.supply.DepsSurface.pullRequest(repo, policy, net, security, open)
      case DepsAction.Alert =>
        histos.supply.DepsSurface.alert(repo, resolution, policy, net)
      case DepsAction.Snapshot(submit) =>
        histos.supply.DepsSurface.snapshot(repo, resolution, net, submit)
    remembered.either.flatMap {
      case Left(error) =>
        ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held))
      case Right(_) =>
        effect.provideSomeLayer[Stdio](histos.supply.GitRead.live).map { result =>
          val exit =
            if result.code == 0 then CliExit.Success
            else if result.code == 2 then CliExit.Usage
            else CliExit.Failed
          Completed(exit, result.text, "", Playback.Held)
        }
    }

  /** `--yes` writes every offer. A terminal asks. A pipe prints the report and writes nothing. */
  private def updateChoice(
      yes: Boolean,
      theme: histos.theme.Theme,
      appearance: Appearance,
  ): URIO[Stdio, histos.supply.UpdateChoice] =
    if yes then ZIO.succeed(histos.supply.UpdateChoice.ApplyAll)
    else
      ZIO.serviceWith[Stdio]: stdio =>
        if stdio.prompts then histos.supply.UpdateChoice.Ask(prompt(theme, appearance))
        else histos.supply.UpdateChoice.DeclineAll

  private def prompt(theme: histos.theme.Theme, appearance: Appearance)(offer: histos.supply.Offer): UIO[Boolean] =
    val text = Paint.paint(offer.painted, theme, appearance)
    (zio.Console.print(s"$text ? [y/N] ") *> zio.Console.readLine)
      .map(line => line.trim.equalsIgnoreCase("y") || line.trim.equalsIgnoreCase("yes"))
      .orElseSucceed(false)
      .withConsole(zio.Console.ConsoleLive)

  /** The surface reads the build and the zipx files and writes the build on the calling thread. */
  private[histos] def setup(
      repo: Path,
      from: Option[histos.supply.SetupSource],
      write: histos.supply.PolicyWrite,
      confirm: histos.supply.ZipxConfirm,
  ): UIO[Completed] =
    ZIO
      .attemptBlocking(histos.supply.SetupSurface.run(repo, from, write, confirm))
      .refineToOrDie[java.io.IOException]
      .fold(
        _ =>
          Completed(
            CliExit.Failed,
            "",
            s"setup supply-chain could not read or write a file under $repo",
            Playback.Held,
          ),
        (code, text) =>
          val exit = if code == 0 then CliExit.Success else if code == 2 then CliExit.Usage else CliExit.Failed
          Completed(exit, text, "", Playback.Held),
      )

  /** The process entry. A socket hit builds none of the compile services. Each miss provides only what that miss uses.
    * [[Main]] provides the live release feed, Coursier's resolve, and the probed standard streams.
    */
  private[histos] def launch(args: List[String], repo: Path): URIO[Scope & ReleaseFeed & Resolve & Stdio, Completed] =
    val peeled = ColorFlag.peel(args)
    appearance(peeled.color, peeled.truecolor, peeled.log).flatMap: view =>
      given Appearance = view
      if bootstrapCommand(peeled.args) then launchAt(peeled, repo, project = false)
      else
        ProjectRoot
          .require(repo)
          .foldZIO(
            error => ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held)),
            root => launchAt(peeled, root, project = true),
          )

  /** These commands operate before a project exists, without starting a project session. */
  private def bootstrapCommand(args: List[String]): Boolean =
    args.isEmpty || args.headOption.exists {
      case "new" | "init" | "help" | "--help" | "-h" | "completion" | "toolchain" | "update" => true
      case _                                                                                 => false
    }

  private def launchAt(
      peeled: Peeled,
      repo: Path,
      project: Boolean,
  )(using Appearance): URIO[Scope & ReleaseFeed & Resolve & Stdio, Completed] =
    System.property("os.name").orElseSucceed(None).flatMap {
      case Some(name) if Os.from(name) == Os.Windows =>
        ZIO.succeed(Completed(CliExit.Usage, "", HostSupport.refused, Playback.Held))
      case _ =>
        val prepare = UpgradeNotice
          .advice(repo)
          .flatMap(lag => ZIO.foreachDiscard(lag)(found => sayError(found.text))) *> Connection.ensure(repo).ignore
        ZIO.whenDiscard(project && !peeled.args.headOption.contains("affected"))(prepare) *>
          parseLine(peeled.args).foldZIO(
            {
              case CliParseError.UnknownRoot(_) =>
                Grammar
                  .pluginLine(peeled.args)
                  .foldZIO(
                    detail => ZIO.succeed(Completed(CliExit.Usage, "", FaultText.show(detail.diagnose), Playback.Held)),
                    (tokens, lock) =>
                      given LockChoice = LockChoice(lock)
                      inProcess(repo)((api, machine) => withLocal(machine)(contributed(tokens, repo, api))),
                  )
              case detail =>
                ZIO.succeed(Completed(CliExit.Usage, "", FaultText.show(detail.diagnose), Playback.Held))
            },
            line => route(peeled.args, repo, noted(peeled.log, line)),
          )
    }

  /** Ink from the flag, then `NO_COLOR`, then whether stdout is a terminal. Depth from the flag, else `COLORTERM`. */
  private def appearance(
      color: ColorChoice,
      truecolor: TruecolorChoice,
      log: CompileLog,
  ): URIO[Stdio, Appearance] =
    for
      stdio     <- ZIO.service[Stdio]
      noColor   <- System.env("NO_COLOR").orElseSucceed(None)
      colorTerm <- System.env("COLORTERM").orElseSucceed(None)
    yield Appearance(
      Paint.decide(color, stdio.output == Attached.Terminal, noColor),
      Paint.depth(truecolor, colorTerm),
      log,
    )

  /** `--verbose` is peeled before the grammar sees it. Doctor reads it here. */
  private def noted(log: CompileLog, line: InvocationLine): InvocationLine =
    line.copy(command = noted(log, line.command))

  private def noted(log: CompileLog, command: Command): Command =
    (log, command) match
      case (CompileLog.Phases, Command.Doctor(area, form, preflight, fix, _, projects)) =>
        Command.Doctor(area, form, preflight, fix, DoctorDetail.Verbose, projects)
      case _ => command

  private def perform(
      args: List[String],
      repo: Path,
      apiJar: Path,
      line: InvocationLine,
  )(using Appearance): URIO[Local, Completed] =
    given LockChoice = LockChoice(line.lock)
    commanded(args, repo, apiJar, line)

  private def commanded(
      args: List[String],
      repo: Path,
      apiJar: Path,
      line: InvocationLine,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    ApiClock
      .admit(repo)
      .flatMap:
        case ApiClock.Admit.Rebuild(_, commit) => repack(args, repo, apiJar, commit)
        case ApiClock.Admit.Warn(_)            => commandedBody(args, repo, apiJar, line)
        case ApiClock.Admit.Go                 => commandedBody(args, repo, apiJar, line)

  private def commandedBody(
      args: List[String],
      repo: Path,
      apiJar: Path,
      line: InvocationLine,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    line.command match
      case Command.Version =>
        versionText(repo).foldZIO(
          error => ZIO.succeed(held("", CallResult.Fault(BuildFault.Launcher(error)))),
          text =>
            ZIO.succeed(ApiClock.versionLines(text)).flatMap { shown =>
              attach(
                repo,
                Call.Version,
                ZIO.succeed(held(shown, CallResult.reported())),
              )
            },
        )
      case Command.Update(form, stable) =>
        refreshPin(repo, form, stable)
      case Command.ToolchainClient =>
        toolchainClient
      case Command.Graph                                   => graph(repo, apiJar)
      case Command.Run(id, platform, args, main, versions) =>
        run(repo, apiJar, id, platform, args, main, versions)
      case Command.Plugin(id, pluginArgs) =>
        plugin(repo, apiJar, id, pluginArgs)
      case Command.Test(projects, affected, mode, patterns, filter, platforms, versions) =>
        test(
          repo,
          apiJar,
          AffectedChoice.selection(projects, affected, platforms, versions),
          patterns,
          mode,
          filter,
        )
      case asked: Command.Coverage =>
        Operation.plainCall(asked) match
          case Right(call) => attach(repo, call, locally(repo, apiJar, call))
          case Left(error) => ZIO.succeed(Completed(CliExit.Usage, "", error.message, Playback.Held))
      case Command.Affected(base) =>
        val call = Call.Affected(base)
        attach(repo, call, locally(repo, apiJar, call))
      case Command.Watch(inner, _)                                 => watch(repo, apiJar, inner)
      case Command.Compile(projects, platforms, versions, sources) =>
        compile(repo, apiJar, projects, platforms, versions, sources)
      case Command.Clean(projects, extent) =>
        clean(repo, apiJar, projects, extent)
      case Command.Assembly(modules)          => assembly(repo, apiJar, modules)
      case Command.PublishCheck(tokens, base) =>
        publishCheck(repo, apiJar, tokens, base)
      case Command.PublishLocal(tokens, base) =>
        publishLocal(repo, apiJar, tokens, base)
      case Command.PublishWithdraw =>
        publishWithdraw(repo, apiJar)
      case Command.PublishSnapshots(tokens) =>
        publishSnapshots(repo, apiJar, tokens)
      case Command.PublishGithub(tokens) =>
        publishGithub(repo, apiJar, tokens)
      case Command.PublishRelease(automatic, tokens) =>
        publishRelease(repo, apiJar, automatic, tokens)
      case Command.PublishPromote(id) =>
        publishPromote(repo, apiJar, id)
      case Command.PublishDrop(id) =>
        publishDrop(repo, apiJar, id)
      case Command.PublishAssets(tokens) =>
        publishAssets(repo, apiJar, tokens)
      case Command.Mcp              => mcp(repo, apiJar)
      case Command.Bsp              => bsp(repo, apiJar)
      case Command.Server           => serve(repo, apiJar)
      case Command.Portal           => portal(repo)
      case Command.CachePath        => attach(repo, Call.CachePath, cachePath)
      case Command.CacheList        => attach(repo, Call.CacheList, cacheList)
      case Command.CacheClean(mode) =>
        attach(repo, Call.CacheClean(mode), cacheClean(mode))
      case Command.CachePromote(from, to) =>
        attach(repo, Call.CachePromote(from, to), cachePromote(from, to))
      case Command.CacheForget(target) =>
        val call = Call.CacheForget(target)
        attach(repo, call, locally(repo, apiJar, call))
      case Command.CacheVerify(projects) =>
        val call = Call.CacheVerify(projects)
        attach(repo, call, locally(repo, apiJar, call))
      case Command.Resolve(action)  => resolve(repo, apiJar, action)
      case Command.Workflow(action) =>
        attach(repo, Call.Workflow(action), workflowLocal(repo, apiJar, action))
      case Command.Verify(job) =>
        val call = Call.Verify(job)
        compileAttached(repo, call, locally(repo, apiJar, call))
      case Command.Fmt(targets, mode) =>
        val call = Call.Format(targets, mode)
        attach(repo, call, locally(repo, apiJar, call))
      case Command.Scalafix(check) =>
        val call = Call.Scalafix(check)
        attach(repo, call, locally(repo, apiJar, call))
      case Command.Reload                                        => reload(repo)
      case Command.Reboot                                        => reboot(repo)
      case Command.Stop                                          => stop(repo)
      case Command.Cancel(id)                                    => cancel(repo, id)
      case Command.PreviewCompile(projects, platforms, versions) =>
        val call = Call.PreviewCompile(projects, platforms, versions)
        attach(repo, call, locally(repo, apiJar, call))
      case Command.PreviewTest(projects, affected, mode, patterns, filter, platforms, versions) =>
        previewTest(repo, apiJar, projects, affected, mode, patterns, filter, platforms, versions)
      case Command.PreviewPublishLocal(tokens) =>
        previewPublishLocal(repo, apiJar, tokens)
      case Command.PreviewPublishSnapshots(tokens) =>
        previewPublishSnapshots(repo, apiJar, tokens)
      case Command.PreviewClean(projects, extent) =>
        previewClean(repo, apiJar, projects, extent)
      case Command.PreviewRun(id, platform, main, versions) =>
        previewRun(repo, apiJar, id.value, platform, main, versions)
      case Command.PreviewPlugin(id) =>
        previewRun(repo, apiJar, id.render, None, None)
      case Command.Observe =>
        attach(repo, Call.Observe, observe(repo))
      case Command.New(name, choice, branch, plugin) =>
        fresh(repo, apiJar, Some(name), choice, None, branch, plugin = plugin)
      case Command.Init(choice, source, branch) =>
        fresh(repo, apiJar, None, choice, source, branch)
      case asked: Command.Doctor =>
        Operation.plainCall(asked) match
          case Right(call) => attach(repo, call, locally(repo, apiJar, call))
          case Left(error) => ZIO.succeed(Completed(CliExit.Usage, "", error.message, Playback.Held))
      case Command.Bump(part, ships) =>
        val call = Call.Bump(BumpAsk(part, ships))
        attach(repo, call, locally(repo, apiJar, call))
      case Command.Explain(id) =>
        ZIO.succeed(explain(id))
      case Command.Deps(action) =>
        Operation.plainCall(Command.Deps(action)) match
          case Right(call) => attach(repo, call, locally(repo, apiJar, call))
          case Left(error) => ZIO.succeed(Completed(CliExit.Usage, "", error.message, Playback.Held))
      case asked: Command.Setup =>
        Operation.plainCall(asked) match
          case Right(call) => attach(repo, call, locally(repo, apiJar, call))
          case Left(error) => ZIO.succeed(Completed(CliExit.Usage, "", error.message, Playback.Held))
      case Command.Help(words) =>
        ZIO.succeed(answered(words))
      case Command.Completion(request) =>
        shellScript(request)
      case Command.Complete(query) =>
        namesFromServer(repo, query)

  private def answered(words: List[String]): Completed =
    Help.render(words) match
      case Right(text) => Completed(CliExit.Success, s"$text\n", "", Playback.Held)
      case Left(error) => Completed(CliExit.Usage, "", error.message, Playback.Held)

  private def shellScript(request: CompletionRequest): URIO[Any, Completed] =
    ShellChoice
      .live(request.shell)
      .foldZIO(
        fault => ZIO.succeed(Completed(CliExit.Usage, "", fault.message, Playback.Held)),
        kind =>
          request match
            case CompletionRequest.Show(_) =>
              ZIO.succeed(Completed(CliExit.Success, CompletionSurface.script(kind) + "\n", "", Playback.Held))
            case CompletionRequest.Install(_) =>
              System.property("user.home").orElseSucceed(None).flatMap {
                case Some(dir) if dir.nonEmpty =>
                  CompletionSurface
                    .write(Path.of(dir), kind)
                    .foldZIO(
                      failure => ZIO.succeed(Completed(CliExit.Failed, "", failure.message, Playback.Held)),
                      text => ZIO.succeed(Completed(CliExit.Success, text + "\n", "", Playback.Held)),
                    )
                case _ =>
                  ZIO.succeed(
                    Completed(CliExit.Failed, "", IoFailure(Path.of("user.home"), IoFault.Read).message, Playback.Held)
                  )
              },
      )

  /** Names from a server that is already listening. A missing record, another version, or any failure prints nothing
    * and does not start a server. Lines are already on stdout when the exchange succeeds.
    */
  private def namesFromServer(repo: Path, query: CatalogQuery): URIO[Stdio, Completed] =
    val quiet = ZIO.succeed(Completed(CliExit.Success, "", "", Playback.Held))
    versionOf(repo).foldZIO(
      _ => quiet,
      {
        case None       => quiet
        case Some(text) =>
          Attach.decide(repo, text).flatMap {
            case Decision.Open(socket) =>
              remote(repo, socket, Call.Catalog(query))(using Appearance.plain, LockChoice(None)).foldZIO(
                _ => quiet,
                _ => quiet,
              )
            case Decision.Absent | Decision.DifferentVersion(_) => quiet
          }
      },
    )

  /** Loopback rehearsal of the Central portal. Does not load the graph. */
  private def portal(repo: Path): URIO[Machine & Scope & Stdio, Completed] =
    ZIO.serviceWithZIO[Machine] { machine =>
      PortalServer.credentials(machine.env) match
        case Left(error) =>
          ZIO.succeed(Completed(CliExit.Failed, "", FaultText.show(error.diagnose), Playback.Held))
        case Right(secret) =>
          PortalServer
            .serve(repo.resolve(".histos").resolve("portal"), secret)
            .foldZIO(
              error => ZIO.succeed(Completed(CliExit.Failed, "", FaultText.show(error.diagnose), Playback.Held)),
              bound => say(bound.url) *> ZIO.never.as(Completed(CliExit.Success, bound.url, "", Playback.Heard)),
            )
    }

  /** Read the stored tally. Does not load the graph. */
  private def observe(repo: Path): UIO[Completed] =
    histos.report.Stored
      .read(repo)
      .foldZIO(
        error =>
          Console
            .printLineError(FaultText.show(error.diagnose))
            .ignore
            .as(
              Completed(CliExit.Failed, "", FaultText.show(error.diagnose), Playback.Heard)
            ),
        found =>
          Console
            .printLine(found.toJson)
            .ignore
            .as(
              Completed(CliExit.Success, found.toJson, "", Playback.Heard)
            ),
      )

  /** One `Call.Watch`. The server, or this process when no server is up, runs that call again after a source save.
    * `mcp`, `bsp`, `server`, `portal`, `observe`, `reboot`, and a nested watch are usage and do not start a transport.
    */
  private def watch(
      repo: Path,
      apiJar: Path,
      inner: Command,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    Operation.operation(inner) match
      case Left(error) =>
        ZIO.succeed(Completed(CliExit.Usage, "", FaultText.show(error.diagnose), Playback.Held))
      case Right(pending) =>
        Operation
          .seal(pending)
          .flatMap(sealedCall => retarget(repo, apiJar, inner, sealedCall))
          .flatMap: call =>
            attach(repo, Call.Watch(call, WatchPolicy.After), watchLocal(repo, apiJar, call, WatchPolicy.After))

  private def policyOf(args: List[String]): WatchPolicy =
    if args.headOption.contains("--restart") then WatchPolicy.Restart else WatchPolicy.After

  private def watchLocal(
      repo: Path,
      apiJar: Path,
      inner: Call,
      policy: WatchPolicy,
  )(using appearance: Appearance, choice: LockChoice): URIO[Local, Completed] =
    Ref
      .make(Completed(CliExit.Success, "", "", Playback.Held))
      .flatMap { result =>
        Ref.make(Show.start).flatMap { shown =>
          ZIO.environment[Stdio].flatMap { io =>
            val printing = new Say({
              case Message.Event(event) =>
                Show.follow(repo, shown, event, appearance, say, sayError, inner.attendance).provideEnvironment(io)
              case Message.Output(encoded) =>
                histos.server.RunBytes.decode(encoded) match
                  case Some(bytes) => histos.build.Build.write(bytes)
                  case None        => ZIO.unit
              case Message.Done(done) =>
                val finished = done match
                  case CallResult.Reported(_) =>
                    Completed(CliExit.from(done), "", "", Playback.Heard)
                  case CallResult.Fault(fault) =>
                    Completed(
                      CliExit.from(done),
                      "",
                      FaultText.show(fault.diagnose),
                      Playback.Held,
                    )
                result.set(finished)
              case _ => ZIO.unit
            })
            val roots = ZIO.serviceWithZIO[Loader](_.load(repo, apiJar)).either.map {
              case Left(_)       => Watching.definitions(repo)
              case Right(loaded) => Watching.watched(repo, inner, loaded.graph)
            }
            val loop = policy match
              case WatchPolicy.Restart =>
                Watching.beside(
                  printing,
                  operate(repo, apiJar, inner, printing),
                  roots,
                  changed =>
                    val compile = Watching.compileFor(inner)
                    Ref
                      .make(Option.empty[CallResult])
                      .flatMap: finished =>
                        operate(repo, apiJar, compile, printing.dropExitInto(finished)) *>
                          finished.get.zip(roots).map((found, watched) => Watching.restarts(found, changed, watched)),
                )
              case WatchPolicy.After =>
                Watching.session(repo, printing, operate(repo, apiJar, inner, printing.dropExit), roots)
            loop.foldZIO(
              error =>
                ZIO.succeed(
                  Completed(CliExit.Failed, "", error.message, Playback.Held)
                ),
              _ => result.get,
            )
          }
        }
      }

  /** The no-server path for one call. Watch uses [[operate]] and does not call `perform`. */
  private def locally(
      repo: Path,
      apiJar: Path,
      call: Call,
  )(using appearance: Appearance, choice: LockChoice): URIO[Local, Completed] =
    ZIO.environmentWithZIO[Machine & Stdio] { services =>
      val machine = services.get[Machine]
      Ref.make(Map.empty[RunId, Fiber[ServerError, Unit]]).flatMap { runs =>
        versionText(repo).orElseSucceed("").flatMap { shown =>
          Ref.make(Show.start).flatMap { frame =>
            val build =
              Build.here[Local](
                repo,
                apiJar,
                machine,
                runs,
                track = false,
                shown,
                adopted(repo, apiJar, _),
                cliEdges(repo, _),
                heard(repo, frame, _, call.attendance).provideEnvironment(services),
                histos.process.Terminal.Owned,
                call => CallerFacts.cli(call, choice.mode, services.get[Stdio].prompts),
              )
            build
              .perform(call)
              .runCollect
              .foldCauseZIO(
                cause =>
                  if cause.isInterruptedOnly then ZIO.succeed(Completed(CliExit.Failed, "", "", Playback.Heard))
                  else
                    cause.failureOrCause match
                      case Left(error) =>
                        ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held))
                      case Right(rest) => ZIO.failCause(rest),
                beats =>
                  val feeds = beats.map(Build.feed)
                  val done  = completed(repo, feeds)
                  if finished(feeds) then ZIO.succeed(done)
                  else sayError("the call did not finish").as(done),
              )
          }
        }
      }
    }

  /** A watch iteration. The say is the session, so this does not open a second stream. */
  private def operate(
      repo: Path,
      apiJar: Path,
      call: Call,
      say: Say,
  )(using choice: LockChoice): ZIO[Local, ServerError, Unit] =
    ZIO.serviceWithZIO[Machine] { machine =>
      Ref.make(Map.empty[RunId, Fiber[ServerError, Unit]]).flatMap { runs =>
        versionText(repo).orElseSucceed("").flatMap { shown =>
          adopted(repo, apiJar, call).flatMap { loaded =>
            val mode = loaded match
              case Right(Some(have)) => have.graph.resolution
              case _                 => histos.Resolution.Solve
            histos.resolve.ResolutionService
              .open(repo, mode)
              .mapError(ServerError.Resolve(_))
              .flatMap { report =>
                // This process is the session. The daemon desk is not in scope.
                ConsentDesk
                  .open(
                    repo,
                    ConsentDesk.strategy(ExecutionKind.Local, choice.mode),
                    ConsentDesk.command,
                    ConsentDesk.preparer(repo),
                    ConsentDesk.feed(say),
                  )
                  .flatMap: desk =>
                    val width = loaded match
                      case Right(Some(have)) => Parallelism.of(have.graph.parallelism).width
                      case _                 => Parallelism.default.width
                    val pool =
                      loaded match
                        case Right(Some(have)) => ZIO.succeed(have.plugins.pool)
                        case _                 => histos.schedule.Pool.make(width)
                    val ran = (relay: histos.process.RunRelay) =>
                      pool.flatMap: held =>
                        histos.zinc.CompileMemo.provide(
                          histos.zinc.Compilers.provide(width)(
                            Perform
                              .run(
                                repo,
                                apiJar,
                                loaded,
                                machine,
                                runs,
                                track = false,
                                shown,
                                call,
                                say,
                                cliEdges(repo, say),
                                desk,
                                relay,
                              )
                              .provideSomeLayer(
                                zio.ZLayer.succeed(report) ++ histos.format.Formatters.live ++ zio.ZLayer.succeed(held)
                              )
                          )
                        )
                    Build.relay(histos.process.Terminal.Owned, call)(ran)
              }
          }
        }
      }
    }

  private def adopted(
      repo: Path,
      apiJar: Path,
      call: Call,
  ): ZIO[Local, ServerError, Either[BuildFault, Option[LoadedBuild]]] =
    if !Perform.needsGraph(call) then ZIO.succeed(Right(None))
    else
      ZIO.serviceWithZIO[Loader](_.load(repo, apiJar)).either.map {
        case Left(error)  => Left(BuildFault.Load(error))
        case Right(build) => Right(Some(build))
      }

  private def cliEdges(repo: Path, say: Say): Perform.Edges[Local] =
    Perform.Edges(
      watch = (_, _, edge) =>
        Calls.finish(
          edge,
          CallResult.Fault(
            BuildFault.Rejected(Rejection.Watch(CliParseError.WatchCommand("watch does not nest").message))
          ),
        ),
      reload = ZIO.fail(ServerError.NoServer),
      reboot = _ =>
        bootCall(repo, Daemon.spawn).flatMap { socket =>
          say(Message.Event(BuildEvent.Out(socket.toString))) *> Calls.finish(say, CallResult.reported())
        },
      stop = Calls.finish(say, CallResult.reported()),
      bsp = Calls.finish(
        say,
        CallResult.Fault(BuildFault.Rejected(Rejection.Watch(CliParseError.Rejected.message))),
      ),
      compiled = ZIO.unit,
    )

  private[cli] def heard(
      repo: Path,
      shown: Ref[Show.Shown],
      beat: Beat,
      attendance: histos.server.Attendance = histos.server.Attendance.Quiet,
  )(using appearance: Appearance): URIO[Stdio, Unit] =
    beat match
      case Beat.Heard(event) =>
        Show.follow(repo, shown, event, appearance, say, sayError, attendance)
      case Beat.Bytes(data) =>
        histos.build.Build.write(data)
      case Beat.Finished(CallResult.Fault(fault)) =>
        val text = FaultText.show(fault.diagnose)
        if text.isEmpty then ZIO.unit else sayError(text)
      case Beat.Finished(_) => ZIO.unit

  /** No server, so nothing was printed yet. Finish prints this once. */
  private def held(out: String, result: CallResult): Completed =
    val err = result match
      case CallResult.Fault(fault)     => FaultText.show(fault.diagnose)
      case CallResult.Reported(report) => report.err.mkString("\n")
    Completed(CliExit.from(result), out, err, Playback.Held)

  private type Local = Loader & Scope & ContentStore & Machine & Resolve & IvyRoot & Stdio

  /** What a launch provides before a miss builds its services. */
  private type Launched = Scope & Resolve & Stdio

  private def graph(
      repo: Path,
      apiJar: Path,
  )(using Appearance, LockChoice): URIO[Loader & Scope & ContentStore & Resolve & Stdio, Completed] =
    attach(repo, Call.Graph, graphLocal(repo, apiJar))

  private def graphLocal(
      repo: Path,
      apiJar: Path,
  ): URIO[Loader & Scope & ContentStore & Resolve, Completed] =
    ZIO
      .serviceWithZIO[Loader](_.load(repo, apiJar))
      .either
      .map:
        case Left(err) =>
          held("", CallResult.Fault(BuildFault.Load(err)))
        case Right(loaded) =>
          held(
            GraphText.render(loaded.graph, loaded.plugins.links),
            CallResult.reported(),
          )

  private def run(
      repo: Path,
      apiJar: Path,
      id: TaskId,
      platform: Option[histos.PlatformSelection],
      args: List[String],
      main: Option[histos.MainClass],
      versions: Option[histos.ScalaSelection] = None,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val built =
      if id.builtIn then ZIO.succeed(Call.Task(id.value, PluginArgs.empty))
      else histos.process.Shells.capture.map(launch => Call.Run(id.value, platform, launch, args, main, versions))
    built.flatMap(call => attach(repo, call, locally(repo, apiJar, call)))

  private def compile(
      repo: Path,
      apiJar: Path,
      projects: List[ProjectName],
      platforms: histos.PlatformSelection,
      versions: histos.ScalaSelection = histos.ScalaSelection.All,
      sources: histos.CompileExtent = histos.CompileExtent.Main,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    compileAt(
      repo,
      projects,
      locally(repo, apiJar, Call.Compile(projects, platforms, versions, sources)),
      platforms,
      versions,
      sources,
    )

  /** `miss` is forced only when the socket is missing or dead, so a hit never builds [[compileServices]]. */
  private[histos] def compileAt[R](
      repo: Path,
      projects: List[ProjectName],
      miss: => URIO[R, Completed],
      platforms: histos.PlatformSelection = histos.PlatformSelection.All,
      versions: histos.ScalaSelection = histos.ScalaSelection.All,
      sources: histos.CompileExtent = histos.CompileExtent.Main,
  )(using Appearance, LockChoice): URIO[R & Stdio, Completed] =
    val call = Call.Compile(projects, platforms, versions, sources)
    LockDisposition.unapplied(call, summon[LockChoice].mode) match
      case Some(mode) =>
        ZIO.succeed(held("", CallResult.Fault(BuildFault.Resolve(LockDisposition.refused(mode)))))
      case None =>
        compileAttached(repo, call, miss)

  private def compileAttached[R](
      repo: Path,
      call: Call,
      miss: => URIO[R, Completed],
  )(using Appearance, LockChoice): URIO[R & Stdio, Completed] =
    pinned(repo, miss)(text =>
      Attach
        .decide(repo, text)
        .flatMap {
          case Decision.Open(socket) =>
            remote(repo, socket, call).foldZIO(
              {
                case ServerError.Unreachable(_) if !SessionClaim.boots(call) => miss
                case error                                                   => ZIO.succeed(stopped(error))
              },
              done => ZIO.succeed(done),
            )
          case Decision.DifferentVersion(socket) =>
            supplant(repo, socket, started(repo, call, miss))(next =>
              remote(repo, next, call).foldZIO(
                {
                  case ServerError.Unreachable(_) => started(repo, call, miss)
                  case error                      => ZIO.succeed(stopped(error))
                },
                ZIO.succeed,
              )
            )
          case Decision.Absent =>
            started(repo, call, miss)
        }
    )

  /** A batch command starts one server with `spawn` and attaches to it. The repo does not need a `./histos` script. */
  private def ensureServer(
      repo: Path,
      spawn: Path => IO[ServerError, Unit],
  ): UIO[Either[ServerError, Option[Path]]] =
    startServer(repo, spawn).either.map(_.map(Some(_)))

  private def startServer(repo: Path, spawn: Path => IO[ServerError, Unit]): IO[ServerError, Path] =
    val log = repo.resolve(".histos").resolve("server.log")
    histos.server.ServerStamp
      .note(repo)
      .flatMap: before =>
        watching(log):
          gated(repo)(
            won = spawn(repo) *> awaitServer(repo, before),
            lost = awaitServer(repo, before),
          )

  /** Print `compiling <file>` lines appended while `wait` runs. */
  private def watching[R, E, A](log: Path)(wait: ZIO[R, E, A]): ZIO[R, E, A] =
    BootNotice
      .mark(log)
      .flatMap: from =>
        BootNotice
          .follow(log, from)
          .fork
          .flatMap: relay =>
            wait.ensuring(relay.interrupt)

  /** One command holds the gate across a stop and the start that follows it. */
  private def gated[R](repo: Path)(
      won: ZIO[R, ServerError, Path],
      lost: ZIO[R, ServerError, Path],
  ): ZIO[R, ServerError, Path] =
    val home = repo.resolve(".histos")
    val gate = home.resolve("server.starting")
    ZIO.acquireReleaseWith(
      ZIO
        .attemptBlocking {
          Files.createDirectories(home)
          java.nio.channels.FileChannel.open(
            gate,
            java.nio.file.StandardOpenOption.CREATE,
            java.nio.file.StandardOpenOption.WRITE,
          )
        }
        .mapError(_ => ServerError.Io(ServerIo.Bind(gate)))
    )(channel => ZIO.attemptBlocking(channel.close()).ignore) { channel =>
      ZIO
        .attemptBlocking(Option(channel.tryLock()))
        .mapError(_ => ServerError.Io(ServerIo.Bind(gate)))
        .flatMap {
          case None    => lost
          case Some(_) => won
        }
    }

  /** Stop the server at `socket`, then start this command's. The lock covers both, so the record is never the previous
    * process's.
    */
  private def bringUp(repo: Path, socket: Path): IO[ServerError, Path] =
    val log = repo.resolve(".histos").resolve("server.log")
    histos.server.ServerStamp.note(repo).flatMap { before =>
      watching(log) {
        gated(repo)(
          won = histos.server.Attach.stop(repo, socket) *> Daemon.spawn(repo) *> awaitServer(repo, before),
          lost = awaitServer(repo, before).flatMap { fresh =>
            versionOf(repo).orElseSucceed(None).flatMap {
              case None       => ZIO.succeed(fresh)
              case Some(text) =>
                histos.server.Record.read(repo).flatMap {
                  case Some(written) if written.version == text => ZIO.succeed(written.socket)
                  case Some(written) => ZIO.fail(ApiClock.restart(socket, text, written.version))
                  case None          => ZIO.fail(ServerError.Unreachable(socket))
                }
            }
          },
        )
      }
    }

  /** A record written at or before `before` is the previous server. The socket can accept before the new file lands. */
  private def awaitServer(
      repo: Path,
      before: Option[java.nio.file.attribute.FileTime],
  ): IO[ServerError, Path] =
    val attempts                               = 1200
    def poll(left: Int): IO[ServerError, Path] =
      histos.server.ServerStamp
        .note(repo)
        .flatMap: now =>
          if histos.server.ServerStamp.writtenAfter(before, now) then
            histos.server.Record.read(repo).flatMap {
              case Some(written)     => ZIO.succeed(written.socket)
              case None if left <= 0 =>
                histos.server.SocketPath.at(repo).flatMap(socket => ZIO.fail(ServerError.Unreachable(socket)))
              case None => ZIO.sleep(50.millis) *> poll(left - 1)
            }
          else if left <= 0 then
            histos.server.SocketPath.at(repo).flatMap(socket => ZIO.fail(ServerError.Unreachable(socket)))
          else ZIO.sleep(50.millis) *> poll(left - 1)
    poll(attempts)

  private def stopped(error: ServerError): Completed =
    Completed(CliExit.Failed, "", error.message, Playback.Held)

  /** Start one server and attach to it. `miss` runs only when this command could not record a socket. */
  private def started[R](
      repo: Path,
      call: Call,
      miss: => URIO[R, Completed],
  )(using Appearance, LockChoice): URIO[R & Stdio, Completed] =
    ensureServer(repo, Daemon.spawn).flatMap {
      case Left(error)                             => ZIO.succeed(stopped(error))
      case Right(None) if SessionClaim.boots(call) =>
        ZIO.succeed(stopped(ServerError.NoServer))
      case Right(None)         => miss
      case Right(Some(socket)) =>
        remote(repo, socket, call).foldZIO(
          error => ZIO.succeed(stopped(error)),
          done => ZIO.succeed(done),
        )
    }

  /** Stop the recorded server, then run `use` on the one this command starts. `fallback` runs when the version is
    * unknown.
    */
  private def supplant[R](
      repo: Path,
      socket: Path,
      fallback: => URIO[R, Completed],
  )(use: Path => URIO[R, Completed]): URIO[R & Stdio, Completed] =
    versionOf(repo).orElseSucceed(None).flatMap {
      case None       => fallback
      case Some(text) =>
        histos.server.Record.read(repo).flatMap { stored =>
          val was  = stored.map(_.version).getOrElse(text)
          val line = ApiClock.stopText(was, socket.toString)
          sayError(line) *>
            bringUp(repo, socket).foldZIO(
              error => ZIO.succeed(stopped(error)),
              next => use(next),
            )
        }
    }

  /** Stop a running server, then start this command's. No server is the cold start. */
  private def stop(repo: Path)(using Appearance): URIO[Stdio, Completed] =
    val quiet = ZIO.succeed(Completed(CliExit.Success, "", "", Playback.Held))
    pinned(repo, quiet)(text =>
      Attach.decide(repo, text).flatMap {
        case Decision.Absent       => quiet
        case Decision.Open(socket) =>
          halt(repo, socket, text)
        case Decision.DifferentVersion(socket) =>
          halt(repo, socket, text)
      }
    )

  private def halt(repo: Path, socket: Path, text: String)(using Appearance): URIO[Stdio, Completed] =
    histos.server.Record.read(repo).flatMap { stored =>
      val was  = stored.map(_.version).getOrElse(text)
      val line = ApiClock.stopText(was, socket.toString)
      sayError(line) *>
        histos.server.Attach
          .stop(repo, socket)
          .foldZIO(
            error => ZIO.succeed(stopped(error)),
            _ => ZIO.succeed(Completed(CliExit.Success, "", "", Playback.Held)),
          )
    }

  /** Only the local path loads. A matching server already holds the graph. */
  private def loaded[R](repo: Path, apiJar: Path)(
      use: histos.load.LoadedBuild => URIO[R, Completed]
  ): URIO[R & Loader & Scope & ContentStore & Resolve, Completed] =
    ZIO
      .serviceWithZIO[Loader](_.load(repo, apiJar))
      .foldZIO(
        error => ZIO.succeed(held("", CallResult.Fault(BuildFault.Load(error)))),
        use,
      )

  private def previewTest(
      repo: Path,
      apiJar: Path,
      projects: List[ProjectName],
      affected: AffectedChoice,
      mode: TestMode,
      patterns: List[SuitePattern],
      filter: TestFilter,
      platforms: histos.PlatformSelection,
      versions: histos.ScalaSelection = histos.ScalaSelection.All,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call =
      Call.PreviewTest(AffectedChoice.selection(projects, affected, platforms, versions), patterns, mode, filter)
    attach(repo, call, locally(repo, apiJar, call))

  private def previewPublishLocal(
      repo: Path,
      apiJar: Path,
      tokens: List[histos.publish.PublishToken],
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call  = Call.PreviewPublishLocal(tokens)
    val named = tokens.map(_.value)
    ZIO.serviceWithZIO[Machine]: machine =>
      attach(
        repo,
        call,
        loaded(repo, apiJar)(build => previewLocalPlan(repo, build, named, machine.env)),
      )

  private def previewPublishSnapshots(
      repo: Path,
      apiJar: Path,
      tokens: List[String],
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.PreviewPublishSnapshots(tokens)
    ZIO.serviceWithZIO[Machine]: machine =>
      attach(
        repo,
        call,
        loaded(repo, apiJar)(build => previewSnapshotPlan(repo, build, tokens, machine.env)),
      )

  private def previewLocalPlan(
      repo: Path,
      loaded: histos.load.LoadedBuild,
      tokens: List[String],
      env: Map[String, String],
  ): UIO[Completed] =
    Plan
      .publishLocal(repo, loaded.graph, tokens, env)
      .fold(
        error => held("", CallResult.Fault(BuildFault.Preview(Plan.failure(error)))),
        plan => held(Plan.renderPublish(plan), CallResult.reported()),
      )

  private def previewSnapshotPlan(
      repo: Path,
      loaded: histos.load.LoadedBuild,
      tokens: List[String],
      env: Map[String, String],
  ): UIO[Completed] =
    Plan
      .publishSnapshots(repo, loaded.graph, tokens, env)
      .fold(
        error => held("", CallResult.Fault(BuildFault.Preview(Plan.failure(error)))),
        plan => held(Plan.renderPublish(plan), CallResult.reported()),
      )

  /** Empty names skip the graph. Nothing is deleted. */
  private def previewClean(
      repo: Path,
      apiJar: Path,
      projects: List[ProjectName],
      extent: histos.server.CleanExtent,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.PreviewClean(projects, extent)
    extent match
      case histos.server.CleanExtent.Full =>
        attach(repo, call, previewCleanFullLocal(repo))
      case histos.server.CleanExtent.Products =>
        attach(
          repo,
          call,
          if projects.isEmpty then previewCleanAll(repo)
          else loaded(repo, apiJar)(previewCleanLocal(repo, _, projects)),
        )

  private def previewCleanAll(repo: Path): UIO[Completed] =
    val plan = Plan.cleanAll(repo)
    ZIO.succeed(held(Plan.renderClean(repo, plan), CallResult.reported()))

  private def previewCleanLocal(
      repo: Path,
      loaded: histos.load.LoadedBuild,
      projects: List[ProjectName],
  ): UIO[Completed] =
    Plan
      .clean(repo, loaded.graph, projects)
      .fold(
        error => held("", CallResult.Fault(BuildFault.Preview(Plan.failure(error)))),
        plan => held(Plan.renderClean(repo, plan), CallResult.reported()),
      )

  private def previewCleanFullLocal(repo: Path): UIO[Completed] =
    val plan = Plan.cleanFull(repo)
    ZIO.succeed(held(Plan.renderClean(repo, plan), CallResult.reported()))

  private def previewRun(
      repo: Path,
      apiJar: Path,
      id: String,
      platform: Option[histos.PlatformSelection],
      main: Option[histos.MainClass],
      versions: Option[histos.ScalaSelection] = None,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    attach(
      repo,
      Call.PreviewRun(id, platform, main, versions),
      locally(repo, apiJar, Call.PreviewRun(id, platform, main, versions)),
    )

  private def previewRunLocal(
      loaded: histos.load.LoadedBuild,
      id: String,
      platform: Option[Platform],
  ): UIO[Completed] =
    ZIO.succeed:
      Plan.run(loaded.graph, id, platform) match
        case Left(error) =>
          held("", CallResult.Fault(BuildFault.Preview(Plan.failure(error))))
        case Right(plan) =>
          held(Plan.renderRun(plan), CallResult.reported())

  private def assembly(
      repo: Path,
      apiJar: Path,
      modules: List[String],
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.Assembly(modules)
    attach(repo, call, locally(repo, apiJar, call))

  /** Diagnostics are already on the console. A compile failure keeps the one-line summary here.
    */
  private[histos] def compileFailure(error: GraphCompileError): String =
    compileReport(error)

  private def compileReport(error: GraphCompileError): String =
    error match
      case GraphCompileError.Failed(module, version, _, _) =>
        s"'${module.value}' ${version.value} failed to compile"
      case GraphCompileError.Cells(errors) =>
        val count = errors.size
        if count == 1 then "1 cell failed to compile"
        else s"$count cells failed to compile"
      case other => other.message

  private def publishCheck(
      repo: Path,
      apiJar: Path,
      tokens: List[histos.publish.PublishToken],
      base: Option[String],
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    DiffBase
      .resolve(repo, base)
      .flatMap(resolved => proofScope(repo, apiJar, resolved.refName))
      .flatMap: scope =>
        val call = Call.PublishCheck(tokens, ProofAsk.Scope(scope))
        attach(repo, call, locally(repo, apiJar, call))

  private def publishLocal(
      repo: Path,
      apiJar: Path,
      tokens: List[histos.publish.PublishToken],
      base: Option[String],
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    proofScope(repo, apiJar, base).flatMap: scope =>
      val call = Call.PublishLocal(tokens, ProofAsk.Scope(scope))
      attach(repo, call, locally(repo, apiJar, call))

  private def publishWithdraw(repo: Path, apiJar: Path)(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.PublishWithdraw
    attach(repo, call, locally(repo, apiJar, call))

  private def publishSnapshots(
      repo: Path,
      apiJar: Path,
      tokens: List[String],
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.PublishSnapshots(tokens)
    attach(repo, call, locally(repo, apiJar, call))

  private def publishGithub(
      repo: Path,
      apiJar: Path,
      tokens: List[String],
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.PublishGithub(tokens)
    attach(repo, call, locally(repo, apiJar, call))

  private def publishRelease(
      repo: Path,
      apiJar: Path,
      automatic: Boolean,
      tokens: List[String],
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.PublishRelease(tokens, automatic)
    attach(repo, call, locally(repo, apiJar, call))

  private def publishPromote(
      repo: Path,
      apiJar: Path,
      id: histos.central.DeploymentId,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.PublishPromote(id)
    attach(repo, call, locally(repo, apiJar, call))

  private def publishDrop(
      repo: Path,
      apiJar: Path,
      id: histos.central.DeploymentId,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.PublishDrop(id)
    attach(repo, call, locally(repo, apiJar, call))

  private def publishAssets(
      repo: Path,
      apiJar: Path,
      tokens: List[String],
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.PublishAssets(tokens)
    attach(repo, call, locally(repo, apiJar, call))

  /** Compile the selected cells, then one subprocess per cell. `no tests` is success and is not a passing suite.
    */
  private def test(
      repo: Path,
      apiJar: Path,
      selection: histos.TestSelection,
      patterns: List[SuitePattern],
      mode: TestMode,
      filter: TestFilter,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.Test(selection, patterns, mode, filter)
    attach(repo, call, locally(repo, apiJar, call))

  /** Pack this checkout and run the command again on the jar that pack prints. The pack runs in this process. The
    * command runs in the next one, with `HISTOS_PIN` set to the id the pack printed, so this jar does not run it.
    */
  private def repack(
      args: List[String],
      repo: Path,
      apiJar: Path,
      commit: String,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    (histos.publish.PublishToken.from("histos") match
      case Left(_)      => ZIO.dieMessage("the histos publish token is one word")
      case Right(found) =>
        locally(repo, apiJar, Call.PublishLocal(List(found), ProofAsk.all)).flatMap: packed =>
          val pin = packed.out.linesIterator.map(histos.ToolchainSkew.pin).collectFirst { case Some(id) => id }
          (packed.exit, pin) match
            case (CliExit.Success, Some(id)) =>
              sayError(s"packed $commit. running $id") *> relaunch(args, repo, id)
            case _ => ZIO.succeed(packed)
    )

  /** Replace this process with `./histos` in `repo`, pinned to `id`. That shim execs the toolchain jar. The child's
    * status is this command's status. A command that could not start keeps the failure here.
    */
  private def relaunch(args: List[String], repo: Path, id: String): URIO[Stdio, Completed] =
    val failed = held("", CallResult.Fault(BuildFault.Io(IoFailure(repo, IoFault.Stat))))
    ZIO.scoped:
      ZIO
        .acquireRelease(
          ZIO
            .attemptBlocking:
              val command = java.util.ArrayList[String]()
              command.add("./histos")
              args.foreach(command.add)
              val process = new ProcessBuilder(command).directory(repo.toFile).inheritIO()
              process.environment().put("HISTOS_PIN", id)
              process.start()
            .mapError(_ => failed)
        )(started => ZIO.attemptBlocking(started.destroyForcibly()).ignore)
        .flatMap: started =>
          ZIO
            .attemptBlockingInterrupt(started.waitFor())
            .mapError(_ => failed)
            .map: status =>
              Completed(if status == 0 then CliExit.Success else CliExit.Failed, "", "", Playback.Heard)
        .merge

  private def say(text: String): URIO[Stdio, Unit] =
    Console.printLine(text).orElseSucceed(())

  private def sayError(text: String): URIO[Stdio, Unit] =
    Console.printLineError(text).orElseSucceed(())

  private def cachePath: URIO[ContentStore, Completed] =
    ZIO.serviceWith[ContentStore](store => held(store.root.toString, CallResult.reported()))

  private def cacheList: URIO[ContentStore, Completed] =
    ZIO
      .serviceWithZIO[ContentStore](_.list)
      .mapBoth(
        err => held("", CallResult.Fault(BuildFault.Cache(err))),
        entries =>
          val text =
            if entries.isEmpty then ""
            else
              entries
                .map(entry => s"${entry.digest.value} ${entry.bytes}")
                .mkString("\n")
          held(text, CallResult.reported()),
      )
      .merge

  private def cacheClean(mode: CacheCleanMode): URIO[ContentStore, Completed] =
    ZIO
      .serviceWithZIO[ContentStore]: store =>
        Clock.instant.flatMap(now => store.clean(now, ContentStore.Retention, mode))
      .mapBoth(
        err => held("", CallResult.Fault(BuildFault.Cache(err))),
        entries =>
          val verb = mode match
            case CacheCleanMode.DryRun => "would remove"
            case CacheCleanMode.Remove => "removed"
          val text =
            if entries.isEmpty then s"$verb nothing"
            else
              entries
                .map(entry => s"$verb ${entry.digest.value}")
                .mkString("\n")
          held(text, CallResult.reported()),
      )
      .merge

  /** The remote URI is configuration. HTTP copies the index. gRPC has no list, so promote names that limit. */
  private def cachePromote(from: CacheNamespace, to: CacheNamespace): UIO[Completed] =
    ZIO
      .scoped(CacheConfig.processEnv.flatMap(env => CacheConfig.promote(env, from, to)))
      .fold(
        error => held("", CallResult.Fault(BuildFault.Remote(error))),
        _ => held("", CallResult.reported()),
      )

  /** Adopt the graph for generated ownership; load-failure recovery cleans ordinary products only. A live server still
    * holds the compile permit.
    */
  private def clean(
      repo: Path,
      apiJar: Path,
      projects: List[ProjectName],
      extent: histos.server.CleanExtent,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.Clean(projects, extent)
    extent match
      case histos.server.CleanExtent.Full =>
        attach(repo, call, cleanLoaded(repo, apiJar)(build => cleanFullLocal(repo, Some(build)))(cleanFullLocal(repo)))
      case histos.server.CleanExtent.Products =>
        attach(
          repo,
          call,
          if projects.isEmpty then cleanLoaded(repo, apiJar)(cleanNamed(repo, _, Nil))(cleanLocal(repo))
          else loaded(repo, apiJar)(cleanNamed(repo, _, projects)),
        )

  /** Recovery without a graph deletes ordinary products only, never generated aliases or storage. */
  private[histos] def cleanLoaded[R](repo: Path, apiJar: Path)(
      use: histos.load.LoadedBuild => URIO[R, Completed]
  )(fallback: => URIO[R, Completed]): URIO[R & Loader & Scope & ContentStore & Resolve, Completed] =
    ZIO.serviceWithZIO[Loader](_.load(repo, apiJar)).foldZIO(_ => fallback, use)

  private[histos] def cleanLocal(repo: Path): UIO[Completed] =
    histos.clean.Products
      .wipe(repo)
      .fold(
        error => held("", CallResult.Fault(BuildFault.Io(error))),
        _ => held(histos.clean.Products.line(Nil), CallResult.reported()),
      )

  private[histos] def cleanNamed(
      repo: Path,
      build: histos.load.LoadedBuild,
      projects: List[ProjectName],
  ): UIO[Completed] =
    histos.server.Calls
      .cleanProducts(repo, build.graph, build.plugins, projects)
      .fold(
        error => held("", CallResult.Fault(error)),
        names => held(histos.clean.Products.line(names), CallResult.reported()),
      )

  /** Products go first. A store failure is exit 3 and does not claim success.
    */
  private[histos] def cleanFullLocal(
      repo: Path,
      build: Option[histos.load.LoadedBuild] = None,
  ): URIO[ContentStore, Completed] =
    val removed = build match
      case Some(build) => histos.server.Calls.cleanProducts(repo, build.graph, build.plugins, Nil).unit
      case None        => histos.clean.Products.wipe(repo).mapError(BuildFault.Io(_))
    removed.foldZIO(
      error => ZIO.succeed(held("", CallResult.Fault(error))),
      _ =>
        ZIO
          .serviceWithZIO[ContentStore]: store =>
            Clock.instant.flatMap(now => store.forget(histos.cache.CacheProject.of(repo), now))
          .fold(
            error => held("", CallResult.Fault(BuildFault.Cache(error))),
            entries => held(histos.clean.Products.forgotten(entries), CallResult.reported()),
          ),
    )

  private def resolve(
      repo: Path,
      apiJar: Path,
      action: ResolveAction,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    attach(
      repo,
      Call.Resolve(action),
      resolveLocal(repo, apiJar, action),
    )

  /** The daemon is absent on this path, so this process is the session. Not a second coordinator beside one. */
  private def resolveLocal(
      repo: Path,
      apiJar: Path,
      action: ResolveAction,
  )(using choice: LockChoice): URIO[Local, Completed] =
    ZIO.serviceWithZIO[Machine]: machine =>
      zio.System.envs
        .orElseSucceed(Map.empty)
        .flatMap: env =>
          ConsentDesk
            .open(
              repo,
              ConsentDesk.strategy(CallerFacts.execution(env), choice.mode),
              ConsentDesk.command,
              ConsentDesk.preparer(repo),
              _ => ZIO.unit,
            )
            .flatMap: desk =>
              Calls
                .resolveWork(repo, apiJar, action, machine.native, desk, None, choice.mode)
                .fold(
                  {
                    case error: LoadError =>
                      held("", CallResult.Fault(BuildFault.Load(error)))
                    case error: ResolveError =>
                      held("", CallResult.Fault(BuildFault.Resolve(error)))
                  },
                  text => held(text, CallResult.reported()),
                )

  private[histos] def affected(
      repo: Path,
      apiJar: Path,
      base: Option[String],
  ): URIO[Loader & Scope & ContentStore & Resolve, Completed] =
    def report(text: String): Completed = Completed(CliExit.Success, s"$text\n", "", Playback.Held)
    DiffBase
      .resolve(repo, base)
      .flatMap: resolved =>
        ZIO
          .foreach(resolved.refName)(ref => changed(repo, ref).option)
          .map(_.flatten)
          .flatMap:
            case None        => ZIO.succeed(report("""["all"]"""))
            case Some(Nil)   => ZIO.succeed(report("[]"))
            case Some(paths) =>
              ZIO
                .serviceWithZIO[Loader](_.load(repo, apiJar))
                .fold(
                  error => Completed(CliExit.Failed, "", error.message, Playback.Held),
                  loaded => report(Affected.encode(Affected.decide(loaded.graph, paths))),
                )

  /** Why `git diff` named no files. `affected` then selects the whole suite. */
  private[histos] enum DiffFault:
    case Start
    case Read
    case Status(code: Int)

    def message: String = this match
      case Start        => "could not start git diff"
      case Read         => "could not read git diff"
      case Status(code) => s"git diff exited with status $code"
  end DiffFault

  /** The files `git diff --name-only <base>...HEAD` names in `repo`. */
  private[histos] def changed(repo: Path, base: String): IO[DiffFault, List[String]] =
    for
      running <- ZIO
        .attemptBlocking(
          ProcessBuilder("git", "diff", "--name-only", "--no-ext-diff", "--end-of-options", s"$base...HEAD", "--")
            .directory(repo.toFile)
            .redirectError(ProcessBuilder.Redirect.DISCARD)
            .start()
        )
        .refineToOrDie[java.io.IOException]
        .orElseFail(DiffFault.Start)
      exit <- ZIO
        .attemptBlocking:
          val text = String(running.getInputStream.readAllBytes, java.nio.charset.StandardCharsets.UTF_8)
          (running.waitFor(), text)
        .refineToOrDie[java.io.IOException]
        .orElseFail(DiffFault.Read)
      names <- exit match
        case (0, text)   => ZIO.succeed(text.split('\n').toList.filter(_.nonEmpty))
        case (status, _) => ZIO.fail(DiffFault.Status(status))
    yield names

  /** No base and `--base all` compare every published JVM member. A diff is resolved here. The engine does not run git.
    */
  private[histos] def proofScope(
      repo: Path,
      apiJar: Path,
      base: Option[String],
  ): URIO[Loader & Scope & ContentStore & Resolve, histos.publish.ProofScope] =
    base match
      case None | Some("all") => ZIO.succeed(histos.publish.ProofScope.All)
      case Some(sha)          =>
        proofScopeRequired(repo, apiJar, sha).orElseSucceed(histos.publish.ProofScope.All)

  /** MCP uses this strict form. A scoping failure must not broaden a publish. */
  private[histos] def proofScopeRequired(
      repo: Path,
      apiJar: Path,
      base: String,
  ): ZIO[Loader & Scope & ContentStore & Resolve, DiffFault | LoadError, histos.publish.ProofScope] =
    if base == "all" then ZIO.succeed(histos.publish.ProofScope.All)
    else
      ZIO
        .serviceWithZIO[Loader](_.load(repo, apiJar))
        .flatMap(loaded => proofScopeFor(repo, loaded.graph, base))

  private[cli] def proofScopeFor(
      repo: Path,
      graph: histos.ProjectGraph,
      base: String,
  ): IO[DiffFault, histos.publish.ProofScope] =
    changed(repo, base).map: paths =>
      Affected.decide(graph, paths) match
        case Affected.Selection.Everything     => histos.publish.ProofScope.All
        case Affected.Selection.Modules(names) => histos.publish.ProofScope.Selected(names.toSet)

  /** A sealed publish call carries `All`. Replace it when this command named a base. */
  private def retarget(
      repo: Path,
      apiJar: Path,
      command: Command,
      call: Call,
  ): URIO[Loader & Scope & ContentStore & Resolve, Call] =
    val base = command match
      case Command.PublishCheck(_, asked) => asked
      case Command.PublishLocal(_, asked) => asked
      case _                              => None
    (call, base) match
      case (Call.PublishCheck(tokens, _), Some(_)) =>
        proofScope(repo, apiJar, base).map(scope => Call.PublishCheck(tokens, ProofAsk.Scope(scope)))
      case (Call.PublishLocal(tokens, _), Some(_)) =>
        proofScope(repo, apiJar, base).map(scope => Call.PublishLocal(tokens, ProofAsk.Scope(scope)))
      case _ => ZIO.succeed(call)

  /** `--base <sha>` loads the graph in this process. Anything else keeps `All` and does not run git. */
  private def dispatchScope(
      repo: Path,
      base: Option[String],
  )(use: histos.publish.ProofScope => URIO[Launched, Completed]): URIO[Launched, Completed] =
    base match
      case None | Some("all") => use(histos.publish.ProofScope.All)
      case Some(_)            =>
        inProcessReady(repo)((api, machine) => withLoader(machine)(proofScope(repo, api, base).flatMap(use)))

  private[histos] def scalafix(
      repo: Path,
      apiJar: Path,
      check: Boolean,
  ): URIO[Loader & Scope & ContentStore & Resolve, Completed] =
    loaded(repo, apiJar): build =>
      histos.scalafix.ScalafixRun
        .run(repo, build.graph, check)
        .fold(
          error => held("", CallResult.reported(error.message)),
          text => held(text, CallResult.reported()),
        )

  private def workflowLocal(
      repo: Path,
      apiJar: Path,
      action: WorkflowAction,
  ): URIO[Loader & Scope & ContentStore & Resolve, Completed] =
    ZIO
      .serviceWithZIO[Loader](_.load(repo, apiJar))
      .either
      .flatMap:
        case Left(error) =>
          ZIO.succeed(
            held("", CallResult.Fault(BuildFault.Load(error)))
          )
        case Right(loaded) =>
          Calls
            .sonaOf(loaded)
            .flatMap(sona => Calls.workflowWork(repo, loaded.graph, sona, action))
            .fold(
              fault => held("", CallResult.Fault(fault)),
              file => held(file.toString, CallResult.reported()),
            )

  private def mcp(
      repo: Path,
      apiJar: Path,
  ): URIO[Local, Completed] =
    ZIO.serviceWithZIO[Machine]: machine =>
      HistosMcp
        .serve(repo, apiJar, LinePipe.standard, machine)
        .provideSomeLayer[Local](histos.supply.DoctorSurface.reads)
        .fold(
          err => Completed(CliExit.Failed, "", err.message, Playback.Held),
          _ => Completed(CliExit.Success, "", "", Playback.Held),
        )

  private def launcherFailed(error: LauncherError): Completed =
    held("", CallResult.Fault(BuildFault.Launcher(error)))

  private def pinned[R](
      repo: Path,
      missing: => URIO[R, Completed],
  )(present: String => URIO[R, Completed]): URIO[R, Completed] =
    versionOf(repo).foldZIO(
      error => ZIO.succeed(launcherFailed(error)),
      {
        case None       => missing
        case Some(text) => present(text)
      },
    )

  private def bsp(repo: Path, apiJar: Path): URIO[Local, Completed] =
    bspAt(repo, bspLocal(repo, apiJar))

  private def bspAt[R](repo: Path, miss: => URIO[R, Completed]): URIO[R & Stdio, Completed] =
    pinned(repo, miss)(text =>
      Attach
        .decide(repo, text)
        .flatMap {
          case Decision.Open(socket) =>
            Client
              .splice(socket)
              .foldZIO(
                {
                  case ServerError.Unreachable(_) => miss
                  case error                      => ZIO.succeed(stopped(error))
                },
                code =>
                  ZIO.succeed(
                    Completed(
                      if code == 0 then CliExit.Success else CliExit.Failed,
                      "",
                      "",
                      Playback.Held,
                    )
                  ),
              )
          case Decision.DifferentVersion(socket) =>
            supplant(repo, socket, miss)(next =>
              Client
                .splice(next)
                .foldZIO(
                  {
                    case ServerError.Unreachable(_) => miss
                    case error                      => ZIO.succeed(stopped(error))
                  },
                  code =>
                    ZIO.succeed(
                      Completed(
                        if code == 0 then CliExit.Success else CliExit.Failed,
                        "",
                        "",
                        Playback.Held,
                      )
                    ),
                )
            )
          case Decision.Absent => miss
        }
    )

  private def reload(repo: Path)(using Appearance, LockChoice): URIO[Stdio, Completed] =
    pinned(
      repo,
      ZIO.succeed(Completed(CliExit.Failed, "", ServerError.NoServer.message, Playback.Held)),
    )(text =>
      Attach
        .decide(repo, text)
        .flatMap {
          case Decision.DifferentVersion(socket) =>
            val quiet =
              ZIO.succeed(Completed(CliExit.Failed, "", ServerError.NoServer.message, Playback.Held))
            supplant(repo, socket, quiet)(next =>
              remote(repo, next, Call.Reload).foldZIO(
                {
                  case ServerError.Unreachable(_) => quiet
                  case error                      =>
                    ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held))
                },
                ZIO.succeed,
              )
            )
          case Decision.Absent =>
            ZIO.succeed(
              Completed(
                CliExit.Failed,
                "",
                ServerError.NoServer.message,
                Playback.Held,
              )
            )
          case Decision.Open(socket) =>
            remote(repo, socket, Call.Reload).foldZIO(
              {
                case ServerError.Unreachable(_) =>
                  ZIO.succeed(
                    Completed(
                      CliExit.Failed,
                      "",
                      ServerError.NoServer.message,
                      Playback.Held,
                    )
                  )
                case error =>
                  ZIO.succeed(
                    Completed(
                      CliExit.Failed,
                      "",
                      error.message,
                      Playback.Held,
                    )
                  )
              },
              done => ZIO.succeed(done),
            )
        }
    )

  /** The id is the run id the server minted. No server has no runs. */
  private def cancel(repo: Path, id: RunId)(using Appearance, LockChoice): URIO[Stdio, Completed] =
    attach(
      repo,
      Call.Cancel(id),
      Ref
        .make(Map.empty[RunId, Fiber[ServerError, Unit]])
        .flatMap(runs => recorded(repo, Calls.cancel(runs, id, _))),
    )

  private[cli] def recorded[R](
      repo: Path,
      run: Say => ZIO[R, ServerError, Unit],
  )(using Appearance): URIO[R & Stdio, Completed] =
    Ref.make(Chunk.empty[Feed]).flatMap { feeds =>
      Ref.make(Show.start).flatMap { shown =>
        ZIO.environment[Stdio].flatMap { io =>
          run(speaking(repo, feeds, shown, io)).foldCauseZIO(
            cause =>
              if cause.isInterruptedOnly then ZIO.succeed(Completed(CliExit.Failed, "", "", Playback.Heard))
              else
                cause.failureOrCause match
                  case Left(error) =>
                    ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held))
                  case Right(rest) => ZIO.failCause(rest),
            _ =>
              feeds.get.flatMap: chunk =>
                val done = completed(repo, chunk)
                if finished(chunk) then ZIO.succeed(done)
                else sayError("the call did not finish").as(done),
          )
        }
      }
    }

  private def finished(feeds: Chunk[Feed]): Boolean =
    feeds.exists:
      case Feed.Done(_) => true
      case _            => false

  /** Print, then append, so the line is on the console before the next message. A fault is printed here and marked
    * heard, so finish does not print it again.
    */
  private def speaking(
      repo: Path,
      feeds: Ref[Chunk[Feed]],
      shown: Ref[Show.Shown],
      io: ZEnvironment[Stdio],
  )(using appearance: Appearance): Say =
    new Say({
      case Message.Event(event) =>
        Show.follow(repo, shown, event, appearance, say, sayError).provideEnvironment(io) *>
          feeds.update(_ :+ Feed.Event(event))
      case Message.Output(encoded) =>
        histos.server.RunBytes.decode(encoded) match
          case Some(bytes) =>
            histos.build.Build.write(bytes) *> feeds.update(_ :+ Feed.Output(bytes))
          case None => ZIO.unit
      case Message.Done(CallResult.Fault(fault)) =>
        val text  = FaultText.show(fault.diagnose)
        val shown = if text.isEmpty then ZIO.unit else sayError(text).provideEnvironment(io)
        shown *> feeds.update(_ :+ Feed.Done(CallResult.Fault(fault)))
      case Message.Done(result) =>
        feeds.update(_ :+ Feed.Done(result))
      case _ => ZIO.unit
    })

  private def completed(repo: Path, feeds: Chunk[Feed]): Completed =
    val events               = feeds.collect { case Feed.Event(event) => event }
    val (outLines, errLines) = Show.transcript(repo, events)
    val faults               = feeds.collect {
      case Feed.Done(CallResult.Fault(fault)) if FaultText.show(fault.diagnose).nonEmpty =>
        FaultText.show(fault.diagnose)
    }
    val out = outLines.mkString("\n")
    val err = (errLines ++ faults).mkString("\n")
    feeds.reverse.collectFirst { case Feed.Done(result) => result } match
      case Some(result) =>
        Completed(CliExit.from(result), out, err, Playback.Heard)
      case None =>
        Completed(CliExit.Failed, out, "the call did not finish", Playback.Heard)

  /** Stop the running server and start this command's. No server starts one. The command returns when it is listening.
    */
  private[histos] def reboot(repo: Path)(using Appearance, LockChoice): URIO[Stdio, Completed] =
    rebootAt(repo, cold(repo))

  private def cold(repo: Path): URIO[Any, Completed] =
    bootCall(repo, Daemon.spawn).fold(
      error => Completed(CliExit.Failed, "", error.message, Playback.Held),
      socket => Completed(CliExit.Success, socket.toString, "", Playback.Held),
    )

  private def rebootAt[R](repo: Path, miss: => URIO[R, Completed])(using
      Appearance,
      LockChoice,
  ): URIO[R & Stdio, Completed] =
    pinned(repo, miss)(text =>
      Attach
        .decide(repo, text)
        .flatMap:
          case Decision.Absent       => miss
          case Decision.Open(socket) =>
            supplant(repo, socket, miss)(fresh =>
              ZIO.succeed(Completed(CliExit.Success, fresh.toString, "", Playback.Held))
            )
          case Decision.DifferentVersion(socket) =>
            supplant(repo, socket, miss)(fresh =>
              ZIO.succeed(Completed(CliExit.Success, fresh.toString, "", Playback.Held))
            )
    )

  private enum Boot:
    case Up
    case Load(error: LoadError)
    case Jdk(error: GraphCompileError)
    case Transport(error: ServerError)
    case Pin(error: LauncherError)

  /** Start a server in this process. The socket line is printed here. The effect waits until the server stops. */
  private def boot(
      repo: Path,
      apiJar: Path,
  ): URIO[Local, Boot] =
    ZIO.environmentWithZIO[Machine & Resolve & ContentStore] { env =>
      val machine = env.get[Machine]
      ZIO.serviceWithZIO[Loader] { loader =>
        loader
          .load(repo, apiJar)
          .foldZIO(
            error => ZIO.succeed(Boot.Load(error)),
            loaded =>
              ZIO
                .serviceWithZIO[Machine](GraphCompile.jdk)
                .foldZIO(
                  error => ZIO.succeed(Boot.Jdk(error)),
                  jdk =>
                    versionOf(repo).foldZIO(
                      error => ZIO.succeed(Boot.Pin(error)),
                      {
                        case None =>
                          ZIO.succeed(Boot.Pin(LauncherError.Absent(repo.resolve(LauncherPin.file))))
                        case Some(text) =>
                          Daemon
                            .open(
                              repo,
                              loaded,
                              jdk,
                              text,
                              apiJar,
                              classpath => loader.reportBuild(repo, classpath).provideEnvironment(env),
                              machine,
                              Daemon.relaunch,
                            )
                            .flatMap { running =>
                              say(running.record.socket.toString) *> running.done
                            }
                            .foldCauseZIO(
                              cause =>
                                cause.failureOrCause match
                                  case Left(error) => ZIO.succeed(Boot.Transport(error))
                                  case Right(rest) => ZIO.failCause(rest),
                              _ => ZIO.succeed(Boot.Up),
                            )
                      },
                    ),
                ),
          )
      }
    }

  private def serve(
      repo: Path,
      apiJar: Path,
  ): URIO[Local, Completed] =
    ZIO.serviceWithZIO[Machine]: machine =>
      ManagedRoots
        .withDaemonScratch(machine.histosHome)(scratch =>
          JvmCompile.prepareDaemonFileTree(scratch) *> ZIO.scoped(boot(repo, apiJar))
        )
        .fold(
          error => loadFailed(LoadError.Io(error)),
          {
            case Boot.Up               => Completed(CliExit.Success, "", "", Playback.Held)
            case Boot.Load(error)      => held("", CallResult.Fault(BuildFault.Load(error)))
            case Boot.Jdk(error)       => held("", Perform.notCompiled(error))
            case Boot.Pin(error)       => launcherFailed(error)
            case Boot.Transport(error) => Completed(CliExit.Failed, "", error.message, Playback.Held)
          },
        )

  /** The socket the server `spawn` started recorded. A start that writes no socket is [[ServerError.NoServer]]. */
  private[histos] def bootCall(repo: Path, spawn: Path => IO[ServerError, Unit]): IO[ServerError, Path] =
    ensureServer(repo, spawn).flatMap {
      case Left(error)         => ZIO.fail(error)
      case Right(None)         => ZIO.fail(ServerError.NoServer)
      case Right(Some(socket)) => ZIO.succeed(socket)
    }

  /** A matching server runs the command. A writer reboots another driver first. A query runs locally beside that
    * driver. `local` runs when that socket is missing or dead.
    */
  private def attach[R](
      repo: Path,
      call: Call,
      local: => URIO[R, Completed],
  )(using Appearance, LockChoice): URIO[R & Stdio, Completed] =
    LockDisposition.unapplied(call, summon[LockChoice].mode) match
      case Some(mode) =>
        ZIO.succeed(held("", CallResult.Fault(BuildFault.Resolve(LockDisposition.refused(mode)))))
      case None =>
        attached(repo, call, local)

  /** The command on the toolchain this process is already running. */
  private def attached[R](
      repo: Path,
      call: Call,
      local: => URIO[R, Completed],
  )(using Appearance, LockChoice): URIO[R & Stdio, Completed] =
    pinned(repo, local)(text =>
      Attach
        .decide(repo, text)
        .flatMap {
          case Decision.Open(socket) =>
            speak(repo, socket, call, local)
          case Decision.DifferentVersion(socket) =>
            if SessionClaim.boots(call) then
              supplant(repo, socket, started(repo, call, local))(next => speak(repo, next, call, local))
            else local
          case Decision.Absent =>
            if SessionClaim.boots(call) then started(repo, call, local) else local
        }
    )

  private def speak[R](
      repo: Path,
      socket: Path,
      call: Call,
      local: => URIO[R, Completed],
  )(using Appearance, LockChoice): URIO[R & Stdio, Completed] =
    remote(repo, socket, call).foldZIO(
      {
        case ServerError.Unreachable(_) if !SessionClaim.boots(call) => local
        case error                                                   =>
          ZIO.succeed(
            Completed(
              CliExit.Failed,
              "",
              error.message,
              Playback.Held,
            )
          )
      },
      done => ZIO.succeed(done),
    )

  private[cli] def remote(
      repo: Path,
      socket: java.nio.file.Path,
      call: Call,
      terminal: histos.process.Terminal = histos.process.Terminal.Owned,
  )(using appearance: Appearance, choice: LockChoice): ZIO[Stdio, ServerError, Completed] =
    zio.Ref.make(Completed(CliExit.Success, "", "", Playback.Held)).zip(Ref.make(Show.start)).flatMap {
      (result, shown) =>
        ZIO.service[Stdio].flatMap { stdio =>
          Build
            .attached(socket, terminal, call => CallerFacts.cli(call, choice.mode, stdio.prompts))
            .perform(call)
            .foreach {
              case Beat.Heard(event) =>
                Show.follow(repo, shown, event, appearance, say, sayError, call.attendance)
              case Beat.Bytes(data) =>
                histos.build.Build.write(data)
              case Beat.Finished(done) =>
                val finished = done match
                  case CallResult.Reported(_) =>
                    Completed(CliExit.from(done), "", "", Playback.Heard)
                  case CallResult.Fault(fault) =>
                    Completed(CliExit.from(done), "", FaultText.show(fault.diagnose), Playback.Held)
                result.set(finished)
            } *> result.get
        }
    }

  private def bspLocal(
      repo: Path,
      apiJar: Path,
  ): URIO[Local, Completed] =
    ZIO.environmentWithZIO[Loader & Resolve & ContentStore & Machine]: env =>
      val loader = env.get[Loader]
      loader
        .load(repo, apiJar)
        .foldZIO(
          error =>
            ZIO.succeed(
              Completed(CliExit.Failed, "", error.message, Playback.Held)
            ),
          loaded =>
            ZIO
              .serviceWithZIO[Machine](GraphCompile.jdk)
              .foldZIO(
                error =>
                  ZIO
                    .succeed(
                      Completed(
                        CliExit.Failed,
                        "",
                        error.message,
                        Playback.Held,
                      )
                    ),
                jdk =>
                  FrameQueue.open(java.lang.System.out).flatMap { sink =>
                    val notify = (line: String) => sink.offer(line).ignore
                    Runtimes
                      .read(env.get[Machine], loaded.graph.runnerTools.nodePath)
                      .flatMap: runtimes =>
                        Bsp
                          .open(
                            repo,
                            loaded.graph,
                            jdk,
                            runtimes,
                            loaded.buildFileClasspath,
                            notify,
                            classpath => loader.reportBuild(repo, classpath).provideEnvironment(env),
                            compile => compile,
                            None,
                            Some(loaded.plugins),
                          )
                          .either
                          .flatMap:
                            case Left(error) =>
                              ZIO.succeed(
                                Completed(
                                  CliExit.Failed,
                                  "",
                                  error.message,
                                  Playback.Held,
                                )
                              )
                            case Right(session) =>
                              histos.resolve.ResolutionService
                                .open(repo, loaded.graph)
                                .mapError(ServerError.Resolve(_))
                                .flatMap { report =>
                                  histos.zinc.CompileMemo
                                    .provide(
                                      histos.zinc.Compilers
                                        .provide(Parallelism.of(loaded.graph.parallelism).width)(
                                          speak(session, sink).provideSomeLayer(
                                            zio.ZLayer.succeed(report) ++ zio.ZLayer.succeed(loaded.plugins.pool)
                                          )
                                        )
                                    )
                                }
                                .foldZIO(
                                  error =>
                                    ZIO.succeed(
                                      Completed(
                                        CliExit.Failed,
                                        "",
                                        error.message,
                                        Playback.Held,
                                      )
                                    ),
                                  code =>
                                    ZIO.succeed(
                                      Completed(
                                        if code == 0 then CliExit.Success
                                        else CliExit.Failed,
                                        "",
                                        "",
                                        Playback.Held,
                                      )
                                    ),
                                )
                  },
              ),
        )

  /** Same reader and writer as a server splice. Stdio has no histos exit marker. */
  private def speak(
      session: Bsp.Session,
      sink: FrameQueue,
  ): ZIO[
    Resolve & ContentStore & Scope & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
    ServerError,
    Int,
  ] =
    val stdin  = Path.of("stdin")
    val stdout = Path.of("stdout")
    val send   =
      (line: String) => sink.offer(line).mapError(_ => ServerError.Io(ServerIo.Write(stdout)))
    val next = Frame.read(java.lang.System.in).mapError(_ => ServerError.Io(ServerIo.Read(stdin)))
    session.follow *>
      Daemon.outbox(send).flatMap { box =>
        Daemon
          .requests(next, box.offer, payload => session.answer(payload), box.done)
          .flatMap(code => box.close.as(code))
      }

  private def contributed(
      args: List[String],
      repo: Path,
      apiJar: Path,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val (watched, tokens) = args match
      case "~" :: rest => (true, rest)
      case other       => (false, other)
    ZIO
      .serviceWithZIO[Loader](_.load(repo, apiJar))
      .either
      .flatMap:
        case Left(err) =>
          ZIO.succeed(
            Completed(CliExit.Failed, "", err.message, Playback.Held)
          )
        case Right(loaded) =>
          declared(loaded.graph, tokens) match
            case Some(alias) =>
              val call = if watched then Call.Watch(alias, WatchPolicy.After) else alias
              compileAttached(repo, call, locally(repo, apiJar, call))
            case None =>
              taskFrom(loaded, tokens) match
                case TaskParsed.Usage(message) =>
                  ZIO.succeed(Completed(CliExit.Usage, "", message, Playback.Held))
                case TaskParsed.Ready(task) =>
                  if watched then
                    attach(repo, Call.Watch(task, WatchPolicy.After), watchLocal(repo, apiJar, task, WatchPolicy.After))
                  else attach(repo, task, locally(repo, apiJar, task))

  private[histos] def watchCall(
      tokens: List[String],
      restart: Boolean,
      repo: Path,
      apiJar: Path,
  ): ZIO[Loader & Scope & ContentStore & Resolve, BuildFault, (Call, Option[histos.lock.LockMode])] =
    def rejected(error: CliParseError): BuildFault = BuildFault.Rejected(Rejection.Watch(error.message))
    val words                                      = List("~") ++ Option.when(restart)("--restart") ++ tokens
    Grammar
      .parseLine(words)
      .either
      .flatMap:
        case Left(CliParseError.UnknownRoot(_)) if !restart =>
          for
            lifted <- Grammar.pluginLine(tokens).mapError(rejected)
            loaded <- ZIO.serviceWithZIO[Loader](_.load(repo, apiJar)).mapError(BuildFault.Load(_))
            task   <- declared(loaded.graph, lifted._1) match
              case Some(alias) => ZIO.succeed(alias)
              case None        =>
                taskFrom(loaded, lifted._1) match
                  case TaskParsed.Usage(message) => ZIO.fail(BuildFault.Rejected(Rejection.Watch(message)))
                  case TaskParsed.Ready(call)    => ZIO.succeed(call)
          yield (Call.Watch(task, WatchPolicy.After), lifted._2)
        case Left(error)                                               => ZIO.fail(rejected(error))
        case Right(InvocationLine(Command.Watch(command, args), lock)) =>
          ZIO
            .fromEither(Operation.operation(command))
            .mapError(rejected)
            .flatMap:
              case Operation.Pending.Program(id, platform, argv, main, versions) =>
                val tool = histos.server.RunLaunch.Tool(Map.empty, None)
                ZIO.succeed((Call.Watch(Call.Run(id, platform, tool, argv, main, versions), policyOf(args)), lock))
              case Operation.Pending.Ready(call) =>
                retarget(repo, apiJar, command, call).map(sealedCall => (Call.Watch(sealedCall, policyOf(args)), lock))
        case Right(_) => ZIO.fail(rejected(CliParseError.Rejected))

  /** A single token that names an alias on this build. Plugin commands keep the remaining shapes. */
  private def declared(graph: histos.ProjectGraph, tokens: List[String]): Option[Call] =
    tokens match
      case name :: Nil =>
        histos.plugin.CommandName.from(name).toOption.flatMap(found => graph.alias(found).map(_ => Call.Alias(found)))
      case _ => None

  private def taskFrom(
      loaded: histos.load.LoadedBuild,
      tokens: List[String],
  ): TaskParsed =
    val commands = loaded.graph.plugins.flatMap: plugin =>
      plugin.contribution.commands.map(BoundCommand(plugin.id, _))
    PluginCommands.parse(commands, tokens) match
      case Left(error) =>
        TaskParsed.Usage(FaultText.show(error.diagnose))
      case Right((id, pluginArgs)) =>
        TaskParsed.Ready(Call.Task(id.render, pluginArgs))

  private enum TaskParsed:
    case Ready(call: Call)
    case Usage(text: String)

  private def plugin(
      repo: Path,
      apiJar: Path,
      id: PluginTaskId,
      args: PluginArgs,
  )(using Appearance, LockChoice): URIO[Local, Completed] =
    val call = Call.Task(id.render, args)
    attach(repo, call, locally(repo, apiJar, call))

  /** The call a batch command sends. Other commands stay on the JVM route. */
  private[histos] def callOf(command: Command): UIO[Option[Call]] =
    command match
      case Command.Compile(projects, platforms, versions, sources) =>
        ZIO.succeed(Some(Call.Compile(projects, platforms, versions, sources)))
      case Command.Test(projects, affected, mode, patterns, filter, platforms, versions) =>
        ZIO.succeed(
          Some(Call.Test(AffectedChoice.selection(projects, affected, platforms, versions), patterns, mode, filter))
        )
      case Command.Run(id, platform, args, main, versions) =>
        if id.builtIn then ZIO.succeed(Some(Call.Task(id.value, PluginArgs.empty)))
        else
          histos.process.Shells.capture.map(launch => Some(Call.Run(id.value, platform, launch, args, main, versions)))
      case Command.Clean(projects, extent) => ZIO.succeed(Some(Call.Clean(projects, extent)))
      case Command.Fmt(targets @ (histos.format.FormatTargets.Build | histos.format.FormatTargets.Projects(_)), mode) =>
        ZIO.succeed(Some(Call.Format(targets, mode)))
      case _ => ZIO.succeed(None)

  private def dispatched(command: Command)(use: Call => URIO[Launched, Completed]): URIO[Launched, Completed] =
    callOf(command).flatMap:
      case Some(call) => use(call)
      case None       => ZIO.succeed(Completed(CliExit.Usage, "", "histos could not build that call", Playback.Held))

  private def toolchainClient: URIO[Launched, Completed] =
    histos.program.ClientLink.run.foldZIO(
      error => ZIO.succeed(Completed(CliExit.Failed, "", error.message, Playback.Held)),
      _ => ZIO.succeed(Completed(CliExit.Success, "", "", Playback.Held)),
    )

  private def route(
      args: List[String],
      repo: Path,
      line: InvocationLine,
  )(using Appearance): URIO[Launched, Completed] =
    given LockChoice = LockChoice(line.lock)
    routed(args, repo, line)

  private def routed(
      args: List[String],
      repo: Path,
      line: InvocationLine,
  )(using Appearance, LockChoice): URIO[Launched, Completed] =
    line.command match
      case Command.Version =>
        versionText(repo).foldZIO(
          error => ZIO.succeed(held("", CallResult.Fault(BuildFault.Launcher(error)))),
          text => attach(repo, Call.Version, ZIO.succeed(held(text, CallResult.reported()))),
        )
      case Command.Update(form, stable) =>
        refreshPin(repo, form, stable)
      case Command.ToolchainClient =>
        toolchainClient
      case Command.Graph =>
        attach(repo, Call.Graph, inProcessReady(repo)((api, machine) => withLoader(machine)(graphLocal(repo, api))))
      case Command.Run(_, _, _, _, _) =>
        dispatched(line.command)(call => served(repo, call))
      case Command.Plugin(id, pluginArgs) =>
        served(repo, Call.Task(id.render, pluginArgs))
      case _: Command.Test =>
        dispatched(line.command)(call => served(repo, call))
      case asked: Command.Coverage =>
        Operation.plainCall(asked) match
          case Right(call) => served(repo, call)
          case Left(error) => ZIO.succeed(Completed(CliExit.Usage, "", error.message, Playback.Held))
      case Command.Affected(base) =>
        served(repo, Call.Affected(base))
      case Command.Watch(inner, args) =>
        Operation.operation(inner) match
          case Left(error)    => ZIO.succeed(Completed(CliExit.Usage, "", error.message, Playback.Held))
          case Right(pending) =>
            Operation
              .seal(pending)
              .flatMap: sealedCall =>
                val policy = policyOf(args)
                val run    = (call: Call) =>
                  attach(
                    repo,
                    Call.Watch(call, policy),
                    inProcessReady(repo)((api, machine) => withLocal(machine)(watchLocal(repo, api, call, policy))),
                  )
                inner match
                  case Command.PublishCheck(_, Some(base)) if base != "all" =>
                    inProcessReady(repo)((api, machine) =>
                      withLocal(machine)(retarget(repo, api, inner, sealedCall).flatMap(run))
                    )
                  case Command.PublishLocal(_, Some(base)) if base != "all" =>
                    inProcessReady(repo)((api, machine) =>
                      withLocal(machine)(retarget(repo, api, inner, sealedCall).flatMap(run))
                    )
                  case _ => run(sealedCall)
      case Command.Compile(projects, platforms, versions, sources) =>
        dispatched(line.command)(call =>
          compileAt(repo, projects, compileServices(repo, call), platforms, versions, sources)
        )
      case Command.Fmt(targets, mode) =>
        served(repo, Call.Format(targets, mode))
      case Command.Scalafix(check) =>
        served(repo, Call.Scalafix(check))
      case Command.Clean(projects, extent) =>
        dispatched(line.command)(call =>
          extent match
            case histos.server.CleanExtent.Full =>
              attach(
                repo,
                call,
                inProcess(repo)((api, machine) =>
                  withLoader(machine)(
                    cleanLoaded(repo, api)(build => cleanFullLocal(repo, Some(build)))(cleanFullLocal(repo))
                  )
                ),
              )
            case histos.server.CleanExtent.Products =>
              attach(
                repo,
                call,
                inProcess(repo)((api, machine) =>
                  withLoader(machine)(
                    if projects.isEmpty then cleanLoaded(repo, api)(cleanNamed(repo, _, Nil))(cleanLocal(repo))
                    else loaded(repo, api)(cleanNamed(repo, _, projects))
                  )
                ),
              )
        )
      case Command.Assembly(modules) =>
        served(repo, Call.Assembly(modules))
      case Command.PublishCheck(tokens, base) =>
        DiffBase
          .resolve(repo, base)
          .flatMap: resolved =>
            dispatchScope(repo, resolved.refName)(scope =>
              served(repo, Call.PublishCheck(tokens, ProofAsk.Scope(scope)))
            )
      case Command.PublishLocal(tokens, base) =>
        dispatchScope(repo, base)(scope => served(repo, Call.PublishLocal(tokens, ProofAsk.Scope(scope))))
      case Command.PublishWithdraw =>
        served(repo, Call.PublishWithdraw)
      case Command.PublishSnapshots(tokens) =>
        served(repo, Call.PublishSnapshots(tokens))
      case Command.PublishGithub(tokens) =>
        served(repo, Call.PublishGithub(tokens))
      case Command.PublishRelease(automatic, tokens) =>
        served(repo, Call.PublishRelease(tokens, automatic))
      case Command.PublishPromote(id) =>
        served(repo, Call.PublishPromote(id))
      case Command.PublishDrop(id) =>
        served(repo, Call.PublishDrop(id))
      case Command.PublishAssets(tokens) =>
        served(repo, Call.PublishAssets(tokens))
      case Command.Mcp =>
        inProcessReady(repo)((api, machine) => withLocal(machine)(mcp(repo, api)))
      case Command.Bsp =>
        bspAt(repo, inProcessReady(repo)((api, machine) => withLocal(machine)(bspLocal(repo, api))))
      case Command.Server =>
        inProcessReady(repo)((api, machine) => withLocal(machine)(serve(repo, api)))
      case Command.Portal =>
        machineReady(repo)(machine => portal(repo).provideSome[Scope & Stdio](ZLayer.succeed(machine)))
      case Command.CachePath =>
        attach(repo, Call.CachePath, machineReady(repo)(machine => storeOf(machine)(cachePath)))
      case Command.CacheList =>
        attach(repo, Call.CacheList, machineReady(repo)(machine => storeOf(machine)(cacheList)))
      case Command.CacheClean(mode) =>
        attach(repo, Call.CacheClean(mode), machineReady(repo)(machine => storeOf(machine)(cacheClean(mode))))
      case Command.CachePromote(from, to) =>
        attach(repo, Call.CachePromote(from, to), cachePromote(from, to))
      case Command.CacheForget(target) =>
        served(repo, Call.CacheForget(target))
      case Command.CacheVerify(projects) =>
        served(repo, Call.CacheVerify(projects))
      case Command.Resolve(action) =>
        attach(
          repo,
          Call.Resolve(action),
          inProcessReady(repo)((api, machine) => withLocal(machine)(resolveLocal(repo, api, action))),
        )
      case Command.Verify(job) =>
        val call = Call.Verify(job)
        compileAttached(repo, call, compileServices(repo, call))
      case Command.Workflow(action) =>
        attach(
          repo,
          Call.Workflow(action),
          inProcessReady(repo)((api, machine) => withLoader(machine)(workflowLocal(repo, api, action))),
        )
      case Command.Reload =>
        reload(repo)
      case Command.Reboot =>
        reboot(repo)
      case Command.Stop =>
        stop(repo)
      case Command.Cancel(id) =>
        cancel(repo, id)
      case Command.PreviewCompile(projects, platforms, versions) =>
        attach(
          repo,
          Call.PreviewCompile(projects, platforms, versions),
          compileServices(repo, Call.PreviewCompile(projects, platforms, versions)),
        )
      case Command.PreviewTest(projects, affected, mode, patterns, filter, platforms, versions) =>
        val call =
          Call.PreviewTest(AffectedChoice.selection(projects, affected, platforms, versions), patterns, mode, filter)
        attach(repo, call, compileServices(repo, call))
      case Command.PreviewPublishLocal(tokens) =>
        val call  = Call.PreviewPublishLocal(tokens)
        val named = tokens.map(_.value)
        attach(
          repo,
          call,
          inProcessReady(repo) { (api, machine) =>
            withLoader(machine)(loaded(repo, api)(build => previewLocalPlan(repo, build, named, machine.env)))
          },
        )
      case Command.PreviewPublishSnapshots(tokens) =>
        val call = Call.PreviewPublishSnapshots(tokens)
        attach(
          repo,
          call,
          inProcessReady(repo) { (api, machine) =>
            withLoader(machine)(
              loaded(repo, api)(build => previewSnapshotPlan(repo, build, tokens, machine.env))
            )
          },
        )
      case Command.PreviewClean(projects, extent) =>
        val call = Call.PreviewClean(projects, extent)
        extent match
          case histos.server.CleanExtent.Full =>
            attach(repo, call, previewCleanFullLocal(repo))
          case histos.server.CleanExtent.Products =>
            attach(
              repo,
              call,
              if projects.isEmpty then previewCleanAll(repo)
              else loadedMiss(repo)(previewCleanLocal(repo, _, projects)),
            )
      case Command.PreviewRun(id, platform, main, versions) =>
        attach(
          repo,
          Call.PreviewRun(id.value, platform, main, versions),
          compileServices(repo, Call.PreviewRun(id.value, platform, main, versions)),
        )
      case Command.PreviewPlugin(id) =>
        attach(repo, Call.PreviewRun(id.render, None), loadedMiss(repo)(previewRunLocal(_, id.render, None)))
      case Command.Observe =>
        attach(repo, Call.Observe, observe(repo))
      case Command.New(name, choice, branch, plugin) =>
        inProcessReady(repo)((api, machine) =>
          withLocal(machine)(fresh(repo, api, Some(name), choice, None, branch, plugin = plugin))
        )
      case Command.Init(choice, source, branch) =>
        inProcessReady(repo)((api, machine) => withLocal(machine)(fresh(repo, api, None, choice, source, branch)))
      case asked: Command.Doctor =>
        Operation.plainCall(asked) match
          case Right(call) => served(repo, call)
          case Left(error) => ZIO.succeed(Completed(CliExit.Usage, "", error.message, Playback.Held))
      case Command.Bump(part, ships) =>
        served(repo, Call.Bump(BumpAsk(part, ships)))
      case Command.Explain(id) =>
        ZIO.succeed(explain(id))
      case Command.Deps(action) =>
        Operation.plainCall(Command.Deps(action)) match
          case Right(call) => served(repo, call)
          case Left(error) => ZIO.succeed(Completed(CliExit.Usage, "", error.message, Playback.Held))
      case asked: Command.Setup =>
        Operation.plainCall(asked) match
          case Right(call) => served(repo, call)
          case Left(error) => ZIO.succeed(Completed(CliExit.Usage, "", error.message, Playback.Held))
      case Command.Help(words) =>
        ZIO.succeed(answered(words))
      case Command.Completion(request) =>
        shellScript(request)
      case Command.Complete(query) =>
        namesFromServer(repo, query)

  /** A call the server can answer. The local build runs only when the socket does not. */
  private def served(repo: Path, call: Call)(using Appearance, LockChoice): URIO[Launched, Completed] =
    attach(repo, call, compileServices(repo, call))

  /** Loader, the toolchain, and the compiler. Built only when this effect runs. */
  private def compileServices(repo: Path, call: Call)(using Appearance, LockChoice): URIO[Launched, Completed] =
    inProcessReady(repo)((api, machine) => withLocal(machine)(locally(repo, api, call)))

  private def loadedMiss(repo: Path)(use: histos.load.LoadedBuild => UIO[Completed]): URIO[Launched, Completed] =
    inProcessReady(repo)((api, machine) => withLoader(machine)(loaded(repo, api)(use)))

  /** Jars and the machine, then `use`. Nothing here runs until the caller runs this effect. */
  private def inProcess(repo: Path)(use: (Path, Machine) => URIO[Launched, Completed]): URIO[Launched, Completed] =
    apiAndMachine(repo).flatMap:
      case Left(done)            => ZIO.succeed(done)
      case Right((api, machine)) => use(api, machine)

  private def inProcessReady(
      repo: Path
  )(use: (Path, Machine) => URIO[Launched, Completed]): URIO[Launched, Completed] =
    inProcess(repo) { (api, machine) =>
      Toolchain
        .prepare(machine)
        .foldZIO(
          err => ZIO.succeed(toolchainFailed(err)),
          _ => use(api, machine),
        )
    }

  private def machineOf(repo: Path)(use: Machine => URIO[Launched, Completed]): URIO[Launched, Completed] =
    Machine.load(repo).foldZIO(err => ZIO.succeed(toolchainFailed(err)), use)

  private def machineReady(repo: Path)(use: Machine => URIO[Launched, Completed]): URIO[Launched, Completed] =
    machineOf(repo): machine =>
      Toolchain
        .prepare(machine)
        .foldZIO(
          err => ZIO.succeed(toolchainFailed(err)),
          _ => use(machine),
        )

  private def withLocal(machine: Machine)(body: URIO[Local, Completed]): URIO[Launched, Completed] =
    body.provideSome[Launched](
      Loader.durable,
      ZLayer.succeed(ContentStore.in(machine.cache)),
      ZLayer.succeed(machine),
      IvyRoot.ivy2Local,
    )

  private def withLoader(
      machine: Machine
  )(body: URIO[Loader & ContentStore & Launched, Completed]): URIO[Launched, Completed] =
    body.provideSome[Launched](
      Loader.durable,
      ZLayer.succeed(ContentStore.in(machine.cache)),
    )

  private def storeOf(machine: Machine)(body: URIO[ContentStore, Completed]): URIO[Scope, Completed] =
    body.provide(ZLayer.succeed(ContentStore.in(machine.cache)))

  private def apiAndMachine(repo: Path): UIO[Either[Completed, (Path, Machine)]] =
    jars.foldZIO(
      err => ZIO.succeed(Left(loadFailed(err))),
      api =>
        Machine
          .load(repo)
          .foldZIO(
            err => ZIO.succeed(Left(toolchainFailed(err))),
            machine => ZIO.succeed(Right((api, machine))),
          ),
    )

  private def toolchainFailed(err: ToolchainError): Completed =
    Completed(CliExit.Failed, "", err.message, Playback.Held)

  private def loadFailed(err: LoadError): Completed =
    Completed(CliExit.Failed, "", err.message, Playback.Held)

  private def jars: IO[LoadError, Path] =
    located.flatMap: program =>
      cacheHome.flatMap: cache =>
        BuildClasspath(program, cache)

  private def located: IO[LoadError, Path] =
    val location = Option(classOf[histos.HistosBuild].getProtectionDomain)
      .flatMap(domain => Option(domain.getCodeSource))
      .flatMap(source => Option(source.getLocation))
    location match
      case None      => ZIO.fail(LoadError.MissingFile(Path.of("histos-api.jar")))
      case Some(url) =>
        ZIO
          .attempt(Path.of(url.toURI))
          .orElseFail(LoadError.Io(IoFailure(Path.of(url.toString), histos.workspace.IoFault.Read)))

  private def cacheHome: IO[LoadError, Path] =
    for
      xdg <- System
        .env("XDG_CACHE_HOME")
        .orElseFail(LoadError.Io(IoFailure(Path.of("XDG_CACHE_HOME"), histos.workspace.IoFault.Read)))
      home <- System
        .property("user.home")
        .orElseFail(LoadError.Io(IoFailure(Path.of("user.home"), histos.workspace.IoFault.Read)))
      root <- (xdg.filter(_.nonEmpty), home.filter(_.nonEmpty)) match
        case (Some(dir), _) => ZIO.succeed(Path.of(dir, "histos"))
        case (_, Some(dir)) => ZIO.succeed(Path.of(dir, ".cache", "histos"))
        case _              => ZIO.fail(LoadError.NoHome)
    yield root
end Cli

object Main extends ZIOAppDefault:
  def run =
    ZIO.scoped:
      for
        args <- getArgs.map(_.toList)
        done <- Cli
          .launch(args, Path.of("").toAbsolutePath)
          .provideSomeLayer[Scope](ReleaseFeed.live ++ Resolve.coursier ++ Stdio.probed)
        _ <- finish(done)
      yield ()

  /** Flush, then `_exit`, before the CLI scope closes. JVM halt still waits up to 300ms for NIO pollers blocked in
    * kqueue. The native client already `_exit`s for the same reason: the command is done.
    */
  private def finish(done: Completed): UIO[Unit] =
    val pending = done.playback match
      case Playback.Heard => ZIO.unit
      case Playback.Held  =>
        Console.printLine(done.out).when(done.out.nonEmpty).ignore *>
          Console.printLineError(done.err).when(done.err.nonEmpty).ignore
    pending *> ZIO.succeed {
      java.lang.System.out.flush()
      java.lang.System.err.flush()
      histos.process.ImmediateExit.now(done.exit.code)
    }
end Main
