package histos.cli

import histos.doctor.{FixMode, Suggest}
import histos.cache.CacheCleanMode
import histos.central.DeploymentId
import histos.plugin.{CommandName, PluginTaskId}
import histos.publish.{PinForm, PublishToken}
import histos.schedule.CacheNamespace
import histos.lock.{DispositionSubject, LockMode, LockPrecedence, PrecedenceFault}
import histos.server.{CatalogQuery, CleanExtent, ForgetFault, ForgetTarget, ResolveAction}
import histos.task.{RunId, TaskId}
import histos.testrun.{SuitePattern, TagName, TestFilter, TestMode, TestTerm}
import histos.workflow.WorkflowAction
import histos.format.{FormatMode, FormatTargets}
import histos.supply.{PolicyWrite, SetupSource, ZipxConfirm}

import java.nio.file.Path

import zio.NonEmptyChunk
import histos.scaffold.ImportSource
import histos.version.{BumpPart, ShipName}
import histos.ProjectName

import zio.json.*
import zio.{IO, ZIO}
import zio.cli.{
  Args,
  CliConfig,
  Command as CliCommand,
  CommandDirective,
  HelpDoc,
  Options,
  ValidationError,
  ValidationErrorType,
}

/** zio-cli grammar. The wire value still has the raw name. [[Grammar.parse]] turns that name into a
  * [[histos.task.TaskId]] and, for a module, a platform.
  */
object Grammar:
  private enum Wire:
    case Version, Graph, Mcp, Bsp, Server, Portal, CachePath, CacheList, Reload, Reboot, Stop, ToolchainClient
    case Update(form: PinForm, stable: Boolean)
    case Verify(job: Option[String])
    case Cancel(id: String)
    case New(name: String, bare: Boolean, yes: Boolean, branch: Option[String], plugin: Boolean)
    case Init(bare: Boolean, yes: Boolean, from: Option[String], branch: Option[String])
    case Run(name: String, platform: Option[String])
    case Test(tokens: List[String])
    case Coverage(projects: List[String], floors: histos.FloorInput)
    case Affected(base: Option[String])
    case Compile(projects: List[String])
    case Clean(tokens: List[String])
    case Assembly(modules: List[String])
    case PublishCheck(tokens: List[String], base: Option[String])
    case PublishLocal(tokens: List[String], base: Option[String])
    case PublishWithdraw
    case PublishSnapshots(projects: List[String])
    case PublishGithub(projects: List[String])
    case PublishRelease(automatic: Boolean, tokens: List[String])
    case PublishPromote(id: String)
    case PublishDrop(id: String)
    case PublishAssets(tokens: List[String])
    case CacheClean(mode: CacheCleanMode)
    case CachePromote(from: String, to: String)
    case CacheForget(target: String)
    case CacheVerify(projects: List[String])
    case Resolve(action: ResolveAction)
    case Workflow(action: WorkflowAction)
    case Fmt(check: Boolean, files: Boolean, args: List[String])
    case Scalafix(check: Boolean)
    case PreviewCompile(projects: List[String])
    case PreviewTest(tokens: List[String])
    case PreviewPublishLocal(tokens: List[String])
    case PreviewPublishSnapshots(projects: List[String])
    case PreviewClean(tokens: List[String])
    case PreviewRun(name: String, platform: Option[String])
    case Observe
    case Doctor(
        area: Option[String],
        json: Boolean,
        preflight: Option[String],
        fix: Boolean,
        yes: Boolean,
        verbose: Boolean,
        projects: List[String],
    )
    case Deps(action: DepsAction)
    case Setup(from: Option[String], fix: Boolean, yes: Boolean)
    case Bump(part: BumpPart, ships: List[String])
    case Help(words: List[String])

  private val version = CliCommand("version").map(_ => Wire.Version)
  private val pinForm =
    (Options.boolean("freeze") ++ Options.boolean("follow")).mapOrFail:
      case (false, false) => Right(PinForm.Keep)
      case (true, false)  => Right(PinForm.Freeze)
      case (false, true)  => Right(PinForm.Follow)
      case _              => refused
  private val launcherUpdate =
    CliCommand("update", pinForm ++ Options.boolean("stable")).map { (form, stable) =>
      Wire.Update(form, stable)
    }
  private val toolchainClient =
    CliCommand("toolchain").subcommands(CliCommand("client").map(_ => Wire.ToolchainClient))
  private val graph = CliCommand("graph").map(_ => Wire.Graph)
  private val run   =
    CliCommand("run", Args.text("name") ++ Args.text("platform").atMost(1))
      .map { case (name, platform) =>
        Wire.Run(name, platform.headOption)
      }
  private val test =
    CliCommand("test", Args.text("token").*).map(tokens => Wire.Test(tokens.toList))
  private val coverageFloors =
    Options.integer("min-stmt").optional ++
      Options.integer("min-branch").optional ++
      Options.integer("min-stmt-file").optional ++
      Options.integer("min-branch-file").optional ++
      Options.integer("min-stmt-package").optional ++
      Options.integer("min-branch-package").optional
  private val coverage =
    CliCommand("coverage", coverageFloors, Args.text("project").*).map {
      case (
            (statements, branches, fileStatements, fileBranches, packageStatements, packageBranches),
            projects,
          ) =>
        Wire.Coverage(
          projects.toList,
          histos.FloorInput(
            statements,
            branches,
            fileStatements,
            fileBranches,
            packageStatements,
            packageBranches,
          ),
        )
    }
  private val affected   = CliCommand("affected", Options.text("base").optional).map(Wire.Affected(_))
  private val compile    = CliCommand("compile", Args.text("project").*).map(names => Wire.Compile(names.toList))
  private val cleanBuild = CliCommand("clean", Args.text("token").*).map(tokens => Wire.Clean(tokens.toList))
  private val assembly   =
    CliCommand("assembly", Args.text("module").*).map(names => Wire.Assembly(names.toList))
  private val publishCheck =
    CliCommand("check", Options.text("base").optional, Args.text("token").*).map { case (base, tokens) =>
      Wire.PublishCheck(tokens.toList, base)
    }
  private val publishLocal =
    CliCommand("local", Options.text("base").optional, Args.text("token").*).map { case (base, tokens) =>
      Wire.PublishLocal(tokens.toList, base)
    }
  private val publishWithdraw =
    CliCommand("withdraw").map(_ => Wire.PublishWithdraw)
  private val publishSnapshots =
    CliCommand("snapshots", Options.text("base").optional, Args.text("project").*).map { case (_, names) =>
      Wire.PublishSnapshots(names.toList)
    }
  private val publishGithub =
    CliCommand("github", Args.text("token").*).map(tokens => Wire.PublishGithub(tokens.toList))
  private val publishRelease =
    CliCommand("release", Options.boolean("automatic") ++ Options.text("base").optional, Args.text("token").*).map {
      case ((automatic, _), names) =>
        val raw    = names.toList
        val tokens = raw.filterNot(_ == "--automatic")
        Wire.PublishRelease(automatic || raw.exists(_ == "--automatic"), tokens)
    }
  private val publishPromote =
    CliCommand("promote", Args.text("deployment")).map(Wire.PublishPromote(_))
  private val publishDrop =
    CliCommand("drop", Args.text("deployment")).map(Wire.PublishDrop(_))
  private val publishAssets =
    CliCommand("assets", Args.text("token").*).map(tokens => Wire.PublishAssets(tokens.toList))
  private val publish =
    CliCommand("publish").subcommands(
      publishCheck | publishLocal | publishWithdraw | publishSnapshots | publishGithub | publishRelease | publishAssets |
        publishPromote | publishDrop
    )
  private val mcp    = CliCommand("mcp").map(_ => Wire.Mcp)
  private val bsp    = CliCommand("bsp").map(_ => Wire.Bsp)
  private val server = CliCommand("server").map(_ => Wire.Server)
  private val portal = CliCommand("portal").map(_ => Wire.Portal)
  private val reload = CliCommand("reload").map(_ => Wire.Reload)
  private val reboot = CliCommand("reboot").map(_ => Wire.Reboot)
  private val stop   = CliCommand("stop").map(_ => Wire.Stop)
  private val cancel =
    CliCommand("cancel", Args.text("id")).map(Wire.Cancel(_))
  private val path    = CliCommand("path").map(_ => Wire.CachePath)
  private val list    = CliCommand("list").map(_ => Wire.CacheList)
  private val refused =
    Left(ValidationError(ValidationErrorType.InvalidValue, HelpDoc.empty))
  private val cacheMode =
    Options.boolean("dry-run").map(dry => if dry then CacheCleanMode.DryRun else CacheCleanMode.Remove)
  private val clean   = CliCommand("clean", cacheMode).map(Wire.CacheClean(_))
  private val promote =
    CliCommand("promote", Options.text("from") ++ Options.text("to")).map { (from, to) =>
      Wire.CachePromote(from, to)
    }
  private val forget        = CliCommand("forget", Args.text("target")).map(Wire.CacheForget(_))
  private val verify        = CliCommand("verify", Args.text("module").*).map(names => Wire.CacheVerify(names.toList))
  private val cache         = CliCommand("cache").subcommands(path | list | clean | promote | forget | verify)
  private val resolveAction =
    (Options.boolean("update") ++ Options.boolean("check")).mapOrFail:
      case (false, false) => Right(ResolveAction.Verify)
      case (true, false)  => Right(ResolveAction.Update)
      case (false, true)  => Right(ResolveAction.Check)
      case (true, true)   => refused
  private val resolve =
    CliCommand("resolve", resolveAction).map(Wire.Resolve(_))
  private val workflowAction =
    (Options.boolean("check") ++ Options.boolean("update")).mapOrFail:
      case (true, true) => refused
      case (_, true)    => Right(WorkflowAction.Update)
      case _            => Right(WorkflowAction.Check)
  private val workflow =
    CliCommand("workflow", workflowAction).map(Wire.Workflow(_))
  private val projectVerify = CliCommand("verify", Options.text("job").optional).map(Wire.Verify(_))
  private val fmt           =
    CliCommand("fmt", Options.boolean("check") ++ Options.boolean("file"), Args.text("target").*).map {
      case ((check, files), args) => Wire.Fmt(check, files, args.toList)
    }
  private val scalafix =
    CliCommand("scalafix", Options.boolean("check")).map(check => Wire.Scalafix(check))
  private val previewCompile =
    CliCommand("compile", Args.text("project").*).map(names => Wire.PreviewCompile(names.toList))
  private val previewTest =
    CliCommand("test", Args.text("token").*).map(tokens => Wire.PreviewTest(tokens.toList))
  private val previewPublishSnapshots =
    CliCommand("snapshots", Args.text("project").*).map(names => Wire.PreviewPublishSnapshots(names.toList))
  private val previewPublishLocal =
    CliCommand("local", Args.text("token").*).map(tokens => Wire.PreviewPublishLocal(tokens.toList))
  private val previewPublish =
    CliCommand("publish").subcommands(previewPublishLocal | previewPublishSnapshots)
  private val previewClean =
    CliCommand("clean", Args.text("token").*).map(tokens => Wire.PreviewClean(tokens.toList))
  private val previewRun =
    CliCommand("run", Args.text("name") ++ Args.text("platform").atMost(1))
      .map { case (name, platform) =>
        Wire.PreviewRun(name, platform.headOption)
      }
  private val doctor =
    CliCommand(
      "doctor",
      Options.text("area").optional ++ Options.boolean("json") ++ Options.text("preflight").optional ++
        Options.boolean("fix") ++ Options.boolean("yes") ++ Options.boolean("verbose"),
      Args.text("project").*,
    ).map { case ((area, json, preflight, fix, yes, verbose), projects) =>
      Wire.Doctor(area, json, preflight, fix, yes, verbose, projects.toList)
    }
  private val depsCheck  = CliCommand("check").map(_ => Wire.Deps(DepsAction.Check))
  private val depsUpdate =
    CliCommand("update", Options.boolean("yes") ++ Options.boolean("security")).map { (yes, security) =>
      Wire.Deps(DepsAction.Update(yes, security))
    }
  private val depsAudit =
    CliCommand("audit", Options.boolean("report")).map(report => Wire.Deps(DepsAction.Audit(report)))
  private val depsPr =
    CliCommand("pr", Options.boolean("security") ++ Options.boolean("open")).map { (security, open) =>
      Wire.Deps(DepsAction.Pr(security, open))
    }
  private val depsAlert    = CliCommand("alert").map(_ => Wire.Deps(DepsAction.Alert))
  private val depsSnapshot =
    CliCommand("snapshot", Options.boolean("submit")).map(submit => Wire.Deps(DepsAction.Snapshot(submit)))
  private val deps =
    CliCommand("deps").subcommands(depsCheck | depsUpdate | depsAudit | depsPr | depsAlert | depsSnapshot)
  private val supplyChain =
    CliCommand("supply-chain", Options.text("from").optional ++ Options.boolean("fix") ++ Options.boolean("yes"))
      .map { case (from, fix, yes) => Wire.Setup(from, fix, yes) }
  private val setup   = CliCommand("setup").subcommands(supplyChain)
  private val helpCmd =
    CliCommand("help", Args.text("topic").*).map(words => Wire.Help(words.toList))
  private val freshFlags =
    Options.boolean("bare") ++ Options.boolean("yes") ++ Options.text("branch").optional
  private val newFlags =
    freshFlags ++ Options.boolean("plugin")
  private val fresh =
    CliCommand("new", newFlags, Args.text("name")).map { case ((bare, yes, branch, plugin), name) =>
      Wire.New(name, bare, yes, branch, plugin)
    }
  private val init =
    CliCommand("init", freshFlags ++ Options.text("from").optional).map { case (bare, yes, branch, from) =>
      Wire.Init(bare, yes, from, branch)
    }
  private val observe  = CliCommand("observe").map(_ => Wire.Observe)
  private val bumpPart =
    (Options.boolean("major") ++ Options.boolean("minor") ++ Options.boolean("patch")).mapOrFail:
      case (true, false, false)  => Right(BumpPart.Major)
      case (false, true, false)  => Right(BumpPart.Minor)
      case (false, false, true)  => Right(BumpPart.Patch)
      case (false, false, false) => Right(BumpPart.Patch)
      case _                     => refused
  private val bump =
    CliCommand("bump", bumpPart, Args.text("ship").*).map { (part, ships) =>
      Wire.Bump(part, ships.toList)
    }
  private val preview = CliCommand("preview").subcommands(
    previewCompile | previewTest | previewPublish | previewClean | previewRun
  )
  private val commands =
    version | launcherUpdate | graph | run | test | coverage | affected | compile | fresh | init | cleanBuild | assembly | publish | mcp | bsp | server | portal | cache | resolve | workflow | projectVerify | fmt | scalafix | reload | reboot | stop | cancel | observe | doctor | deps | setup | bump | preview | toolchainClient | helpCmd
  private val root = CliCommand("histos").subcommands(commands)

  /** The root commands. Each one's word is in `CommandName.reserved`, so no plugin command can take it. */
  private[cli] val builtIns: CliCommand[?] = commands

  private[histos] def commandPaths: Set[String] =
    def leafPaths(command: CliCommand[?]): Set[List[String]] = command match
      case CliCommand.Single(name, _, _, _)      => Set(List(name))
      case CliCommand.Map(inner, _)              => leafPaths(inner)
      case CliCommand.OrElse(left, right)        => leafPaths(left) ++ leafPaths(right)
      case CliCommand.Subcommands(parent, child) =>
        for
          prefix <- leafPaths(parent)
          suffix <- leafPaths(child)
        yield prefix ++ suffix
    leafPaths(builtIns).map(_.mkString(" ")) ++ CompletionSurface.commandPaths ++ Set("--explain", "complete", "~")

  /** Reserved root words never fall through to plugin dispatch, including a word held for a later surface.
    */
  private val roots: Set[String] = CommandName.reserved.map(_.value)

  def parse(args: List[String]): IO[CliParseError, Command] =
    parseLine(args).map(_.command)

  /** A plugin token the built-in grammar does not own. `--lock` is still this command's disposition. */
  def pluginLine(args: List[String]): IO[CliParseError, (List[String], Option[LockMode])] =
    val (prefix, body) = args match
      case "~" :: "--restart" :: rest => (List("~", "--restart"), rest)
      case "~" :: rest                => (List("~"), rest)
      case other                      => (Nil, other)
    peelDisposition(body) match
      case Left(fault)   => ZIO.fail(CliParseError.Lock(fault))
      case Right(peeled) =>
        peeled.refresh match
          case Some(_) => ZIO.fail(CliParseError.Lock(PrecedenceFault.NotRefresh))
          case None    =>
            ZIO
              .fromEither(LockPrecedence.admit(DispositionSubject.Prepare, peeled.lock).left.map(CliParseError.Lock(_)))
              .map(mode => (prefix ++ peeled.args, mode))

  def parseLine(args: List[String]): IO[CliParseError, InvocationLine] =
    args match
      case "~" :: Nil =>
        ZIO.fail(CliParseError.WatchCommand("watch needs a command"))
      case "~" :: "~" :: _ =>
        ZIO.fail(CliParseError.WatchCommand("watch does not nest"))
      case "~" :: rest =>
        val (policy, body) = rest match
          case "--restart" :: tail => (histos.server.WatchPolicy.Restart, tail)
          case other               => (histos.server.WatchPolicy.After, other)
        val (kept, argv) = peelRun(body)
        peelDisposition(kept) match
          case Left(fault)   => ZIO.fail(CliParseError.Lock(fault))
          case Right(peeled) =>
            prepared(peeled.args).flatMap: ready =>
              parseRoot(ready.args, argv)
                .flatMap(command => withSelection(command, ready))
                .flatMap(command => withExcludes(command, ready))
                .flatMap(command => watched(command, policy))
                .flatMap(command => lineOf(command, peeled))
                .map(line => InvocationLine(Command.Watch(line.command, rest), line.lock))
      case "--explain" :: Nil =>
        ZIO.fail(CliParseError.Pattern("--explain needs a check id"))
      case "--explain" :: id :: Nil =>
        ZIO.succeed(InvocationLine(Command.Explain(id), None))
      case "--explain" :: _ =>
        ZIO.fail(CliParseError.Pattern("--explain takes one check id"))
      case "completion" :: rest =>
        ZIO
          .fromEither(CompletionRequest.parse(rest).left.map(CliParseError.Pattern(_)))
          .map(request => InvocationLine(Command.Completion(request), None))
      case "complete" :: rest =>
        ZIO.fromEither(completeQuery(rest)).map(query => InvocationLine(Command.Complete(query), None))
      case _ =>
        val (kept, argv) = peelRun(args)
        peelDisposition(kept) match
          case Left(fault)   => ZIO.fail(CliParseError.Lock(fault))
          case Right(peeled) =>
            prepared(peeled.args).flatMap: ready =>
              parseRoot(ready.args, argv)
                .flatMap(command => withSelection(command, ready))
                .flatMap(command => withExcludes(command, ready))
                .flatMap(command => lineOf(command, peeled))

  private final case class Disposition(
      args: List[String],
      lock: Option[histos.lock.LockMode],
      refresh: Option[List[String]],
  )

  /** `--lock` and `--refresh` are peeled before zio-cli. A run's program arguments are already split off. */
  private def peelDisposition(args: List[String]): Either[PrecedenceFault, Disposition] =
    def loop(
        rest: List[String],
        kept: List[String],
        lock: Option[histos.lock.LockMode],
        refresh: Option[List[String]],
        selecting: Boolean,
    ): Either[PrecedenceFault, Disposition] =
      rest match
        case Nil           => Right(Disposition(kept.reverse, lock, refresh.map(_.reverse)))
        case "--lock" :: _ => Left(PrecedenceFault.UnknownLock(""))
        case head :: tail if head.startsWith("--lock=") =>
          lock match
            case Some(_) => Left(PrecedenceFault.RepeatedLock)
            case None    =>
              LockPrecedence.fromToken(head.drop("--lock=".length)) match
                case Left(fault) => Left(fault)
                case Right(mode) => loop(tail, kept, Some(mode), refresh, false)
        case "--refresh" :: tail =>
          refresh match
            case Some(_) => Left(PrecedenceFault.RefreshRepeated)
            case None    => loop(tail, kept, lock, Some(Nil), true)
        case head :: tail if selecting && !head.startsWith("-") =>
          refresh match
            case Some(names) => loop(tail, kept, lock, Some(head :: names), true)
            case None        => loop(tail, head :: kept, lock, refresh, false)
        case head :: tail =>
          loop(tail, head :: kept, lock, refresh, false)
    loop(args, Nil, None, None, false)

  private def lineOf(command: Command, peeled: Disposition): IO[CliParseError, InvocationLine] =
    refreshed(command, peeled.refresh).flatMap: chosen =>
      ZIO.fromEither(
        LockPrecedence
          .admit(LockGrammar.subject(chosen), peeled.lock)
          .left
          .map(CliParseError.Lock(_))
          .map(mode => InvocationLine(chosen, mode))
      )

  private def refreshed(command: Command, refresh: Option[List[String]]): IO[CliParseError, Command] =
    (command, refresh) match
      case (Command.Resolve(ResolveAction.Verify), Some(raw)) =>
        projectNames(raw).map(selectors => Command.Resolve(ResolveAction.Refresh(selectors)))
      case (Command.Resolve(_), Some(_)) =>
        ZIO.fail(CliParseError.Lock(PrecedenceFault.RefreshCombined))
      case (_, Some(_)) =>
        ZIO.fail(CliParseError.Lock(PrecedenceFault.NotRefresh))
      case (other, None) =>
        ZIO.succeed(other)

  private def projectNames(raw: List[String]): IO[CliParseError, List[ProjectName]] =
    ZIO.fromEither(parsedNames(raw))

  /** `--restart` repeats a program. Every other watched command runs, then polls. */
  private def watched(command: Command, policy: histos.server.WatchPolicy): IO[CliParseError, Command] =
    policy match
      case histos.server.WatchPolicy.After   => ZIO.succeed(command)
      case histos.server.WatchPolicy.Restart =>
        command match
          case Command.Run(id, _, _, _, _) if !id.builtIn => ZIO.succeed(command)
          case _                                          =>
            ZIO.fail(CliParseError.WatchCommand("--restart watches a program"))

  /** Tokens after a run's `--` are the program's arguments. Any other command keeps its text. */
  private def peelRun(args: List[String]): (List[String], List[String]) =
    args match
      case "run" :: rest =>
        val (before, after) = splitDash(rest)
        ("run" :: before, after)
      case other => (other, Nil)

  private def splitDash(args: List[String]): (List[String], List[String]) =
    def loop(seen: List[String], rest: List[String]): (List[String], List[String]) =
      rest match
        case "--" :: tail => (seen.reverse, tail)
        case head :: tail => loop(head :: seen, tail)
        case Nil          => (seen.reverse, Nil)
    loop(Nil, args)

  private def parseRoot(args: List[String], programArgs: List[String]): IO[CliParseError, Command] =
    gate(args) match
      case Some(error) => ZIO.fail(error)
      case None        =>
        root
          .parse("histos" :: args, CliConfig.default)
          .mapError(error => failure(error, args))
          .flatMap:
            case CommandDirective.UserDefined(Nil, wire) => command(wire, programArgs)
            case CommandDirective.UserDefined(_, _)      =>
              ZIO.fail(shim(args).getOrElse(CliParseError.UnexpectedArguments))
            case CommandDirective.BuiltIn(_) =>
              args match
                case "publish" :: Nil              => ZIO.fail(CliParseError.PublishForm)
                case "preview" :: "publish" :: Nil => ZIO.fail(CliParseError.PublishForm)
                case _                             => ZIO.fail(CliParseError.Help)

  private def command(wire: Wire, programArgs: List[String]): IO[CliParseError, Command] =
    wire match
      case Wire.Version              => ZIO.succeed(Command.Version)
      case Wire.Update(form, stable) => ZIO.succeed(Command.Update(form, stable))
      case Wire.ToolchainClient      => ZIO.succeed(Command.ToolchainClient)
      case Wire.Graph                => ZIO.succeed(Command.Graph)
      case Wire.Mcp                  => ZIO.succeed(Command.Mcp)
      case Wire.Bsp                  => ZIO.succeed(Command.Bsp)
      case Wire.Server               => ZIO.succeed(Command.Server)
      case Wire.Portal               => ZIO.succeed(Command.Portal)
      case Wire.CachePath            => ZIO.succeed(Command.CachePath)
      case Wire.CacheList            => ZIO.succeed(Command.CacheList)
      case Wire.Reload               => ZIO.succeed(Command.Reload)
      case Wire.Reboot               => ZIO.succeed(Command.Reboot)
      case Wire.Stop                 => ZIO.succeed(Command.Stop)
      case Wire.Cancel(id)           =>
        ZIO.fromEither(
          RunId.from(id).left.map(CliParseError.RunId(_)).map(Command.Cancel(_))
        )
      case Wire.CacheClean(mode)       => ZIO.succeed(Command.CacheClean(mode))
      case Wire.CachePromote(from, to) =>
        ZIO.fromEither(namespaces(from, to)).map { (source, dest) =>
          Command.CachePromote(source, dest)
        }
      case Wire.CacheForget(target) =>
        ZIO.fromEither(forgotten(target)).map(Command.CacheForget(_))
      case Wire.CacheVerify(projects) =>
        projectList("cache verify", projects).map(Command.CacheVerify(_))
      case Wire.Resolve(action)  => ZIO.succeed(Command.Resolve(action))
      case Wire.Workflow(action) => ZIO.succeed(Command.Workflow(action))
      case Wire.Verify(job)      =>
        ZIO
          .foreach(job)(raw =>
            ZIO.fromEither(histos.plugin.JobName.from(raw)).mapError(error => CliParseError.Pattern(error.message))
          )
          .map(Command.Verify(_))
      case Wire.Fmt(check, files, args) => ZIO.fromEither(fmtOf(check, files, args))
      case Wire.Scalafix(check)         => ZIO.succeed(Command.Scalafix(check))
      case Wire.Test(tokens)            =>
        tested(
          "test",
          tokens,
          (projects, affected, mode, patterns, filter, platforms, versions) =>
            Command.Test(projects, affected, mode, patterns, filter, platforms, versions),
        )
      case Wire.Coverage(projects, raw) =>
        ZIO
          .fromEither(histos.CoverageFloors.parse(raw))
          .mapError(error => CliParseError.Pattern(error.message))
          .flatMap: floors =>
            projectList("coverage", projects).map: names =>
              Command.Coverage(names, floors, histos.coverage.Excludes(Nil, Nil))
      case Wire.Affected(base) =>
        ZIO.succeed(Command.Affected(base))
      case Wire.New(name, bare, yes, branch, plugin) =>
        ZIO.succeed(Command.New(name, ScaffoldChoice.from(bare, yes), branch, plugin))
      case Wire.Init(bare, yes, from, branch) =>
        val choice = ScaffoldChoice.from(bare, yes)
        from match
          case None      => ZIO.succeed(Command.Init(choice, None, branch))
          case Some(raw) =>
            ImportSource.from(raw) match
              case Some(source) => ZIO.succeed(Command.Init(choice, Some(source), branch))
              case None         => ZIO.fail(CliParseError.Pattern("init --from is sbt or zipx"))
      case Wire.Observe                                                    => ZIO.succeed(Command.Observe)
      case Wire.Doctor(area, json, preflight, fix, yes, verbose, projects) =>
        doctorOf(area, json, preflight, fix, yes, verbose, projects)
      case Wire.Deps(action)      => ZIO.succeed(Command.Deps(action))
      case Wire.Bump(part, ships) =>
        ZIO
          .foreach(ships)(raw =>
            ZIO.fromEither(ShipName.from(raw).left.map(error => CliParseError.Pattern(error.message)))
          )
          .map(names => Command.Bump(part, names))
      case Wire.Setup(from, fix, yes) =>
        setupOf(from, fix, yes)
      case Wire.Help(words) =>
        ZIO.succeed(Command.Help(words))
      case Wire.Compile(projects) =>
        projectList("compile", projects).map(Command.Compile(_))
      case Wire.Clean(tokens) =>
        cleaned("clean", tokens, Command.Clean.apply)
      case Wire.Assembly(modules) =>
        ZIO.succeed(Command.Assembly(modules))
      case Wire.PublishCheck(tokens, base) =>
        publishTokens(tokens).map(parsed => Command.PublishCheck(parsed, base))
      case Wire.PublishLocal(tokens, base) =>
        publishTokens(tokens).map(parsed => Command.PublishLocal(parsed, base))
      case Wire.PublishWithdraw =>
        ZIO.succeed(Command.PublishWithdraw)
      case Wire.PublishSnapshots(tokens) =>
        ZIO.succeed(Command.PublishSnapshots(tokens))
      case Wire.PublishGithub(tokens) =>
        ZIO.succeed(Command.PublishGithub(tokens))
      case Wire.PublishRelease(automatic, tokens) =>
        ZIO.succeed(Command.PublishRelease(automatic, tokens))
      case Wire.PublishPromote(id) =>
        deployment(id).map(Command.PublishPromote(_))
      case Wire.PublishDrop(id) =>
        deployment(id).map(Command.PublishDrop(_))
      case Wire.PublishAssets(tokens) =>
        ZIO.succeed(Command.PublishAssets(tokens))
      case Wire.PreviewCompile(projects) =>
        projectList("preview compile", projects).map(Command.PreviewCompile(_))
      case Wire.PreviewTest(tokens) =>
        tested(
          "preview test",
          tokens,
          (projects, affected, mode, patterns, filter, platforms, versions) =>
            Command.PreviewTest(projects, affected, mode, patterns, filter, platforms, versions),
        )
      case Wire.PreviewPublishLocal(tokens) =>
        publishTokens(tokens).map(Command.PreviewPublishLocal(_))
      case Wire.PreviewPublishSnapshots(tokens) =>
        ZIO.succeed(Command.PreviewPublishSnapshots(tokens))
      case Wire.PreviewClean(tokens) =>
        cleaned("preview clean", tokens, Command.PreviewClean.apply)
      case Wire.PreviewRun(raw, token) =>
        namedRun(raw, token).map:
          case NamedRun.Module(id, platform) =>
            Command.PreviewRun(id, platform)
          case NamedRun.Plugin(id) => Command.PreviewPlugin(id)
      case Wire.Run(raw, token) =>
        namedRun(raw, token).flatMap:
          case NamedRun.Module(id, platform) =>
            if id.builtIn && programArgs.nonEmpty then
              ZIO.fail(CliParseError.Pattern(s"'${id.value}' does not take program arguments"))
            else ZIO.succeed(Command.Run(id, platform, programArgs))
          case NamedRun.Plugin(id) =>
            if programArgs.nonEmpty then
              ZIO.fail(CliParseError.Pattern(s"'${id.render}' does not take program arguments"))
            else ZIO.succeed(Command.Plugin(id, histos.plugin.PluginArgs.empty))

  private final case class Prepared(
      args: List[String],
      classlikes: List[String],
      files: List[String],
      platforms: Option[histos.PlatformSelection] = None,
      main: Option[histos.MainClass] = None,
      versions: Option[histos.ScalaSelection] = None,
      tests: Boolean = false,
  )

  private def prepared(args: List[String]): IO[CliParseError, Prepared] =
    ZIO.fromEither(splitSelection(args).flatMap: selected =>
      splitCoverage(selected.args).map: coverage =>
        coverage.copy(
          platforms = selected.platforms.orElse(coverage.platforms),
          main = selected.main.orElse(coverage.main),
          versions = selected.versions.orElse(coverage.versions),
          tests = selected.tests,
        ))

  private def splitSelection(args: List[String]): Either[CliParseError, Prepared] =
    val surface = args match
      case "preview" :: ("compile" | "run") :: _ => true
      case ("compile" | "run") :: _              => true
      case _                                     => false
    val running = args match
      case "run" :: _ | "preview" :: "run" :: _ => true
      case _                                    => false
    val compiling = args match
      case "compile" :: _ => true
      case _              => false
    def loop(
        rest: List[String],
        kept: List[String],
        platforms: List[String],
        versions: List[String],
        main: Option[histos.MainClass],
        tests: Boolean,
    ): Either[CliParseError, Prepared] =
      rest match
        case Nil =>
          val selection =
            if platforms.isEmpty then Right(None)
            else histos.PlatformSelection.from(platforms.reverse).left.map(CliParseError.Selection(_)).map(Some(_))
          val asked =
            if versions.isEmpty then Right(None)
            else histos.ScalaSelection.from(versions.reverse).left.map(CliParseError.Selection(_)).map(Some(_))
          for
            chosen <- selection
            scalas <- asked
            _      <- chosen match
              case Some(histos.PlatformSelection.Only(values)) if running && values.all.distinct.size != 1 =>
                Left(CliParseError.Selection(histos.SelectionError.RunMany(values)))
              case _ => Right(())
            _ <- scalas match
              case Some(histos.ScalaSelection.Only(first, more)) if running && more.nonEmpty =>
                Left(CliParseError.Selection(histos.SelectionError.RunScalaMany(first :: more)))
              case _ => Right(())
          yield Prepared(kept.reverse, Nil, Nil, chosen, main, scalas, tests)
        case "--platform" :: Nil            => Left(CliParseError.Selection(histos.SelectionError.Empty))
        case "--platform" :: value :: tail  => loop(tail, kept, value :: platforms, versions, main, tests)
        case "--scala" :: Nil               => Left(CliParseError.Pattern("--scala needs a Scala version"))
        case "--scala" :: value :: tail     => loop(tail, kept, platforms, value :: versions, main, tests)
        case "--tests" :: tail if compiling =>
          if tests then Left(CliParseError.Pattern("compile --tests is already set"))
          else loop(tail, kept, platforms, versions, main, true)
        case "--tests" :: _                       => Left(CliParseError.Pattern("only compile takes --tests"))
        case "--main" :: Nil                      => Left(CliParseError.MainClass(histos.MainClassError.Empty))
        case "--main" :: value :: tail if running =>
          if main.isDefined then Left(CliParseError.Pattern("run --main is already set"))
          else
            histos.MainClass
              .from(value)
              .left
              .map(CliParseError.MainClass(_))
              .flatMap(found => loop(tail, kept, platforms, versions, Some(found), tests))
        case token :: tail => loop(tail, token :: kept, platforms, versions, main, tests)
    if surface then loop(args, Nil, Nil, Nil, None, false) else Right(Prepared(args, Nil, Nil))

  private def withSelection(command: Command, ready: Prepared): IO[CliParseError, Command] =
    val platforms = ready.platforms.getOrElse(histos.PlatformSelection.All)
    val versions  = ready.versions.getOrElse(histos.ScalaSelection.All)
    command match
      case found: Command.Compile =>
        val sources = if ready.tests then histos.CompileExtent.MainAndTest else histos.CompileExtent.Main
        ZIO.succeed(found.copy(platforms = platforms, scala = versions, sources = sources))
      case found: Command.PreviewCompile => ZIO.succeed(found.copy(platforms = platforms, scala = versions))
      case found: Command.Test           => ZIO.succeed(found)
      case found: Command.PreviewTest    => ZIO.succeed(found)
      case found: Command.Coverage       =>
        ready.platforms match
          case None =>
            ZIO.succeed(found.copy(scala = versions))
          case Some(histos.PlatformSelection.Only(values)) if values.all.distinct == List(histos.Platform.Jvm) =>
            ZIO.succeed(found.copy(scala = versions))
          case Some(_) =>
            ZIO.fail(CliParseError.Pattern("coverage measures the JVM only"))
      case found: Command.Run if !found.id.builtIn =>
        ZIO.succeed(found.copy(platform = ready.platforms, main = ready.main, scala = ready.versions))
      case found: Command.PreviewRun if !found.id.builtIn =>
        ZIO.succeed(found.copy(platform = ready.platforms, main = ready.main, scala = ready.versions))
      case _ if ready.platforms.isDefined || ready.main.isDefined || ready.versions.isDefined =>
        ZIO.fail(CliParseError.Pattern("only module runs take --platform, --scala, or --main"))
      case other => ZIO.succeed(other)

  private def splitCoverage(args: List[String]): Either[CliParseError, Prepared] =
    args match
      case "coverage" :: rest =>
        takeExcludes(rest, Nil, Nil, Nil, Nil, Nil).flatMap: (kept, classlikes, files, platforms, versions) =>
          val chosen =
            if platforms.isEmpty then Right(None)
            else histos.PlatformSelection.from(platforms.reverse).left.map(CliParseError.Selection(_)).map(Some(_))
          val asked =
            if versions.isEmpty then Right(None)
            else histos.ScalaSelection.from(versions.reverse).left.map(CliParseError.Selection(_)).map(Some(_))
          for
            selected <- chosen
            scalas   <- asked
          yield Prepared("coverage" :: kept, classlikes.reverse, files.reverse, selected, None, scalas)
      case _ => Right(Prepared(args, Nil, Nil))

  private def takeExcludes(
      args: List[String],
      classlikes: List[String],
      files: List[String],
      kept: List[String],
      platforms: List[String],
      versions: List[String],
  ): Either[CliParseError, (List[String], List[String], List[String], List[String], List[String])] =
    args match
      case Nil                      => Right((kept.reverse, classlikes, files, platforms, versions))
      case "--exclude-class" :: Nil =>
        Left(CliParseError.Pattern("coverage --exclude-class needs a regex"))
      case "--exclude-class" :: value :: rest =>
        takeExcludes(rest, value :: classlikes, files, kept, platforms, versions)
      case "--exclude-file" :: Nil =>
        Left(CliParseError.Pattern("coverage --exclude-file needs a regex"))
      case "--exclude-file" :: value :: rest =>
        takeExcludes(rest, classlikes, value :: files, kept, platforms, versions)
      case "--platform" :: Nil           => Left(CliParseError.Selection(histos.SelectionError.Empty))
      case "--platform" :: value :: rest =>
        takeExcludes(rest, classlikes, files, kept, value :: platforms, versions)
      case "--scala" :: Nil           => Left(CliParseError.Pattern("--scala needs a Scala version"))
      case "--scala" :: value :: rest =>
        takeExcludes(rest, classlikes, files, kept, platforms, value :: versions)
      case flag :: Nil if histos.FloorName.known(flag) =>
        Left(CliParseError.Pattern(s"coverage $flag needs an integer"))
      case flag :: value :: rest if histos.FloorName.known(flag) =>
        if kept.contains(flag) then Left(CliParseError.Pattern(s"coverage $flag is already set"))
        else takeExcludes(rest, classlikes, files, value :: flag :: kept, platforms, versions)
      case head :: rest =>
        takeExcludes(rest, classlikes, files, head :: kept, platforms, versions)

  private def withExcludes(command: Command, ready: Prepared): IO[CliParseError, Command] =
    command match
      case found: Command.Coverage =>
        ZIO
          .fromEither(histos.coverage.Excludes.check(ready.classlikes, ready.files))
          .mapBoth(
            error => CliParseError.Pattern(error.message),
            excludes => found.copy(excludes = excludes),
          )
      case other => ZIO.succeed(other)

  /** Shim words win. A removed word fails before zio-cli and before a plugin can take it. */
  private def gate(args: List[String]): Option[CliParseError] =
    shim(args).orElse(retired(args))

  private def retired(args: List[String]): Option[CliParseError] =
    args match
      case "testOnly" :: _                  => Some(CliParseError.Retired("testOnly", "test --only"))
      case "testQuick" :: _                 => Some(CliParseError.Retired("testQuick", "test --quick"))
      case "cleanFull" :: _                 => Some(CliParseError.Retired("cleanFull", "clean --full"))
      case "publishLocal" :: _              => Some(CliParseError.Retired("publishLocal", "publish local"))
      case "client" :: _                    => Some(CliParseError.Retired("client", "publish"))
      case "launcher" :: _                  => Some(CliParseError.Retired("launcher", "update"))
      case "toolchain" :: "client" :: _     => None
      case "toolchain" :: _                 => Some(CliParseError.Retired("toolchain", "doctor"))
      case "preview" :: "testOnly" :: _     => Some(CliParseError.Retired("preview testOnly", "preview test --only"))
      case "preview" :: "testQuick" :: _    => Some(CliParseError.Retired("preview testQuick", "preview test --quick"))
      case "preview" :: "cleanFull" :: _    => Some(CliParseError.Retired("preview cleanFull", "preview clean --full"))
      case "preview" :: "publishLocal" :: _ =>
        Some(CliParseError.Retired("preview publishLocal", "preview publish local"))
      case _ => None

  private def tested(
      command: String,
      tokens: List[String],
      build: (
          List[ProjectName],
          AffectedChoice,
          TestMode,
          List[SuitePattern],
          TestFilter,
          histos.PlatformSelection,
          histos.ScalaSelection,
      ) => Command,
  ): IO[CliParseError, Command] =
    ZIO.fromEither(splitTest(command, tokens)).flatMap { parts =>
      for
        names    <- projectList(command, parts.projects)
        patterns <- ZIO.fromEither(suitePatterns(parts.patterns.distinct))
        picked   <- choice(parts.affected)
        _        <-
          if parts.suite.isDefined && names.nonEmpty then
            ZIO.fail(CliParseError.Pattern(s"$command --suite cannot be combined with named projects"))
          else ZIO.unit
        scoped = parts.suite.fold(picked)(eligible => AffectedChoice.Within(eligible, picked))
      yield build(names, scoped, parts.mode, patterns, parts.filter, parts.platforms, parts.versions)
    }

  private def cleaned(
      command: String,
      tokens: List[String],
      build: (List[ProjectName], CleanExtent) => Command,
  ): IO[CliParseError, Command] =
    ZIO.fromEither(splitClean(command, tokens)).flatMap { (raw, extent) =>
      if extent == CleanExtent.Full && raw.nonEmpty then
        ZIO.fail(CliParseError.Pattern(s"$command --full does not take a project"))
      else projectList(command, raw).map(names => build(names, extent))
    }

  private final case class TestParts(
      projects: List[String],
      affected: Option[String],
      mode: TestMode,
      patterns: List[String],
      filter: TestFilter,
      platforms: histos.PlatformSelection,
      suite: Option[List[ProjectName]],
      versions: histos.ScalaSelection = histos.ScalaSelection.All,
  )

  /** Every list flag consumes one escaped text list; project placement is independent of flags. */
  private def splitTest(command: String, args: List[String]): Either[CliParseError, TestParts] =
    def loop(rest: List[String], parts: TestParts): Either[CliParseError, TestParts] = rest match
      case Nil               => Right(parts)
      case "--quick" :: tail =>
        if parts.mode == TestMode.Quick then Left(CliParseError.Pattern(s"$command --quick is already set"))
        else loop(tail, parts.copy(mode = TestMode.Quick))
      case "--scala" :: Nil           => Left(CliParseError.Pattern("--scala needs a Scala version"))
      case "--scala" :: value :: tail =>
        histos.ScalaSelection
          .from(List(value))
          .left
          .map(CliParseError.Selection(_))
          .flatMap: selected =>
            loop(tail, parts.copy(versions = histos.ScalaSelection.union(parts.versions, selected)))
      case "--platform" :: Nil           => Left(CliParseError.Selection(histos.SelectionError.Empty))
      case "--platform" :: value :: tail =>
        histos.PlatformSelection
          .from(List(value))
          .left
          .map(CliParseError.Selection(_))
          .flatMap: selected =>
            val combined = (parts.platforms, selected) match
              case (histos.PlatformSelection.All, chosen)                                     => chosen
              case (histos.PlatformSelection.Only(have), histos.PlatformSelection.Only(more)) =>
                histos.PlatformSelection.only(have.first, (have.rest ++ more.all)*)
              case (histos.PlatformSelection.Only(_), histos.PlatformSelection.All) => histos.PlatformSelection.All
            loop(tail, parts.copy(platforms = combined))
      case "--only" :: Nil => Left(CliParseError.Pattern(s"$command --only needs a pattern"))
      case "--only" :: value :: _ if value.startsWith("-") =>
        Left(CliParseError.Pattern(s"$command --only needs a pattern"))
      case "--only" :: value :: tail =>
        histos.TextList
          .parse(List(value))
          .left
          .map(CliParseError.TextList(_))
          .flatMap(entries => loop(tail, parts.copy(patterns = (parts.patterns ++ entries).distinct)))
      case "--affected" :: Nil => Left(CliParseError.Pattern(s"$command --affected needs a JSON list"))
      case "--affected" :: value :: _ if value.startsWith("-") =>
        Left(CliParseError.Pattern(s"$command --affected needs a JSON list"))
      case "--affected" :: value :: tail =>
        if parts.affected.isDefined then Left(CliParseError.Pattern(s"$command --affected is already set"))
        else loop(tail, parts.copy(affected = Some(value)))
      case "--suite" :: Nil           => Left(CliParseError.Pattern(s"$command --suite needs a JSON list"))
      case "--suite" :: value :: tail =>
        if parts.suite.isDefined then Left(CliParseError.Pattern(s"$command --suite is already set"))
        else
          value
            .fromJson[List[String]]
            .left
            .map(_ => CliParseError.Pattern(s"$command --suite needs a JSON list"))
            .flatMap(parsedNames)
            .flatMap(names => loop(tail, parts.copy(suite = Some(names))))
      case "--test" :: Nil           => Left(CliParseError.Pattern(s"$command --test needs a term"))
      case "--test" :: value :: tail =>
        textValues(value)(raw => TestTerm.from(raw).left.map(CliParseError.TestTerm(_))).flatMap(entries =>
          loop(tail, parts.copy(filter = parts.filter.copy(tests = (parts.filter.tests ++ entries).distinct)))
        )
      case "--tag" :: Nil           => Left(CliParseError.Pattern(s"$command --tag needs a name"))
      case "--tag" :: value :: tail =>
        textValues(value)(raw => TagName.from(raw).left.map(CliParseError.TagName(_))).flatMap(entries =>
          loop(tail, parts.copy(filter = parts.filter.copy(tags = (parts.filter.tags ++ entries).distinct)))
        )
      case "--ignore-tag" :: Nil           => Left(CliParseError.Pattern(s"$command --ignore-tag needs a name"))
      case "--ignore-tag" :: value :: tail =>
        textValues(value)(raw => TagName.from(raw).left.map(CliParseError.TagName(_))).flatMap(entries =>
          loop(
            tail,
            parts.copy(filter = parts.filter.copy(ignoredTags = (parts.filter.ignoredTags ++ entries).distinct)),
          )
        )
      case flag :: _ if flag.startsWith("-") => Left(CliParseError.Pattern(Help.flag(command, flag)))
      case token :: tail                     => loop(tail, parts.copy(projects = parts.projects :+ token))
    loop(args, TestParts(Nil, None, TestMode.Run, Nil, TestFilter.empty, histos.PlatformSelection.All, None))

  private def splitClean(
      command: String,
      args: List[String],
  ): Either[CliParseError, (List[String], CleanExtent)] =
    def loop(
        rest: List[String],
        projects: List[String],
        full: Boolean,
    ): Either[CliParseError, (List[String], CleanExtent)] =
      rest match
        case Nil =>
          val extent = if full then CleanExtent.Full else CleanExtent.Products
          Right((projects.reverse, extent))
        case "--full" :: tail =>
          if full then Left(CliParseError.Pattern(s"$command --full is already set"))
          else loop(tail, projects, true)
        case flag :: _ if flag.startsWith("-") =>
          Left(CliParseError.Pattern(Help.flag(command, flag)))
        case token :: tail =>
          loop(tail, token :: projects, full)
    loop(args, Nil, false)

  private def textValues[A](value: String)(parse: String => Either[CliParseError, A]): Either[CliParseError, List[A]] =
    histos.TextList
      .parse(List(value))
      .left
      .map(CliParseError.TextList(_))
      .flatMap: entries =>
        entries.foldLeft[Either[CliParseError, List[A]]](Right(Nil)): (acc, raw) =>
          for
            found <- acc
            next  <- parse(raw)
          yield found :+ next

  private def suitePatterns(raw: List[String]): Either[CliParseError, List[SuitePattern]] =
    raw.foldLeft[Either[CliParseError, List[SuitePattern]]](Right(Nil)): (acc, token) =>
      for
        have    <- acc
        pattern <- SuitePattern.from(token).left.map(CliParseError.SuitePattern(_))
      yield have :+ pattern

  private def publishTokens(raw: List[String]): IO[CliParseError, List[PublishToken]] =
    ZIO.foreach(raw): token =>
      ZIO.fromEither(PublishToken.from(token).left.map(error => CliParseError.Pattern(error.message)))

  private def deployment(raw: String): IO[CliParseError, DeploymentId] =
    ZIO.fromEither(DeploymentId.from(raw).left.map(error => CliParseError.Pattern(error.message)))

  private def doctorOf(
      area: Option[String],
      json: Boolean,
      preflight: Option[String],
      fix: Boolean,
      yes: Boolean,
      verbose: Boolean,
      projects: List[String],
  ): IO[CliParseError, Command] =
    val form   = if json then ReportForm.Json else ReportForm.Text
    val detail = if verbose then DoctorDetail.Verbose else DoctorDetail.Brief
    val mode   = FixMode.from(fix, yes)
    for
      scope <- ZIO.foreach(area)(raw =>
        ZIO.fromEither(DoctorScope.parse(raw).left.map(error => CliParseError.Pattern(error.message)))
      )
      job <- ZIO.foreach(preflight)(raw =>
        ZIO.fromEither(DoctorScope.preflight(raw).left.map(error => CliParseError.Pattern(error.message)))
      )
      names <- projectList("doctor", projects)
    yield Command.Doctor(scope, form, job, mode, detail, names)

  private def setupOf(from: Option[String], fix: Boolean, yes: Boolean): IO[CliParseError, Command] =
    val write   = if fix then PolicyWrite.Write else PolicyWrite.Preview
    val confirm = if yes then ZipxConfirm.Delete else ZipxConfirm.Ask
    setupSource(from).map(source => Command.Setup(source, write, confirm))

  private[histos] def setupSource(raw: Option[String]): IO[CliParseError, Option[SetupSource]] =
    raw match
      case None         => ZIO.succeed(None)
      case Some("zipx") => ZIO.succeed(Some(SetupSource.Zipx))
      case Some(text)   =>
        if text.isEmpty then ZIO.fail(CliParseError.Pattern("setup --from names zipx or a relative directory"))
        else
          scala.util.Try(Path.of(text)).toOption match
            case None =>
              ZIO.fail(CliParseError.Pattern("setup --from names zipx or a relative directory"))
            case Some(path) if path.isAbsolute =>
              ZIO.fail(CliParseError.Pattern("setup --from names zipx or a relative directory"))
            case Some(_) =>
              ZIO.succeed(Some(SetupSource.Directory(text)))

  private enum NamedRun:
    case Module(id: TaskId, platform: Option[histos.PlatformSelection])
    case Plugin(id: PluginTaskId)

  private def choice(raw: Option[String]): IO[CliParseError, AffectedChoice] =
    raw match
      case None       => ZIO.succeed(AffectedChoice.Unset)
      case Some(text) =>
        text.fromJson[List[String]] match
          case Left(_) =>
            ZIO.fail(CliParseError.Pattern("affected is a JSON list of module names"))
          case Right(Nil) =>
            ZIO.succeed(AffectedChoice.NoneSelected)
          case Right(names) if names.contains("all") =>
            ZIO.succeed(AffectedChoice.Everything)
          case Right(names) =>
            ZIO
              .foreach(names)(name => ZIO.fromEither(ProjectName.from(name)).mapError(CliParseError.ProjectName(_)))
              .map(parsed => AffectedChoice.Only(parsed))

  /** zio-cli reads an option only while it is the next token, so a flag after a target is still in `args`. No target is
    * the build. `--file` makes every target a repository-relative file.
    */
  private def fmtOf(check: Boolean, files: Boolean, args: List[String]): Either[CliParseError, Command] =
    val mode    = if check || args.contains("--check") then FormatMode.Check else FormatMode.Write
    val named   = files || args.contains("--file")
    val targets = args.filterNot(token => token == "--check" || token == "--file")
    targets.find(_.startsWith("-")) match
      case Some(flag) => Left(CliParseError.Fmt(FmtUsage.Flag(flag)))
      case None       =>
        val chosen =
          if named then
            targets
              .foldRight[Either[FmtUsage, List[Path]]](Right(Nil))((raw, rest) =>
                rest.flatMap(paths => path(raw).map(_ :: paths))
              )
              .flatMap(paths => NonEmptyChunk.fromIterableOption(paths).toRight(FmtUsage.NoFiles))
              .map(FormatTargets.Files(_))
              .left
              .map(CliParseError.Fmt(_))
          else
            parsedNames(targets).map(names =>
              NonEmptyChunk.fromIterableOption(names).fold(FormatTargets.Build)(FormatTargets.Projects(_))
            )
        chosen.map(Command.Fmt(_, mode))

  private def path(raw: String): Either[FmtUsage, Path] =
    scala.util.Try(Path.of(raw)).toOption match
      case None                            => Left(FmtUsage.BadPath(raw))
      case Some(found) if found.isAbsolute => Left(FmtUsage.Absolute(raw))
      case Some(found)                     => Right(found)

  private def projectList(
      command: String,
      projects: List[String],
  ): IO[CliParseError, List[ProjectName]] =
    projects.find(_.startsWith("-")) match
      case Some(flag) =>
        ZIO.fail(CliParseError.Pattern(Help.flag(command, flag)))
      case None => ZIO.fromEither(parsedNames(projects))

  private def parsedNames(raw: List[String]): Either[CliParseError, List[ProjectName]] =
    raw.foldLeft[Either[CliParseError, List[ProjectName]]](Right(Nil)): (acc, token) =>
      for
        have <- acc
        name <- ProjectName.from(token).left.map(CliParseError.ProjectName(_))
      yield have :+ name

  /** The same id `run` accepts: a module, `inspect`, `versions`, or a plugin task.
    */
  private def namedRun(
      raw: String,
      token: Option[String],
  ): IO[CliParseError, NamedRun] =
    if raw.contains('/') then
      token match
        case Some(_) => ZIO.fail(CliParseError.TaskPlatform(raw))
        case None    =>
          ZIO
            .fromEither(PluginTaskId.parse(raw))
            .mapBoth(
              error => CliParseError.BadPluginTask(error),
              NamedRun.Plugin(_),
            )
    else
      ZIO
        .fromEither(TaskId.from(raw))
        .mapError(_ => CliParseError.BadTaskId)
        .flatMap: id =>
          val task = id.builtIn
          token match
            case Some(_) if task =>
              ZIO.fail(CliParseError.TaskPlatform(id.value))
            case None                          => ZIO.succeed(NamedRun.Module(id, None))
            case Some("jvm" | "js" | "native") =>
              ZIO.fail(CliParseError.Retired("run <module> <platform>", "run <module> --platform <platform>"))
            case Some(_) => ZIO.fail(CliParseError.UnexpectedArguments)

  private def forgotten(raw: String): Either[CliParseError, ForgetTarget] =
    ForgetTarget
      .from(raw)
      .left
      .map:
        case ForgetFault.Namespace(error) => CliParseError.Namespace(error)
        case ForgetFault.Project(error)   => CliParseError.ProjectName(error)

  private def namespaces(from: String, to: String): Either[CliParseError, (CacheNamespace, CacheNamespace)] =
    for
      source <- CacheNamespace.from(from).left.map(CliParseError.Namespace(_))
      dest   <- CacheNamespace.from(to).left.map(CliParseError.Namespace(_))
    yield (source, dest)

  private def failure(error: ValidationError, args: List[String]): CliParseError =
    args match
      case "cache" :: "promote" :: _ =>
        error.validationErrorType match
          case ValidationErrorType.MissingValue | ValidationErrorType.InvalidArgument =>
            CliParseError.Pattern("cache promote needs --from and --to")
          case _ => reject(error, args)
      case "publish" :: ("check" | "local" | "snapshots" | "release" | "assets" | "promote" | "drop") :: _ =>
        reject(error, args)
      case "publish" :: _                                         => CliParseError.PublishForm
      case "preview" :: "publish" :: ("local" | "snapshots") :: _ => reject(error, args)
      case "preview" :: "publish" :: _                            => CliParseError.PublishForm
      case _                                                      => reject(error, args)

  private def completeQuery(args: List[String]): Either[CliParseError, CatalogQuery] =
    CatalogQuery.parse(args).toRight(CliParseError.Pattern("histos complete projects|modules|plugins|flags <command>"))

  private def shim(args: List[String]): Option[CliParseError] =
    args match
      case "self" :: _ =>
        Some(CliParseError.Pattern("histos self update is run by the installed shim\nhistos help self"))
      case "toolchain" :: "install" :: _ =>
        Some(
          CliParseError.Pattern(
            "histos toolchain install <version> is run by the installed shim\nhistos help toolchain"
          )
        )
      case "toolchain" :: "list" :: _ =>
        Some(CliParseError.Pattern("histos toolchain list is run by the installed shim\nhistos help toolchain"))
      case _ => None

  private def reject(
      error: ValidationError,
      args: List[String],
  ): CliParseError =
    shim(args) match
      case Some(held) => held
      case None       =>
        error.validationErrorType match
          case ValidationErrorType.CommandMismatch                                    => mismatched(args)
          case ValidationErrorType.InvalidArgument | ValidationErrorType.MissingValue =>
            CliParseError.MissingArgument
          case _ => CliParseError.Rejected

  private def mismatched(args: List[String]): CliParseError =
    args match
      case "cache" :: token :: _ =>
        CliParseError.UnknownCommand(
          token,
          Suggest.near(token, List("path", "list", "clean", "promote", "forget", "verify")),
        )
      case "deps" :: token :: _ =>
        CliParseError.UnknownCommand(
          token,
          Suggest.near(token, List("check", "update", "audit", "pr", "alert", "snapshot")),
        )
      case "preview" :: token :: _ =>
        CliParseError.UnknownCommand(
          token,
          Suggest.near(token, List("compile", "test", "publish", "clean", "run")),
        )
      case "setup" :: token :: _ =>
        CliParseError.UnknownCommand(token, Suggest.near(token, List("supply-chain")))
      case "help" :: token :: _ =>
        CliParseError.UnknownCommand(token, Suggest.near(token, Help.names))
      case head :: _ if roots.contains(head) =>
        CliParseError.UnknownCommand(head, Suggest.near(head, Help.names))
      case head :: _ =>
        CliParseError.UnknownRoot(head)
      case Nil =>
        CliParseError.UnknownRoot("")
end Grammar
