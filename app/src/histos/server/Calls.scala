package histos.server

import histos.jdk.{JdkRuntime, Sha256}
import histos.assembly.{Assemble, AssemblyPath}
import histos.cache.{CacheCleanMode, CacheForget, CacheVerify, ContentStore}
import histos.build.BuildEvent
import histos.cli.{Cli, CompileConsole, GraphText, Lines, Show, TestLogs}
import histos.theme.{Role, Theme}
import histos.report.{BuildFault, CallResult, Diagnostic, Observation, Rejection, Report, Stored, Tally, WorkflowFault}
import histos.testrun.{
  ModuleTest,
  ModuleTestError,
  SessionFeed,
  SuitePattern,
  TestEvidence,
  TestFeed,
  TestFilter,
  TestMode,
  TestRun,
  TestStatus,
  TestedCell,
}
import histos.preview.Plan
import histos.zinc.{CompileFeed, GraphCompile, GraphCompileError}
import histos.jdk.{Machine, Os}
import histos.load.{LoadError, LoadedBuild, Loader, PluginLink, PluginRuntime}
import histos.load.PluginFault
import histos.plugin.{
  ApiDigest,
  ClientId,
  CliParam,
  CommandIdentity,
  Interaction,
  InvocationContext,
  InvocationId,
  OfflineSelection,
  PluginArgs,
  PluginCoordinate,
  PluginDetail,
  PluginEvents,
  PluginRunError,
  PluginTaskId,
  ResolutionIntent,
}
import histos.publish.{
  IvyRoot,
  LauncherPin,
  LauncherScript,
  PinForm,
  PublishedShim,
  PublishRun,
  ReleaseError,
  ScriptError,
}
import histos.lock.{ExecutionKind, LockBlocked, LockMode, LockRefusal, LockStrategyError, LockTransactionError}
import histos.resolve.{
  BuildResolvers,
  DependencyLock,
  LockRepairError,
  LockStoreFault,
  PluginRequest,
  PluginUpdate,
  PrepareOutcome,
  PrepareRequest,
  Resolve,
  ResolveError,
}
import histos.schedule.{CacheConfig, CacheError, CacheNamespace, Parallelism, RemoteCache}
import histos.workspace.{IoFailure, IoFault}
import histos.task.{RunId, TaskError, TaskId, TaskResult}
import histos.native.NativeOrigin
import histos.toolchain.{Runtimes, Survey}
import histos.version.VersionTask
import histos.workflow.{CiBranch, CiError, RenderingShip, Workflow, WorkflowAction}
import histos.{
  BuildError,
  Module,
  Platform,
  ProjectGraph,
  ProjectName,
  Publication,
  Publishing,
  Sona,
  ToolchainIdentity,
}

import zio.json.*
import zio.{Chunk, Exit, Fiber, IO, Promise, Random, Ref, Scope, UIO, URIO, ZIO, ZLayer}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicReference

/** One CLI message, sent as a frame or kept for a tool result. */
final class Say private (
    private val send: Message => IO[ServerError, Unit],
    private val minted: AtomicReference[Option[String]],
    private val kept: AtomicReference[Option[Observation]],
    private val noted: AtomicReference[Chunk[Diagnostic]],
):
  def this(send: Message => IO[ServerError, Unit]) =
    this(
      send,
      new AtomicReference[Option[String]](None),
      new AtomicReference[Option[Observation]](None),
      new AtomicReference[Chunk[Diagnostic]](Chunk.empty),
    )

  def apply(message: Message): IO[ServerError, Unit] = send(enrich(message))

  /** Buffers filled during the run belong on the report. A fault is already complete. */
  private def enrich(message: Message): Message =
    message match
      case Message.Done(CallResult.Reported(report)) =>
        Message.Done(
          CallResult.Reported(
            report.copy(
              run = report.run.orElse(minted.get),
              observation = report.observation.orElse(kept.get),
              diagnostics = if report.diagnostics.isEmpty then noted.get else report.diagnostics,
            )
          )
        )
      case other => other

  /** The id [[Calls.tracked]] minted. Not read back from the transcript. */
  def mint(id: histos.task.RunId): UIO[Unit] =
    ZIO.succeed(minted.set(Some(id.value))).unit

  def keep(observation: Observation): UIO[Unit] =
    ZIO.succeed(kept.set(Some(observation))).unit

  def forget: UIO[Unit] =
    ZIO.succeed(kept.set(None)).unit

  def run: UIO[Option[String]] = ZIO.succeed(minted.get)

  def observation: UIO[Option[Observation]] = ZIO.succeed(kept.get)

  /** The chunk read once at the end of compile or test. Cells append on the console ref, not here. */
  def note(found: Chunk[Diagnostic]): UIO[Unit] =
    ZIO.succeed(noted.set(found)).unit

  def diagnostics: UIO[Chunk[Diagnostic]] = ZIO.succeed(noted.get)

  /** Inner watch iterations keep their text and do not end the session. */
  def dropExit: Say =
    new Say(
      {
        case Message.Done(CallResult.Fault(fault)) =>
          val err = fault.message
          if err.isEmpty then ZIO.unit else send(Message.Event(BuildEvent.Err(err)))
        case Message.Done(CallResult.Reported(_)) => ZIO.unit
        case other                                => send(other)
      },
      minted,
      kept,
      noted,
    )

  /** [[dropExit]], and the result the inner call finished with lands in `finished`. */
  def dropExitInto(finished: Ref[Option[CallResult]]): Say =
    val dropped = dropExit
    new Say(
      {
        case done @ Message.Done(result) => finished.set(Some(result)) *> dropped.send(done)
        case other                       => dropped.send(other)
      },
      minted,
      kept,
      noted,
    )
end Say

object Say:
  def frames(sink: histos.bsp.FrameQueue, socket: Path): Say =
    val minted = new AtomicReference[Option[String]](None)
    val kept   = new AtomicReference[Option[Observation]](None)
    val noted  = new AtomicReference[Chunk[Diagnostic]](Chunk.empty)
    new Say(
      message => sink.offer(wire(message)).mapError(_ => ServerError.Io(ServerIo.Write(socket))),
      minted,
      kept,
      noted,
    )

  def record(repo: Path, feeds: Ref[Chunk[Feed]]): UIO[Say] =
    Ref.make(Show.start).map { shown =>
      new Say({
        case Message.Event(event) =>
          feeds.update(_ :+ Feed.Event(event)) *> histos.mcp.Notice.show(repo, shown, event)
        case Message.Done(result) => feeds.update(_ :+ Feed.Done(result))
        case _                    => ZIO.unit
      })
    }

  private[histos] def wire(message: Message): String = message.toJson
end Say

/** One graph command, written as the CLI would print it. */
object Calls:
  def graph(
      graph: ProjectGraph,
      plugins: PluginRuntime,
      say: Say,
  ): IO[ServerError, Unit] =
    told(say, GraphText.render(graph, plugins.links)) *> ok(say)

  /** One name per line. An empty answer is only the terminal frame. */
  def catalog(graph: ProjectGraph, kind: CatalogQuery, say: Say): IO[ServerError, Unit] =
    val lines = kind match
      case CatalogQuery.Projects => graph.projects.map(_.name.value)
      case CatalogQuery.Modules  =>
        graph.projects.collect { case module: Module => module.name.value }
      case CatalogQuery.Plugins =>
        graph.plugins.flatMap(_.contribution.commands.map(_.name.value))
      case CatalogQuery.Flags(command) =>
        graph.plugins.flatMap(_.contribution.commands).filter(_.name.value == command).flatMap { spec =>
          spec.params.collect { case CliParam.Flag(name) => s"--${name.value}" }
        }
    ZIO.foreachDiscard(lines)(line => told(say, line)) *> ok(say)

  def withdraw(
      repo: Path,
      graph: ProjectGraph,
      machine: Machine,
      say: Say,
  ): ZIO[IvyRoot, ServerError, Unit] =
    histos.publish.LocalWithdraw
      .run(repo, graph, machine)
      .foldZIO(
        failure => finish(say, CallResult.Fault(BuildFault.Publish(failure))),
        report => told(say, report.lines.mkString("\n")) *> ok(say),
      )

  def publishCheck(
      repo: Path,
      graph: ProjectGraph,
      machine: Machine,
      jdk: JdkRuntime,
      tokens: List[String],
      scope: histos.publish.ProofScope,
      say: Say,
      launcher: ApiDigest,
      plugins: Option[histos.load.PluginRuntime] = None,
  ): ZIO[Resolve & ContentStore, ServerError, Unit] =
    publishCheckPrepared(repo, graph, machine, jdk, tokens, scope, say, launcher, plugins, None)

  private[histos] def publishCheckPrepared(
      repo: Path,
      graph: ProjectGraph,
      machine: Machine,
      jdk: JdkRuntime,
      tokens: List[String],
      scope: histos.publish.ProofScope,
      say: Say,
      launcher: ApiDigest,
      plugins: Option[histos.load.PluginRuntime],
      prepared: Option[histos.build.BuildRuntime],
  ): ZIO[Resolve & ContentStore, ServerError, Unit] =
    layout(say, graph) *>
      CompileConsole.open(repo, graph.moduleColumn).flatMap { console =>
        reported(
          repo,
          say,
          console,
          histos.publish.PublishRun.checkPrepared(
            repo,
            graph,
            tokens,
            jdk,
            machine.env,
            launcher,
            scope,
            feed => speak(say, console, feed).ignore,
            hear(say),
            plugins,
            prepared,
          ),
        )
      }

  def publishLocal(
      repo: Path,
      graph: ProjectGraph,
      build: histos.HistosBuild,
      machine: Machine,
      jdk: JdkRuntime,
      tokens: List[String],
      scope: histos.publish.ProofScope,
      say: Say,
      launcher: ApiDigest,
      plugins: Option[histos.load.PluginRuntime] = None,
  ): ZIO[Resolve & ContentStore & IvyRoot, ServerError, Unit] =
    layout(say, graph) *>
      CompileConsole.open(repo, graph.moduleColumn).flatMap { console =>
        reported(
          repo,
          say,
          console,
          PublishRun.local(
            repo,
            graph,
            build,
            tokens,
            jdk,
            machine.env,
            launcher,
            scope,
            feed => speak(say, console, feed).ignore,
            hear(say),
            plugins,
          ),
        )
      }

  def publishSnapshots(
      repo: Path,
      graph: ProjectGraph,
      build: histos.HistosBuild,
      machine: Machine,
      jdk: JdkRuntime,
      tokens: List[String],
      say: Say,
      launcher: ApiDigest,
      plugins: Option[histos.load.PluginRuntime] = None,
  ): ZIO[Resolve & ContentStore, ServerError, Unit] =
    layout(say, graph) *>
      CompileConsole.open(repo, graph.moduleColumn).flatMap { console =>
        reported(
          repo,
          say,
          console,
          PublishRun.snapshots(
            repo,
            graph,
            build,
            tokens,
            jdk,
            machine.env,
            launcher,
            feed => speak(say, console, feed).ignore,
            hear(say),
            plugins,
          ),
        )
      }

  def publishGithub(
      repo: Path,
      graph: ProjectGraph,
      build: histos.HistosBuild,
      machine: Machine,
      jdk: JdkRuntime,
      tokens: List[String],
      say: Say,
      launcher: ApiDigest,
      plugins: Option[histos.load.PluginRuntime] = None,
  ): ZIO[Resolve & ContentStore, ServerError, Unit] =
    layout(say, graph) *>
      CompileConsole.open(repo, graph.moduleColumn).flatMap { console =>
        reported(
          repo,
          say,
          console,
          PublishRun.github(
            repo,
            graph,
            build,
            tokens,
            jdk,
            machine.env,
            launcher,
            feed => speak(say, console, feed).ignore,
            hear(say),
            plugins,
          ),
        )
      }

  def publishRelease(
      repo: Path,
      graph: ProjectGraph,
      build: histos.HistosBuild,
      machine: Machine,
      jdk: JdkRuntime,
      tokens: List[String],
      automatic: Boolean,
      say: Say,
      launcher: ApiDigest,
      plugins: Option[histos.load.PluginRuntime] = None,
  ): ZIO[Resolve & ContentStore, ServerError, Unit] =
    layout(say, graph) *>
      CompileConsole.open(repo, graph.moduleColumn).flatMap { console =>
        released(
          repo,
          say,
          console,
          PublishRun.release(
            repo,
            graph,
            build,
            tokens,
            jdk,
            machine.env,
            automatic,
            launcher,
            feed => speak(say, console, feed).ignore,
            hear(say),
            plugins,
          ),
        )
      }

  def promote(repo: Path, machine: Machine, id: String, say: Say): IO[ServerError, Unit] =
    changed(say, PublishRun.promote(repo, machine.env, id, hear(say)))

  def drop(
      repo: Path,
      graph: ProjectGraph,
      machine: Machine,
      id: String,
      say: Say,
  ): IO[ServerError, Unit] =
    changed(say, PublishRun.drop(repo, graph, machine.env, id, hear(say)))

  def publishAssets(
      repo: Path,
      graph: ProjectGraph,
      machine: Machine,
      tokens: List[String],
      say: Say,
  ): IO[ServerError, Unit] =
    PublishRun
      .assets(repo, graph, tokens, machine.env)
      .foldZIO(
        failure => finish(say, CallResult.Fault(BuildFault.Release(failure.message))),
        report =>
          val shown  = if report.anyFailed then report.uploaded else report.lines
          val result =
            if report.anyFailed then CallResult.Fault(BuildFault.Release(report.failed.mkString("\n")))
            else CallResult.reported()
          told(say, shown.mkString("\n")) *> finish(say, result),
      )

  private[histos] def released[R](
      repo: Path,
      say: Say,
      console: histos.cli.CompileConsole.Session,
      ran: ZIO[R, ReleaseError, histos.publish.ReleaseReport],
  ): ZIO[R, ServerError, Unit] =
    ran.foldZIO(
      failure =>
        console.announce((text, role) => status(say, text, role)) *>
          finishNoted(
            repo,
            say,
            console,
            List(console.observation),
            CallResult.Fault(releaseFault(failure)),
          ),
      report =>
        val shown =
          if report.anyFailed then report.refused ++ report.held ++ report.deployed.map(_.line)
          else report.lines
        val result =
          if report.anyFailed then CallResult.Fault(BuildFault.Release(report.failed.mkString("\n")))
          else CallResult.reported()
        console.announce((text, role) => status(say, text, role)) *>
          told(say, shown.mkString("\n")) *>
          finishNoted(repo, say, console, List(console.observation), result),
    )

  private def changed(say: Say, ran: IO[ReleaseError, Unit]): IO[ServerError, Unit] =
    ran.foldZIO(
      failure => finish(say, CallResult.Fault(BuildFault.Release(failure.message))),
      _ => ok(say),
    )

  private def reported[R](
      repo: Path,
      say: Say,
      console: histos.cli.CompileConsole.Session,
      ran: ZIO[R, histos.publish.LocalPublishError, histos.publish.PublishRun.Report],
  ): ZIO[R, ServerError, Unit] =
    ran.foldZIO(
      failure =>
        console.announce((text, role) => status(say, text, role)) *>
          finishNoted(
            repo,
            say,
            console,
            List(console.observation),
            CallResult.Fault(BuildFault.Publish(failure)),
          ),
      report =>
        console.announce((text, role) => status(say, text, role)) *>
          told(say, report.lines.mkString("\n")) *> finishNoted(
            repo,
            say,
            console,
            List(console.observation),
            CallResult.reported(),
          ),
    )

  /** `compiled` fires once the program's compile is done, before it links and starts. */
  def run(
      repo: Path,
      graph: ProjectGraph,
      jdk: JdkRuntime,
      machine: Machine,
      id: String,
      platform: Option[histos.PlatformSelection],
      launch: histos.server.RunLaunch,
      args: List[String],
      say: Say,
      compiled: UIO[Unit],
      relay: histos.process.RunRelay = histos.process.RunRelay.Closed,
      main: Option[histos.MainClass] = None,
      plugins: Option[histos.load.PluginRuntime] = None,
      versions: Option[histos.ScalaSelection] = None,
  ): ZIO[Resolve & ContentStore & histos.resolve.ResolutionService, ServerError, Unit] =
    opened(say) { remote =>
      CompileConsole
        .open(repo)
        .flatMap: console =>
          Ref
            .make(0)
            .zip(Runtimes.read(machine, graph.runnerTools.nodePath))
            .flatMap: (exit, runtimes) =>
              histos.program.Program
                .console(
                  repo,
                  graph,
                  id,
                  jdk,
                  runtimes,
                  platform,
                  launch,
                  args,
                  relay,
                  feed => speak(say, console, feed).ignore,
                  console.announce((text, role) => status(say, text, role).ignore) *> compiled,
                  main,
                  plugins,
                  versions,
                )
                .provideSomeLayer(ZLayer.succeed(remote))
                .foreach:
                  case histos.program.ProgramFeed.Begin(module, version, target) =>
                    told(say, s"${module.value} ${version.value} ${target.token}")
                  case histos.program.ProgramFeed.Out(text) => told(say, text)
                  case histos.program.ProgramFeed.Err(text) =>
                    errLine(say, text)
                  case histos.program.ProgramFeed.Bytes(data) =>
                    say(Message.Output(histos.server.RunBytes.encode(data)))
                  case histos.program.ProgramFeed.Exited(_, _, _, code) =>
                    ZIO.when(code != 0)(exit.set(code)).unit
                .foldZIO(
                  {
                    case error: histos.program.ProgramError =>
                      val announced = error match
                        case histos.program.ProgramError.Compile(_) =>
                          console.announce((text, role) => status(say, text, role))
                        case _ => ZIO.unit
                      val result = Faults.programStopped(error) match
                        case Some(why) => CallResult.Fault(why)
                        case None      => CallResult.reported(error.message)
                      announced *> finishNoted(
                        repo,
                        say,
                        console,
                        List(console.observation),
                        result,
                      )
                    case error: ServerError => ZIO.fail(error)
                  },
                  _ =>
                    exit.get.flatMap: code =>
                      finishNoted(
                        repo,
                        say,
                        console,
                        List(console.observation),
                        CallResult.reported(program = Some(code)),
                      ),
                )
    }

  def client(
      repo: Path,
      graph: ProjectGraph,
      module: ProjectName,
      jdk: JdkRuntime,
      machine: Machine,
      say: Say,
  ): ZIO[Resolve & ContentStore & histos.resolve.ResolutionService, ServerError, Unit] =
    opened(say) { remote =>
      CompileConsole
        .open(repo)
        .flatMap: console =>
          Runtimes
            .read(machine, graph.runnerTools.nodePath)
            .flatMap: runtimes =>
              histos.program.Program
                .link(
                  repo,
                  graph,
                  module.value,
                  histos.program.ClientBinary.destination(repo),
                  jdk,
                  runtimes,
                  feed => speak(say, console, feed).ignore,
                )
                .provideSomeLayer(ZLayer.succeed(remote))
                .foldZIO(
                  error =>
                    val announced = error match
                      case histos.program.ProgramError.Compile(_) =>
                        console.announce((text, role) => status(say, text, role))
                      case _ => ZIO.unit
                    val result = Faults.programStopped(error) match
                      case Some(why) => CallResult.Fault(why)
                      case None      => CallResult.reported(error.message)
                    announced *> finishNoted(
                      repo,
                      say,
                      console,
                      List(console.observation),
                      result,
                    )
                  ,
                  path =>
                    told(say, path.toString) *> finishNoted(
                      repo,
                      say,
                      console,
                      List(console.observation),
                      CallResult.reported(),
                    ),
                )
    }

  def task(
      repo: Path,
      graph: ProjectGraph,
      plugins: PluginRuntime,
      machine: Machine,
      id: String,
      args: PluginArgs,
      say: Say,
      caller: Option[histos.plugin.InvocationContext] = None,
      events: histos.plugin.PluginEvents.Invocation = histos.plugin.PluginEvents.closedInvocation,
  ): ZIO[Resolve & histos.load.Loader & ContentStore & histos.resolve.ResolutionService, ServerError, Unit] =
    taskPrepared(repo, graph, plugins, machine, id, args, say, caller, events, None)

  private[histos] def taskPrepared(
      repo: Path,
      graph: ProjectGraph,
      plugins: PluginRuntime,
      machine: Machine,
      id: String,
      args: PluginArgs,
      say: Say,
      caller: Option[histos.plugin.InvocationContext],
      events: histos.plugin.PluginEvents.Invocation,
      prepared: Option[histos.build.BuildRuntime],
  ): ZIO[Resolve & histos.load.Loader & ContentStore & histos.resolve.ResolutionService, ServerError, Unit] =
    TaskId.from(id) match
      case Left(error)                             => fault(say, BuildFault.Task(error))
      case Right(found) if found == TaskId.Inspect =>
        if args != PluginArgs.empty then reject(say, Rejection.TaskArguments(found.value))
        else told(say, graph.projects.map(_.name.value).mkString(",")) *> ok(say)
      case Right(found) if found == TaskId.Versions =>
        if args != PluginArgs.empty then reject(say, Rejection.TaskArguments(found.value))
        else
          VersionTask
            .fromRepo(graph, repo, machine.env)
            .foldZIO(
              error => fault(say, BuildFault.Task(error)),
              result => told(say, result.render) *> ok(say),
            )
      case Right(found) if found == TaskId.Doc =>
        if args != PluginArgs.empty then reject(say, Rejection.TaskArguments(found.value))
        else
          histos.doc.DocTask
            .fromRepo(graph, repo, machine, plugins, prepared)
            .foldZIO(
              error => fault(say, BuildFault.Task(error)),
              result => told(say, result.render) *> ok(say),
            )
      case Right(found) if found == TaskId.Host =>
        if args != PluginArgs.empty then reject(say, Rejection.TaskArguments(found.value))
        else
          HostTask
            .fromRepo(repo, machine)
            .foldZIO(
              error => fault(say, BuildFault.Task(error)),
              result => told(say, result.render) *> ok(say),
            )
      case Right(_) =>
        PluginTaskId.parse(id) match
          case Left(error)   => fault(say, BuildFault.PluginTask(error))
          case Right(taskId) => plugin(plugins, taskId, args, say, caller, events)

  def toolchain(
      machine: Machine,
      graph: ProjectGraph,
      say: Say,
  ): IO[ServerError, Unit] =
    Survey
      .read(machine, graph)
      .foldZIO(
        error => told(say, Survey.shown(error)) *> fault(say, BuildFault.Survey(error)),
        found => told(say, Survey.text(found)) *> ok(say),
      )

  def resolve(
      repo: Path,
      apiJar: Path,
      action: ResolveAction,
      say: Say,
      native: histos.native.NativeOrigin,
      desk: ConsentDesk,
      caller: Option[InvocationContext],
      lock: Option[LockMode] = None,
  ): ZIO[Resolve & Loader, ServerError, Unit] =
    resolveWork(repo, apiJar, action, native, desk, caller, lock).foldZIO(
      {
        case error: LoadError    => fault(say, BuildFault.Load(error))
        case error: ResolveError => fault(say, BuildFault.Resolve(error))
      },
      text => told(say, text) *> ok(say),
    )

  /** Load the graph, then solve and commit once. Check and verify load that generation. Update replaces the plugin
    * section with the graph's ship pins. A locked load fetches those pins and does not solve them. The adopted graph is
    * not the update input.
    */
  def resolveWork(
      repo: Path,
      apiJar: Path,
      action: ResolveAction,
      native: histos.native.NativeOrigin,
      desk: ConsentDesk,
      caller: Option[InvocationContext],
      lock: Option[LockMode] = None,
  ): ZIO[Loader & Resolve, LoadError | ResolveError, String] =
    LockDisposition.unapplied(Call.Resolve(action), lock) match
      case Some(mode) => ZIO.fail(LockDisposition.refused(mode))
      case None       => resolveBody(repo, apiJar, action, native, desk, caller, lock)

  /** Re-read retained snapshot locators through the session desk. No selector is every retained locator. An absent mode
    * is the desk strategy, so the caller's execution kind chooses offer or frozen. An unattended offer is consent, not
    * a successful write.
    */
  private[histos] def refresh(
      desk: ConsentDesk,
      repo: Path,
      selectors: List[ProjectName],
      lock: Option[LockMode],
      caller: Option[InvocationContext],
  ): IO[ResolveError, String] =
    val request = PrepareRequest(
      refreshContext(caller, selectors),
      ResolutionIntent.Inherit,
      PluginEvents.closedInvocation,
      lock,
      refresh = true,
    )
    val path = repo.resolve("dependencies.lock")
    for
      before  <- readLockText(path)
      outcome <- desk.prepare(request).mapError(refreshFailure)
      text    <- refreshText(outcome, before, path, request.context.interaction)
    yield text

  private def resolveBody(
      repo: Path,
      apiJar: Path,
      action: ResolveAction,
      native: histos.native.NativeOrigin,
      desk: ConsentDesk,
      caller: Option[InvocationContext],
      lock: Option[LockMode],
  ): ZIO[Loader & Resolve, LoadError | ResolveError, String] =
    val followed: ZIO[Loader & Resolve, LoadError | ResolveError, String] =
      action match
        case ResolveAction.Update =>
          for
            prior <- Resolve.readLock(repo).catchSome { case ResolveError.NoLock(_) =>
              ZIO.succeed(DependencyLock(Nil))
            }
            built <- generation(_.loadLocked(repo, apiJar, prior))
            requests = pluginRequests(built.graph)
            plugins <- Resolve.planPlugins(requests, BuildResolvers(built.graph.resolvers))
            updated <- Resolve.update(
              repo,
              built.graph,
              BuildResolvers(built.graph.resolvers),
              native,
              PluginUpdate.Replace(plugins),
            )
          yield updated
        case ResolveAction.Check =>
          generation(_.load(repo, apiJar)).flatMap(built => checkLock(repo, built.graph, native))
        case ResolveAction.Verify =>
          for
            built <- generation(_.load(repo, apiJar))
            text  <- Resolve.verify(
              repo,
              built.graph,
              BuildResolvers(built.graph.resolvers),
              native,
            )
          yield text
        case ResolveAction.Refresh(selectors) =>
          refresh(desk, repo, selectors, lock, caller)
    followed.flatMap: text =>
      action match
        case ResolveAction.Refresh(_) => ZIO.succeed(text)
        case _                        =>
          Resolve
            .readLock(repo)
            .map(lock => DependencyLock.withEvictions(text, lock))

  private[histos] def checkLock(
      repo: Path,
      graph: ProjectGraph,
      native: histos.native.NativeOrigin,
  ): ZIO[Resolve, ResolveError, String] =
    val resolvers = BuildResolvers(graph.resolvers)
    Resolve.check(repo, graph, resolvers, native).tap(_ => Resolve.checkPlugins(repo, pluginRequests(graph), resolvers))

  private def refreshContext(caller: Option[InvocationContext], selectors: List[ProjectName]): InvocationContext =
    val command = CommandIdentity.Refresh(selectors)
    caller match
      case Some(found) => found.copy(command = command)
      case None        =>
        InvocationContext(
          InvocationId.derive("resolve-refresh"),
          ClientId("cli"),
          command,
          ExecutionKind.Local,
          Interaction.Offers,
          OfflineSelection.Online,
        )

  private def refreshText(
      outcome: PrepareOutcome,
      before: String,
      path: Path,
      interaction: Interaction,
  ): IO[ResolveError, String] =
    outcome match
      case PrepareOutcome.Selected(_) =>
        ZIO.succeed("no locator changed\nNo lock write.")
      case PrepareOutcome.Offered(offer) =>
        interaction match
          case Interaction.Unattended =>
            ZIO.fail(ResolveError.Transaction(LockTransactionError.ConsentRequired(offer.proposal)))
          case Interaction.Offers =>
            ZIO.succeed(s"snapshot refresh offered ${offer.proposal.value}\nNo lock write.")
      case PrepareOutcome.Committed(_, _) =>
        readLockText(path).map: after =>
          val names = changedLocators(before, after)
          s"snapshot refresh committed\nlocators ${names.mkString(",")}"
      case PrepareOutcome.Blocked(blocked) =>
        ZIO.fail(blockedFailure(blocked))

  private def changedLocators(before: String, after: String): List[String] =
    val previous = retainLines(before).toMap
    retainLines(after).flatMap: (name, digest) =>
      previous.get(name) match
        case Some(old) if old != digest => List(name)
        case Some(_)                    => Nil
        case None                       => List(name)

  private def retainLines(text: String): List[(String, String)] =
    text.linesIterator.foldLeft(List.empty[(String, String)]): (acc, line) =>
      line.split(" ", -1).toList match
        case "retain" :: name :: digest :: Nil => acc :+ ((name, digest))
        case _                                 => acc

  private def readLockText(path: Path): IO[ResolveError, String] =
    ZIO
      .attemptBlocking:
        if Files.isRegularFile(path) then Files.readString(path, StandardCharsets.UTF_8) else ""
      .mapError(_ => ResolveError.Io(IoFailure(path, IoFault.Read)))

  private def refreshFailure(error: LockRepairError): ResolveError =
    ConsentDesk.reportOf(error) match
      case ConsentReport.Transaction(typed) => typed
      case ConsentReport.Corrupt(detail)    => ResolveError.LockDetail(detail)
      case ConsentReport.Unreported(found)  => unreported(found)

  private def unreported(error: LockRepairError): ResolveError =
    error match
      case LockRepairError.Transaction(typed) => ResolveError.Transaction(typed)
      case LockRepairError.Solve(detail)      => ResolveError.LockDetail(detail)
      case LockRepairError.Strategy(found)    => ResolveError.LockDetail(strategyDetail(found))
      case LockRepairError.Store(fault)       => storeFailure(fault)
      case LockRepairError.Transition(_, _)   =>
        ResolveError.LockDetail(PluginDetail("the lock repair transition is illegal"))

  private def strategyDetail(error: LockStrategyError): PluginDetail =
    error match
      case LockStrategyError.Configuration(detail) => detail
      case LockStrategyError.Adapter(detail)       => detail
      case LockStrategyError.Policy(detail)        => detail

  private def storeFailure(fault: LockStoreFault): ResolveError =
    fault match
      case LockStoreFault.Corrupt(detail)   => ResolveError.LockDetail(detail)
      case LockStoreFault.StaleBase         => ResolveError.LockDetail(PluginDetail("the lock revision moved"))
      case LockStoreFault.Unreadable        => ResolveError.LockDetail(PluginDetail("the lock could not be read"))
      case LockStoreFault.Unwritable        => ResolveError.LockDetail(PluginDetail("the lock could not be written"))
      case LockStoreFault.AtomicUnavailable =>
        ResolveError.Transaction(LockTransactionError.AtomicUnavailable)

  private def blockedFailure(blocked: LockBlocked): ResolveError =
    blocked.refusal match
      case LockRefusal.FrozenDrift    => ResolveError.Transaction(LockTransactionError.Unapplied(LockMode.Frozen))
      case LockRefusal.Policy(detail) => ResolveError.LockDetail(detail)

  private def pluginRequests(graph: ProjectGraph): List[PluginRequest] =
    graph.coordinates.collect:
      case PluginCoordinate.Published(dependency, link) => PluginRequest.Dep(dependency, link)

  private def generation[A](
      load: Loader => ZIO[Scope, LoadError, A]
  ): ZIO[Loader, LoadError, A] =
    ZIO.serviceWithZIO[Loader] { loader =>
      for
        scope  <- Scope.make
        result <- scope.extend(load(loader)).ensuring(scope.close(Exit.unit))
      yield result
    }

  def workflow(
      repo: Path,
      loaded: LoadedBuild,
      action: WorkflowAction,
      say: Say,
  ): IO[ServerError, Unit] =
    (rendering zip shim).foldZIO(
      why => fault(say, why),
      (ship, sha) => workflow(repo, loaded, action, say, ship, sha),
    )

  /** The rendering ship and the shim digest are arguments. [[workflow]] reads both from the launcher jar. */
  private[histos] def workflow(
      repo: Path,
      loaded: LoadedBuild,
      action: WorkflowAction,
      say: Say,
      ship: RenderingShip,
      sha: Sha256,
  ): IO[ServerError, Unit] =
    sonaOf(loaded).flatMap(sona =>
      workflowWork(repo, loaded.graph, sona, action, ship, sha).foldZIO(
        why => fault(say, why),
        file => told(say, file.toString) *> ok(say),
      )
    )

  /** The build's `sona`, closed over the idle stock. Check and update read secrets and follow-up. They do not publish.
    */
  def sonaOf(loaded: LoadedBuild): UIO[Publishing] =
    ZIO.service[Publishing].provideLayer(ZLayer.succeed(Sona.idle) >>> loaded.build.sona)

  /** Workflow files and launcher scripts. The pin is not advanced. */
  /** Each file the run changed, or would change under a check, is a line. A check that found one, or any fault, is a
    * failed run.
    */
  def format(
      repo: Path,
      graph: ProjectGraph,
      targets: histos.format.FormatTargets,
      mode: histos.format.FormatMode,
      say: Say,
  ): ZIO[histos.resolve.ResolutionService & histos.format.Formatters, ServerError, Unit] =
    histos.format.FormatRun
      .run(repo, graph, targets, mode)
      .foldZIO(
        why => fault(say, BuildFault.Format(why)),
        report =>
          ZIO.foreachDiscard(report.detail)(told(say, _)) *>
            (if report.failed then finish(say, CallResult.reported(report.summary))
             else told(say, report.summary) *> ok(say)),
      )

  def workflowWork(
      repo: Path,
      graph: ProjectGraph,
      sona: Publishing,
      action: WorkflowAction,
  ): IO[BuildFault, Path] =
    rendering.flatMap: ship =>
      shim.flatMap: sha =>
        workflowWork(repo, graph, sona, action, ship, sha)

  private[histos] def workflowWork(
      repo: Path,
      graph: ProjectGraph,
      sona: Publishing,
      action: WorkflowAction,
      ship: RenderingShip,
      sha: Sha256,
  ): IO[BuildFault, Path] =
    val present = action match
      case WorkflowAction.Check  => Workflow.present(repo).mapError(files)
      case WorkflowAction.Update => ZIO.unit
    present *> CiBranch
      .read(repo)
      .mapError(files)
      .flatMap: branch =>
        val rendered = action match
          case WorkflowAction.Check =>
            Workflow.check(repo, graph, sona)(using branch, ship).mapError(refused)
          case WorkflowAction.Update =>
            Workflow.update(repo, graph, sona)(using branch, ship).mapError(refused)
        val scripts = action match
          case WorkflowAction.Check =>
            LauncherScript.check(repo, sha).mapError(scriptsFault)
          case WorkflowAction.Update =>
            LauncherScript.update(repo, sha).mapError(scriptsFault)
        rendered *> scripts.as(Workflow.path(repo))

  private def rendering: IO[BuildFault, RenderingShip] =
    ToolchainIdentity.loaded match
      case None        => ZIO.fail(files(CiError.NoShip))
      case Some(found) =>
        ZIO.fromEither(RenderingShip.from(found.commit)).mapError(files)

  private def shim: IO[BuildFault, Sha256] =
    ZIO.fromEither(PublishedShim.load).mapError(scriptsFault)

  private def scriptsFault(error: ScriptError): BuildFault =
    BuildFault.Workflow(WorkflowFault.Scripts(error))

  private def files(error: CiError): BuildFault =
    BuildFault.Workflow(WorkflowFault.Files(error))

  /** A graph fault from the wiring's jobs is the broken graph the loader would have named. */
  private def refused(error: CiError | BuildError | histos.testrun.TestSelectionError): BuildFault =
    error match
      case ci: CiError                                  => files(ci)
      case graph: BuildError                            => BuildFault.Load(LoadError.BrokenGraph(graph))
      case selection: histos.testrun.TestSelectionError =>
        BuildFault.Test(ModuleTestError.Scoped(histos.testrun.ScopedTestFailure.Selection(selection)))

  def version(repo: Path, text: String, say: Say): IO[ServerError, Unit] =
    ZIO.succeed(histos.ApiClock.versionLines(text)).flatMap(shown => told(say, shown) *> ok(say))

  def cachePath(say: Say): ZIO[ContentStore, ServerError, Unit] =
    ZIO.serviceWithZIO[ContentStore] { store =>
      told(say, store.root.toString) *> ok(say)
    }

  def cacheList(say: Say): ZIO[ContentStore, ServerError, Unit] =
    ZIO
      .serviceWithZIO[ContentStore](_.list)
      .foldZIO(
        error => fault(say, BuildFault.Cache(error)),
        entries =>
          val text =
            if entries.isEmpty then ""
            else
              entries
                .map(entry => s"${entry.digest.value} ${entry.bytes}")
                .mkString("\n")
          told(say, text) *> ok(say),
      )

  def cacheClean(
      mode: CacheCleanMode,
      say: Say,
  ): ZIO[ContentStore, ServerError, Unit] =
    ZIO
      .serviceWithZIO[ContentStore]: store =>
        zio.Clock.instant
          .flatMap(now => store.clean(now, ContentStore.Retention, mode))
      .foldZIO(
        error => fault(say, BuildFault.Cache(error)),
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
          told(say, text) *> ok(say),
      )

  /** A namespace purge opens a writer even on a laptop. A module drops that module's local compile hits. */
  def cacheForget(repo: Path, target: ForgetTarget, say: Say): ZIO[ContentStore, ServerError, Unit] =
    target match
      case ForgetTarget.Namespace(namespace) =>
        ZIO
          .scoped(CacheConfig.processEnv.flatMap(env => CacheConfig.openWriter(env, namespace).flatMap(_.purge)))
          .foldZIO(
            error => fault(say, BuildFault.Remote(error)),
            _ => told(say, s"forgot ${namespace.token}") *> ok(say),
          )
      case ForgetTarget.Module(name) =>
        ZIO
          .serviceWithZIO[ContentStore](store => CacheForget.module(repo, store, name))
          .foldZIO(
            {
              case found: CacheError => fault(say, BuildFault.Cache(found))
              case found: IoFailure  => fault(say, BuildFault.Io(found))
            },
            _ => told(say, s"forgot ${name.value}") *> ok(say),
          )

  /** Recompile stored hits. A named module is a run that failed. An empty list verified. */
  def cacheVerify(
      repo: Path,
      graph: ProjectGraph,
      projects: List[ProjectName],
      jdk: JdkRuntime,
      machine: Machine,
      say: Say,
  ): ZIO[Resolve & ContentStore, ServerError, Unit] =
    ZIO
      .serviceWithZIO[ContentStore]: store =>
        CacheVerify.differ(repo, graph, projects, jdk, machine.native, store)
      .foldZIO(
        {
          case found: CacheError => fault(say, BuildFault.Cache(found))
          case found: IoFailure  => fault(say, BuildFault.Io(found))
        },
        names =>
          if names.isEmpty then told(say, "verified") *> ok(say)
          else finish(say, CallResult.reported(names.map(_.value).mkString("\n"))),
      )

  /** The remote URI is configuration. HTTP copies the index. gRPC has no list, so promote names that limit. */
  def cachePromote(from: CacheNamespace, to: CacheNamespace, say: Say): IO[ServerError, Unit] =
    ZIO
      .scoped(CacheConfig.processEnv.flatMap(env => CacheConfig.promote(env, from, to)))
      .foldZIO(
        error => fault(say, BuildFault.Remote(error)),
        _ => ok(say),
      )

  def launcher(repo: Path, action: LauncherAction, say: Say): IO[ServerError, Unit] =
    val wrote = action match
      case LauncherAction.Update => LauncherPin.update(repo, PinForm.Keep, stable = false)
      case LauncherAction.Latest => LauncherPin.latest(repo)
    wrote.foldZIO(
      error => fault(say, BuildFault.Launcher(error)),
      pin => told(say, pin.shown) *> ok(say),
    )

  def assembly(
      repo: Path,
      graph: ProjectGraph,
      jdk: JdkRuntime,
      machine: Machine,
      modules: List[String],
      say: Say,
  ): ZIO[Resolve & ContentStore & histos.resolve.ResolutionService, ServerError, Unit] =
    modules match
      case Nil   => reject(say, Rejection.AssemblyModules(assemblyNames(graph)))
      case asked =>
        layout(say, graph) *>
          CompileConsole
            .open(repo, graph.moduleColumn)
            .flatMap: console =>
              assembleNamed(repo, graph, jdk, machine, asked, say, console, Nil)

  private def assembleNamed(
      repo: Path,
      graph: ProjectGraph,
      jdk: JdkRuntime,
      machine: Machine,
      remaining: List[String],
      say: Say,
      console: CompileConsole.Session,
      written: List[String],
  ): ZIO[Resolve & ContentStore & histos.resolve.ResolutionService, ServerError, Unit] =
    remaining match
      case Nil =>
        console.announce((text, role) => status(say, text, role)) *>
          ZIO.foreachDiscard(written)(line => told(say, line)) *>
          finishNoted(repo, say, console, List(console.observation), CallResult.reported())
      case raw :: rest =>
        ProjectName.from(raw) match
          case Left(error) => reject(say, Rejection.ProjectName(error))
          case Right(name) =>
            val destination = graph.get(name) match
              case Some(module: Module) => AssemblyPath.output(repo, module)
              case _                    => repo.resolve("target").resolve("assembly").resolve(s"${name.value}.jar")
            Assemble
              .run(
                repo,
                graph,
                jdk,
                NativeOrigin.read(machine.env),
                name,
                destination,
                feed => speak(say, console, feed).ignore,
              )
              .foldZIO(
                error =>
                  val result = Faults.assembleStopped(error) match
                    case Some(why) => CallResult.Fault(why)
                    case None      => CallResult.reported(error.message)
                  console.announce((text, role) => status(say, text, role)) *>
                    finishNoted(repo, say, console, List(console.observation), result)
                ,
                assembled =>
                  assembleNamed(
                    repo,
                    graph,
                    jdk,
                    machine,
                    rest,
                    say,
                    console,
                    written :+ relative(repo, assembled.path),
                  ),
              )

  private def assemblyNames(graph: ProjectGraph): List[String] =
    graph.projects.flatMap:
      case module: Module =>
        module.publication match
          case Publication.Assembly(_) => List(module.name.value)
          case _                       => Nil
      case _ => Nil

  def compile(
      repo: Path,
      graph: ProjectGraph,
      projects: List[ProjectName],
      jdk: JdkRuntime,
      machine: Machine,
      say: Say,
      plugins: histos.load.PluginRuntime,
      platforms: histos.PlatformSelection = histos.PlatformSelection.All,
      versions: histos.ScalaSelection = histos.ScalaSelection.All,
      sources: histos.CompileExtent = histos.CompileExtent.Main,
  ): ZIO[
    Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
    ServerError,
    Unit,
  ] =
    opened(say) { remote =>
      layout(say, graph) *> CompileConsole.open(repo, graph.moduleColumn).flatMap { console =>
        val compile = ZIO
          .scoped {
            for
              roots <- ZIO.fromEither(
                histos.build.BuildRuntime.compileRoots(graph, projects, platforms, versions, sources)
              )
              lock    <- ZIO.serviceWithZIO[histos.resolve.ResolutionService](_.current)
              runtime <- histos.build.BuildRuntime.open(
                Some(plugins),
                parallelism = Parallelism.of(graph.parallelism),
              )
              _ <- runtime
                .ensure(
                  histos.build.ExecutionRequest(
                    histos.zinc.CompileSession(repo, graph, jdk, NativeOrigin.read(machine.env), lock),
                    roots,
                    feed => speak(say, console, feed).ignore,
                  )
                )
                .mapError(histos.testrun.TestFailures(_))
            yield ()
          }
          .provideSomeLayer(ZLayer.succeed(remote))
        compile.foldZIO(
          error =>
            val result = error match
              case ModuleTestError.Compile(error) => Perform.notCompiled(error)
              case other                          => CallResult.Fault(BuildFault.Test(other))
            console.announce((text, role) => status(say, text, role)) *>
              finishNoted(repo, say, console, List(console.observation), result)
          ,
          _ =>
            console.announce((text, role) => status(say, text, role)) *>
              finishNoted(repo, say, console, List(console.observation), CallResult.reported()),
        )
      }
    }

  private def releaseFault(error: ReleaseError): BuildFault = error match
    case ReleaseError.Stage(error) => BuildFault.Publish(error)
    case other                     => BuildFault.Release(other.message)

  /** Missing committed products refuse preview. Producers are never invoked by this read-only projection. */
  private[histos] def previewUsing[A](
      graph: ProjectGraph,
      plugins: histos.load.PluginRuntime,
      roots: List[histos.build.BuildNode],
  )(use: histos.zinc.GeneratedRoots => IO[Plan.ProjectionError, A]): IO[BuildFault, A] =
    ZIO.scoped {
      for
        dag <- ZIO
          .fromEither(histos.build.BuildDag.plan(graph, roots))
          .mapError(error => BuildFault.Preview(Plan.failure(error)))
        views <- ZIO.foreach(dag.nodes.collect { case histos.build.BuildNode.Generate(id) => id }) { id =>
          plugins
            .generated(id)
            .mapError(BuildFault.Plugin(_))
            .map(_.values.map { location =>
              histos.zinc.GeneratedLocation(
                histos.zinc.GeneratedRootId(id, location.output.name),
                location.output.kind,
                location.path,
              )
            })
        }
        result <- use(histos.zinc.GeneratedRoots.Provided(views.flatten))
          .mapError(error => BuildFault.Preview(Plan.failure(error)))
      yield result
    }

  def previewCompile(
      repo: Path,
      graph: ProjectGraph,
      projects: List[ProjectName],
      say: Say,
      plugins: histos.load.PluginRuntime,
      platforms: histos.PlatformSelection = histos.PlatformSelection.All,
      versions: histos.ScalaSelection = histos.ScalaSelection.All,
  ): IO[ServerError, Unit] =
    ZIO
      .fromEither(histos.build.BuildRuntime.compileRoots(graph, projects, platforms, versions))
      .mapError(error => BuildFault.Preview(histos.preview.PreviewError.Test(error)))
      .flatMap { roots =>
        previewUsing(graph, plugins, roots)(generated =>
          Plan.show(repo, graph, projects, generated, platforms, versions)
        )
      }
      .foldZIO(error => fault(say, error), text => told(say, text) *> ok(say))

  def previewTest(
      repo: Path,
      graph: ProjectGraph,
      selection: histos.TestSelection,
      patterns: List[histos.testrun.SuitePattern],
      say: Say,
      plugins: histos.load.PluginRuntime,
  ): IO[ServerError, Unit] =
    ZIO
      .fromEither(histos.testrun.TestCells.plan(graph, selection))
      .mapError(error =>
        BuildFault.Preview(
          Plan.failure(histos.preview.PreviewError.Scoped(histos.testrun.ScopedTestFailure.Selection(error)))
        )
      )
      .flatMap { selected =>
        previewUsing(graph, plugins, selected.compileStageRoots.map(histos.build.BuildNode.Compile(_))) { generated =>
          Plan.testSelection(repo, graph, selection, generated).map(plan => Plan.narrow(plan, patterns))
        }
      }
      .foldZIO(
        error => fault(say, error),
        plan => told(say, Plan.renderTest(repo, plan)) *> ok(say),
      )

  def previewPublishLocal(
      repo: Path,
      graph: ProjectGraph,
      tokens: List[String],
      env: Map[String, String],
      say: Say,
  ): IO[ServerError, Unit] =
    Plan
      .publishLocal(repo, graph, tokens, env)
      .foldZIO(
        error => fault(say, BuildFault.Preview(Plan.failure(error))),
        plan => told(say, Plan.renderPublish(plan)) *> ok(say),
      )

  def previewPublishSnapshots(
      repo: Path,
      graph: ProjectGraph,
      tokens: List[String],
      env: Map[String, String],
      say: Say,
  ): IO[ServerError, Unit] =
    Plan
      .publishSnapshots(repo, graph, tokens, env)
      .foldZIO(
        error => fault(say, BuildFault.Preview(Plan.failure(error))),
        plan => told(say, Plan.renderPublish(plan)) *> ok(say),
      )

  /** Named and whole graph-backed previews include declared generated ownership. */
  def previewClean(
      repo: Path,
      graph: ProjectGraph,
      projects: List[ProjectName],
      say: Say,
  ): IO[ServerError, Unit] =
    Plan
      .clean(repo, graph, projects)
      .foldZIO(
        error => fault(say, BuildFault.Preview(Plan.failure(error))),
        plan => told(say, Plan.renderClean(repo, plan)) *> ok(say),
      )

  def previewCleanAll(repo: Path, say: Say): IO[ServerError, Unit] =
    val plan = Plan.cleanAll(repo)
    told(say, Plan.renderClean(repo, plan)) *> ok(say)

  def previewCleanFull(repo: Path, say: Say): IO[ServerError, Unit] =
    val plan = Plan.cleanFull(repo)
    told(say, Plan.renderClean(repo, plan)) *> ok(say)

  def previewRun(
      graph: ProjectGraph,
      id: String,
      platform: Option[histos.PlatformSelection],
      say: Say,
      main: Option[histos.MainClass] = None,
      versions: Option[histos.ScalaSelection] = None,
  ): IO[ServerError, Unit] =
    Plan.runSelected(graph, id, platform, main, versions) match
      case Left(error) => fault(say, BuildFault.Preview(Plan.failure(error)))
      case Right(plan) => told(say, Plan.renderRun(plan)) *> ok(say)

  /** Generated readers must retire before any ordinary class products are deleted. */
  def clean(
      repo: Path,
      graph: ProjectGraph,
      projects: List[ProjectName],
      say: Say,
      plugins: histos.load.PluginRuntime,
  ): ZIO[histos.zinc.CompileMemo & histos.zinc.Compilers, ServerError, Unit] =
    val removed = cleanProducts(repo, graph, plugins, projects).map(histos.clean.Products.line)
    removed.foldZIO(
      error => fault(say, error),
      line => release *> told(say, line) *> ok(say),
    )

  private[histos] def cleanProducts(
      repo: Path,
      graph: ProjectGraph,
      plugins: histos.load.PluginRuntime,
      projects: List[ProjectName],
  ): IO[BuildFault, List[ProjectName]] =
    histos.clean.Products
      .namedUsing(histos.clean.GeneratedCleaner(plugins.cleanProducts))(
        repo,
        graph,
        projects,
      )
      .mapError(cleanFault)

  def wipe(repo: Path, say: Say): ZIO[histos.zinc.CompileMemo & histos.zinc.Compilers, ServerError, Unit] =
    histos.clean.Products
      .wipe(repo)
      .foldZIO(
        error => fault(say, BuildFault.Io(error)),
        _ => release *> told(say, histos.clean.Products.line(Nil)) *> ok(say),
      )

  /** Products go first. A store failure is exit 3 and does not claim success.
    */
  def cleanFull(repo: Path, say: Say, build: Option[histos.load.LoadedBuild] = None): ZIO[
    ContentStore & histos.zinc.CompileMemo & histos.zinc.Compilers,
    ServerError,
    Unit,
  ] =
    val removed = build match
      case Some(build) => cleanProducts(repo, build.graph, build.plugins, Nil).unit
      case None        => histos.clean.Products.wipe(repo).mapError(BuildFault.Io(_))
    removed.foldZIO(
      error => fault(say, error),
      _ =>
        release *>
          ZIO
            .serviceWithZIO[ContentStore]: store =>
              zio.Clock.instant.flatMap(now => store.forget(histos.cache.CacheProject.of(repo), now))
            .foldZIO(
              error => fault(say, BuildFault.Cache(error)),
              entries => told(say, histos.clean.Products.forgotten(entries)) *> ok(say),
            ),
    )

  /** Products are gone, or the build was reloaded. Drop remembered inputs and the resident compiler. */
  def release: zio.URIO[histos.zinc.CompileMemo & histos.zinc.Compilers, Unit] =
    histos.zinc.CompileMemo.forget *> ZIO.serviceWithZIO[histos.zinc.Compilers](_.drop)

  def test(
      repo: Path,
      graph: ProjectGraph,
      selection: histos.TestSelection,
      patterns: List[SuitePattern],
      mode: TestMode,
      filter: TestFilter,
      jdk: JdkRuntime,
      machine: Machine,
      say: Say,
      plugins: histos.load.PluginRuntime,
      evidence: TestEvidence = TestEvidence.SuiteExit,
  ): ZIO[
    Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
    ServerError,
    Unit,
  ] =
    testPrepared(repo, graph, selection, patterns, mode, filter, jdk, machine, say, plugins, None, evidence)

  private[histos] def testPrepared(
      repo: Path,
      graph: ProjectGraph,
      selection: histos.TestSelection,
      patterns: List[SuitePattern],
      mode: TestMode,
      filter: TestFilter,
      jdk: JdkRuntime,
      machine: Machine,
      say: Say,
      plugins: histos.load.PluginRuntime,
      prepared: Option[histos.build.BuildRuntime],
      evidence: TestEvidence = TestEvidence.SuiteExit,
  ): ZIO[
    Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
    ServerError,
    Unit,
  ] =
    opened(say) { remote =>
      layout(say, graph) *>
        CompileConsole.open(repo, graph.moduleColumn).flatMap { console =>
          CompileConsole.notes(graph.moduleColumn).flatMap { notes =>
            Ref.make(Chunk.empty[TestedCell]).flatMap { ranCells =>
              Ref.make(List.empty[String]).flatMap { missed =>
                Ref.make(SuiteCount.empty).flatMap { totals =>
                  val close =
                    console.announce((text, role) => status(say, text, role)) *>
                      notes.announce((text, role) => status(say, text, role)) *>
                      totals.get.flatMap { count =>
                        val lines =
                          Lines.versionTallies(count.versions.toList.map { (version, row) =>
                            Lines.VersionTally(version, row.passed, row.failed, row.cached)
                          }) ++ Lines.suites(count.passed, count.failed, count.cached, count.modules.size).toList
                        ZIO.foreachDiscard(lines)(line =>
                          status(say, line, if count.failed == 0 then Role.TallyOk else Role.TallyBad)
                        )
                      }
                  val ran =
                    for
                      runtimes <- Runtimes.read(machine, graph.runnerTools.nodePath)
                      _        <- zio.stream.ZStream
                        .unwrapScoped(
                          prepared
                            .fold(
                              histos.build.BuildRuntime
                                .open(Some(plugins), parallelism = Parallelism.of(graph.parallelism))
                            )(ZIO.succeed(_))
                            .map(runtime =>
                              runtime.tests(
                                TestRun(
                                  repo,
                                  graph,
                                  Nil,
                                  jdk,
                                  runtimes,
                                  mode,
                                  patterns,
                                  filter,
                                  (module, version, platform, facts) =>
                                    notes(module, version, platform, facts).flatMap { line =>
                                      val spoken =
                                        if facts.changed then told(say, line)
                                        else status(say, line, Role.Unchanged)
                                      spoken.ignore
                                    },
                                  requested = Some(selection),
                                  evidence = evidence,
                                )
                              )
                            )
                        )
                        .provideSomeLayer(ZLayer.succeed(remote))
                        .foreach {
                          case SessionFeed.Compile(feed) =>
                            feed match
                              case CompileFeed.Failed(error) =>
                                missed.update(_ :+ error.message) *> speak(say, console, feed)
                              case _ => speak(say, console, feed)
                          case SessionFeed.Test(feed) =>
                            remember(totals, feed) *>
                              logTest(repo, graph, feed) *>
                              say(Message.Event(BuildEvent.Test(feed))) *>
                              (feed match
                                case TestFeed.Done(cell) => ranCells.update(_ :+ cell)
                                case _                   => ZIO.unit)
                        }
                      _             <- close
                      compileErrors <- missed.get
                      cells         <- ranCells.get
                    yield CallResult.reported(compileErrors.mkString("\n"), cells)
                  ran.foldZIO(
                    {
                      case error: ServerError     => ZIO.fail(error)
                      case error: ModuleTestError =>
                        close *>
                          missed.get.flatMap { compileErrors =>
                            val summary = error match
                              case ModuleTestError.NoneMatched(_) if compileErrors.nonEmpty =>
                                compileErrors.mkString("\n")
                              case other => other.message
                            val result = Faults.testStopped(error) match
                              case Some(why) => CallResult.Fault(why)
                              case None      => CallResult.reported(summary)
                            finishNoted(
                              repo,
                              say,
                              console,
                              List(console.observation, notes.observation),
                              result,
                            )
                          }
                    },
                    result =>
                      finishNoted(
                        repo,
                        say,
                        console,
                        List(console.observation, notes.observation),
                        result,
                      ),
                  )
                }
              }
            }
          }
        }
    }

  def cancel(
      runs: Ref[Map[RunId, Fiber[ServerError, Unit]]],
      id: RunId,
      say: Say,
  ): IO[ServerError, Unit] =
    runs.modify(map => (map.get(id), map - id)).flatMap {
      case None        => fault(say, BuildFault.Task(TaskError.UnknownRun(id)))
      case Some(fiber) =>
        fiber.interrupt.flatMap { exit =>
          if exit.isInterrupted then told(say, "cancelled") *> ok(say)
          else fault(say, BuildFault.Task(TaskError.UnknownRun(id)))
        }
    }

  /** The fiber is in the map before `run <id>` is sent, and the body starts after that line. A second call gets its own
    * id.
    */
  def tracked[R](
      runs: Ref[Map[RunId, Fiber[ServerError, Unit]]],
      say: Say,
  )(body: ZIO[R, ServerError, Unit]): ZIO[R, ServerError, Unit] =
    for
      uuid <- Random.nextUUID
      runId = RunId.trusted(uuid.toString)
      go    <- Promise.make[Nothing, Unit]
      fiber <- (go.await *> body).fork
      _     <- runs.update(_ + (runId -> fiber))
      _     <- (say.mint(runId) *> told(say, s"run ${runId.value}")).tapError(_ =>
        runs.update(_ - runId) *> fiber.interrupt
      )
      _ <- go.succeed(())
      _ <- fiber.join.foldCauseZIO(
        cause =>
          runs.update(_ - runId) *>
            (if cause.isInterruptedOnly then fault(say, BuildFault.Interrupted)
             else
               cause.failureOrCause match
                 case Left(error) => finish(say, CallResult.reported(error.message))
                 case Right(_)    => reject(say, Rejection.RunFailed)),
        _ => runs.update(_ - runId),
      )
    yield ()

  /** Open the process cache for this call. A bad URI fails the call. An unset URI is off. */
  private def opened[R](say: Say)(body: RemoteCache => ZIO[R, ServerError, Unit]): ZIO[R, ServerError, Unit] =
    ZIO.scoped:
      CacheConfig.processEnv.flatMap: env =>
        CacheConfig
          .open(env)
          .foldZIO(
            error => fault(say, BuildFault.Remote(error)),
            remote => body(remote),
          )

  private def plugin(
      plugins: PluginRuntime,
      id: PluginTaskId,
      args: PluginArgs,
      say: Say,
      caller: Option[histos.plugin.InvocationContext],
      events: histos.plugin.PluginEvents.Invocation,
  ): ZIO[ContentStore & Resolve & histos.resolve.ResolutionService, ServerError, Unit] =
    ZIO.serviceWithZIO[ContentStore] { store =>
      ZIO.scoped:
        CacheConfig.processEnv.flatMap: env =>
          CacheConfig
            .open(env)
            .foldZIO(
              error => fault(say, BuildFault.Remote(error)),
              remote =>
                plugins
                  .run(id, args, caller.getOrElse(histos.load.PluginRuntime.standIn(id)), events)
                  .provideSome[Resolve & ContentStore & histos.resolve.ResolutionService](
                    ZLayer.succeed(ContentStore.actions(store)),
                    ZLayer.succeed(remote),
                  )
                  .foldZIO(
                    error => fault(say, BuildFault.Plugin(error)),
                    result => told(say, result.text) *> ok(say),
                  ),
            )
    }

  private def cleanFault(
      error: histos.select.SelectError | histos.workspace.IoFailure | histos.build.BuildDagError |
        histos.load.PluginFault
  ): BuildFault =
    error match
      case found: histos.select.SelectError  => BuildFault.Select(found)
      case found: histos.workspace.IoFailure => BuildFault.Io(found)
      case found: histos.load.PluginFault    => BuildFault.Plugin(found)
      case found: histos.build.BuildDagError =>
        BuildFault.Test(histos.testrun.ModuleTestError.Scoped(histos.testrun.TestFailures.graph(found)))

  private def relative(repo: Path, path: Path): String =
    val base = repo.toAbsolutePath.normalize
    val full = path.toAbsolutePath.normalize
    (if full.startsWith(base) then base.relativize(full) else full).toString
      .replace('\\', '/')

  private def layout(say: Say, graph: ProjectGraph): IO[ServerError, Unit] =
    say(Message.Event(BuildEvent.Layout(graph.moduleColumn))) *>
      say(Message.Event(BuildEvent.Theme(graph.theme.orElse(Theme.standard))))

  private def speak(
      say: Say,
      console: CompileConsole.Session,
      feed: CompileFeed,
  ): IO[ServerError, Unit] =
    console.hear(feed) *> say(Message.Event(BuildEvent.Compile(feed)))

  private def remember(totals: Ref[SuiteCount], feed: TestFeed): UIO[Unit] =
    def bump(version: String)(adjust: SuiteCount.VersionCount => SuiteCount.VersionCount): SuiteCount => SuiteCount =
      count =>
        val current = count.versions.getOrElse(version, SuiteCount.VersionCount(0, 0, 0))
        count.copy(versions = count.versions.updated(version, adjust(current)))
    feed match
      case TestFeed.Done(cell) =>
        val name    = cell.module.value
        val version = cell.version.value
        cell.status match
          case TestStatus.Passed =>
            totals.update(count =>
              bump(version)(row => row.copy(passed = row.passed + 1))(
                count.copy(passed = count.passed + 1, modules = count.modules + name)
              )
            )
          case TestStatus.Failed(_) =>
            totals.update(count =>
              bump(version)(row => row.copy(failed = row.failed + 1))(
                count.copy(failed = count.failed + 1, modules = count.modules + name)
              )
            )
          case TestStatus.NoTests | TestStatus.Unmatched => ZIO.unit
      case TestFeed.Cached(module, version, _, _) =>
        totals.update(count =>
          bump(version.value)(row => row.copy(cached = row.cached + 1))(
            count.copy(cached = count.cached + 1, modules = count.modules + module.value)
          )
        )
      case TestFeed.Begin(_, _, _) | TestFeed.Out(_, _, _, _) | TestFeed.Err(_, _, _, _) =>
        ZIO.unit

  /** The file gets the same plain lines the console prints. The status line is the last line of that cell.
    */
  private def logTest(repo: Path, graph: ProjectGraph, feed: TestFeed): UIO[Unit] =
    if !graph.testLog then ZIO.unit
    else
      val (module, version, platform) = feed match
        case TestFeed.Begin(module, version, platform)     => (module, version, platform)
        case TestFeed.Out(module, version, platform, _)    => (module, version, platform)
        case TestFeed.Err(module, version, platform, _)    => (module, version, platform)
        case TestFeed.Done(cell)                           => (cell.module, cell.version, cell.platform)
        case TestFeed.Cached(module, version, platform, _) => (module, version, platform)
      val lines = Show(repo, BuildEvent.Test(feed), graph.moduleColumn).collect {
        case line if line.text.nonEmpty => line.text
      }
      ZIO.foreachDiscard(lines)(line => TestLogs.append(repo, module, version, platform, line))

  private final case class SuiteCount(
      passed: Int,
      failed: Int,
      cached: Int,
      modules: Set[String],
      versions: Map[String, SuiteCount.VersionCount] = Map.empty,
  )

  private object SuiteCount:
    final case class VersionCount(passed: Int, failed: Int, cached: Int)
    val empty: SuiteCount = SuiteCount(0, 0, 0, Set.empty)

  private def failedSuite(status: TestStatus): Boolean =
    status match
      case TestStatus.Failed(_)                                          => true
      case TestStatus.NoTests | TestStatus.Unmatched | TestStatus.Passed =>
        false

  def tell(say: Say, text: String): IO[ServerError, Unit] =
    told(say, text)

  def finish(say: Say, result: CallResult): IO[ServerError, Unit] =
    done(say, result)

  private def hear(say: Say): String => UIO[Unit] =
    text => told(say, text).ignore

  private def told(say: Say, text: String): IO[ServerError, Unit] =
    if text.isEmpty then ZIO.unit else say(Message.Event(BuildEvent.Out(text)))

  private def status(say: Say, text: String, role: Role): IO[ServerError, Unit] =
    if text.isEmpty then ZIO.unit else say(Message.Event(BuildEvent.Status(text, role)))

  private def errLine(say: Say, text: String): IO[ServerError, Unit] =
    say(Message.Event(BuildEvent.Err(text)))

  /** A reported summary is a live line. A fault is only the terminal frame. */
  private def done(say: Say, result: CallResult): IO[ServerError, Unit] =
    val live = result match
      case CallResult.Reported(report) =>
        ZIO.foreachDiscard(report.err)(line => errLine(say, line))
      case CallResult.Fault(_) => ZIO.unit
    live *> say(Message.Done(result))

  private def ok(say: Say): IO[ServerError, Unit] =
    done(say, CallResult.reported())

  private def fault(say: Say, why: BuildFault): IO[ServerError, Unit] =
    done(say, CallResult.Fault(why))

  private def reject(say: Say, why: Rejection): IO[ServerError, Unit] =
    fault(say, BuildFault.Rejected(why))

  /** Compile and test read the console once. The terminal frame then carries that chunk. */
  private[histos] def finishNoted(
      repo: Path,
      say: Say,
      console: CompileConsole.Session,
      parts: List[UIO[Option[Observation]]],
      result: CallResult,
  ): IO[ServerError, Unit] =
    console.diagnostics.flatMap(say.note) *>
      finishObserved(repo, say, parts, result)

  /** Compile, test, run, assembly, and publish replace the stored tally. A store failure on a result that would succeed
    * is [[BuildFault.Store]]. A result that already failed keeps its kind and gains the store line. A fault is left as
    * it is.
    */
  private def finishObserved(
      repo: Path,
      say: Say,
      parts: List[UIO[Option[Observation]]],
      result: CallResult,
  ): IO[ServerError, Unit] =
    ZIO.foreach(parts)(identity).flatMap { found =>
      val observation = Tally.combine(found)
      val remembered  = observation match
        case Some(value) => say.keep(value)
        case None        => say.forget
      remembered *> failing(say, result).flatMap { failed =>
        Stored
          .keep(repo, observation)
          .foldZIO(
            failure =>
              if failed then done(say, remember(result, failure.message))
              else fault(say, BuildFault.Store(failure)),
            _ => done(say, result),
          )
      }
    }

  /** Error diagnostics, a failed cell, a non-zero program, or an error line. */
  private def failing(say: Say, result: CallResult): UIO[Boolean] =
    result match
      case CallResult.Fault(_)         => ZIO.succeed(true)
      case CallResult.Reported(report) =>
        say.diagnostics.map: noted =>
          report.err.nonEmpty ||
            report.program.exists(_ != 0) ||
            report.tests.exists(cell => failedSuite(cell.status)) ||
            erred(report.diagnostics) ||
            erred(noted)

  private def erred(found: Chunk[Diagnostic]): Boolean =
    found.exists(_.severity == histos.report.Severity.Error)

  private def remember(result: CallResult, line: String): CallResult =
    result match
      case CallResult.Reported(report) => CallResult.Reported(report.copy(err = report.err :+ line))
      case fault                       => fault

  def proof(
      repo: Path,
      apiJar: Path,
      ask: ProofAsk,
  ): URIO[histos.load.Loader & ContentStore & histos.resolve.Resolve, histos.publish.ProofScope] =
    ZIO.scoped:
      ask match
        case ProofAsk.Scope(scope) => ZIO.succeed(scope)
        case ProofAsk.Base(base)   => histos.cli.Cli.proofScope(repo, apiJar, base)

  def contributed(build: LoadedBuild, tokens: List[String]): Either[String, Call] =
    val alias = tokens match
      case name :: Nil =>
        histos.plugin.CommandName
          .from(name)
          .toOption
          .flatMap(found => build.graph.alias(found).map(_ => Call.Alias(found)))
      case _ => None
    alias match
      case Some(call) => Right(call)
      case None       =>
        val commands = build.graph.plugins.flatMap: plugin =>
          plugin.contribution.commands.map(histos.cli.BoundCommand(plugin.id, _))
        histos.cli.PluginCommands.parse(commands, tokens) match
          case Left(error)             => Left(histos.doctor.FaultText.show(error.diagnose))
          case Right((id, pluginArgs)) => Right(Call.Task(id.render, pluginArgs))

  def coverage(
      repo: Path,
      build: LoadedBuild,
      machine: Machine,
      jdk: histos.jdk.JdkRuntime,
      ask: CoverageAsk,
      say: Say,
  ): ZIO[
    Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
    ServerError,
    Unit,
  ] =
    for
      at       <- zio.Clock.instant.map(_.toEpochMilli)
      runtimes <- histos.toolchain.Runtimes.read(machine, build.graph.runnerTools.nodePath)
      _        <- histos.cli.Cli.coverageArgs(
        build.graph,
        ask.floors,
        histos.coverage.Excludes(ask.classlikes, ask.files),
      ) match
        case Left(error) =>
          finish(say, CallResult.Fault(BuildFault.Rejected(Rejection.Watch(error.message))))
        case Right(floors, excludes) =>
          histos.coverage.Run
            .execute(
              histos.coverage.CoverageRequest(
                repo,
                build.graph,
                ask.projects,
                jdk,
                runtimes,
                floors,
                excludes,
                at,
                ask.scala,
              ),
              histos.coverage.CoverageLines(
                out = text => tell(say, text).ignore,
                err = text => errLine(say, text).ignore,
              ),
              Some(build.plugins),
            )
            .foldZIO(
              failure => finish(say, CallResult.reported(failure.message)),
              {
                case histos.coverage.CoverageResult.Met(text) =>
                  tell(say, text) *> finish(say, CallResult.reported())
                case histos.coverage.CoverageResult.Missed(text) =>
                  tell(say, text) *> finish(say, CallResult.reported(text))
              },
            )
    yield ()

  def affected(repo: Path, graph: ProjectGraph, base: Option[String], say: Say): IO[ServerError, Unit] =
    histos.workflow.DiffBase
      .resolve(repo, base)
      .flatMap: resolved =>
        ZIO
          .foreach(resolved.refName)(ref => histos.cli.Cli.changed(repo, ref).option)
          .map(_.flatten)
          .flatMap:
            case None =>
              tell(say, """["all"]""") *> finish(say, CallResult.reported())
            case Some(Nil) =>
              tell(say, "[]") *> finish(say, CallResult.reported())
            case Some(paths) =>
              val text = histos.workflow.Affected.encode(histos.workflow.Affected.decide(graph, paths))
              tell(say, text) *> finish(say, CallResult.reported())
      .mapError(_ => ServerError.Protocol)

  def scalafix(repo: Path, graph: ProjectGraph, check: Boolean, say: Say): ZIO[
    Resolve & ContentStore,
    ServerError,
    Unit,
  ] =
    ZIO.scoped:
      histos.scalafix.ScalafixRun
        .run(repo, graph, check)
        .foldZIO(
          error => errLine(say, error.message).ignore *> finish(say, CallResult.reported(error.message)),
          text => tell(say, text).ignore *> finish(say, CallResult.reported()),
        )

  def doctor(
      repo: Path,
      graph: ProjectGraph,
      ask: DoctorAsk,
      machine: Machine,
      say: Say,
  ): ZIO[ContentStore & Resolve, ServerError, Unit] =
    ZIO.scoped:
      histos.doctor.DoctorLaunch.modules(graph, ask.projects) match
        case Left(error) =>
          finish(
            say,
            CallResult.Fault(BuildFault.Rejected(Rejection.Watch(histos.doctor.FaultText.show(error.diagnose)))),
          )
        case Right(launch) =>
          histos.supply.DoctorSurface
            .run(
              repo,
              graph,
              histos.supply.DoctorSurface.Request(
                ask.area,
                ask.json,
                ask.preflight.map(_.value),
                ask.fix,
                ask.yes,
                launch,
                ask.verbose,
              ),
              machine,
              histos.cli.Appearance.plain,
            )
            .provideSomeLayer(
              ZLayer.succeed(histos.cli.Stdio.redirected) ++ histos.supply.DoctorSurface.reads ++
                histos.supply.CommandRunner.attached
            )
            .flatMap: (code, text) =>
              tell(say, text).ignore *>
                finish(say, if code == 0 then CallResult.reported() else CallResult.reported(text))

  def deps(repo: Path, graph: ProjectGraph, ask: DepsAsk, say: Say): ZIO[Resolve, ServerError, Unit] =
    ZIO.scoped {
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
              else
                Resolve
                  .remember(repo, graph, histos.resolve.BuildResolvers(graph.resolvers))
                  .unit
            }
      val theme      = graph.theme.orElse(histos.theme.Theme.standard)
      val appearance = histos.cli.Appearance.plain
      val effect     = ask match
        case DepsAsk.Check =>
          histos.supply.DepsSurface.check(repo, resolution, policy, net, theme, appearance)
        case DepsAsk.Update(yes, security) =>
          val choice =
            if yes then histos.supply.UpdateChoice.ApplyAll else histos.supply.UpdateChoice.DeclineAll
          histos.supply.DepsSurface.update(repo, resolution, policy, net, security, theme, appearance, choice)
        case DepsAsk.Audit(report) =>
          histos.supply.DepsSurface.audit(repo, resolution, report, net)
        case DepsAsk.Pr(security, open) =>
          histos.supply.DepsSurface.pullRequest(repo, policy, net, security, open)
        case DepsAsk.Alert =>
          histos.supply.DepsSurface.alert(repo, resolution, policy, net)
        case DepsAsk.Snapshot(submit) =>
          histos.supply.DepsSurface.snapshot(repo, resolution, net, submit)
      remembered.either.flatMap:
        case Left(error) =>
          finish(say, CallResult.Fault(BuildFault.Resolve(error)))
        case Right(_) =>
          effect
            .provideSomeLayer(ZLayer.succeed(histos.cli.Stdio.redirected) ++ histos.supply.GitRead.live)
            .flatMap: result =>
              tell(say, result.text).ignore *>
                finish(
                  say,
                  if result.code == 0 then CallResult.reported() else CallResult.reported(result.text),
                )
    }

  def setup(repo: Path, ask: SetupAsk, say: Say): IO[ServerError, Unit] =
    val from = ask.from.map:
      case "zipx" => histos.supply.SetupSource.Zipx
      case raw    => histos.supply.SetupSource.Directory(raw)
    val write =
      if ask.write then histos.supply.PolicyWrite.Write else histos.supply.PolicyWrite.Preview
    val confirm =
      if ask.confirmDelete then histos.supply.ZipxConfirm.Delete else histos.supply.ZipxConfirm.Ask
    ZIO
      .attemptBlocking(histos.supply.SetupSurface.run(repo, from, write, confirm))
      .refineToOrDie[java.io.IOException]
      .foldZIO(
        _ => finish(say, CallResult.reported(s"setup supply-chain could not read or write a file under $repo")),
        (code, text) =>
          tell(say, text).ignore *>
            finish(say, if code == 0 then CallResult.reported() else CallResult.reported(text)),
      )

  def bump(repo: Path, graph: ProjectGraph, ask: BumpAsk, say: Say): ZIO[Resolve, ServerError, Unit] =
    ZIO.scoped {
      val source = repo.resolve("histos.scala")
      val edited: ZIO[Resolve & Scope, histos.workspace.IoFailure | histos.version.BumpFault, String] =
        for
          text <- ZIO
            .attemptBlocking(java.nio.file.Files.readString(source))
            .orElseFail(histos.workspace.IoFailure(source, histos.workspace.IoFault.Read))
          report <- histos.version.ShipBumpRun.run(
            graph,
            ask.part,
            ask.ships,
            text,
            module => histos.version.CoursierStables.list(module, graph.resolvers),
          )
          dressed <- ZIO.foreach(report.source)(raw => dressBump(repo, graph, raw))
          next = report.copy(source = dressed)
          _ <- ZIO.foreachDiscard(next.source): rewritten =>
            ZIO
              .attemptBlocking(java.nio.file.Files.writeString(source, rewritten))
              .orElseFail(histos.workspace.IoFailure(source, histos.workspace.IoFault.Write))
        yield next.text
      edited.foldZIO(
        {
          case fault: histos.workspace.IoFailure =>
            finish(say, CallResult.reported(fault.message))
          case fault: histos.version.BumpFault =>
            finish(say, CallResult.reported(fault.message))
        },
        text => tell(say, text).ignore *> finish(say, CallResult.reported()),
      )
    }

  def observe(repo: Path, say: Say): IO[ServerError, Unit] =
    histos.report.Stored
      .read(repo)
      .foldZIO(
        error =>
          errLine(say, histos.doctor.FaultText.show(error.diagnose)).ignore *>
            finish(say, CallResult.Fault(BuildFault.Rejected(Rejection.Watch(error.message)))),
        found => tell(say, found.toJson).ignore *> finish(say, CallResult.reported()),
      )

  private def dressBump(
      repo: Path,
      graph: ProjectGraph,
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
end Calls
