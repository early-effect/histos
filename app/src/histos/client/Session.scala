package histos.client

import histos.ApiClock
import histos.build.{Beat, Build, BuildEvent}
import histos.cli.{Cli, Depth, LockChoice, Operation, Show}
import histos.jdk.Machine
import histos.load.{LoadError, LoadedBuild, Loader}
import histos.mcp.Notice
import histos.plugin.PluginArgs
import histos.report.{BuildFault, CallResult, Rejection, Report}
import histos.publish.LauncherError
import histos.lock.ExecutionKind
import histos.server.{
  Attach,
  Attendance,
  Call,
  Calls,
  ConsentDesk,
  Decision,
  Feed,
  Fingerprint,
  Message,
  LockDisposition,
  Perform,
  Record,
  Say,
  ServerError,
  SessionClaim,
  Successor,
  Watching,
}
import histos.task.{RunId, TaskId}
import histos.schedule.Parallelism
import histos.{MainClass, Platform, ScalaSelection, SelectionError}

import java.nio.file.Path

import zio.{Chunk, Console, Exit, Fiber, Ref, Scope, UIO, ZIO}

/** One MCP process. It sends [[histos.server.Call]] while the server matches, and keeps a single graph otherwise.
  */
object Session:
  /** A call that reached no result. */
  enum TransportError:
    case Remote(error: ServerError)
    case DidNotFinish

    def message: String = this match
      case Remote(error) => error.message
      case DidNotFinish  => "the call did not finish"
  end TransportError

  /** A tool failed. A fault is a request that never became a report. Transport is a call that reached no result. */
  enum CallProblem:
    case Fault(fault: BuildFault)
    case Transport(error: TransportError)

  final case class Held(
      fingerprint: Fingerprint,
      loaded: LoadedBuild,
      scope: Scope.Closeable,
  )

  final case class Desk(
      held: Ref[Option[Held]],
      runs: Ref[Map[RunId, Fiber[ServerError, Unit]]],
  )

  def desk: UIO[Desk] =
    for
      held <- Ref.make(Option.empty[Held])
      runs <- Ref.make(Map.empty[RunId, Fiber[ServerError, Unit]])
    yield Desk(held, runs)

  private type Env = Loader & histos.resolve.Resolve & histos.cache.ContentStore & histos.publish.IvyRoot & Scope

  def perform(
      repo: Path,
      apiJar: Path,
      machine: Machine,
      desk: Desk,
      call: Call,
      paint: Option[Depth] = None,
      lock: Option[histos.lock.LockMode] = None,
  ): ZIO[Env, TransportError, CallResult] =
    given LockChoice = LockChoice(lock)
    LockDisposition.unapplied(call, lock) match
      case Some(mode) => ZIO.succeed(CallResult.Fault(BuildFault.Resolve(LockDisposition.refused(mode))))
      case None       => performAdmitted(repo, apiJar, machine, desk, call, paint)

  private def performAdmitted(
      repo: Path,
      apiJar: Path,
      machine: Machine,
      desk: Desk,
      call: Call,
      paint: Option[Depth],
  )(using LockChoice): ZIO[Env, TransportError, CallResult] =
    Cli
      .versionText(repo)
      .foldZIO(
        {
          case absent: LauncherError.Absent =>
            call match
              case Call.Version => ZIO.succeed(CallResult.Fault(BuildFault.Launcher(absent)))
              case _            => locally(repo, apiJar, machine, desk, call, "", paint)
          case error =>
            ZIO.succeed(CallResult.Fault(BuildFault.Launcher(error)))
        },
        text =>
          Attach.decide(repo, text).flatMap {
            case Decision.DifferentVersion(socket) =>
              drop(desk) *>
                Record.read(repo).flatMap { stored =>
                  val was  = stored.map(_.version).getOrElse(text)
                  val line = ApiClock.stopText(was, socket.toString)
                  call match
                    case Call.Reboot(_) | Call.Stop =>
                      Console.printLineError(line).ignore *>
                        Attach
                          .stop(repo, socket)
                          .mapError(TransportError.Remote(_))
                          .as(CallResult.reported())
                          .flatMap(withProcess(repo, call, _))
                    case _ if SessionClaim.boots(call) =>
                      Console.printLineError(line).ignore *>
                        Attach.stop(repo, socket).mapError(TransportError.Remote(_)) *>
                        Cli
                          .bootCall(repo, histos.server.Daemon.spawn)
                          .mapError(TransportError.Remote(_))
                          .flatMap(next => ask(repo, apiJar, machine, desk, call, text, next, paint))
                          .flatMap(withProcess(repo, call, _))
                    case _ =>
                      locally(repo, apiJar, machine, desk, call, text, paint)
                        .flatMap(withProcess(repo, call, _))
                }
            case Decision.Open(socket) =>
              drop(desk) *> ask(repo, apiJar, machine, desk, call, text, socket, paint)
                .flatMap(withProcess(repo, call, _))
            case Decision.Absent =>
              if SessionClaim.boots(call) then
                Cli
                  .bootCall(repo, histos.server.Daemon.spawn)
                  .mapError(TransportError.Remote(_))
                  .flatMap(socket => ask(repo, apiJar, machine, desk, call, text, socket, paint))
                  .flatMap(withProcess(repo, call, _))
              else locally(repo, apiJar, machine, desk, call, text, paint).flatMap(withProcess(repo, call, _))
          },
      )

  /** Version names this MCP process. Reboot returns the line and the socket instead of an empty tool result. */
  private def withProcess(repo: Path, call: Call, result: CallResult): UIO[CallResult] =
    call match
      case Call.Version =>
        ApiClock.mcpLine.map(line => note(result, line, front = false))
      case Call.Reboot(_) =>
        Successor.here.zip(Record.read(repo)).map { (onto, stored) =>
          val next   = onto.version.getOrElse("none")
          val was    = stored.map(_.version).getOrElse(next)
          val socket = stored.map(_.socket.toString).getOrElse(repo.toString)
          val line   = ApiClock.rebootText(next, was, socket)
          note(result, line, front = true)
        }
      case _ => ZIO.succeed(result)

  private def note(result: CallResult, line: String, front: Boolean): CallResult =
    result match
      case CallResult.Reported(report) =>
        val out = if front then line +: report.out else report.out :+ line
        CallResult.Reported(report.copy(out = out))
      case other => other

  private def ask(
      repo: Path,
      apiJar: Path,
      machine: Machine,
      desk: Desk,
      call: Call,
      shown: String,
      socket: Path,
      paint: Option[Depth],
  )(using choice: LockChoice): ZIO[Env, TransportError, CallResult] =
    Ref.make(Show.start).flatMap { frame =>
      Build
        .attached(socket, envelope = call => CallerFacts.mcpLock(call, choice.mode))
        .perform(call)
        .tap {
          case Beat.Heard(event) => Notice.show(repo, frame, event)
          case Beat.Bytes(_)     => ZIO.unit
          case Beat.Finished(_)  => ZIO.unit
        }
        .runCollect
        .foldZIO(
          {
            case ServerError.Unreachable(_) if !SessionClaim.boots(call) =>
              locally(repo, apiJar, machine, desk, call, shown, paint)
            case other => ZIO.fail(TransportError.Remote(other))
          },
          beats => ZIO.fromEither(spoken(repo, beats.map(Build.feed).toList, paint, call.attendance)),
        )
    }

  /** A report is the tool value, including a compile or test that ran and failed. A fault fails the tool. */
  def deliver[R](call: ZIO[R, TransportError, CallResult]): ZIO[R, CallProblem, Report] =
    call
      .mapError(CallProblem.Transport(_))
      .flatMap:
        case CallResult.Reported(report) => ZIO.succeed(report)
        case CallResult.Fault(fault)     => ZIO.fail(CallProblem.Fault(fault))

  /** `inspect`, `versions`, `doc`, and a plugin task reject a platform. A main may name one. An empty id names nothing,
    * as `run ""` on the command line.
    */
  def runCall(
      id: String,
      platform: Option[String],
      args: PluginArgs,
      env: Map[String, String] = Map.empty,
      directory: Option[java.nio.file.Path] = None,
      argv: List[String] = Nil,
      versions: Option[String] = None,
      main: Option[String] = None,
  ): Either[BuildFault, Call] =
    TaskId
      .from(id)
      .left
      .map(_ => BuildFault.Rejected(Rejection.MissingRunName))
      .flatMap: named =>
        val task = id.contains("/") || named.builtIn
        if !task && args != PluginArgs.empty then Left(BuildFault.Rejected(Rejection.TaskArguments(id)))
        else if task && (env.nonEmpty || directory.isDefined || argv.nonEmpty) then
          Left(BuildFault.Rejected(Rejection.TaskArguments(id)))
        else if task && platform.isDefined then Left(BuildFault.Rejected(Rejection.TaskPlatform(id)))
        else if task && versions.isDefined then Left(BuildFault.Rejected(Rejection.TaskScala(id)))
        else if task && main.isDefined then Left(BuildFault.Rejected(Rejection.TaskMain(id)))
        else if task then Right(Call.Task(id, args))
        else
          val launch = histos.server.RunLaunch.Tool(env, directory)
          for
            chosen <- platform match
              case None      => Right(None)
              case Some(raw) =>
                Platform.from(raw) match
                  case Left(error)  => Left(BuildFault.Platform(error))
                  case Right(found) => Right(Some(histos.PlatformSelection.only(found)))
            asked <- versions match
              case None      => Right(None)
              case Some(raw) =>
                ScalaSelection
                  .from(List(raw))
                  .left
                  .map(error => BuildFault.Rejected(Rejection.Selection(error)))
                  .flatMap {
                    case ScalaSelection.Only(first, rest) if rest.nonEmpty =>
                      Left(BuildFault.Rejected(Rejection.Selection(SelectionError.RunScalaMany(first :: rest))))
                    case found => Right(Some(found))
                  }
            entry <- parseMain(main).left.map(BuildFault.Rejected(_))
          yield Call.Run(id, chosen, launch, argv, main = entry, scala = asked)

  private[histos] def parseMain(raw: Option[String]): Either[Rejection, Option[MainClass]] = raw match
    case None       => Right(None)
    case Some(text) => MainClass.from(text).left.map(Rejection.InvalidMain(_)).map(Some(_))

  /** The terminal frame is the result. Live lines already on that report are not copied again. */
  def spoken(
      repo: Path,
      feeds: List[Feed],
      paint: Option[Depth] = None,
      attendance: Attendance = Attendance.Quiet,
  ): Either[TransportError, CallResult] =
    val events  = Chunk.fromIterable(feeds.collect { case Feed.Event(event) => event })
    val program = feeds.collect { case Feed.Output(bytes) => bytes }.foldLeft(Chunk.empty[Byte])(_ ++ _)
    val stdout  =
      Chunk.fromIterable(String(program.toArray, java.nio.charset.StandardCharsets.UTF_8).linesIterator.toList)
    val (out, errLines) = paint match
      case None        => Show.transcript(repo, events, attendance)
      case Some(depth) => Show.colored(repo, events, depth, attendance)
    feeds.reverse.collectFirst { case Feed.Done(result) => result } match
      case None                              => Left(TransportError.DidNotFinish)
      case Some(fault @ CallResult.Fault(_)) => Right(fault)
      case Some(CallResult.Reported(report)) =>
        Right(
          CallResult.Reported(
            report.copy(
              out = mergeLines(report.out, out) ++ stdout,
              err = report.err ++ errLines.filterNot(report.err.contains),
            )
          )
        )

  private def locally(
      repo: Path,
      apiJar: Path,
      machine: Machine,
      desk: Desk,
      call: Call,
      shown: String,
      paint: Option[Depth],
  )(using choice: LockChoice): ZIO[Env, TransportError, CallResult] =
    Ref.make(Show.start).flatMap { frame =>
      val build =
        Build.here[Env](
          repo,
          apiJar,
          machine,
          desk.runs,
          track = true,
          shown,
          prepared(repo, apiJar, desk, _),
          sessionEdges(repo, apiJar, machine, desk),
          {
            case Beat.Heard(event) => Notice.show(repo, frame, event)
            case Beat.Bytes(_)     => ZIO.unit
            case Beat.Finished(_)  => ZIO.unit
          },
          envelope = call => CallerFacts.mcpLock(call, choice.mode),
        )
      build.perform(call).runCollect.mapError(TransportError.Remote(_)).flatMap { beats =>
        ZIO.fromEither(spoken(repo, beats.map(Build.feed).toList, paint, call.attendance))
      }
    }

  private def mergeLines(have: Chunk[String], more: Chunk[String]): Chunk[String] =
    if have.isEmpty then more else have ++ more.filterNot(have.contains)

  /** One call on the say the caller already owns. Watch iterations pass [[Say.dropExit]]. */
  private def answer(
      repo: Path,
      apiJar: Path,
      machine: Machine,
      desk: Desk,
      call: Call,
      say: Say,
  )(using LockChoice): ZIO[Env, ServerError, Unit] =
    Cli
      .versionText(repo)
      .foldZIO(
        {
          case absent: LauncherError.Absent if call == Call.Version =>
            say(Message.Done(CallResult.Fault(BuildFault.Launcher(absent))))
          case _: LauncherError.Absent =>
            answered(repo, apiJar, machine, desk, call, say, "")
          case error =>
            say(Message.Done(CallResult.Fault(BuildFault.Launcher(error))))
        },
        text => answered(repo, apiJar, machine, desk, call, say, text),
      )

  private def answered(
      repo: Path,
      apiJar: Path,
      machine: Machine,
      desk: Desk,
      call: Call,
      say: Say,
      shown: String,
  )(using choice: LockChoice): ZIO[Env, ServerError, Unit] =
    prepared(repo, apiJar, desk, call).flatMap { loaded =>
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
            .flatMap: consent =>
              val width = loaded match
                case Right(Some(have)) => Parallelism.of(have.graph.parallelism).width
                case _                 => Parallelism.default.width
              val pool =
                loaded match
                  case Right(Some(have)) => ZIO.succeed(have.plugins.pool)
                  case _                 => histos.schedule.Pool.make(width)
              pool.flatMap: held =>
                histos.zinc.CompileMemo.provide(
                  histos.zinc.Compilers.provide(width)(
                    Perform
                      .run(
                        repo,
                        apiJar,
                        loaded,
                        machine,
                        desk.runs,
                        track = true,
                        shown,
                        call,
                        say,
                        sessionEdges(repo, apiJar, machine, desk)(say),
                        consent,
                        lock = choice.mode,
                      )
                      .provideSomeLayer(
                        zio.ZLayer.succeed(report) ++ histos.format.Formatters.live ++ zio.ZLayer.succeed(held)
                      )
                  )
                )
        }
    }

  private def prepared(
      repo: Path,
      apiJar: Path,
      desk: Desk,
      call: Call,
  ): ZIO[
    Loader & histos.resolve.Resolve & histos.cache.ContentStore,
    ServerError,
    Either[BuildFault, Option[LoadedBuild]],
  ] =
    if !Perform.needsGraph(call) then ZIO.succeed(Right(None))
    else
      fresh(repo, apiJar, desk).foldZIO(
        {
          case error: LoadError   => ZIO.succeed(Left(BuildFault.Load(error)))
          case error: ServerError => ZIO.fail(error)
        },
        loaded => ZIO.succeed(Right(Some(loaded))),
      )

  private def sessionEdges(
      repo: Path,
      apiJar: Path,
      machine: Machine,
      desk: Desk,
  )(using LockChoice): Say => Perform.Edges[Env] =
    say =>
      Perform.Edges(
        watch = (inner, policy, edge) => watch(repo, apiJar, machine, desk, inner, policy, edge),
        reload = ZIO.fail(ServerError.NoServer),
        reboot = _ =>
          Cli.bootCall(repo, histos.server.Daemon.spawn).flatMap { socket =>
            say(Message.Event(BuildEvent.Out(socket.toString))) *> Calls.finish(say, CallResult.reported())
          },
        stop = Calls.finish(say, CallResult.reported()),
        bsp = Calls.finish(say, CallResult.Fault(BuildFault.Rejected(Rejection.NotATool))),
        compiled = ZIO.unit,
      )

  private def watch(
      repo: Path,
      apiJar: Path,
      machine: Machine,
      desk: Desk,
      inner: Call,
      policy: histos.server.WatchPolicy,
      say: Say,
  )(using LockChoice): ZIO[Env, ServerError, Unit] =
    Operation.underWatch(inner, policy) match
      case Left(error) =>
        Calls.finish(say, CallResult.Fault(BuildFault.Rejected(Rejection.Watch(error.message))))
      case Right(call) =>
        val watched = fresh(repo, apiJar, desk).foldZIO(
          {
            case _: LoadError       => ZIO.succeed(Watching.definitions(repo))
            case error: ServerError => ZIO.fail(error)
          },
          loaded => ZIO.succeed(Watching.watched(repo, call, loaded.graph)),
        )
        policy match
          case histos.server.WatchPolicy.Restart =>
            Watching.beside(
              say,
              answer(repo, apiJar, machine, desk, call, say),
              watched,
              changed =>
                val compile = Watching.compileFor(call)
                Ref
                  .make(Option.empty[CallResult])
                  .flatMap: finished =>
                    answer(repo, apiJar, machine, desk, compile, say.dropExitInto(finished)) *>
                      finished.get.zip(watched).map((found, roots) => Watching.restarts(found, changed, roots)),
            )
          case histos.server.WatchPolicy.After =>
            Watching.session(
              repo,
              say,
              answer(repo, apiJar, machine, desk, call, say.dropExit),
              watched,
            )

  private def fresh(
      repo: Path,
      apiJar: Path,
      desk: Desk,
  ): ZIO[
    Loader & histos.resolve.Resolve & histos.cache.ContentStore,
    LoadError | ServerError,
    LoadedBuild,
  ] =
    desk.held.get.flatMap:
      case Some(held) =>
        Fingerprint
          .read(repo, held.loaded.graph.resolution)
          .flatMap: now =>
            if held.fingerprint == now then ZIO.succeed(held.loaded)
            else held.scope.close(Exit.unit) *> open(repo, apiJar, desk)
      case None =>
        open(repo, apiJar, desk)

  private def open(
      repo: Path,
      apiJar: Path,
      desk: Desk,
  ): ZIO[
    Loader & histos.resolve.Resolve & histos.cache.ContentStore,
    LoadError | ServerError,
    LoadedBuild,
  ] =
    for
      scope  <- Scope.make
      loaded <- scope
        .extend(ZIO.serviceWithZIO[Loader](_.load(repo, apiJar)))
        .tapError(_ => scope.close(Exit.unit))
      now <- Fingerprint.read(repo, loaded.graph.resolution)
      _   <- desk.held.set(Some(Held(now, loaded, scope)))
    yield loaded

  private def drop(desk: Desk): UIO[Unit] =
    desk.held.get.flatMap {
      case None       => ZIO.unit
      case Some(held) =>
        held.scope.close(Exit.unit) *> desk.held.set(None)
    }
end Session
