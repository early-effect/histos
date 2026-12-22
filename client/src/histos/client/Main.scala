package histos.client

import histos.ApiClock
import histos.bsp.{Frame, FrameQueue}
import histos.build.BuildEvent
import histos.cli.{
  Appearance,
  CliExit,
  ColorFlag,
  CompileConsole,
  CompletionRequest,
  CompletionSurface,
  Help,
  Paint,
  Peeled,
  ShellChoice,
  Show,
}
import histos.scaffold.Fresh
import histos.lock.LockMode
import histos.server.{
  Attendance,
  BootNotice,
  Call,
  CatalogQuery,
  CommandFrame,
  Feed,
  RunLaunch,
  ServerError,
  ServerFile,
  ServerHandoff,
  ServerPid,
  ServerStamp,
  ServerWait,
  Successor,
  WatchPolicy,
}
import histos.report.CallResult
import histos.workspace.ProjectRoot
import histos.report.WireJson.given zio.json.JsonCodec[histos.lock.InvocationEnvelope]

import java.nio.file.{Files, Path, StandardOpenOption}

import scala.jdk.CollectionConverters.*
import scala.scalanative.libc.signal
import scala.scalanative.libc.stdlib
import scala.scalanative.posix.{signal as posixSignal, unistd}
import scala.scalanative.unsafe.{CInt, Ptr}
import scala.scalanative.unsigned.*

import zio.json.*
import zio.{ExitCode, IO, Runtime, Scope, UIO, ZIO, ZIOAppArgs, ZIOAppDefault, ZLayer, durationInt}

/** Batch commands. `server`, `bsp`, `mcp`, and `portal` exec `java -jar`. Zinc stays in the JVM server.
  *
  * ZIO never installs its shutdown hook on Scala Native, and nothing there consults `gracefulShutdownTimeout`.
  * Returning from `run` calls `exit`, which can hang while the pool and the GC threads are still up. This process
  * flushes and calls `_exit` after a batch session, after the JVM child returns, and after a fatal error. SIGINT and
  * SIGTERM do the same. SIGTERM also signals the daemon, because this process will not run a shutdown hook.
  */
object Main extends ZIOAppDefault:
  private val interruptNote: Ptr[Byte] =
    val note = stdlib.malloc(1.toCSize)
    if note != null then note(0) = 'I'.toByte
    note

  @volatile private var armed           = false
  @volatile private var pass            = false
  @volatile private var hits            = 0
  @volatile private var wakeWrite: CInt = -1
  @volatile private var daemonPid: CInt = -1

  signal.signal(signal.SIGINT, onSignal(_))
  signal.signal(signal.SIGTERM, onSignal(_))

  /** ZIO on Native rethrows a fatal error into the worker thread, which dies without ending its fiber, so the run would
    * wait forever. `leave` ends the process first. ZIO's own handler after it only gives the hook its `Nothing`.
    */
  override val bootstrap: ZLayer[ZIOAppArgs, Any, Any] =
    Runtime.setReportFatal: thrown =>
      val fatal = Fatal.of(thrown)
      leave(fatal.exit.code, Some(fatal.line))
      Runtime.defaultReportFatal(thrown)

  /** `SIGTERM` always ends the process. The first `SIGINT` during a run is a frame. The second ends the process. While
    * this process is waiting on the jar, `SIGINT` belongs to that jar. Ending this process also signals the daemon, so
    * a cancelled CI step does not leave that JVM for the runner to reap.
    */
  private def onSignal(sig: CInt): Unit =
    if sig == signal.SIGTERM then
      retireDaemon()
      unistd._exit((128 + sig).toInt)
    else if pass then ()
    else if !armed || wakeWrite < 0 || interruptNote == null then
      retireDaemon()
      unistd._exit((128 + sig).toInt)
    else
      hits += 1
      if hits >= 2 then
        retireDaemon()
        unistd._exit(130)
      else unistd.write(wakeWrite, interruptNote, 1.toCSize)

  /** `kill` is async-signal-safe. The pid is recorded before this process talks to the daemon. */
  private def retireDaemon(): Unit =
    val pid = daemonPid
    if pid > 1 then posixSignal.kill(pid, signal.SIGTERM)
    daemonPid = -1

  /** The stdin relay calls these around a program run. A signal handler only writes the interrupt byte. */
  private[client] def arm(fd: CInt): Unit =
    wakeWrite = fd
    hits = 0
    armed = true

  private[client] def disarm(): Unit =
    armed = false
    wakeWrite = -1

  override def run =
    for
      args <- ZIO.serviceWith[zio.ZIOAppArgs](_.getArgs)
      raw        = args.toList
      peeled     = ColorFlag.peel(raw)
      appearance = seen(peeled)
      code <- Batch.parse(peeled.args) match
        case Left(message) => ZIO.succeed(leave(CliExit.Usage.code, Some(message)))
        case Right(parsed) => dispatch(parsed, raw, appearance)
    yield ExitCode(code)

  private def dispatch(
      parsed: Batch.Parsed,
      raw: List[String],
      appearance: Appearance,
  ): ZIO[Scope, Nothing, Int] =
    parsed match
      case Batch.Parsed.Ready(call, lock)                                 => batch(call, appearance, lock)
      case Batch.Parsed.Program(id, platform, argv, main, versions, lock) =>
        batch(Call.Run(id, platform, shell, argv, main, versions), appearance, lock)
      case Batch.Parsed.Names(query) =>
        query match
          case None        => ZIO.succeed(halt(0))
          case Some(asked) => catalog(asked)
      case Batch.Parsed.Version(_)                 => session(appearance)(version)
      case Batch.Parsed.Stop                       => session(appearance)(stop)
      case Batch.Parsed.Reload                     => session(appearance)(reload)
      case Batch.Parsed.Reboot                     => session(appearance)(reboot)
      case Batch.Parsed.Watch(inner, policy, lock) =>
        watch(inner, policy, appearance, lock)
      case Batch.Parsed.Jvm(_, _)      => jvm(raw)
      case Batch.Parsed.Local(command) =>
        command match
          case Batch.LocalCommand.Update(_) | Batch.LocalCommand.Toolchain(_) => jvm(raw)
          case other                                                          => local(other)

  private def local(command: Batch.LocalCommand): ZIO[Any, Nothing, Int] =
    command match
      case Batch.LocalCommand.Help(words) =>
        Help.render(words) match
          case Right(text) => ZIO.succeed(printed(0, text))
          case Left(error) => ZIO.succeed(leave(CliExit.Usage.code, Some(error.message)))
      case Batch.LocalCommand.Explain(id) =>
        histos.doctor.ToolchainExplain.text(id) match
          case Some(body) => ZIO.succeed(printed(0, body))
          case None       =>
            ZIO.succeed(
              leave(
                CliExit.Usage.code,
                Some(s"no explanation for '$id'. Known checks: ${histos.doctor.ToolchainExplain.known}."),
              )
            )
      case Batch.LocalCommand.Completion(args) =>
        completion(args)
      case Batch.LocalCommand.New(args) =>
        Fresh
          .create(Path.of("").toAbsolutePath, args, Option(System.getenv("HISTOS_VERSION")))
          .foldZIO(
            message => ZIO.succeed(leave(CliExit.Usage.code, Some(message))),
            report => ZIO.succeed(printed(0, report.out)),
          )
      case Batch.LocalCommand.Init(args) =>
        Fresh
          .init(Path.of("").toAbsolutePath, args, Option(System.getenv("HISTOS_VERSION")))
          .foldZIO(
            message => ZIO.succeed(leave(CliExit.Usage.code, Some(message))),
            report => ZIO.succeed(printed(0, report.out)),
          )
      case Batch.LocalCommand.Update(_) | Batch.LocalCommand.Toolchain(_) =>
        ZIO.succeed(leave(CliExit.Failed.code, Some("the shim runs this command")))

  private def completion(args: List[String]): ZIO[Any, Nothing, Int] =
    CompletionRequest.parse(args) match
      case Left(message)  => ZIO.succeed(leave(CliExit.Usage.code, Some(message)))
      case Right(request) =>
        ShellChoice
          .live(request.shell)
          .foldZIO(
            fault => ZIO.succeed(leave(CliExit.Usage.code, Some(fault.message))),
            kind =>
              request match
                case CompletionRequest.Show(_) =>
                  ZIO.succeed(printed(0, CompletionSurface.script(kind)))
                case CompletionRequest.Install(_) =>
                  Option(System.getProperty("user.home")).filter(_.nonEmpty) match
                    case None =>
                      ZIO.succeed(leave(CliExit.Failed.code, Some("user.home is unset")))
                    case Some(home) =>
                      CompletionSurface
                        .write(Path.of(home), kind)
                        .foldZIO(
                          failure => ZIO.succeed(leave(CliExit.Failed.code, Some(failure.message))),
                          text => ZIO.succeed(printed(0, text)),
                        ),
          )

  private def printed(code: Int, text: String): Int =
    if text.nonEmpty then
      System.out.print(text)
      if !text.endsWith("\n") then System.out.println()
    halt(code)

  /** Names from a server that is already listening. No record, a different version, or any failure prints nothing and
    * does not start a server or a JVM.
    */
  private def catalog(query: CatalogQuery): ZIO[Scope, Nothing, Int] =
    val quiet = ZIO.succeed(halt(0))
    ProjectRoot.require(Path.of("")).foldZIO(_ => quiet, repo => catalogAt(repo, query))

  private def catalogAt(repo: Path, query: CatalogQuery): ZIO[Scope, Nothing, Int] =
    val quiet = ZIO.succeed(halt(0))
    readRecord(repo).foldZIO(
      _ => quiet,
      {
        case None         => quiet
        case Some(record) =>
          agrees(record).foldZIO(
            _ => quiet,
            ok =>
              if !ok then quiet
              else
                val socket = Path.of(record.socket)
                listening(socket).flatMap { live =>
                  if !live then quiet
                  else
                    exchange(repo, socket, Call.Catalog(query), Appearance.plain, None).foldZIO(_ => quiet, _ => quiet)
                },
          )
      },
    )

  /** A terminal and an unset `NO_COLOR` take color. `--truecolor` does not turn color on. */
  private def seen(peeled: Peeled): Appearance =
    val terminal  = unistd.isatty(1) == 1
    val noColor   = Option(System.getenv("NO_COLOR"))
    val colorTerm = Option(System.getenv("COLORTERM"))
    Appearance(
      Paint.decide(peeled.color, terminal, noColor),
      Paint.depth(peeled.truecolor, colorTerm),
      peeled.log,
    )

  /** This process's environment and working directory. The program's streams stay pipes. */
  private def shell: RunLaunch.Shell =
    RunLaunch.Shell(environment, Path.of("").toAbsolutePath)

  private def environment: Map[String, String] =
    val raw = System.getenv()
    if raw == null then Map.empty else raw.asScala.toMap

  private def batch(call: Call, appearance: Appearance, lock: Option[LockMode]): ZIO[Scope, Nothing, Int] =
    session(appearance): (repo, seen) =>
      talk(repo, call, seen, lock)

  private def session(appearance: Appearance)(
      body: (Path, Appearance) => ZIO[Scope, ServerError, Int]
  ): ZIO[Scope, Nothing, Int] =
    ProjectRoot
      .require(Path.of(""))
      .foldZIO(
        error => ZIO.succeed(leave(CliExit.Failed.code, Some(error.message))),
        repo =>
          remember(repo) *> body(repo, appearance).foldZIO(
            error => ZIO.succeed(leave(CliExit.Failed.code, Some(error.message))),
            code => ZIO.succeed(leave(code, None)),
          ),
      )

  private def watch(
      inner: Batch.Parsed,
      policy: WatchPolicy,
      appearance: Appearance,
      lock: Option[LockMode],
  ): ZIO[Scope, Nothing, Int] =
    inner match
      case Batch.Parsed.Ready(call, _) =>
        batch(Call.Watch(call, policy), appearance, lock)
      case Batch.Parsed.Program(id, platform, argv, main, versions, _) =>
        batch(Call.Watch(Call.Run(id, platform, shell, argv, main, versions), policy), appearance, lock)
      case _ =>
        ZIO.succeed(leave(CliExit.Usage.code, Some("watch needs a command the server can repeat")))

  /** `version` and `stop` do not boot a missing server. */
  private def version(repo: Path, appearance: Appearance): ZIO[Scope, ServerError, Int] =
    localVersion(repo).flatMap: text =>
      listeningCall(repo, Call.Version, appearance, None).flatMap:
        case Some(code) => ZIO.succeed(code)
        case None       =>
          ZIO.succeed {
            System.out.println(text)
            0
          }

  private def stop(repo: Path, appearance: Appearance): ZIO[Scope, ServerError, Int] =
    listeningCall(repo, Call.Stop, appearance, None).map(_.getOrElse(0)).ensuring(ZIO.succeed { daemonPid = -1 })

  /** `reload` fails when no server is listening. */
  private def reload(repo: Path, appearance: Appearance): ZIO[Scope, ServerError, Int] =
    listeningCall(repo, Call.Reload, appearance, None).flatMap:
      case Some(code) => ZIO.succeed(code)
      case None       => ZIO.fail(ServerError.NoServer)

  /** Boot a missing server. A live one is replaced, then this command waits until the successor listens. */
  private def reboot(repo: Path, appearance: Appearance): ZIO[Scope, ServerError, Int] =
    readRecord(repo).flatMap:
      case None         => boot(repo).as(0)
      case Some(record) =>
        val socket = Path.of(record.socket)
        listening(socket).flatMap: live =>
          if !live then clear(repo) *> boot(repo).as(0)
          else
            Successor.here.flatMap: onto =>
              exchange(repo, socket, Call.Reboot(onto), appearance, None).either *>
                awaitSuccessor(repo, socket).as(0)

  private def awaitSuccessor(repo: Path, previous: Path): IO[ServerError, Path] =
    def poll(left: Int): IO[ServerError, Path] =
      readRecord(repo).flatMap:
        case Some(record) =>
          val socket = Path.of(record.socket)
          listening(socket).flatMap: live =>
            if live then agreed(repo, socket)
            else if left > 0 then ZIO.sleep(50.millis) *> poll(left - 1)
            else ZIO.fail(ServerError.Unreachable(socket))
        case None =>
          if left > 0 then ZIO.sleep(50.millis) *> poll(left - 1)
          else ZIO.fail(ServerError.Unreachable(previous))
    poll(1200)

  private def listeningCall(
      repo: Path,
      call: Call,
      appearance: Appearance,
      lock: Option[LockMode],
  ): ZIO[Scope, ServerError, Option[Int]] =
    readRecord(repo).flatMap:
      case None         => ZIO.succeed(None)
      case Some(record) =>
        val socket = Path.of(record.socket)
        listening(socket).flatMap: live =>
          if !live then clear(repo).as(None)
          else
            agrees(record).flatMap: ok =>
              if ok then exchange(repo, socket, call, appearance, lock).map(Some(_))
              else if call == Call.Stop then exchange(repo, socket, call, appearance, lock).map(Some(_))
              else ZIO.succeed(None)

  private def localVersion(repo: Path): UIO[String] =
    ZIO
      .attemptBlocking {
        Option(System.getenv("HISTOS_VERSION")).map(_.trim).filter(_.nonEmpty) match
          case Some(passed) => s"histos $passed"
          case None         =>
            val pin = repo.resolve("build.properties")
            if !Files.isRegularFile(pin) then "histos"
            else
              Files
                .readString(pin)
                .linesIterator
                .map(_.trim)
                .collectFirst:
                  case line if line.startsWith("histos.version=") =>
                    s"histos ${line.drop("histos.version=".length).trim}"
                .getOrElse("histos")
      }
      .orElseSucceed("histos")

  /** Print `line` when one is present, then `_exit`. `_exit` does not return. The code keeps the caller's type. */
  private def leave(code: Int, line: Option[String]): Int =
    line.foreach(text => System.err.println(text))
    halt(code)

  private def halt(code: Int): Int =
    System.out.flush()
    System.err.flush()
    unistd._exit(code)
    code

  private def talk(
      repo: Path,
      call: Call,
      appearance: Appearance,
      lock: Option[LockMode],
  ): ZIO[Scope, ServerError, Int] =
    readRecord(repo).flatMap:
      case None         => boot(repo).flatMap(socket => exchange(repo, socket, call, appearance, lock))
      case Some(record) =>
        agrees(record).flatMap: ok =>
          val socket = Path.of(record.socket)
          if ok then
            exchange(repo, socket, call, appearance, lock).catchSome:
              case ServerError.Unreachable(_) =>
                listening(socket).flatMap { live =>
                  if live then ZIO.fail(ServerError.Unreachable(socket))
                  else clear(repo) *> boot(repo).flatMap(fresh => exchange(repo, fresh, call, appearance, lock))
                }
          else replace(repo, socket, record.version, call, appearance, lock)

  private def exchange(
      repo: Path,
      socket: Path,
      call: Call,
      appearance: Appearance,
      lock: Option[LockMode],
  ): ZIO[Scope, ServerError, Int] =
    ZIO
      .acquireRelease(UnixPipe.connect(socket))(session => ZIO.succeed(session.close()))
      .flatMap: session =>
        drive(repo, socket, session, call, appearance, lock).flatMap(ZIO.fromEither)

  private def drive(
      repo: Path,
      socket: Path,
      session: UnixPipe.Session,
      call: Call,
      appearance: Appearance,
      lock: Option[LockMode],
  ): ZIO[Scope, Nothing, Either[ServerError, Int]] =
    val prompts = unistd.isatty(0) == 1 && unistd.isatty(1) == 1
    CallerFacts.native(call, environment, prompts, lock).flatMap { posted =>
      FrameQueue.open(session.output).flatMap { sink =>
        sink
          .offer(posted.toJson)
          .foldZIO(
            _ => ZIO.succeed(Left(ServerError.Io(histos.server.ServerIo.Write(socket)))),
            _ =>
              ZIO.attemptBlocking(Frame.take(session.input)).orDie.flatMap {
                case Left(_)     => ZIO.succeed(Left(ServerError.Io(histos.server.ServerIo.Read(socket))))
                case Right(head) =>
                  CommandFrame.ready(head) match
                    case Left(error) => ZIO.succeed(Left(error))
                    case Right(_)    =>
                      copyInput(call, sink) *> frames(
                        repo,
                        socket,
                        session.input,
                        Show.start,
                        appearance,
                        call.attendance,
                      )
              },
          )
      }
    }

  /** Stdin frames start after the envelope. Both are offered to the connection writer. */
  private def copyInput(call: Call, sink: FrameQueue): ZIO[Scope, Nothing, Unit] =
    call.attendance match
      case Attendance.Program                 => StdinRelay.attach(sink)
      case Attendance.Held | Attendance.Quiet => ZIO.unit

  private def frames(
      repo: Path,
      socket: Path,
      input: java.io.InputStream,
      shown: Show.Shown,
      appearance: Appearance,
      attendance: Attendance,
  ): ZIO[Any, Nothing, Either[ServerError, Int]] =
    ZIO.attemptBlocking(Frame.take(input)).orDie.flatMap {
      case Left(_)      => ZIO.succeed(Left(ServerError.Io(histos.server.ServerIo.Read(socket))))
      case Right(taken) =>
        CommandFrame.read(taken) match
          case Left(error)                                 => ZIO.succeed(Left(error))
          case Right(Feed.Event(BuildEvent.Layout(width))) =>
            frames(repo, socket, input, shown.copy(column = width), appearance, attendance)
          case Right(Feed.Event(BuildEvent.Theme(value))) =>
            frames(
              repo,
              socket,
              input,
              shown.copy(theme = value.orElse(histos.theme.Theme.standard)),
              appearance,
              attendance,
            )
          case Right(Feed.Event(event)) =>
            ZIO.succeed(show(repo, event, shown, appearance, attendance)) *>
              frames(repo, socket, input, shown, appearance, attendance)
          case Right(Feed.Output(bytes)) =>
            ZIO.succeed {
              System.out.write(bytes.toArray)
              System.out.flush()
            } *> frames(repo, socket, input, shown, appearance, attendance)
          case Right(Feed.Done(result)) => ZIO.succeed(Right(finish(result)))
    }

  private[client] def show(
      repo: Path,
      event: BuildEvent,
      shown: Show.Shown,
      appearance: Appearance,
      attendance: Attendance,
  ): Unit =
    Show(repo, event, shown.column, appearance.log, attendance).foreach:
      case line: CompileConsole.Line.Out =>
        System.out.println(Paint.paint(line.spans, shown.theme, appearance))
      case line: CompileConsole.Line.Err =>
        System.err.println(Paint.paint(line.spans, shown.theme, appearance))

  private def finish(result: CallResult): Int =
    val exit = CliExit.from(result)
    result match
      case CallResult.Fault(fault) =>
        val text = histos.doctor.FaultText.show(fault.diagnose)
        if text.nonEmpty then System.err.println(text)
        exit.code
      case _ => exit.code

  /** Stop the recorded server and start this command's, under one lock. The record is removed by the server as it
    * exits, and the next server writes the next record.
    */
  private def replace(
      repo: Path,
      socket: Path,
      was: String,
      call: Call,
      appearance: Appearance,
      lock: Option[LockMode],
  ): ZIO[Scope, ServerError, Int] =
    val line = ApiClock.stopText(was, socket.toString)
    ZIO.succeed(java.lang.System.err.println(line)) *>
      handoff(repo, socket, appearance).flatMap(fresh => exchange(repo, fresh, call, appearance, lock))

  private def handoff(
      repo: Path,
      socket: Path,
      appearance: Appearance,
  ): ZIO[Scope, ServerError, Path] =
    val home = repo.resolve(".histos")
    val gate = home.resolve("server.starting")
    val log  = home.resolve("server.log")
    ServerStamp.note(repo).flatMap { before =>
      held(home, gate)(
        won = readRecord(repo).flatMap {
          case Some(record) =>
            agrees(record).flatMap { ok =>
              val current = Path.of(record.socket)
              if ok then ZIO.succeed(current)
              else stopThenStart(repo, current, log, before, appearance)
            }
          case None => startChild(repo, socket, log, before)
        },
        lost = watching(log)(
          untilUp(socket) *> awaitWritten(repo, socket, before) *> agreed(repo, socket) <* remember(repo)
        ),
      )
    }

  /** The server at `socket` exits, then this command's server starts. A record with nobody listening is removed here.
    */
  private def stopThenStart(
      repo: Path,
      socket: Path,
      log: Path,
      before: Option[java.nio.file.attribute.FileTime],
      appearance: Appearance,
  ): ZIO[Scope, ServerError, Path] =
    listening(socket).flatMap { live =>
      ServerHandoff.step(recorded = true, listening = live, same = false) match
        case ServerHandoff.Step.Use   => ZIO.succeed(socket)
        case ServerHandoff.Step.Start =>
          clear(repo) *> startChild(repo, socket, log, before)
        case ServerHandoff.Step.Stop =>
          exchange(repo, socket, Call.Stop, appearance, None).either.flatMap { result =>
            readRecord(repo).flatMap {
              case None    => startChild(repo, socket, log, before)
              case Some(_) =>
                result match
                  case Right(_) => awaitGone(repo, socket) *> startChild(repo, socket, log, before)
                  case Left(_)  =>
                    listening(socket).flatMap { still =>
                      if still then ZIO.fail(ServerError.DidNotStop(socket))
                      else clear(repo) *> startChild(repo, socket, log, before)
                    }
            }
          }
    }

  private def agreed(repo: Path, socket: Path): IO[ServerError, Path] =
    readRecord(repo).flatMap {
      case Some(record) =>
        agrees(record).flatMap { ok =>
          if ok then ZIO.succeed(Path.of(record.socket))
          else
            ZIO
              .attempt(Option(System.getenv("HISTOS_VERSION")).filter(_.nonEmpty))
              .mapError(_ => ServerError.Protocol)
              .flatMap { found =>
                val wanted = found match
                  case Some(version) => version
                  case None          => record.version
                ZIO.fail(ApiClock.restart(socket, wanted, record.version))
              }
        }
      case None => ZIO.fail(ServerError.Unreachable(socket))
    }

  private def awaitGone(repo: Path, socket: Path): IO[ServerError, Unit] =
    def poll(left: Int): IO[ServerError, Unit] =
      readRecord(repo).flatMap {
        case None                => ZIO.unit
        case Some(_) if left > 0 => ZIO.sleep(50.millis) *> poll(left - 1)
        case Some(_)             => ZIO.fail(ServerError.DidNotStop(socket))
      }
    poll(1200)

  private def listening(socket: Path): UIO[Boolean] =
    UnixPipe
      .connect(socket)
      .fold(
        _ => false,
        session =>
          session.close(); true,
      )

  private def remember(repo: Path): UIO[Unit] =
    ZIO.attemptBlocking(ServerPid.read(repo)).orElseSucceed(None).map {
      case Some(pid) => daemonPid = pid
      case None      => ()
    }

  private def notePid(process: Process): Unit =
    val pid = process.pid()
    if pid > 1 && pid <= Int.MaxValue then daemonPid = pid.toInt

  private def clear(repo: Path): UIO[Unit] =
    ZIO.attemptBlocking {
      Files.deleteIfExists(ServerStamp.file(repo))
      Files.deleteIfExists(ServerPid.file(repo))
      daemonPid = -1
    }.ignore

  private def readRecord(repo: Path): IO[ServerError, Option[ServerFile]] =
    val file = repo.resolve(".histos").resolve("server.json")
    ZIO
      .attemptBlocking {
        if !Files.isRegularFile(file) then None
        else ServerFile.parse(Files.readString(file))
      }
      .mapError(_ => ServerError.Io(histos.server.ServerIo.Read(file)))

  /** Unset `HISTOS_VERSION` is a client the wrapper did not launch. It does not judge the server. */
  private def agrees(record: ServerFile): IO[ServerError, Boolean] =
    ZIO
      .attempt(Option(System.getenv("HISTOS_VERSION")).filter(_.nonEmpty))
      .mapError(_ => ServerError.Protocol)
      .map:
        case None        => true
        case Some(found) => found == record.version

  /** One starter holds the gate. Everyone waits until the checkout's socket accepts. */
  private def boot(repo: Path): IO[ServerError, Path] =
    histos.server.SocketPath.at(repo).flatMap(socket => bootAt(repo, socket))

  private def bootAt(repo: Path, socket: Path): IO[ServerError, Path] =
    val home = repo.resolve(".histos")
    val gate = home.resolve("server.starting")
    val log  = home.resolve("server.log")
    ServerStamp
      .note(repo)
      .flatMap: before =>
        held(home, gate)(
          won = startChild(repo, socket, log, before),
          lost = watching(log)(untilUp(socket) *> awaitWritten(repo, socket, before).as(socket) <* remember(repo)),
        )

  private def held[R](home: Path, gate: Path)(
      won: ZIO[R, ServerError, Path],
      lost: ZIO[R, ServerError, Path],
  ): ZIO[R, ServerError, Path] =
    ZIO.acquireReleaseWith(
      ZIO
        .attemptBlocking {
          Files.createDirectories(home)
          java.nio.channels.FileChannel.open(gate, StandardOpenOption.CREATE, StandardOpenOption.WRITE)
        }
        .mapError(_ => ServerError.Io(histos.server.ServerIo.Bind(gate)))
    )(channel => ZIO.attemptBlocking(channel.close()).ignore): channel =>
      ZIO
        .attemptBlocking(Option(channel.tryLock()))
        .mapError(_ => ServerError.Io(histos.server.ServerIo.Bind(gate)))
        .flatMap:
          case None    => lost
          case Some(_) => won

  private def startChild(
      repo: Path,
      socket: Path,
      log: Path,
      before: Option[java.nio.file.attribute.FileTime],
  ): IO[ServerError, Path] =
    watching(log):
      for
        mark    <- logMark(log)
        process <- spawn(repo, log)
        _       <- ServerWait.awaitListening(
          connect(socket),
          ZIO.attempt(process.isAlive).orDie,
          exitedDetail(log, mark, process),
          socket,
          1200,
        )
        _ <- awaitWritten(repo, socket, before)
        _ <- remember(repo)
      yield socket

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

  private def spawn(repo: Path, log: Path): IO[ServerError, Process] =
    val missing = ServerError.Io(histos.server.ServerIo.Bind(log))
    ZIO
      .attempt(Option(System.getenv("HISTOS_JAR")).filter(_.nonEmpty))
      .mapError(_ => missing)
      .flatMap:
        case None      => ZIO.fail(missing)
        case Some(jar) =>
          ZIO
            .attemptBlocking {
              Option(log.getParent).foreach(dir => Files.createDirectories(dir))
              if !Files.exists(log) then Files.createFile(log)
              val java    = Option(System.getenv("HISTOS_JAVA")).filter(_.nonEmpty).getOrElse("java")
              val command =
                java :: "--enable-native-access=ALL-UNNAMED" :: "--sun-misc-unsafe-memory-access=allow" :: "-Xss16m" :: "-jar" :: jar :: "server" :: Nil
              new ProcessBuilder(command*)
                .directory(repo.toFile)
                .redirectInput(ProcessBuilder.Redirect.from(Path.of("/dev/null").toFile))
                .redirectErrorStream(true)
                .redirectOutput(ProcessBuilder.Redirect.appendTo(log.toFile))
                .start()
            }
            .mapError(_ => missing)
            .tap(process => ZIO.succeed(notePid(process)))

  private def logMark(log: Path): UIO[Long] =
    ZIO.attemptBlocking(if Files.isRegularFile(log) then Files.size(log) else 0L).orDie

  /** Text appended to the log after `mark`. The exit code when that text is empty. */
  private def exitedDetail(log: Path, mark: Long, process: Process): UIO[String] =
    ZIO.attemptBlocking {
      val text =
        if Files.isRegularFile(log) then
          val bytes = Files.readAllBytes(log)
          val from  =
            if mark <= 0 then 0
            else if mark >= bytes.length then bytes.length
            else mark.toInt
          new String(bytes, from, bytes.length - from, java.nio.charset.StandardCharsets.UTF_8).trim
        else ""
      if text.nonEmpty then text
      else scala.util.Try(process.exitValue()).toOption.fold("")(_.toString)
    }.orDie

  private def connect(socket: Path): IO[ServerError, Unit] =
    UnixPipe.connect(socket).flatMap(session => ZIO.succeed(session.close()))

  /** The socket can accept before the new server rewrites `server.json`. A record from before `before` is the previous
    * server.
    */
  private def awaitWritten(
      repo: Path,
      socket: Path,
      before: Option[java.nio.file.attribute.FileTime],
  ): IO[ServerError, Unit] =
    def poll(left: Int): IO[ServerError, Unit] =
      ServerStamp
        .note(repo)
        .flatMap: now =>
          if ServerStamp.writtenAfter(before, now) then ZIO.unit
          else if left > 0 then ZIO.sleep(50.millis) *> poll(left - 1)
          else ZIO.fail(ServerError.Unreachable(socket))
    poll(1200)

  private def untilUp(socket: Path): IO[ServerError, Path] =
    ServerWait
      .awaitListening(connect(socket), ZIO.succeed(true), ZIO.succeed(""), socket, 1200)
      .as(socket)

  private def jvm(args: List[String]): ZIO[Any, Nothing, Int] =
    ZIO
      .attemptBlocking {
        val java = Option(System.getenv("HISTOS_JAVA")).filter(_.nonEmpty).getOrElse("java")
        val jar  = Option(System.getenv("HISTOS_JAR")).filter(_.nonEmpty)
        jar match
          case None =>
            System.err.println("HISTOS_JAR is unset")
            1
          case Some(path) =>
            val command =
              java :: "--enable-native-access=ALL-UNNAMED" :: "--sun-misc-unsafe-memory-access=allow" :: "-Xss16m" :: "-jar" :: path :: args
            pass = true
            try new ProcessBuilder(command*).inheritIO().start().waitFor()
            finally pass = false
      }
      .orElseSucceed(1)
      .map(halt)
end Main
