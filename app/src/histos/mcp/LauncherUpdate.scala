package histos.mcp

import heddle.endpoint.Schema
import histos.publish.{LauncherError, LauncherPin}
import histos.report.Report
import histos.workflow.WorkflowAction

import java.nio.charset.StandardCharsets
import java.nio.file.Path

import zio.*
import zio.json.JsonCodec

private[histos] object LauncherUpdate:
  enum PinForm derives Schema, JsonCodec:
    case Keep, Freeze, Follow

    def flags: List[String] = this match
      case Keep   => Nil
      case Freeze => List("--freeze")
      case Follow => List("--follow")
  end PinForm

  final case class Request(
      yes: Boolean = false,
      security: Boolean = false,
      workflow: Boolean = false,
      stable: Boolean = false,
      pin: PinForm = PinForm.Keep,
  ) derives Schema,
        JsonCodec

  enum Status derives Schema, JsonCodec:
    case Confirm, SecurityUnavailable, Updated, Unchanged, UpdateFailed, WorkflowFailed

  final case class Result(
      oldPin: String,
      newPin: String,
      status: Status,
      updateOutput: List[String] = Nil,
      workflowOutput: List[String] = Nil,
  ) derives Schema,
        JsonCodec

  enum Step:
    case Update(stable: Boolean, pin: PinForm)
    case Workflow(action: WorkflowAction)

    def words: List[String] = this match
      // Native client installation and the machine's default pin are separate launcher operations.
      case Update(stable, pin) => List("update", "--no-client") ++ Option.when(stable)("--stable") ++ pin.flags
      case Workflow(action)    => List("workflow", s"--${action.token}")
  end Step

  enum Execution:
    case Exited(code: Int, lines: List[String])
    case UnableToStart(shim: Path)
    case UnableToRead(shim: Path)

    def output: List[String] = this match
      case Exited(0, lines)    => lines
      case Exited(code, lines) => lines :+ s"Histos exited with status $code"
      case UnableToStart(shim) => List(s"Could not start the installed Histos shim at $shim")
      case UnableToRead(shim)  => List(s"Could not read the installed Histos shim result at $shim")

    def succeeded: Boolean = this match
      case Exited(code, _)                    => code == 0
      case UnableToStart(_) | UnableToRead(_) => false
  end Execution

  trait Shim:
    def run(repo: Path, step: Step): UIO[Execution]

  private final case class Settings(shim: Path)

  private def absolute(key: String): Config[Path] =
    Config
      .string(key)
      .mapOrFail: raw =>
        if raw.isEmpty then Left(Config.Error.MissingData(Chunk.empty, "expected a directory"))
        else
          scala.util
            .Try(Path.of(raw))
            .toOption
            .filter(_.isAbsolute)
            .toRight(Config.Error.InvalidData(Chunk.empty, "expected an absolute path"))

  private val settings: Config[Settings] =
    absolute("HISTOS_HOME")
      .orElseIf(_.isMissingDataOnly)(absolute("HOME").map(_.resolve(".histos")))
      .map(home => Settings(home.resolve("bin/histos")))

  val live: ZLayer[Any, Config.Error, LauncherUpdate] =
    ZLayer.fromZIO(ConfigProvider.envProvider.load(settings).flatMap(config => make(LiveShim(config.shim))))

  def make(shim: Shim): UIO[LauncherUpdate] =
    Semaphore.make(1).zipWith(Ref.make(false))((serial, switched) => LauncherUpdate(shim, serial, switched))

  private final class LiveShim(shim: Path) extends Shim:
    def run(repo: Path, step: Step): UIO[Execution] =
      val start = ZIO.attemptBlocking:
        val command = ProcessBuilder((shim.toString :: step.words)*)
          .directory(repo.toFile)
          .redirectInput(ProcessBuilder.Redirect.from(Path.of("/dev/null").toFile))
          .redirectErrorStream(true)
        command.environment().remove("HISTOS_PIN")
        command.start()
      def stop(child: Process): UIO[Unit] = ZIO.attemptBlocking {
        if child.isAlive then child.destroyForcibly()
      }.ignore
      ZIO.acquireReleaseWith(start.option)(ZIO.foreachDiscard(_)(stop)):
        case None        => ZIO.succeed(Execution.UnableToStart(shim))
        case Some(child) =>
          ZIO
            .attemptBlockingCancelable {
              val output = child.getInputStream
              val lines  = try String(output.readAllBytes(), StandardCharsets.UTF_8).linesIterator.toList
              finally output.close()
              Execution.Exited(child.waitFor(), lines)
            }(stop(child))
            .orElseSucceed(Execution.UnableToRead(shim))
end LauncherUpdate

private[histos] final class LauncherUpdate private (
    shim: LauncherUpdate.Shim,
    serial: Semaphore,
    switched: Ref[Boolean],
):
  import LauncherUpdate.*

  def run(repo: Path, request: Request): IO[LauncherError, Result] =
    serial.withPermit:
      LauncherPin
        .read(repo)
        .flatMap: before =>
          val oldPin = before.version
          if request.security then ZIO.succeed(Result(oldPin, oldPin, Status.SecurityUnavailable))
          else if !request.yes then ZIO.succeed(Result(oldPin, oldPin, Status.Confirm))
          else
            for
              _      <- switched.set(true)
              update <- shim.run(repo, Step.Update(request.stable, request.pin))
              after  <- LauncherPin.read(repo)
              status = if oldPin == after.version then Status.Unchanged else Status.Updated
              result <-
                if !update.succeeded then ZIO.succeed(Result(oldPin, after.version, Status.UpdateFailed, update.output))
                else if !request.workflow then ZIO.succeed(Result(oldPin, after.version, status, update.output))
                else
                  shim
                    .run(repo, Step.Workflow(WorkflowAction.Update))
                    .map: workflow =>
                      Result(
                        oldPin,
                        after.version,
                        if workflow.succeeded then status else Status.WorkflowFailed,
                        update.output,
                        workflow.output,
                      )
            yield result

  /** A changed pin can point at code newer than this MCP process, even when the pointer text is unchanged. */
  def workflow[R, E](repo: Path, action: WorkflowAction)(current: => ZIO[R, E, Report]): ZIO[R, E, Report] =
    serial.withPermit:
      switched.get.flatMap: active =>
        if !active then current
        else
          shim
            .run(repo, Step.Workflow(action))
            .map: result =>
              val lines = Chunk.fromIterable(result.output)
              if result.succeeded then Report.empty.copy(out = lines)
              else Report.empty.copy(err = lines)
end LauncherUpdate
