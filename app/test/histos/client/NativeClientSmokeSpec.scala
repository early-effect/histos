package histos.client

import histos.jdk.Toolchain
import histos.process.ProcessTree
import histos.program.ClientBinary
import histos.publish.LauncherPin
import histos.server.{ServerPid, ServerStamp}
import histos.suite.HistosSpec
import histos.workspace.{IoFailure, IoFault, Workspace}

import java.nio.file.{Files, Path}

import zio.*
import zio.test.*

object NativeClientSmokeSpec extends HistosSpec:
  private enum Failure:
    case CheckoutMissing
    case JavaHomeMissing
    case ArtifactMissing(path: Path)
    case Child(path: Path, detail: String)
    case DaemonNotReady(log: String)

  private final case class Artifacts(jar: Path, client: Path)
  private final case class Result(code: Int, output: String)

  private val build =
    """import histos.*
      |
      |object build extends HistosBuild:
      |  def graph = Projects(module("smoke-app", Jvm)(scala"3.10.1"))
      |""".stripMargin

  private val tests = suite("native client smoke")(
    test("the native client reads the checkout daemon's graph and stop retires that daemon") {
      ZIO.scoped:
        for
          checkout  <- checkoutRoot
          artifacts <- prebuilt(checkout)
          pin       <- Workspace.readString(checkout.resolve(LauncherPin.file))
          work      <- scratch
          _         <- Workspace.writeString(work.resolve("histos.scala"), build)
          _         <- Workspace.writeString(work.resolve(LauncherPin.file), pin)
          java      <- zio.System.property("java.home").orElseFail(Failure.JavaHomeMissing)
          home      <- ZIO.fromOption(java).orElseFail(Failure.JavaHomeMissing)
          log = work.resolve("server.log")
          daemon <- launch(
            work,
            log,
            List(
              Path.of(home, "bin", "java").toString,
              Toolchain.NativeAccess,
              Toolchain.LazyVals,
              Toolchain.CompilerStack,
              "-jar",
              artifacts.jar.toString,
              "server",
            ),
          )
          _          <- awaitDaemon(work, log, daemon)
          graph      <- client(work, artifacts.client, "graph")
          stop       <- client(work, artifacts.client, "stop")
          daemonExit <- exit(daemon, log)
          record     <- Workspace.readIfPresent(ServerStamp.file(work))
          pid        <- Workspace.readIfPresent(ServerPid.file(work))
          graphLines = graph.output.linesIterator.toList
        yield assertTrue(
          graph.code == 0,
          graphLines.contains("smoke-app jvm 3.10.1"),
          stop.code == 0,
          daemonExit == 0,
          record.isEmpty,
          pid.isEmpty,
        )
    }
  )

  def spec = tests @@ TestAspect.tag("integration") @@ TestAspect.withLiveClock @@ TestAspect.withLiveSystem

  private def checkoutRoot: IO[Failure, Path] =
    for
      raw  <- zio.System.env("HISTOS_REPO").orElseFail(Failure.CheckoutMissing)
      root <- ZIO.fromOption(raw.filter(_.nonEmpty)).orElseFail(Failure.CheckoutMissing)
      path <- ZIO.attempt(Path.of(root).toAbsolutePath.normalize).orElseFail(Failure.CheckoutMissing)
    yield path

  private def prebuilt(checkout: Path): IO[Failure, Artifacts] =
    val jar                                                         = checkout.resolve("dist").resolve("histos.jar")
    val client                                                      = ClientBinary.destination(checkout)
    def require(path: Path)(present: => Boolean): IO[Failure, Unit] =
      ZIO
        .attemptBlocking(present)
        .orElseFail(Failure.ArtifactMissing(path))
        .flatMap: found =>
          if found then ZIO.unit else ZIO.fail(Failure.ArtifactMissing(path))
    for
      _ <- require(jar)(Files.isRegularFile(jar))
      _ <- require(client)(Files.isRegularFile(client) && Files.isExecutable(client))
    yield Artifacts(jar, client)

  private def scratch: ZIO[Scope, IoFailure, Path] =
    // The daemon socket must fit in a Unix socket address even when the test JVM has a deep temp path.
    val parent = Path.of("/tmp")
    ZIO
      .acquireRelease(
        ZIO
          .attemptBlocking(Files.createTempDirectory(parent, "histos-smoke-"))
          .mapError(IoFailure.causedBy(parent, IoFault.Temp))
      )(path => Workspace.delete(path).ignore)

  private def launch(work: Path, log: Path, argv: List[String]): ZIO[Scope, Failure, Process] =
    ZIO.acquireRelease(
      ZIO
        .attemptBlocking {
          val builder = new ProcessBuilder(argv*)
            .directory(work.toFile)
            .redirectInput(ProcessBuilder.Redirect.from(Path.of("/dev/null").toFile))
            .redirectErrorStream(true)
            .redirectOutput(log.toFile)
          val env = builder.environment()
          env.remove("HISTOS_REPO")
          env.remove("HISTOS_VERSION")
          // The client must use the daemon we own, not start or fall back to another JVM.
          env.remove("HISTOS_JAR")
          env.put("HISTOS_HOME", work.resolve("home").toString)
          builder.start()
        }
        .mapError(error => Failure.Child(log, error.toString))
    )(process => ProcessTree.of(process).flatMap(_.destroy))

  private def awaitDaemon(work: Path, log: Path, daemon: Process): IO[Failure | IoFailure, Unit] =
    val notReady = Workspace.readString(log).orElseSucceed("").flatMap(text => ZIO.fail(Failure.DaemonNotReady(text)))
    def ready: IO[Failure | IoFailure, Unit] =
      ZIO.suspendSucceed:
        if !daemon.isAlive then notReady
        else
          Workspace
            .readIfPresent(ServerPid.file(work))
            .flatMap: pid =>
              if pid.flatMap(ServerPid.parse).exists(_.toLong == daemon.pid()) then ZIO.unit
              else ZIO.sleep(50.millis) *> ready
    ready
      .timeout(60.seconds)
      .flatMap:
        case Some(()) => ZIO.unit
        case None     => notReady

  private def client(work: Path, binary: Path, command: String): IO[Failure | IoFailure, Result] =
    val log = work.resolve(s"$command.log")
    ZIO.scoped:
      for
        process <- launch(work, log, List(binary.toString, command))
        code    <- exit(process, log)
        output  <- Workspace.readString(log)
      yield Result(code, output)

  private def exit(process: Process, log: Path): IO[Failure, Int] =
    ZIO
      .fromCompletionStage(process.onExit())
      .map(_.exitValue())
      .mapError(error => Failure.Child(log, error.toString))
      .timeout(30.seconds)
      .flatMap:
        case Some(code) => ZIO.succeed(code)
        case None       =>
          Workspace
            .readString(log)
            .orElseSucceed("")
            .flatMap: text =>
              ZIO.fail(Failure.Child(log, s"process did not exit: $text"))
end NativeClientSmokeSpec
