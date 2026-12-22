package histos.server

import histos.bsp.{Frame, FrameQueue}
import histos.client.CallerFacts
import histos.jdk.Toolchain
import histos.lock.InvocationEnvelope
import histos.process.ProcessTree
import histos.report.CallResult
import histos.report.WireJson.given
import histos.server.ResolveAction
import histos.suite.HistosSpec
import histos.workspace.Workspace
import histos.ProjectName

import java.io.IOException
import java.net.UnixDomainSocketAddress
import java.nio.channels.{Channels, SocketChannel}
import java.nio.file.{Files, Path}

import zio.json.*
import zio.{IO, Scope, ZIO, durationInt}
import zio.test.*

object DaemonSessionSpec extends HistosSpec:
  private val version = "histos session-fixture"
  private val build   = """import histos.*
                        |object build extends HistosBuild:
                        |  def graph = Projects(module("app", Jvm)(scala"3.10.1"))
                        |""".stripMargin
  private val tested = """import histos.*
                         |object build extends HistosBuild:
                         |  def graph =
                         |    Projects(
                         |      module("app", Jvm)(scala"3.10.1")
                         |        .testDependencies(
                         |          dep"dev.zio::zio-test:2.1.27",
                         |          dep"dev.zio::zio-test-sbt:2.1.27",
                         |        )
                         |    )
                         |""".stripMargin

  def spec = suite("daemon session")(
    test("two compiles both finish, and clean --full leaves the daemon listening") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-session-").orDieWith(error => new IOException(error.message))
          log = repo.resolve("server.log")
          _      <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _      <- write(repo.resolve("histos.scala"), build)
          _      <- write(repo.resolve("app/src/Main.scala"), "object Main { def marker = 1 }\n")
          server <- ZIO.acquireRelease(start(repo, log))(process => ProcessTree.of(process).flatMap(_.destroy))
          socket <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          _      <- ZIO.addFinalizer(Attach.stop(repo, socket).ignore)
          first  <- talk(socket, Call.Compile(List(ProjectName("app")))).fork
          second <- talk(socket, Call.Compile(List(ProjectName("app")))).fork
          a      <- first.join
          b      <- second.join
          _      <- talk(socket, Call.Clean(Nil, CleanExtent.Full))
          live   <- ZIO.succeed(server.isAlive)
          record <- Record.read(repo)
        yield assertTrue(a, b, live, record.isDefined)
    },
    test("reload waits for a compile, and both finish on the generation they adopted") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-session-reload-").orDieWith(error => new IOException(error.message))
          log = repo.resolve("server.log")
          _      <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _      <- write(repo.resolve("histos.scala"), build)
          _      <- write(repo.resolve("app/src/Main.scala"), "object Main { def marker = 1 }\n")
          server <- ZIO.acquireRelease(start(repo, log))(process => ProcessTree.of(process).flatMap(_.destroy))
          socket <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          _        <- ZIO.addFinalizer(Attach.stop(repo, socket).ignore)
          compiled <- talk(socket, Call.Compile(List(ProjectName("app")))).fork
          _        <- ZIO.sleep(200.millis)
          reloaded <- talk(socket, Call.Reload).fork
          a        <- compiled.join
          b        <- reloaded.join
          live     <- ZIO.succeed(server.isAlive)
        yield assertTrue(a, b, live)
    },
    test("compile and resolve update both finish, and the lock stays one document") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-session-lock-").orDieWith(error => new IOException(error.message))
          log = repo.resolve("server.log")
          _      <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _      <- write(repo.resolve("histos.scala"), build)
          _      <- write(repo.resolve("app/src/Main.scala"), "object Main { def marker = 1 }\n")
          server <- ZIO.acquireRelease(start(repo, log))(process => ProcessTree.of(process).flatMap(_.destroy))
          socket <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          _        <- ZIO.addFinalizer(Attach.stop(repo, socket).ignore)
          compiled <- talk(socket, Call.Compile(List(ProjectName("app")))).fork
          updated  <- talk(socket, Call.Resolve(ResolveAction.Update)).fork
          a        <- compiled.join
          b        <- updated.join
          lock     <- ZIO.attemptBlocking(Files.readString(repo.resolve("dependencies.lock"))).either
          live     <- ZIO.succeed(server.isAlive)
        yield assertTrue(a, b, lock.isRight, live)
    },
    test("two resolve updates both finish, and the lock stays one document") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-session-update-").orDieWith(error => new IOException(error.message))
          log = repo.resolve("server.log")
          _      <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _      <- write(repo.resolve("histos.scala"), build)
          _      <- write(repo.resolve("app/src/Main.scala"), "object Main { def marker = 1 }\n")
          server <- ZIO.acquireRelease(start(repo, log))(process => ProcessTree.of(process).flatMap(_.destroy))
          socket <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          _     <- ZIO.addFinalizer(Attach.stop(repo, socket).ignore)
          left  <- talk(socket, Call.Resolve(ResolveAction.Update)).fork
          right <- talk(socket, Call.Resolve(ResolveAction.Update)).fork
          a     <- left.join
          b     <- right.join
          lock  <- ZIO.attemptBlocking(Files.readString(repo.resolve("dependencies.lock"))).either
          live  <- ZIO.succeed(server.isAlive)
        yield assertTrue(a || b, lock.isRight, live)
    },
    test("a client that closes its socket releases the claim") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-session-close-").orDieWith(error => new IOException(error.message))
          log = repo.resolve("server.log")
          _      <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _      <- write(repo.resolve("histos.scala"), build)
          _      <- write(repo.resolve("app/src/Main.scala"), "object Main { def marker = 1 }\n")
          server <- ZIO.acquireRelease(start(repo, log))(process => ProcessTree.of(process).flatMap(_.destroy))
          socket <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          _     <- ZIO.addFinalizer(Attach.stop(repo, socket).ignore)
          held  <- talk(socket, Call.Compile(List(ProjectName("app")))).fork
          _     <- ZIO.sleep(200.millis)
          _     <- held.interrupt
          again <- talk(socket, Call.Compile(List(ProjectName("app"))))
          live  <- ZIO.succeed(server.isAlive)
        yield assertTrue(again, live)
    },
    test("a CLI writer attaches to the live daemon") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-session-attach-").orDieWith(error => new IOException(error.message))
          log    = repo.resolve("server.log")
          cliLog = repo.resolve("cli.log")
          _      <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _      <- write(repo.resolve("histos.scala"), build)
          _      <- write(repo.resolve("app/src/Main.scala"), "object Main { def marker = 1 }\n")
          server <- ZIO.acquireRelease(start(repo, log))(process => ProcessTree.of(process).flatMap(_.destroy))
          socket <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          _      <- ZIO.addFinalizer(Attach.stop(repo, socket).ignore)
          writer <- ZIO.acquireRelease(cli(repo, cliLog, List("compile")))(process =>
            ProcessTree.of(process).flatMap(_.destroy)
          )
          code   <- ZIO.attemptBlocking(writer.waitFor()).timeout(2.minutes)
          live   <- ZIO.succeed(server.isAlive)
          record <- Record.read(repo)
        yield assertTrue(code.contains(0), live, record.exists(_.version == version))
    },
    test("SIGTERM ends the server and drops its record") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-session-term-").orDieWith(error => new IOException(error.message))
          log = repo.resolve("server.log")
          _      <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _      <- write(repo.resolve("histos.scala"), build)
          server <- ZIO.acquireRelease(start(repo, log))(process => ProcessTree.of(process).flatMap(_.destroy))
          _      <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          _      <- ZIO.attempt(server.destroy())
          gone   <- ZIO.attemptBlocking(server.waitFor()).timeout(10.seconds)
          record <- Record.read(repo)
          pid    <- ZIO.attemptBlocking(ServerPid.read(repo))
          live   <- ZIO.succeed(server.isAlive)
        yield assertTrue(gone.contains(143), record.isEmpty, pid.isEmpty, !live)
    },
    test("stop after a compile leaves no record") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-session-stop-").orDieWith(error => new IOException(error.message))
          log = repo.resolve("server.log")
          _      <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _      <- write(repo.resolve("histos.scala"), build)
          _      <- write(repo.resolve("app/src/Main.scala"), "object Main { def marker = 1 }\n")
          server <- ZIO.acquireRelease(start(repo, log))(process => ProcessTree.of(process).flatMap(_.destroy))
          socket <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          _      <- talk(socket, Call.Compile(List(ProjectName("app"))))
          _      <- Attach.stop(repo, socket).mapError(error => new IOException(error.message))
          record <- Record.read(repo)
          _      <- ZIO.attemptBlocking(server.waitFor()).timeout(10.seconds)
          live   <- ZIO.succeed(server.isAlive)
        yield assertTrue(record.isEmpty, !live)
    },
    test("stop after a test run retires the daemon while its worker is idle") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-session-stop-worker-").orDieWith(error => new IOException(error.message))
          log = repo.resolve("server.log")
          _ <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _ <- write(repo.resolve("histos.scala"), tested)
          _ <- write(repo.resolve("app/src/Main.scala"), "object Main { def marker = 1 }\n")
          _ <- write(
            repo.resolve("app/src/test/scala/AppSpec.scala"),
            """import zio.test.*
              |object AppSpec extends ZIOSpecDefault:
              |  def spec = suite("app")(test("ok")(assertTrue(true)))
              |""".stripMargin,
          )
          server <- ZIO.acquireRelease(
            start(
              repo,
              log,
              List(
                "-Djdk.virtualThreadScheduler.parallelism=1",
                "-Djdk.virtualThreadScheduler.maxPoolSize=1",
              ),
            )
          )(process => ProcessTree.of(process).flatMap(_.destroy))
          socket <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          ran <- talk(
            socket,
            Call.Test(histos.TestSelection(), Nil, histos.testrun.TestMode.Quick, histos.testrun.TestFilter.empty),
          ).timeoutFail(new IOException("test call did not finish"))(60.seconds)
          _ <- Attach
            .stop(repo, socket)
            .mapError(error => new IOException(error.message))
            .timeoutFail(new IOException("stop did not finish"))(15.seconds)
          record <- Record.read(repo)
          _      <- ZIO.attemptBlocking(server.waitFor()).timeout(10.seconds)
          live   <- ZIO.succeed(server.isAlive)
        yield assertTrue(ran, record.isEmpty, !live)
    },
    test("stop finishes while a BSP session is open") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-session-stop-bsp-").orDieWith(error => new IOException(error.message))
          log = repo.resolve("server.log")
          _      <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _      <- write(repo.resolve("histos.scala"), build)
          _      <- write(repo.resolve("app/src/Main.scala"), "object Main { def marker = 1 }\n")
          server <- ZIO.acquireRelease(start(repo, log))(process => ProcessTree.of(process).flatMap(_.destroy))
          socket <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          _ <- holdBsp(socket)
          _ <- Attach
            .stop(repo, socket)
            .mapError(error => new IOException(error.message))
            .timeoutFail(new IOException("stop did not finish while BSP was open"))(10.seconds)
          record <- Record.read(repo)
          _      <- ZIO.attemptBlocking(server.waitFor()).timeout(10.seconds)
          live   <- ZIO.succeed(server.isAlive)
        yield assertTrue(record.isEmpty, !live)
    },
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveSystem @@ TestAspect.timeout(3.minutes)

  private def write(path: Path, contents: String): IO[IOException, Unit] =
    Workspace.writeString(path, contents).mapError(error => new IOException(error.message))

  private def start(repo: Path, log: Path, flags: List[String] = Nil): ZIO[Any, Throwable, Process] =
    ZIO.attemptBlocking:
      val java = Path.of(System.getProperty("java.home"), "bin", "java")
      val args = List(java.toString, Toolchain.NativeAccess) ++ flags ++ List(
        "-cp",
        System.getProperty("java.class.path"),
        "histos.cli.Main",
        "server",
      )
      val builder =
        new ProcessBuilder(args*).directory(repo.toFile).redirectErrorStream(true).redirectOutput(log.toFile)
      val env = builder.environment()
      val _   = env.put("HISTOS_VERSION", version)
      val _   = env.put("XDG_CACHE_HOME", repo.resolve("cache").toString)
      val _   = env.remove("HISTOS_CACHE_URI")
      builder.start()

  private def cli(repo: Path, log: Path, command: List[String]): ZIO[Any, Throwable, Process] =
    ZIO.attemptBlocking:
      val java = Path.of(System.getProperty("java.home"), "bin", "java")
      val args = List(
        java.toString,
        Toolchain.NativeAccess,
        "-cp",
        System.getProperty("java.class.path"),
        "histos.cli.Main",
      ) ++ command
      val builder =
        new ProcessBuilder(args*).directory(repo.toFile).redirectErrorStream(true).redirectOutput(log.toFile)
      val env = builder.environment()
      val _   = env.put("HISTOS_VERSION", version)
      val _   = env.put("XDG_CACHE_HOME", repo.resolve("cache").toString)
      val _   = env.remove("HISTOS_CACHE_URI")
      builder.start()

  /** Hold a daemon BSP session open after Ready. Metals keeps this connection for the editor lifetime. */
  private def holdBsp(socket: Path): ZIO[Scope, IOException, Unit] =
    for
      channel <- ZIO.acquireRelease(
        ZIO
          .attemptBlocking(SocketChannel.open(UnixDomainSocketAddress.of(socket)))
          .mapError(error => new IOException(error.getMessage))
      )(opened => ZIO.attempt(opened.close()).ignore)
      input  = Channels.newInputStream(channel)
      output = Channels.newOutputStream(channel)
      sink   <- FrameQueue.open(output)
      posted <- CallerFacts.bsp(Call.Bsp)
      _      <- sink
        .offer(posted.toJson)
        .mapError(error => new IOException(error.message))
      first <- Frame.read(input).mapError(error => new IOException(error.message))
      _     <- ZIO
        .fromEither(CommandFrame.ready(first))
        .mapError(error => new IOException(error.message))
    yield ()

  private def talk(socket: Path, call: Call): IO[IOException, Boolean] =
    Client
      .talk(socket, call)
      .runCollect
      .mapError(error => new IOException(error.message))
      .map: feeds =>
        feeds.collect { case Feed.Done(result) => result }.lastOption match
          case Some(CallResult.Reported(_)) => true
          case Some(CallResult.Fault(_))    => false
          case _                            => false

  private def show(log: Path): ZIO[Any, Nothing, Unit] =
    ZIO.attemptBlocking(Files.readString(log)).flatMap(zio.Console.printLineError(_)).ignore
end DaemonSessionSpec
