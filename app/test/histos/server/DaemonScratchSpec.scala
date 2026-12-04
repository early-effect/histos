package histos.server

import histos.ProjectName
import histos.jdk.Toolchain
import histos.process.ProcessTree
import histos.report.CallResult
import histos.suite.HistosSpec
import histos.workspace.{ManagedRoots, Workspace}

import java.io.IOException
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions

import zio.{IO, ZIO, durationInt}
import zio.test.*

object DaemonScratchSpec extends HistosSpec:
  private val version = "histos scratch-fixture"
  private val build   = """import histos.*
                        |object build extends HistosBuild:
                        |  def graph = Projects(module("app", Jvm)(scala"3.10.1"))
                        |""".stripMargin

  def spec = suite("daemon scratch")(
    test("a running server reloads and compiles without recreating its JVM launch temp directory") {
      ZIO.scoped:
        for
          repo <- Workspace.work("histos-daemon-proof-").orDieWith(error => new IOException(error.message))
          launchTemp = repo.resolve("launcher-tmp")
          source     = repo.resolve("app/src/Main.scala")
          log        = repo.resolve("server.log")
          _      <- ZIO.attemptBlocking(Files.createDirectory(launchTemp))
          _      <- write(repo.resolve("build.properties"), "histos.version=0.7.3\n")
          _      <- write(repo.resolve("histos.scala"), build)
          _      <- write(source, "object Main { def marker = 41 }\n")
          server <- ZIO.acquireRelease(start(repo, launchTemp, log))(process =>
            ProcessTree.of(process).flatMap(_.destroy)
          )
          socket <- Attach
            .await(repo, version)
            .mapError(error => new IOException(error.message))
            .tapError(_ => show(log))
          _        <- ZIO.addFinalizer(Attach.stop(repo, socket).ignore)
          _        <- ZIO.attemptBlocking(Files.delete(launchTemp))
          _        <- write(repo.resolve("histos.scala"), build + "\n// Reload with a new build fingerprint.\n")
          _        <- compile(socket, Call.Reload)
          _        <- compile(socket, Call.Compile(List(ProjectName("app"))))
          removed  <- ZIO.attemptBlocking(Files.notExists(launchTemp))
          compiled <- ZIO.attemptBlocking(
            Files.isRegularFile(repo.resolve(".histos/classes/app/3.10.1/jvm/Main.class"))
          )
          checked <- ZIO.acquireRelease(
            start(repo, repo, repo.resolve("workflow.log"), List("workflow", "--check"), "histos other-toolchain")
          )(process => ProcessTree.of(process).flatMap(_.destroy))
          code   <- ZIO.attemptBlocking(checked.waitFor())
          record <- Record.read(repo)
          live   <- ZIO.succeed(server.isAlive)
        yield assertTrue(removed, compiled, code == 1, record.exists(_.version == version), live)
    },
    test("the daemon re-creates its missing private root and releases it with the server scope") {
      ZIO.scoped:
        for
          home   <- Workspace.work("histos-daemon-home-").orDieWith(error => new IOException(error.message))
          opened <- ManagedRoots.withDaemonScratch(home): current =>
            for
              _     <- Workspace.delete(current.getParent)
              lease <- ZIO.scoped(
                Workspace
                  .work("host-compiler-")
                  .flatMap: path =>
                    ZIO.attemptBlocking(Files.getPosixFilePermissions(current)).map(perms => (path, perms))
              )
            yield (current, lease._1, lease._2)
          (root, lease, perms) = opened
          gone <- ZIO.attemptBlocking(Files.notExists(root))
        yield assertTrue(lease.startsWith(root), perms == PosixFilePermissions.fromString("rwx------"), gone)
    },
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveSystem @@ TestAspect.timeout(2.minutes)

  private def write(path: Path, contents: String): IO[IOException, Unit] =
    Workspace.writeString(path, contents).mapError(error => new IOException(error.message))

  private def start(
      repo: Path,
      temporary: Path,
      log: Path,
      command: List[String] = List("server"),
      toolchain: String = version,
  ): ZIO[Any, Throwable, Process] =
    ZIO.attemptBlocking:
      val java = Path.of(System.getProperty("java.home"), "bin", "java")
      val args = List(
        java.toString,
        Toolchain.NativeAccess,
        s"-Djava.io.tmpdir=$temporary",
        "-cp",
        System.getProperty("java.class.path"),
        "histos.cli.Main",
      ) ++ command
      val builder =
        new ProcessBuilder(args*).directory(repo.toFile).redirectErrorStream(true).redirectOutput(log.toFile)
      val env = builder.environment()
      val _   = env.put("HISTOS_VERSION", toolchain)
      val _   = env.put("XDG_CACHE_HOME", repo.resolve("cache").toString)
      val _   = env.remove("HISTOS_CACHE_URI")
      builder.start()

  private def compile(socket: Path, call: Call): IO[IOException, Unit] =
    Client
      .talk(socket, call)
      .runCollect
      .mapError(error => new IOException(error.message))
      .flatMap: feeds =>
        feeds.collect { case Feed.Done(result) => result }.lastOption match
          case Some(CallResult.Reported(report)) if report.err.isEmpty => ZIO.unit
          case Some(result) => ZIO.fail(new IOException(s"$call: ${result.message}"))
          case None         => ZIO.fail(new IOException(s"$call: daemon sent no completion"))

  private def show(log: Path): ZIO[Any, Nothing, Unit] =
    ZIO.attemptBlocking(Files.readString(log)).flatMap(zio.Console.printLineError(_)).ignore
end DaemonScratchSpec
