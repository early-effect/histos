package histos.server

import histos.jdk.Toolchain
import histos.process.ProcessTree
import histos.report.CallResult
import histos.suite.HistosSpec
import histos.version.BumpPart
import histos.workspace.Workspace
import histos.{CoverageFloors, ProjectName, ScalaSelection}

import java.io.IOException
import java.nio.file.{Files, Path}

import zio.{IO, ZIO, durationInt}
import zio.test.*

object DaemonCallsSpec extends HistosSpec:
  private val version = "histos calls-fixture"
  private val build   = """import histos.*
                       |import histos.plugin.CommandName
                       |object build extends HistosBuild:
                       |  def graph =
                       |    Projects
                       |      .alias(CommandName("hello"))(AliasStep.Compile())
                       |      .apply(module("app", Jvm)(scala"3.10.1"))
                       |""".stripMargin

  def spec = suite("daemon calls")(
    test("contributed argv runs a declared alias") {
      fixture("histos-calls-alias-"): (repo, socket, _) =>
        for
          done <- answer(socket, Call.Contributed(List("hello")))
          live <- ZIO.succeed(Files.isRegularFile(repo.resolve(".histos/classes/app/3.10.1/jvm/Main.class")))
        yield assertTrue(done.finished, live)
    },
    test("publish check accepts a sealed scope and a named base") {
      fixture("histos-calls-proof-"): (_, socket, _) =>
        for
          sealedScope <- answer(socket, Call.PublishCheck(Nil, ProofAsk.Scope(histos.publish.ProofScope.All)))
          named       <- answer(socket, Call.PublishCheck(Nil, ProofAsk.Base(None)))
          local       <- answer(socket, Call.PublishLocal(Nil, ProofAsk.Base(Some("all"))))
        yield assertTrue(sealedScope.finished, named.finished, local.finished)
    },
    test("the daemon answers the command calls the native client will send") {
      fixture("histos-calls-surface-"): (repo, socket, _) =>
        for
          observed <- answer(socket, Call.Observe)
          affected <- answer(socket, Call.Affected(None))
          setup    <- answer(socket, Call.Setup(SetupAsk(None, write = false, confirmDelete = false)))
          scalafix <- answer(socket, Call.Scalafix(check = true))
          doctor   <- answer(
            socket,
            Call.Doctor(DoctorAsk(None, json = false, None, fix = false, yes = false, verbose = false, Nil)),
          )
          deps     <- answer(socket, Call.Deps(DepsAsk.Check))
          bump     <- answer(socket, Call.Bump(BumpAsk(BumpPart.Patch, Nil)))
          coverage <- answer(
            socket,
            Call.Coverage(CoverageAsk(List(ProjectName("app")), CoverageFloors(), Nil, Nil, ScalaSelection.All)),
          )
          preview <- ZIO
            .attemptBlocking(Files.readString(repo.resolve("histos.scala")))
            .mapError(error => new IOException(error.getMessage))
        yield assertTrue(
          observed.finished,
          affected.finished,
          setup.finished,
          scalafix.finished,
          doctor.finished,
          deps.finished,
          bump.finished,
          coverage.finished,
          preview.contains("HistosBuild"),
        )
    },
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveSystem @@ TestAspect.timeout(3.minutes)

  final private case class Answer(finished: Boolean, text: String)

  private def fixture(prefix: String)(
      use: (Path, Path, Process) => ZIO[Any, IOException, TestResult]
  ): ZIO[Any, Throwable, TestResult] =
    ZIO.scoped:
      for
        repo <- Workspace.work(prefix).orDieWith(error => new IOException(error.message))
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
        result <- use(repo, socket, server).tapError(_ => show(log))
      yield result

  private def write(path: Path, contents: String): IO[IOException, Unit] =
    Workspace.writeString(path, contents).mapError(error => new IOException(error.message))

  private def start(repo: Path, log: Path): ZIO[Any, Throwable, Process] =
    ZIO.attemptBlocking:
      val java = Path.of(System.getProperty("java.home"), "bin", "java")
      val args = List(
        java.toString,
        Toolchain.NativeAccess,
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

  private def answer(socket: Path, call: Call): IO[IOException, Answer] =
    Client
      .talk(socket, call)
      .runCollect
      .mapError(error => new IOException(error.message))
      .map: feeds =>
        val text = feeds.collect { case Feed.Event(histos.build.BuildEvent.Out(line)) => line }.mkString("\n")
        feeds.collect { case Feed.Done(result) => result }.lastOption match
          case Some(CallResult.Reported(_)) => Answer(finished = true, text)
          case Some(CallResult.Fault(_))    => Answer(finished = true, text)
          case None                         => Answer(finished = false, text)

  private def show(log: Path): ZIO[Any, Nothing, Unit] =
    ZIO.attemptBlocking(Files.readString(log)).flatMap(zio.Console.printLineError(_)).ignore
end DaemonCallsSpec
