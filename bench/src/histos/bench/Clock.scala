package histos.bench

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.concurrent.TimeUnit

import scala.jdk.CollectionConverters.*

import zio.{Clock as _, *}
import zio.json.*

final case class ClockSample(millis: Long, rebuilt: List[String]) derives JsonCodec

final case class ClockRow(
    fixture: String,
    tool: String,
    task: String,
    samples: List[ClockSample],
    medianMillis: Long,
    firstMillis: Long,
) derives JsonCodec

final case class ClockReport(rows: List[ClockRow], note: String) derives JsonCodec

enum Launch:
  case Jar, Client

  def tool: String = this match
    case Jar    => "histos-jar"
    case Client => "histos-client"
end Launch

object Clock:
  def run(args: List[String]): IO[BenchError, ClockReport] =
    for
      repo   <- Repo.root
      report <- measure(repo, args)
      _      <- write(repo, report)
      _      <- Console.printLine(render(report)).mapError(err => BenchError.Io(repo, err.getClass.getName))
      _      <- ZIO.when(args.contains("--check"))(check(repo, report))
    yield report

  private def measure(repo: Path, args: List[String]): IO[BenchError, ClockReport] =
    val samplesN   = if args.contains("--once") then 1 else 3
    val includeSbt = args.contains("--sbt")
    for
      tools   <- Toolchain.prepare(repo)
      runId   <- ZIO.succeed(java.lang.System.nanoTime().toString)
      graph   <- fixtureRound(repo, tools, "graph", samplesN, includeSbt, runId)
      lib     <- fixtureRound(repo, tools, "lib-zio", samplesN, includeSbt, runId)
      plugins <- fixtureRound(repo, tools, "plugin-lab", samplesN, includeSbt, runId)
      _       <- awaitServersGone(tools.jar)
      _       <- ZIO.when(includeSbt)(shutdownSbt(repo))
    yield ClockReport(
      graph ++ lib ++ plugins,
      "Process start is included. histos-jar and histos-client are separate gates. sbt rows run with --sbt. Cold reports the first sample because sbt 2 keeps a disk cache across clean. Wall clock does not fail CI.",
    )

  private def fixtureRound(
      repo: Path,
      tools: Toolchain,
      name: String,
      samplesN: Int,
      sbt: Boolean,
      runId: String,
  ): IO[BenchError, List[ClockRow]] =
    for
      source     <- Repo.fixture(name)
      jarRows    <- histosRound(repo, tools, source, name, samplesN, Launch.Jar, runId)
      clientRows <- histosRound(repo, tools, source, name, samplesN, Launch.Client, runId)
      zipxRows   <- if sbt then sbtRound(repo, source, name, samplesN, zipx = true, runId) else ZIO.succeed(Nil)
      rawRows    <- if sbt then sbtRound(repo, source, name, samplesN, zipx = false, runId) else ZIO.succeed(Nil)
    yield jarRows ++ clientRows ++ zipxRows ++ rawRows

  private def histosRound(
      checkout: Path,
      tools: Toolchain,
      source: Path,
      fixture: String,
      samplesN: Int,
      launch: Launch,
      runId: String,
  ): IO[BenchError, List[ClockRow]] =
    ZIO.scoped:
      for
        work      <- workDir(checkout, s"$fixture-${launch.tool}")
        _         <- Copy.tree(source, work)
        cold      <- samples(samplesN)(timed(tools, work, launch, List("clean", "--full"), List("compile")))
        warm      <- samples(samplesN)(timed(tools, work, launch, Nil, List("compile")))
        comment   <- editClock(tools, work, fixture, launch, commentEdit(fixture), samplesN, runId)
        signature <- editClock(tools, work, fixture, launch, signatureEdit(fixture), samplesN, runId)
        plugin    <- pluginSourceClock(tools, work, fixture, launch, samplesN, runId)
        extra     <- extraHistos(tools, work, fixture, launch, samplesN)
        _         <- stopHistos(tools, work)
      yield List(
        row(fixture, launch.tool, "cold-compile", cold),
        row(fixture, launch.tool, "noop-compile", warm),
      ) ++ comment ++ signature ++ plugin ++ extra

  private def extraHistos(
      tools: Toolchain,
      work: Path,
      fixture: String,
      launch: Launch,
      samplesN: Int,
  ): IO[BenchError, List[ClockRow]] =
    fixture match
      case "lib-zio" =>
        for
          full    <- samples(samplesN)(timed(tools, work, launch, Nil, List("test")))
          quick   <- samples(samplesN)(timed(tools, work, launch, Nil, List("test", "--quick")))
          pub     <- samples(samplesN)(timed(tools, work, launch, Nil, List("publish", "local")))
          resolve <- samples(samplesN)(timed(tools, work, launch, Nil, List("resolve", "--update")))
        yield List(
          row(fixture, launch.tool, "test", full),
          row(fixture, launch.tool, "test-quick", quick),
          row(fixture, launch.tool, "publish-local", pub),
          row(fixture, launch.tool, "resolve", resolve),
        )
      case "plugin-lab" =>
        for
          cold <- samples(samplesN)(timed(tools, work, launch, List("clean", "--full"), List("graph")))
          warm <- samples(samplesN)(timed(tools, work, launch, Nil, List("graph")))
          ping <- samples(samplesN)(timed(tools, work, launch, Nil, List("run", "bench.echo/ping")))
        yield List(
          row(fixture, launch.tool, "plugin-load-cold", cold),
          row(fixture, launch.tool, "plugin-load-warm", warm),
          row(fixture, launch.tool, "plugin-task", ping),
        )
      case "graph" =>
        samples(samplesN)(timed(tools, work, launch, Nil, List("resolve", "--update"))).map: resolve =>
          List(row(fixture, launch.tool, "resolve", resolve))
      case _ => ZIO.succeed(Nil)

  private def editClock(
      tools: Toolchain,
      work: Path,
      fixture: String,
      launch: Launch,
      edit: Option[(Path, String, String)],
      samplesN: Int,
      runId: String,
  ): IO[BenchError, List[ClockRow]] =
    edit match
      case None                         => ZIO.succeed(Nil)
      case Some((relative, task, text)) =>
        for
          _       <- timed(tools, work, launch, Nil, List("compile"))
          samples <- ZIO.foreach(0 until samplesN): index =>
            timedEdit(tools, work, launch, relative, indexed(text, task, index, s"${launch.tool}-$runId"))
        yield List(row(fixture, launch.tool, task, samples.toList))

  private def pluginSourceClock(
      tools: Toolchain,
      work: Path,
      fixture: String,
      launch: Launch,
      samplesN: Int,
      runId: String,
  ): IO[BenchError, List[ClockRow]] =
    fixture match
      case "plugin-lab" =>
        editClock(tools, work, fixture, launch, pluginSourceEdit, samplesN, runId)
      case _ => ZIO.succeed(Nil)

  private def timedEdit(
      tools: Toolchain,
      work: Path,
      launch: Launch,
      relative: Path,
      text: String,
  ): IO[BenchError, ClockSample] =
    Copy.write(work.resolve(relative), text) *> timed(tools, work, launch, Nil, List("compile"))

  private def indexed(text: String, task: String, index: Int, salt: String): String =
    val token = salt.filter(_.isLetterOrDigit)
    if task.startsWith("signature") then text.replace("def extra: Int = 2", s"def extra${token}_$index: Int = 2")
    else if task.startsWith("plugin-source") then text.replace("pong-plugin", s"pong-plugin-$token-$index")
    else text + s"// sample $token $index\n"

  private def commentEdit(fixture: String): Option[(Path, String, String)] =
    fixture match
      case "graph" =>
        Some(
          (
            Path.of("core/src/main/scala/bench/Core.scala"),
            "comment-compile",
            """package bench
              |
              |object Core:
              |  def value: Int = 1
              |  // comment
              |""".stripMargin,
          )
        )
      case "lib-zio" =>
        Some(
          (
            Path.of("lib/src/main/scala/bench/Lib.scala"),
            "comment-compile",
            """package bench
              |
              |import zio.*
              |
              |object Lib:
              |  def value: UIO[Int] = ZIO.succeed(1)
              |  // comment
              |""".stripMargin,
          )
        )
      case "plugin-lab" =>
        Some(
          (
            Path.of("echo/src/main/scala/bench/Echo.scala"),
            "comment-compile",
            """package bench
              |
              |object Echo:
              |  def value: String = "pong-2"
              |""".stripMargin,
          )
        )
      case _ => None

  private def signatureEdit(fixture: String): Option[(Path, String, String)] =
    fixture match
      case "graph" =>
        Some(
          (
            Path.of("core/src/main/scala/bench/Core.scala"),
            "signature-compile",
            """package bench
              |
              |object Core:
              |  def value: Int = 1
              |  def extra: Int = 2
              |""".stripMargin,
          )
        )
      case "lib-zio" =>
        Some(
          (
            Path.of("lib/src/main/scala/bench/Lib.scala"),
            "signature-compile",
            """package bench
              |
              |import zio.*
              |
              |object Lib:
              |  def value: UIO[Int] = ZIO.succeed(1)
              |  def extra: Int = 2
              |""".stripMargin,
          )
        )
      case _ => None

  private def pluginSourceEdit: Option[(Path, String, String)] =
    Some(
      (
        Path.of("plugin/src/main/scala/bench/EchoPlugin.scala"),
        "plugin-source-compile",
        """package bench
          |
          |import histos.plugin.*
          |
          |import zio.{Scope, ZIO}
          |
          |final case class EchoPlugin() extends HistosPlugin:
          |  val id: PluginId = PluginId("bench.echo")
          |  def contribute: Contribution =
          |    Contribution(
          |      List(
          |        DeclaredTask(
          |          TaskName("ping"),
          |          Seal.Hermetic,
          |          Set.empty,
          |          Nil,
          |          Nil,
          |          Nil,
          |        )
          |      ),
          |      Nil,
          |      Nil,
          |    )
          |  def run(request: RunRequest): ZIO[Scope & PluginScopes, PluginRunError, PluginOutput] =
          |    ZIO.succeed(PluginOutput("pong-plugin", Nil))
          |""".stripMargin,
      )
    )

  private def timed(
      tools: Toolchain,
      work: Path,
      launch: Launch,
      before: List[String],
      command: List[String],
  ): IO[BenchError, ClockSample] =
    ZIO.when(before.nonEmpty)(process(work, argv(tools, launch, before), tools.jarEnv).unit) *>
      timedProcess(work, argv(tools, launch, command), tools.jarEnv)

  private def argv(tools: Toolchain, launch: Launch, command: List[String]): List[String] =
    launch match
      case Launch.Jar    => tools.jarArgv(command)
      case Launch.Client => tools.clientArgv(command)

  private def sbtRound(
      checkout: Path,
      source: Path,
      fixture: String,
      samplesN: Int,
      zipx: Boolean,
      runId: String,
  ): IO[BenchError, List[ClockRow]] =
    val tool = if zipx then "sbt-zipx" else "sbt"
    val tag  = if zipx then s"$fixture-sbt-zipx" else s"$fixture-sbt"
    ZIO.scoped:
      for
        work      <- workDir(checkout, tag)
        _         <- Copy.tree(source, work)
        _         <- ZIO.unless(zipx)(rawSbt(work, fixture))
        cold      <- samples(samplesN)(timedSbt(work, "clean; compile"))
        warm      <- samples(samplesN)(timedSbt(work, "compile"))
        comment   <- sbtEdit(work, fixture, tool, commentEdit(fixture), samplesN, runId)
        signature <- sbtEdit(work, fixture, tool, signatureEdit(fixture), samplesN, runId)
        extra     <- extraSbt(work, fixture, tool, samplesN)
        _         <- stopSbt(work)
      yield List(
        row(fixture, tool, "cold-compile", cold),
        row(fixture, tool, "noop-compile", warm),
      ) ++ comment ++ signature ++ extra

  private def sbtEdit(
      work: Path,
      fixture: String,
      tool: String,
      edit: Option[(Path, String, String)],
      samplesN: Int,
      runId: String,
  ): IO[BenchError, List[ClockRow]] =
    edit match
      case None                         => ZIO.succeed(Nil)
      case Some((relative, task, text)) =>
        for
          _       <- timedSbt(work, "compile")
          samples <- ZIO.foreach(0 until samplesN): index =>
            Copy.write(work.resolve(relative), indexed(text, task, index, s"$tool-$runId")) *> timedSbt(
              work,
              "compile",
            )
        yield List(row(fixture, tool, task, samples.toList))

  private def extraSbt(
      work: Path,
      fixture: String,
      tool: String,
      samplesN: Int,
  ): IO[BenchError, List[ClockRow]] =
    fixture match
      case "lib-zio" =>
        for
          full  <- samples(samplesN)(timedSbt(work, "testFull"))
          quick <- samples(samplesN)(timedSbt(work, "test"))
          pub   <- samples(samplesN)(timedSbt(work, "publishLocal"))
        yield List(
          row(fixture, tool, "test", full),
          row(fixture, tool, "test-quick", quick),
          row(fixture, tool, "publish-local", pub),
        )
      case _ => ZIO.succeed(Nil)

  private def timedSbt(work: Path, command: String): IO[BenchError, ClockSample] =
    timedProcess(work, List("sbt", command), Map.empty)

  private def stopSbt(work: Path): IO[BenchError, Unit] =
    process(work, List("sbt", "shutdown"), Map.empty).unit

  private def shutdownSbt(repo: Path): IO[BenchError, Unit] =
    process(repo, List("sbt", "shutdownall"), Map.empty).unit

  private def stopHistos(tools: Toolchain, work: Path): IO[BenchError, Unit] =
    process(work, tools.jarArgv(List("stop")), tools.jarEnv).flatMap: result =>
      ZIO.when(result.code != 0)(ZIO.fail(BenchError.Process("histos stop", result.code, result.out))).unit
    *> awaitServersGone(tools.jar)

  private def awaitServersGone(jar: Path): IO[BenchError, Unit] =
    ZIO
      .attemptBlocking:
        val needle                              = jar.toAbsolutePath.normalize.toString
        def live: List[java.lang.ProcessHandle] =
          val found   = List.newBuilder[java.lang.ProcessHandle]
          val handles = java.lang.ProcessHandle.allProcesses().iterator()
          while handles.hasNext do
            val handle = handles.next()
            val line   = handle.info().commandLine().orElse("")
            if handle.isAlive && line.contains(needle) && line.contains(" server") then found += handle
          found.result()
        live.foreach: handle =>
          if handle.isAlive then
            val finished = handle.onExit()
            val waited   = finished.completeOnTimeout(handle, 15, TimeUnit.SECONDS)
            waited.get()
            ()
        if live.exists(_.isAlive) then throw new IllegalStateException(s"histos server still running for $needle")
      .mapError(err => BenchError.Usage(err.getMessage))

  private def rawSbt(work: Path, fixture: String): IO[BenchError, Unit] =
    for
      rawBuild   <- Repo.fixture(fixture).map(_.resolve("raw").resolve("build.sbt"))
      rawPlugins <- Repo.fixture(fixture).map(_.resolve("raw").resolve("project").resolve("plugins.sbt"))
      _          <- copyFile(rawBuild, work.resolve("build.sbt"))
      _          <- copyFile(rawPlugins, work.resolve("project").resolve("plugins.sbt"))
      _          <- deleteFile(work.resolve("project").resolve("ZipxVersions.scala"))
    yield ()

  private def deleteFile(path: Path): IO[BenchError, Unit] =
    ZIO
      .attemptBlocking(Files.deleteIfExists(path))
      .mapError(err => BenchError.Io(path, err.getClass.getName))
      .unit

  private def copyFile(from: Path, to: Path): IO[BenchError, Unit] =
    ZIO
      .attemptBlocking:
        Files.createDirectories(to.getParent)
        Files.copy(from, to, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
        ()
      .mapError(err => BenchError.Io(from, err.getClass.getName))

  private def timedProcess(work: Path, argv: List[String], env: Map[String, String]): IO[BenchError, ClockSample] =
    for
      start  <- ZIO.succeed(java.lang.System.nanoTime())
      result <- process(work, argv, env)
      end    <- ZIO.succeed(java.lang.System.nanoTime())
      _      <- ZIO.when(result.code != 0)(ZIO.fail(BenchError.Process(argv.mkString(" "), result.code, result.out)))
    yield ClockSample(TimeUnit.NANOSECONDS.toMillis(end - start), Rebuilt.parse(result.out))

  private def process(work: Path, argv: List[String], env: Map[String, String]): IO[BenchError, ProcessOut] =
    ZIO
      .attemptBlocking:
        val builder = ProcessBuilder(argv*)
        builder.directory(work.toFile)
        builder.redirectErrorStream(true)
        builder.environment.remove("HISTOS_REPO")
        env.foreach((key, value) => builder.environment.put(key, value))
        val process = builder.start()
        val out     = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
        ProcessOut(process.waitFor(), out)
      .mapError(err => BenchError.Process(argv.mkString(" "), -1, err.getClass.getName))

  private def samples(n: Int)(one: IO[BenchError, ClockSample]): IO[BenchError, List[ClockSample]] =
    ZIO.foreach(List.fill(n)(()))(_ => one)

  private def row(fixture: String, tool: String, task: String, samples: List[ClockSample]): ClockRow =
    val sorted = samples.map(_.millis).sorted
    val median = sorted match
      case Nil    => 0L
      case values =>
        values.lift(values.size / 2).getOrElse(0L)
    val first = samples.headOption.map(_.millis).getOrElse(0L)
    ClockRow(fixture, tool, task, samples, median, first)

  private def workDir(checkout: Path, name: String): ZIO[Scope, BenchError, Path] =
    ZIO
      .attemptBlocking:
        val dir = checkout.resolve("bench").resolve("target").resolve("clock").resolve(name)
        deleteTree(dir)
        Files.createDirectories(dir)
        dir
      .mapError(err => BenchError.Io(checkout, err.getClass.getName))

  private def deleteTree(dir: Path): Unit =
    if Files.exists(dir) then
      val walk = Files.walk(dir)
      try walk.sorted(java.util.Comparator.reverseOrder()).forEach(path => Files.deleteIfExists(path))
      finally walk.close()

  private def write(repo: Path, report: ClockReport): IO[BenchError, Unit] =
    val results = repo.resolve("bench").resolve("results")
    Copy.write(results.resolve("latest.json"), report.toJsonPretty) *>
      Copy.write(results.resolve("table.md"), table(report))

  private def table(report: ClockReport): String =
    val header =
      "| fixture | tool | task | median-ms | first-ms | rebuilt |\n| --- | --- | --- | ---: | ---: | --- |"
    val lines = report.rows.map: row =>
      s"| ${row.fixture} | ${row.tool} | ${row.task} | ${row.medianMillis} | ${row.firstMillis} | ${rebuiltCell(row)} |"
    (header :: lines ::: List("", report.note)).mkString("\n")

  private def render(report: ClockReport): String =
    val header = "fixture tool task median-ms first-ms rebuilt"
    val lines  = report.rows.map: row =>
      s"${row.fixture} ${row.tool} ${row.task} ${row.medianMillis} ${row.firstMillis} ${rebuiltCell(row)}"
    (header :: lines ::: List(report.note)).mkString("\n")

  private def rebuiltCell(row: ClockRow): String =
    row.samples.map(_.rebuilt.mkString(",")).mkString(" | ")

  private def check(repo: Path, report: ClockReport): IO[BenchError, Unit] =
    val baseline = repo.resolve("bench").resolve("results").resolve("baseline.json")
    ZIO
      .attemptBlocking(Files.isRegularFile(baseline))
      .mapError(err => BenchError.Io(baseline, err.getClass.getName))
      .flatMap: present =>
        if !present then ZIO.fail(BenchError.Usage("bench/results/baseline.json is missing"))
        else
          ZIO
            .attemptBlocking(Files.readString(baseline))
            .mapError(err => BenchError.Io(baseline, err.getClass.getName))
            .flatMap: text =>
              ZIO
                .fromEither(text.fromJson[ClockReport])
                .mapError(err => BenchError.Json(err))
                .flatMap: stored =>
                  val regressions = report.rows
                    .filter(_.tool.startsWith("histos"))
                    .flatMap: row =>
                      stored.rows
                        .find(old => old.fixture == row.fixture && old.tool == row.tool && old.task == row.task) match
                        case Some(old) if gated(row) > budget(gated(old)) =>
                          List(
                            s"${row.fixture} ${row.tool} ${row.task} ${gated(row)}ms exceeds ${budget(gated(old))}ms"
                          )
                        case None =>
                          List(s"${row.fixture} ${row.tool} ${row.task} is missing from the stored baseline")
                        case _ => Nil
                  if regressions.isEmpty then ZIO.unit
                  else ZIO.fail(BenchError.Usage(regressions.mkString("; ")))

  private def gated(row: ClockRow): Long =
    if row.task.startsWith("cold") then row.firstMillis else row.medianMillis

  private def budget(baseline: Long): Long =
    math.max(baseline + 250L, (baseline * 3L) / 2L)

  final private case class ProcessOut(code: Int, out: String)
end Clock

final case class Toolchain(jar: Path, client: Path):
  def jarArgv(command: List[String]): List[String] =
    List("java", "-jar", jar.toString) ++ command

  def clientArgv(command: List[String]): List[String] =
    client.toString :: command

  def jarEnv: Map[String, String] =
    Map("HISTOS_JAR" -> jar.toString)
end Toolchain

object Toolchain:
  def prepare(repo: Path): IO[BenchError, Toolchain] =
    for
      _ <- assemble(repo)
      jar = repo.resolve("dist").resolve("histos.jar")
      exists <- exists(jar)
      _      <- ZIO.unless(exists)(ZIO.fail(BenchError.Usage(s"assembled jar is missing: $jar")))
      client <- linkClient(repo)
    yield Toolchain(jar, client)

  private def assemble(repo: Path): IO[BenchError, Unit] =
    timed(repo, List(repo.resolve("histos").toString, "assembly", "histos"), Map.empty).unit

  /** Link this checkout's native client. `toolchain client` would relink whatever kit is already in `dist`. */
  private def linkClient(repo: Path): IO[BenchError, Path] =
    val client = repo.resolve("dist").resolve("histos-client")
    delete(client) *>
      timed(repo, List(repo.resolve("histos").toString, "run", "client", "--", "complete"), Map.empty) *>
      linkedClient(repo).flatMap: binary =>
        ZIO
          .attemptBlocking:
            Files.createDirectories(client.getParent)
            Files.copy(binary, client, StandardCopyOption.REPLACE_EXISTING)
            client.toFile.setExecutable(true)
            client
          .mapError(err => BenchError.Io(client, err.getClass.getName))

  private def linkedClient(repo: Path): IO[BenchError, Path] =
    val root = repo.resolve(".histos").resolve("run").resolve("client")
    ZIO
      .attemptBlocking:
        if !Files.isDirectory(root) then None
        else
          val walk = Files.walk(root)
          try
            walk
              .iterator()
              .asScala
              .filter(path => Files.isRegularFile(path) && clientBinary(path))
              .toList
              .maxByOption(path => Files.getLastModifiedTime(path).toMillis)
          finally walk.close()
      .mapError(err => BenchError.Io(root, err.getClass.getName))
      .flatMap:
        case Some(path) => ZIO.succeed(path)
        case None       => ZIO.fail(BenchError.Usage(s"linked client is missing under $root"))

  /** `histos run client` places the binary at `linked/hello`. Older pin layouts left `child/link/hello` or
    * `histos.client.Main`.
    */
  private def clientBinary(path: Path): Boolean =
    val name   = path.getFileName.toString
    val parent = Option(path.getParent).map(_.getFileName.toString)
    (name == "hello" && parent.contains("linked")) ||
    (name == "hello" && parent.contains("link")) ||
    name == "histos.client.Main"

  private def delete(path: Path): IO[BenchError, Unit] =
    ZIO
      .attemptBlocking(Files.deleteIfExists(path))
      .mapError(err => BenchError.Io(path, err.getClass.getName))
      .unit

  private def timed(work: Path, argv: List[String], env: Map[String, String]): IO[BenchError, Unit] =
    ZIO
      .attemptBlocking:
        val builder = ProcessBuilder(argv*)
        builder.directory(work.toFile)
        builder.redirectErrorStream(true)
        builder.environment.remove("HISTOS_REPO")
        env.foreach((key, value) => builder.environment.put(key, value))
        val process = builder.start()
        val out     = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
        val code    = process.waitFor()
        (code, out)
      .mapError(err => BenchError.Process(argv.mkString(" "), -1, err.getClass.getName))
      .flatMap:
        case (0, _)      => ZIO.unit
        case (code, out) => ZIO.fail(BenchError.Process(argv.mkString(" "), code, out))

  private def exists(path: Path): IO[BenchError, Boolean] =
    ZIO
      .attemptBlocking(Files.isRegularFile(path))
      .mapError(err => BenchError.Io(path, err.getClass.getName))
end Toolchain
