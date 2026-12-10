package histos.process

import histos.Platform
import histos.pack.MainClass
import histos.suite.HistosSpec
import histos.workspace.ManagedRoots

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

import zio.{Chunk, Promise, Queue, Scope, ZIO, durationInt}
import zio.test.*

object RunPipeSpec extends HistosSpec:
  private val Echo: String =
    """package demo;
      |
      |public final class Echo {
      |  public static void main(String[] args) throws Exception {
      |    System.out.println("env=" + System.getenv("TERRET_POLICY"));
      |    System.out.println("path=" + System.getenv("PATH"));
      |    System.out.println("dir=" + System.getProperty("user.dir"));
      |    System.out.println("argc=" + args.length);
      |    for (String arg : args) {
      |      if (!arg.equals("read")) System.out.println("arg=" + arg);
      |    }
      |    if (args.length > 0 && args[0].equals("read")) {
      |      byte[] all = System.in.readAllBytes();
      |      System.out.println("in=" + new String(all, java.nio.charset.StandardCharsets.UTF_8));
      |    }
      |  }
      |}
      |""".stripMargin

  private val tests = suite("a program child")(
    test("the child sees the requested variable, the launch directory, and the arguments") {
      prepared: fixture =>
        val Fixture(java, classes, scratch, launch) = fixture
        for
          main   <- echo
          events <- ChildProcess
            .events(
              ChildRequest(
                Platform.Jvm,
                java,
                ChildClasspath(classes, Nil),
                main,
                scratch,
                environment = Map("TERRET_POLICY" -> "Clamp"),
                directory = Some(launch),
                arguments = List("hello", "world"),
              )
            )
            .runCollect
          lines  = events.collect { case ChildEvent.Out(text) => text }.toList
          exited = events.collect { case ChildEvent.Exited(code) => code.value }.toList
          dirOk  <- matches(lines.collectFirst { case line if line.startsWith("dir=") => line.drop(4) }, launch)
          group  <- ZIO.attemptBlocking(Files.isRegularFile(scratch.resolve("group"))).orDie
          leaked <- ZIO.attemptBlocking(Files.exists(launch.resolve("group"))).orDie
        yield assertTrue(
          exited == List(0),
          lines.contains("env=Clamp"),
          lines.contains("path=null"),
          lines.contains("argc=2"),
          lines.contains("arg=hello"),
          lines.contains("arg=world"),
          dirOk,
          group,
          !leaked,
        )
    },
    test("a second run keeps the bootstrap classes and does not compile them again") {
      prepared: fixture =>
        val Fixture(java, classes, scratch, launch) = fixture
        val mark = scratch.resolve("bootstrap").resolve("classes").resolve("subprocess").resolve("Entry.class")
        for
          main <- echo
          request = ChildRequest(
            Platform.Jvm,
            java,
            ChildClasspath(classes, Nil),
            main,
            scratch,
            directory = Some(launch),
          )
          _       <- ChildProcess.events(request).runDrain
          first   <- ZIO.attemptBlocking(Files.getLastModifiedTime(mark).toMillis).orDie
          _       <- ZIO.attemptBlocking(Files.deleteIfExists(scratch.resolve("group"))).orDie
          _       <- ChildProcess.events(request).runDrain
          second  <- ZIO.attemptBlocking(Files.getLastModifiedTime(mark).toMillis).orDie
          present <- ZIO.attemptBlocking(Files.isRegularFile(mark)).orDie
        yield assertTrue(present, first == second)
    },
    test("stdin bytes come back and end of input is the end of the pipe") {
      prepared: fixture =>
        val Fixture(java, classes, scratch, launch) = fixture
        for
          main   <- echo
          queue  <- ZIO.acquireRelease(Queue.unbounded[RelayCommand])(_.shutdown)
          _      <- queue.offer(RelayCommand.Stdin(Chunk.fromArray("hello".getBytes(StandardCharsets.UTF_8))))
          _      <- queue.offer(RelayCommand.End)
          events <- ChildProcess
            .events(
              ChildRequest(
                Platform.Jvm,
                java,
                ChildClasspath(classes, Nil),
                main,
                scratch,
                directory = Some(launch),
                arguments = List("read"),
              ),
              RunRelay.Open(queue.take.map(Some(_))),
            )
            .runCollect
          lines  = events.collect { case ChildEvent.Out(text) => text }.toList
          exited = events.collect { case ChildEvent.Exited(code) => code.value }.toList
        yield assertTrue(exited == List(0), lines.contains("in=hello"))
    },
    test("a native command uses the launch directory") {
      prepared: fixture =>
        val Fixture(_, _, _, launch) = fixture
        for
          events <- ChildProcess
            .command(List("/bin/pwd"), launch, Map("PATH" -> "/usr/bin:/bin"))
            .runCollect
          lines  = events.collect { case ChildEvent.Out(text) => text }.toList
          exited = events.collect { case ChildEvent.Exited(code) => code.value }.toList
          dirOk <- matches(lines.find(_.nonEmpty), launch)
        yield assertTrue(exited == List(0), dirOk)
    },
    test("interrupting the stream ends the process") {
      ZIO.scoped:
        for
          root <- ZIO.acquireRelease(
            ZIO.attemptBlocking(Files.createTempDirectory("histos-interrupt")).orDie
          )(root => ZIO.attemptBlocking(remove(root)).orDie)
          seen  <- Promise.make[Nothing, Long]
          fiber <- ChildProcess
            .command(
              List("/bin/sh", "-c", "echo $$; exec sleep 30"),
              root,
              Map("PATH" -> "/usr/bin:/bin"),
            )
            .mapError(_.message)
            .foreach:
              case ChildEvent.Out(text) =>
                text.toLongOption match
                  case Some(pid) => seen.succeed(pid).unit
                  case None      => ZIO.unit
              case _ => ZIO.unit
            .forkScoped
          reported <- seen.await.timeout(10.seconds)
          pid      <- ZIO.fromOption(reported).orElseFail("child did not report its pid")
          _        <- fiber.interrupt
          alive    <- ZIO.attemptBlocking(ProcessHandle.of(pid).toScala.fold(false)(_.isAlive)).orDie
        yield assertTrue(!alive)
    },
  )

  def spec = tests @@ TestAspect.withLiveClock @@ TestAspect.withLiveSystem

  private final case class Fixture(java: Path, classes: Path, scratch: Path, launch: Path)

  private def prepared[A](use: Fixture => ZIO[Scope, Any, A]): ZIO[Any, Any, A] =
    ZIO.scoped:
      ZIO
        .acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("histos-child")).orDie)(root =>
          ZIO.attemptBlocking(remove(root)).orDie
        )
        .flatMap: root =>
          val classes = root.resolve("classes")
          val scratch = root.resolve("scratch")
          val launch  = root.resolve("launch")
          val source  = classes.resolve("demo").resolve("Echo.java")
          val home    = _root_.java.lang.System.getProperty("java.home")
          val java    = Path.of(home, "bin", "java")
          val javac   = Path.of(home, "bin", "javac")
          for
            _ <- ZIO.attemptBlocking {
              Files.createDirectories(source.getParent)
              Files.createDirectories(scratch)
              Files.createDirectories(launch)
              Files.writeString(source, Echo)
              ()
            }.orDie
            env   <- ZIO.systemWith(_.envs).orDie
            heard <- ChildProcess
              .command(
                List(javac.toString, "-d", classes.toString, source.toString),
                classes,
                env,
              )
              .runCollect
              .mapError(_.message)
            code = heard.collect { case ChildEvent.Exited(exit) => exit.value }.toList
            err  = heard.collect { case ChildEvent.Err(line) => line }.mkString("\n")
            _ <- ZIO.unless(code == List(0))(
              ZIO.fail(if err.isEmpty then s"javac exited $code" else err)
            )
            ran <- use(Fixture(java, classes, scratch, launch))
          yield ran

  private def echo: ZIO[Any, Nothing, MainClass] =
    ZIO.fromEither(MainClass.from("demo.Echo")).orDieWith(error => new IllegalArgumentException(error.message))

  private def matches(printed: Option[String], launch: Path): ZIO[Any, Nothing, Boolean] =
    ZIO
      .attemptBlocking:
        printed match
          case Some(text) => Path.of(text).toRealPath() == launch.toRealPath()
          case None       => false
      .orDie

  private def remove(root: Path): Unit =
    if Files.exists(root) then
      val walk  = ManagedRoots.walkDirectory(ManagedRoots.Origin.Fixture, root)
      val paths =
        try walk.iterator.asScala.toList
        finally walk.close()
      paths.sortBy(_.getNameCount).reverse.foreach(path => Files.deleteIfExists(path))
end RunPipeSpec
