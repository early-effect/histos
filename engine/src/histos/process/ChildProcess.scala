package histos.process

import histos.Platform
import histos.jdk.Toolchain
import histos.pack.MainClass
import histos.testrun.Transcript
import histos.workspace.{IoFailure, IoFault, ManagedRoots}

import java.io.InputStream
import java.nio.charset.{CharacterCodingException, CodingErrorAction, StandardCharsets}
import java.nio.file.{Files, LinkOption, Path}

import scala.jdk.CollectionConverters.*

import zio.{Chunk, IO, Promise, Queue, Scope, System, UIO, ZIO}
import zio.stream.{Take, ZPipeline, ZStream}

/** The status the operating system reported. Zero and non-zero are both statuses.
  */
opaque type ProcessExit = Int

object ProcessExit:
  given CanEqual[ProcessExit, ProcessExit] = CanEqual.derived

  def apply(code: Int): ProcessExit = code

  extension (exit: ProcessExit) def value: Int = exit
end ProcessExit

final case class ChildOutcome(
    exit: ProcessExit,
    out: ProcessOutput,
    err: ProcessOutput,
)

/** Text or bytes from a child, then its status. Output arrives as the process writes it.
  */
enum ChildEvent:
  case Out(text: String)
  case Err(text: String)
  case Bytes(data: Chunk[Byte])
  case Exited(code: ProcessExit)

object ChildProcess:
  enum Stdout:
    case Text, Bytes

  private val EntryClass: MainClass = MainClass.trusted("subprocess.Entry")

  /** Calls `setpgid(0, 0)` before the user main, so children join that group. A parent cannot change the group after
    * `java` has exec'd. This class is the only bootstrap on the test classpath.
    */
  private val EntrySource: String =
    """package subprocess;
      |
      |import java.lang.foreign.FunctionDescriptor;
      |import java.lang.foreign.Linker;
      |import java.lang.foreign.ValueLayout;
      |import java.nio.file.Files;
      |import java.nio.file.Path;
      |
      |public final class Entry {
      |  private Entry() {}
      |
      |  public static void main(String[] args) throws Throwable {
      |    Linker linker = Linker.nativeLinker();
      |    int group = (int) linker.downcallHandle(
      |      linker.defaultLookup().find("setpgid").orElseThrow(),
      |      FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT)
      |    ).invokeExact(0, 0);
      |    if (args.length < 2) System.exit(2);
      |    String groupFile = args[0];
      |    String mainClass = args[1];
      |    String[] user = java.util.Arrays.copyOfRange(args, 2, args.length);
      |    Files.writeString(Path.of(groupFile), Integer.toString(group));
      |    if (group != 0) System.exit(3);
      |    Class.forName(mainClass).getMethod("main", String[].class).invoke(null, (Object) user);
      |  }
      |}
      |""".stripMargin

  /** One subprocess for one main. Programs select byte stdout; tools keep text. Stderr is text. The environment is the
    * request's map. The stream waits for the process, then asks [[Attendance]] whether the group is empty. Interrupt,
    * and an orphan, end the process group and every descendant.
    */
  def events(
      request: ChildRequest,
      relay: RunRelay = RunRelay.Closed,
      stdout: Stdout = Stdout.Text,
  ): ZStream[Any, ChildError, ChildEvent] =
    if request.platform != Platform.Jvm then ZStream.fail(ChildError.UnsupportedPlatform(request.platform))
    else
      ZStream.unwrapScoped {
        for
          _        <- require(request)
          compiler <- ZIO.fromEither(javac(request.java))
          entry    <- bootstrap(request.work, compiler)
          scratch  <- childScratch
          child    <- spawn(start(request, entry, request.temporary.orElse(scratch)), Group.Own, stdout)
          _        <- pump(child.process, relay).forkScoped
        yield attend(child, finish(request, child.process), Group.Own)
      }

  /** A JVM child that stays up. Closing the scope ends the process group. The work directory may already hold the
    * bootstrap from an earlier start.
    */
  def hold(request: ChildRequest): ZIO[Scope, ChildError, Held] =
    if request.platform != Platform.Jvm then ZIO.fail(ChildError.UnsupportedPlatform(request.platform))
    else
      for
        compiler <- ZIO.fromEither(javac(request.java))
        _        <- file(request.java, ChildError.Java(request.java))
        _        <- file(compiler, ChildError.Java(compiler))
        _        <- output(request.classpath.classes, ChildError.Classes(request.classpath.classes))
        _        <- ZIO.foreachDiscard(request.classpath.artifacts)(path => present(path, ChildError.Artifact(path)))
        _        <- ZIO
          .attemptBlocking(Files.createDirectories(request.work))
          .mapError(_ => ChildError.Io(IoFailure(request.work, IoFault.Create)))
        entry   <- bootstrap(request.work, compiler)
        scratch <- childScratch
        process <- ZIO.acquireRelease(
          start(request, entry, request.temporary.orElse(scratch)).tap(begun(_, Group.Own))
        )(stop(_, Group.Own))
      yield Held(process)

  /** Streams of a held child. Stdin stays open so the parent can send the next request. */
  final class Held private[histos] (process: Process):
    def alive: Boolean           = process.isAlive
    def in: java.io.OutputStream = process.getOutputStream
    def out: java.io.InputStream = process.getInputStream
    def err: java.io.InputStream = process.getErrorStream
    def kill: UIO[Unit]          = stop(process, Group.Own)

  /** A linked program: `node`, or a native binary. A small JVM calls `setpgid(0, 0)` and then `execvp`, so the program
    * and everything it starts share that group. The stream waits for the program, then asks [[Attendance]] whether the
    * group is empty. Interrupt, and an orphan, end the group, which still names a descendant after its parent has
    * exited. On Linux that also closes the pipe a blocked read is waiting on.
    */
  def command(
      argv: List[String],
      work: Path,
      environment: Map[String, String],
      relay: RunRelay = RunRelay.Closed,
      stdout: Stdout = Stdout.Text,
  ): ZStream[Any, ChildError, ChildEvent] =
    argv match
      case Nil => ZStream.fail(ChildError.NoProgram)
      case _   =>
        ZStream.unwrapScoped:
          for
            _       <- directory(work, ChildError.Work(work))
            java    <- runningJava
            classes <- launcher(java)
            scratch <- childScratch
            child   <- spawn(startCommand(java, classes, argv, work, environment, scratch), Group.Own, stdout)
            _       <- pump(child.process, relay).forkScoped
          yield attend(child, wait(child.process, Group.Own), Group.Own)

  /** Collect [[events]] for a caller that wants the text after the process ends.
    */
  def run(request: ChildRequest): IO[ChildError, ChildOutcome] =
    collect(events(request))

  private def watched(
      start: IO[ChildError, Process],
      group: Group,
  ): ZStream[Any, ChildError, ChildEvent] =
    ZStream.unwrapScoped:
      spawn(start, group).map: child =>
        attend(child, wait(child.process, group), group)

  private def collect(
      events: ZStream[Any, ChildError, ChildEvent]
  ): IO[ChildError, ChildOutcome] =
    events
      .runFold(Captured(Transcript.empty, None))(capture)
      .flatMap: captured =>
        captured.exit match
          case Some(code) =>
            ZIO.succeed(
              ChildOutcome(code, captured.heard.outText, captured.heard.errText)
            )
          case None => ZIO.fail(ChildError.Status)

  private final case class Captured(
      heard: Transcript,
      exit: Option[ProcessExit],
  )

  private def capture(have: Captured, event: ChildEvent): Captured =
    event match
      case ChildEvent.Out(text)   => have.copy(heard = have.heard.withOut(text))
      case ChildEvent.Err(text)   => have.copy(heard = have.heard.withErr(text))
      case ChildEvent.Bytes(data) =>
        have.copy(heard = have.heard.withOut(new String(data.toArray, StandardCharsets.UTF_8)))
      case ChildEvent.Exited(code) => have.copy(exit = Some(code))

  /** Only a child can make itself a group leader once it has exec'd. The JVM bootstrap does.
    */
  private enum Group:
    case Own, Inherited

  private final case class Child(
      process: Process,
      console: ZStream[Any, ChildError, ChildEvent],
      drained: UIO[Unit],
  )

  /** One fiber per pipe. The readers' scope is forked before the process starts, so it closes after `stop`: a blocked
    * pipe read does not return on interrupt, so the tree dies first and each reader then reaches the end of its pipe.
    * `HaltStrategy.Both`: one pipe ending does not cancel the other. A failure does.
    *
    * Each reader offers into an unbounded queue and completes its promise when the pipe ends. A bounded queue would
    * stop the read while the consumer is paused, and the drain would then treat a dead process as an orphan.
    */
  private def spawn(
      start: IO[ChildError, Process],
      group: Group,
      stdout: Stdout = Stdout.Text,
  ): ZIO[Scope, ChildError, Child] =
    for
      readers <- ZIO.scopeWith(_.fork)
      process <- ZIO.acquireRelease(start.tap(begun(_, group)))(stop(_, group))
      outDone <- Promise.make[Nothing, Unit]
      errDone <- Promise.make[Nothing, Unit]
      output = stdout match
        case Stdout.Text  => text(process.getInputStream).map(ChildEvent.Out(_))
        case Stdout.Bytes =>
          ZStream
            .fromInputStream(process.getInputStream)
            .chunks
            .map(ChildEvent.Bytes(_))
            .mapError(_ => ChildError.Console)
      out <- readers.extend(hear(output, outDone))
      err <- readers.extend(hear(text(process.getErrorStream).map(ChildEvent.Err(_)), errDone))
    yield Child(
      process,
      ZStream.fromQueue(out).flattenTake.merge(ZStream.fromQueue(err).flattenTake),
      outDone.await *> errDone.await,
    )

  private def hear(
      events: ZStream[Any, ChildError, ChildEvent],
      done: Promise[Nothing, Unit],
  ): ZIO[Scope, Nothing, Queue[Take[ChildError, ChildEvent]]] =
    for
      queue <- ZIO.acquireRelease(Queue.unbounded[Take[ChildError, ChildEvent]])(_.shutdown)
      _     <- events.runIntoQueue(queue).ensuring(done.succeed(()).unit).forkScoped
    yield queue

  /** Lines while the process runs, then its status. The status waits on the process, not on the pipes. After it exits,
    * [[Attendance]] reports whether the group still has a member. A member is an orphan and the group is ended. An
    * empty group waits until the pipe readers see the end. Those readers finish when the pipes close, not when the
    * consumer reads, because each reader offers into an unbounded queue.
    */
  private def attend(
      child: Child,
      finish: IO[ChildError, ProcessExit],
      group: Group,
  ): ZStream[Any, ChildError, ChildEvent] =
    ZStream.unwrapScoped:
      for
        result <- Promise.make[ChildError, ChildEvent]
        _      <- finish
          .foldZIO(
            error => end(child.process, group) *> result.fail(error),
            code =>
              Attendance
                .settle(code)
                .provideLayer(Attendance.live(child.process, child.drained))
                .foldZIO(
                  error => end(child.process, group) *> result.fail(error),
                  event => result.succeed(event),
                ),
          )
          .forkScoped
      yield child.console ++ ZStream.fromZIO(result.await)

  private def end(process: Process, group: Group): UIO[Unit] =
    val killed =
      group match
        case Group.Own       => killGroup(process)
        case Group.Inherited => ZIO.unit
    killed *> ProcessTree.of(process).flatMap(_.destroy)

  private def text(input: InputStream): ZStream[Any, ChildError, String] =
    ZStream
      .fromInputStream(input)
      .via(decode >>> ZPipeline.splitLines)
      .mapError(_ => ChildError.Console)

  /** A malformed byte becomes U+FFFD, where `utf8Decode` would fail the whole console.
    */
  private def decode: ZPipeline[Any, CharacterCodingException, Byte, String] =
    ZPipeline.decodeCharsWithDecoder(
      StandardCharsets.UTF_8
        .newDecoder()
        .onMalformedInput(CodingErrorAction.REPLACE)
        .onUnmappableCharacter(CodingErrorAction.REPLACE)
    ) >>> ZPipeline.mapChunks((chars: Chunk[Char]) => Chunk.single(new String(chars.toArray)))

  private def finish(
      request: ChildRequest,
      process: Process,
  ): IO[ChildError, ProcessExit] =
    for
      code <- wait(process, Group.Own)
      _    <- grouped(request.work)
    yield code

  private def require(request: ChildRequest): IO[ChildError, Unit] =
    for
      compiler <- ZIO.fromEither(javac(request.java))
      _        <- file(request.java, ChildError.Java(request.java))
      _        <- file(compiler, ChildError.Java(compiler))
      _        <- output(
        request.classpath.classes,
        ChildError.Classes(request.classpath.classes),
      )
      _ <- ZIO.foreachDiscard(request.classpath.artifacts)(path => present(path, ChildError.Artifact(path)))
      _ <- empty(request.work)
      _ <- ZIO.whenDiscard(request.cwd != request.work)(
        directory(request.cwd, ChildError.Start(request.cwd.toString))
      )
    yield ()

  /** A module output is a class directory. The installed toolchain is a jar, and a child still has to load it.
    */
  private def output(path: Path, error: ChildError): IO[ChildError, Unit] =
    ZIO
      .attemptBlocking(Files.isDirectory(path) || jar(path))
      .mapError(_ => ChildError.Io(IoFailure(path, IoFault.Stat)))
      .flatMap: found =>
        if found then ZIO.unit else ZIO.fail(error)

  private def jar(path: Path): Boolean =
    Files.isRegularFile(path) &&
      Option(path.getFileName).exists(_.toString.endsWith(".jar"))

  /** A classpath entry is a jar or a classes directory. Main classes are a directory.
    */
  private def present(path: Path, error: ChildError): IO[ChildError, Unit] =
    ZIO
      .attemptBlocking(Files.isRegularFile(path) || Files.isDirectory(path))
      .mapError(_ => ChildError.Io(IoFailure(path, IoFault.Stat)))
      .flatMap: found =>
        if found then ZIO.unit else ZIO.fail(error)

  private def file(path: Path, error: ChildError): IO[ChildError, Unit] =
    ZIO
      .attemptBlocking(Files.isRegularFile(path))
      .mapError(_ => ChildError.Io(IoFailure(path, IoFault.Stat)))
      .flatMap: present =>
        if present then ZIO.unit else ZIO.fail(error)

  private def directory(path: Path, error: ChildError): IO[ChildError, Unit] =
    ZIO
      .attemptBlocking(Files.isDirectory(path))
      .mapError(_ => ChildError.Io(IoFailure(path, IoFault.Stat)))
      .flatMap: present =>
        if present then ZIO.unit else ZIO.fail(error)

  private def empty(work: Path): IO[ChildError, Unit] =
    for
      directory <- ZIO
        .attemptBlocking(Files.isDirectory(work, LinkOption.NOFOLLOW_LINKS))
        .mapError(_ => ChildError.Io(IoFailure(work, IoFault.Stat)))
      _       <- ZIO.fail(ChildError.Work(work)).unless(directory)
      entries <- ManagedRoots
        .directoryIO(ManagedRoots.Origin.Temporary, work)
        .flatMap(_.list)
        .mapError(ChildError.Io(_))
      extra = entries.filterNot(entry => Option(entry.path.getFileName).exists(_.toString == "bootstrap"))
      _ <- ZIO.fail(ChildError.Work(work)).when(extra.nonEmpty)
    yield ()

  private def javac(java: Path): Either[ChildError, Path] =
    Option(java.getParent) match
      case Some(bin) => Right(bin.resolve("javac"))
      case None      => Left(ChildError.Java(java))

  /** `javac` is a child like the test itself, so an interrupt kills it instead of waiting out the compile.
    */
  private def bootstrap(work: Path, javac: Path): IO[ChildError, Path] =
    val classes = work.resolve("bootstrap").resolve("classes")
    val mark    = classes.resolve("subprocess").resolve("Entry.class")
    ZIO
      .attemptBlocking(Files.isRegularFile(mark))
      .mapError(_ => ChildError.Io(IoFailure(mark, IoFault.Stat)))
      .flatMap:
        case true  => ZIO.succeed(classes)
        case false =>
          compileBootstrap(work, javac)

  private def compileBootstrap(work: Path, javac: Path): IO[ChildError, Path] =
    for
      written <- ZIO
        .attemptBlocking {
          val root    = work.resolve("bootstrap")
          val sources = root.resolve("subprocess")
          Files.createDirectories(sources)
          val source = sources.resolve("Entry.java")
          Files.writeString(source, EntrySource)
          val classes = root.resolve("classes")
          Files.createDirectories(classes)
          (source, classes)
        }
        .mapError(_ => ChildError.Io(IoFailure(work.resolve("bootstrap"), IoFault.Write)))
      (source, classes) = written
      compiled <- collect(
        watched(startJavac(javac, source, classes, work), Group.Inherited)
      )
      _ <- ZIO.unless(compiled.exit == ProcessExit(0))(
        ZIO.fail(ChildError.Bootstrap(compiled.out))
      )
    yield classes

  /** Stderr joins stdout, so a failed compile reports one text in order. The compiler gets `directory` rather than this
    * process's own, which a fresh work tree can remove while the compiler is starting.
    */
  private def startJavac(
      javac: Path,
      source: Path,
      classes: Path,
      directory: Path,
  ): IO[ChildError, Process] =
    ManagedRoots.daemonScratch
      .mapError(ChildError.Io(_))
      .flatMap: temporary =>
        ZIO
          .attemptBlocking {
            val args = List(javac.toString) ++ temporary.map(path => "-J" + tmpProperty(path)) ++
              List("-d", classes.toString, source.toString)
            val builder = new ProcessBuilder(args.asJava).directory(directory.toFile).redirectErrorStream(true)
            temporary.foreach(path => setTmp(builder.environment(), path))
            builder.start()
          }
          .mapError(_ => ChildError.Start(javac.toString))

  /** `setpgid` then `execvp`. The JVM image is replaced, so the pid Java recorded is the program's pid and the group
    * id.
    */
  private val ExecSource: String =
    """package subprocess;
      |
      |import java.lang.foreign.Arena;
      |import java.lang.foreign.FunctionDescriptor;
      |import java.lang.foreign.Linker;
      |import java.lang.foreign.MemorySegment;
      |import java.lang.foreign.ValueLayout;
      |
      |public final class Exec {
      |  private Exec() {}
      |
      |  public static void main(String[] args) throws Throwable {
      |    if (args.length < 1) System.exit(3);
      |    String[] program = args;
      |    Linker linker = Linker.nativeLinker();
      |    int group = (int) linker.downcallHandle(
      |      linker.defaultLookup().find("setpgid").orElseThrow(),
      |      FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT)
      |    ).invokeExact(0, 0);
      |    if (group != 0) System.exit(3);
      |    try (Arena arena = Arena.ofConfined()) {
      |      MemorySegment argv = arena.allocate(ValueLayout.ADDRESS, program.length + 1L);
      |      for (int i = 0; i < program.length; i++) {
      |        argv.setAtIndex(ValueLayout.ADDRESS, i, arena.allocateFrom(program[i]));
      |      }
      |      argv.setAtIndex(ValueLayout.ADDRESS, program.length, MemorySegment.NULL);
      |      int ran = (int) linker.downcallHandle(
      |        linker.defaultLookup().find("execvp").orElseThrow(),
      |        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS)
      |      ).invokeExact(argv.getAtIndex(ValueLayout.ADDRESS, 0), argv);
      |    }
      |    System.exit(127);
      |  }
      |}
      |""".stripMargin

  private val launcherGate = new java.util.concurrent.Semaphore(1)

  /** Changes when `ExecSource` changes, so a stale class file is not reused. */
  private val launcherId: String =
    histos.jdk.Sha256Digest
      .of(
        Chunk.fromArray(
          ExecSource.getBytes(java.nio.charset.StandardCharsets.UTF_8)
        )
      )
      .value
      .take(16)

  private def runningJava: IO[ChildError, Path] =
    System
      .property("java.home")
      .mapError(_ => ChildError.Property("java.home"))
      .flatMap:
        case Some(home) if home.nonEmpty =>
          val bin = Path.of(home, "bin", "java")
          file(bin, ChildError.Java(bin)).as(bin)
        case _ => ZIO.fail(ChildError.Java(Path.of("java")))

  /** Compiled once per machine. A later command reuses the class file. */
  private def launcher(java: Path): IO[ChildError, Path] =
    for
      daemon <- ManagedRoots.daemonScratch.mapError(ChildError.Io(_))
      parent <- daemon match
        case Some(path) => ZIO.succeed(path)
        case None       =>
          System
            .property("java.io.tmpdir")
            .mapError(_ => ChildError.Property("java.io.tmpdir"))
            .map(tmp => Path.of(tmp.filter(_.nonEmpty).getOrElse("/tmp")))
      root = parent.resolve(s"histos-exec-$launcherId")
      compiler <- ZIO.fromEither(javac(java))
      classes  <- ensureLauncher(compiler, root)
    yield classes

  private def ensureLauncher(javac: Path, root: Path): IO[ChildError, Path] =
    val classes = root.resolve("classes")
    val mark    = classes.resolve(".complete")
    ZIO.acquireReleaseWith(
      ZIO
        .attemptBlockingInterrupt(launcherGate.acquire())
        .mapError(_ => ChildError.Io(IoFailure(root, IoFault.Write)))
    )(_ => ZIO.succeed(launcherGate.release())): _ =>
      ZIO
        .attemptBlocking(Files.isRegularFile(mark))
        .mapError(_ => ChildError.Io(IoFailure(mark, IoFault.Stat)))
        .flatMap:
          case true  => ZIO.succeed(classes)
          case false =>
            for
              (source, _) <- prepareLauncher(root, classes)
              _           <- compileLauncher(javac, source, classes, root)
              _           <- ZIO
                .attemptBlocking(Files.writeString(mark, "ok\n"))
                .mapError(_ => ChildError.Io(IoFailure(mark, IoFault.Write)))
            yield classes

  private def prepareLauncher(
      root: Path,
      classes: Path,
  ): IO[ChildError, (Path, Path)] =
    ZIO
      .attemptBlocking:
        val sources = root.resolve("subprocess")
        Files.createDirectories(sources)
        val source = sources.resolve("Exec.java")
        Files.writeString(source, ExecSource)
        Files.createDirectories(classes)
        (source, classes)
      .mapError(_ => ChildError.Io(IoFailure(root, IoFault.Write)))

  private def compileLauncher(
      javac: Path,
      source: Path,
      classes: Path,
      directory: Path,
  ): IO[ChildError, Unit] =
    ZIO.scoped:
      collect(
        watched(startJavac(javac, source, classes, directory), Group.Inherited)
      ).flatMap: compiled =>
        ZIO
          .unless(compiled.exit == ProcessExit(0))(
            ZIO.fail(ChildError.Bootstrap(compiled.out))
          )
          .unit

  private enum Inlet:
    case Open
    case Shut

  /** `Closed` leaves stdin open. An open relay copies bytes, then closes the pipe on end. A failed write stops: the
    * child is gone.
    */
  private def pump(process: Process, relay: RunRelay): UIO[Unit] =
    relay match
      case RunRelay.Closed     => ZIO.unit
      case RunRelay.Open(take) =>
        def loop(inlet: Inlet): UIO[Unit] =
          take.flatMap:
            case None          => ZIO.unit
            case Some(command) =>
              (inlet, command) match
                case (Inlet.Shut, RelayCommand.Stdin(_))     => loop(Inlet.Shut)
                case (Inlet.Open, RelayCommand.Stdin(bytes)) =>
                  writeIn(process, bytes).flatMap:
                    case Inlet.Open => loop(Inlet.Open)
                    case Inlet.Shut => ZIO.unit
                case (_, RelayCommand.End) =>
                  closeIn(process) *> loop(Inlet.Shut)
                case (_, RelayCommand.Interrupt) =>
                  interrupt(process) *> loop(inlet)
        loop(Inlet.Open)

  private def writeIn(process: Process, bytes: Chunk[Byte]): UIO[Inlet] =
    ZIO
      .attemptBlocking {
        val out = process.getOutputStream
        out.write(bytes.toArray)
        out.flush()
      }
      .as(Inlet.Open)
      .orElseSucceed(Inlet.Shut)

  private def closeIn(process: Process): UIO[Unit] =
    ZIO.attemptBlocking(process.getOutputStream.close()).orElseSucceed(())

  private def interrupt(process: Process): UIO[Unit] =
    ZIO
      .attempt(process.pid())
      .orElseSucceed(0L)
      .flatMap: pid =>
        if pid > 0 && pid <= Int.MaxValue then ZIO.succeed(Posix.signalGroup(pid.toInt, Posix.SigInt)).unit
        else ZIO.unit

  private def childScratch: ZIO[Scope, ChildError, Option[Path]] =
    ManagedRoots.daemonScratch
      .flatMap(owned => ZIO.foreach(owned)(_ => histos.workspace.Workspace.work("child-")))
      .mapError(ChildError.Io(_))

  private def tmpProperty(path: Path): String = s"-Djava.io.tmpdir=${path.toAbsolutePath.normalize}"

  private def setTmp(environment: java.util.Map[String, String], path: Path): Unit =
    List("TMPDIR", "TMP", "TEMP").foreach(key => environment.put(key, path.toAbsolutePath.normalize.toString))

  private def startCommand(
      java: Path,
      classes: Path,
      argv: List[String],
      work: Path,
      environment: Map[String, String],
      temporary: Option[Path],
  ): IO[ChildError, Process] =
    ZIO
      .attemptBlocking {
        val command = List(java.toString, Toolchain.NativeAccess, Toolchain.LazyVals) ++ Toolchain.CapturedOutput ++
          temporary.map(tmpProperty) ++ List("-cp", classes.toString, "subprocess.Exec") ++ argv
        val builder = new ProcessBuilder(command.asJava)
        builder.directory(work.toFile)
        val env = builder.environment()
        env.clear()
        environment.foreach((key, value) => env.put(key, value))
        temporary.foreach(path => setTmp(env, path))
        builder.redirectInput(ProcessBuilder.Redirect.PIPE)
        builder.start()
      }
      .mapError(_ => ChildError.Start(java.toString))

  private def start(request: ChildRequest, entry: Path, temporary: Option[Path]): IO[ChildError, Process] =
    ZIO
      .attemptBlocking {
        val entries = entry :: request.classpath.entries
        val group   = request.work.resolve("group").toAbsolutePath.toString
        val command = List(
          request.java.toString,
          Toolchain.NativeAccess,
          Toolchain.LazyVals,
        ) ++ Toolchain.CapturedOutput ++ request.jvmOptions.arguments ++ temporary.map(tmpProperty) ++ List(
          "-cp",
          entries.map(_.toString).mkString(java.io.File.pathSeparator),
          EntryClass.binary,
          group,
          request.main.binary,
        ) ++ request.arguments
        val builder = new ProcessBuilder(command.asJava)
        builder.directory(request.cwd.toFile)
        val env = builder.environment()
        env.clear()
        request.environment.foreach((key, value) => env.put(key, value))
        temporary.foreach(path => setTmp(env, path))
        builder.redirectInput(ProcessBuilder.Redirect.PIPE)
        builder.start()
      }
      .mapError(_ => ChildError.Start(request.java.toString))

  private def grouped(work: Path): IO[ChildError, Unit] =
    read(work.resolve("group")).flatMap: status =>
      if status.text.trim.toIntOption.contains(0) then ZIO.unit
      else ZIO.fail(ChildError.Group(GroupOp.Set))

  /** `waitFor` ignores `Thread.interrupt`. Cancellation kills the process so the wait returns and the scope can close.
    */
  private def wait(process: Process, group: Group): IO[ChildError, ProcessExit] =
    ZIO
      .attemptBlockingCancelable(process.waitFor())(stop(process, group))
      .mapBoth(_ => ChildError.Status, ProcessExit(_))

  private def read(path: Path): IO[ChildError, ProcessOutput] =
    ZIO
      .attemptBlocking(ProcessOutput.from(Files.readString(path)))
      .mapError(_ => ChildError.Io(IoFailure(path, IoFault.Read)))

  /** The tree is taken before anything dies. The group kill also reaches a descendant that was reparented, because
    * `setpgid` ran before `exec`. That descendant closes its end of the pipe, so a read blocked in this process returns
    * on Linux as well as macOS.
    */
  private def begun(process: Process, group: Group): UIO[Unit] =
    ZIO.succeed {
      group match
        case Group.Own       => ProcessGroups.own(process.pid())
        case Group.Inherited => ()
    }

  private def stop(process: Process, group: Group): UIO[Unit] =
    for
      tree <- ProcessTree.of(process)
      _    <- group match
        case Group.Own       => killGroup(process)
        case Group.Inherited => ZIO.unit
      _ <- tree.destroy
      _ <- ZIO.succeed {
        close(process.getInputStream)
        close(process.getErrorStream)
        close(process.getOutputStream)
        group match
          case Group.Own       => ProcessGroups.release(process.pid())
          case Group.Inherited => ()
      }
    yield ()

  private def killGroup(process: Process): UIO[Unit] =
    ZIO.attempt {
      val pid = process.pid()
      if pid > 0 && pid <= Int.MaxValue then Posix.killGroup(pid.toInt)
    }.ignore

  private def close(stream: java.io.Closeable): Unit =
    try stream.close()
    catch case _: java.io.IOException => ()
end ChildProcess
