package histos.testrun

import histos.process.{ChildError, ChildEvent, ChildProcess, ChildRequest, ProcessExit}
import histos.schedule.Parallelism
import histos.workspace.ManagedRoots

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.nio.file.attribute.BasicFileAttributes
import java.util.UUID

import scala.jdk.CollectionConverters.*

import zio.{Exit, IO, Queue, Ref, Scope, Semaphore, UIO, ZIO, ZLayer}
import zio.stream.{Take, ZPipeline, ZStream}

/** Resident JVM test workers. A warm worker skips the JVM start a one-shot child pays on every full test. The pool
  * stays inside the process parallelism so a finished suite does not keep a JVM for every module.
  */
private[histos] trait TestWorkers:
  def run(request: ChildRequest, note: ProviderNote): ZStream[Any, ChildError, ChildEvent]
  private[histos] def resident: UIO[Int]

private[histos] object TestWorkers:
  val live: ZLayer[Scope, Nothing, TestWorkers] =
    ZLayer.scoped(make)

  def live(limit: Int): ZLayer[Scope, Nothing, TestWorkers] =
    ZLayer.scoped(make(limit))

  def make: ZIO[Scope, Nothing, TestWorkers] =
    make(Parallelism.default.process)

  def make(limit: Int): ZIO[Scope, Nothing, TestWorkers] =
    ZIO.scopeWith: scope =>
      for
        held  <- Ref.make(Map.empty[Key, Worker])
        start <- Semaphore.make(1)
        freed <- Queue.sliding[Unit](1)
        _     <- ZIO.addFinalizer(
          held.get.flatMap(workers => ZIO.foreachDiscard(workers.values)(_.held.kill))
        )
      yield Live(scope, held, start, freed, limit.max(1))

  def provide[R, E, A](effect: ZIO[R & TestWorkers, E, A]): ZIO[R, E, A] =
    provide(Parallelism.default.process)(effect)

  def provide[R, E, A](limit: Int)(effect: ZIO[R & TestWorkers, E, A]): ZIO[R, E, A] =
    ZIO.scoped(
      live(limit).build.flatMap(env => effect.provideSomeLayer(ZLayer.succeed(env.get[TestWorkers])))
    )

  private final case class Key(java: Path, classpath: List[Path], options: List[String], identity: List[String])

  private final case class Session(token: String, queue: Queue[Take[ChildError, ChildEvent]])

  private final case class Worker(
      held: ChildProcess.Held,
      gate: Semaphore,
      work: Path,
      identity: List[String],
      inbox: Ref[Option[Session]],
      users: Ref[Int],
      used: Ref[Long],
  ):
    def close: UIO[Unit] = held.kill

  private final class Live(
      scope: Scope,
      held: Ref[Map[Key, Worker]],
      startLock: Semaphore,
      freed: Queue[Unit],
      limit: Int,
  ) extends TestWorkers:
    def resident: UIO[Int] =
      held.get.map(_.count((_, worker) => worker.held.alive))

    def run(request: ChildRequest, note: ProviderNote): ZStream[Any, ChildError, ChildEvent] =
      ZStream.unwrap:
        identity(request.classpath.entries).flatMap: stamps =>
          val key = Key(request.java, request.classpath.entries, request.jvmOptions.arguments, stamps)
          worker(key, request, stamps).map: found =>
            ZStream.unwrapScoped:
              ZIO.addFinalizer(release(found)) *>
                found.gate.withPermitScoped *>
                ZIO.acquireReleaseExit(session(found, note)) {
                  case (_, exit) if exit.isInterrupted => found.held.kill
                  case _                               => ZIO.unit
                }

    private def worker(key: Key, request: ChildRequest, stamps: List[String]): ZIO[Any, ChildError, Worker] =
      startLock.withPermit:
        prune *> held.get.flatMap: current =>
          current.get(key) match
            case Some(found) if found.held.alive => occupy(found).as(found)
            case Some(dead)                      =>
              dead.close *> held.update(_ - key) *> makeRoom *> start(key, request, stamps).tap(occupy)
            case None =>
              val stale = current.collect:
                case (found, worker)
                    if found.java == key.java && found.classpath == key.classpath && found.options == key.options =>
                  found -> worker
              ZIO.foreachDiscard(stale.values)(_.close) *>
                held.update(_ -- stale.keys) *>
                makeRoom *>
                start(key, request, stamps).tap(occupy)

    private def start(key: Key, request: ChildRequest, stamps: List[String]): ZIO[Any, ChildError, Worker] =
      for
        process <- scope.extend[Any](ChildProcess.hold(request))
        gate    <- Semaphore.make(1)
        inbox   <- Ref.make(Option.empty[Session])
        users   <- Ref.make(0)
        used    <- Ref.make(0L)
        made = Worker(process, gate, request.work, stamps, inbox, users, used)
        _ <- scope.extend[Any](stdout(made).forkScoped.unit)
        _ <- scope.extend[Any](stderr(made).forkScoped.unit)
        // Close kills the process before scoped pump fibers are interrupted. A blocked pipe read ignores interrupt.
        _ <- scope.addFinalizer(made.close)
        _ <- held.update(_.updated(key, made))
      yield made

    private def occupy(worker: Worker): UIO[Unit] =
      worker.users.update(_ + 1) *> stampUsed(worker)

    private def release(worker: Worker): UIO[Unit] =
      worker.users.update(n => (n - 1).max(0)) *> stampUsed(worker) *> freed.offer(()).unit

    private def stampUsed(worker: Worker): UIO[Unit] =
      ZIO.succeed(java.lang.System.nanoTime()).flatMap(worker.used.set)

    private def prune: UIO[Unit] =
      held.get.flatMap: current =>
        ZIO.foreachDiscard(current.toList): (key, worker) =>
          ZIO.when(!worker.held.alive)(worker.close *> held.update(_ - key)).unit

    private def makeRoom: UIO[Unit] =
      prune *> resident.flatMap: count =>
        ZIO
          .when(count >= limit) {
            idleVictim.flatMap:
              case Some((key, worker)) => worker.close *> held.update(_ - key)
              case None                => freed.take *> makeRoom
          }
          .unit

    private def idleVictim: UIO[Option[(Key, Worker)]] =
      held.get.flatMap: current =>
        ZIO
          .foreach(current.toList): (key, worker) =>
            worker.users.get.zip(worker.used.get).map((users, used) => (key, worker, users, used))
          .map: rows =>
            rows
              .collect:
                case (key, worker, 0, used) if worker.held.alive => (key, worker, used)
              .minByOption(_._3)
              .map((key, worker, _) => (key, worker))

    private def session(
        worker: Worker,
        note: ProviderNote,
    ): ZIO[Scope, ChildError, ZStream[Any, ChildError, ChildEvent]] =
      val token = UUID.randomUUID().toString
      for
        file  <- writeRequest(worker.work, token, note)
        queue <- Queue.unbounded[Take[ChildError, ChildEvent]]
        _     <- worker.inbox.set(Some(Session(token, queue)))
        _     <- writeLine(worker.held, file.toAbsolutePath.toString)
      yield ZStream
        .fromQueue(queue)
        .flattenTake
        .ensuring(worker.inbox.set(None))
  end Live

  private def identity(paths: List[Path]): IO[ChildError, List[String]] =
    ZIO
      .foreach(paths)(stamp)
      .mapError(_ => ChildError.Start(paths.headOption.fold("classpath")(_.toString)))

  private def stamp(path: Path): ZIO[Any, Throwable, String] =
    ZIO.attemptBlocking:
      if Files.isDirectory(path) then directory(path)
      else
        val attrs = Files.readAttributes(path, classOf[BasicFileAttributes])
        s"${path}:${attrs.size}:${attrs.lastModifiedTime.toMillis}"

  private def directory(root: Path): String =
    val walk = ManagedRoots.walkDirectory(ManagedRoots.Origin.Classpath, root)
    try
      val lines = walk.iterator.asScala
        .filter(path => Files.isRegularFile(path))
        .map: path =>
          val attrs = Files.readAttributes(path, classOf[BasicFileAttributes])
          s"${root.relativize(path)}:${attrs.size}:${attrs.lastModifiedTime.toMillis}"
        .toList
        .sorted
      s"${root}:${lines.mkString(",")}"
    finally walk.close()

  private def writeRequest(work: Path, token: String, note: ProviderNote): ZIO[Any, ChildError, Path] =
    val file = work.resolve(s"request-$token")
    ZIO
      .attemptBlocking(Files.writeString(file, ProviderRunner.request(token, note)))
      .mapError(_ => ChildError.Start(file.toString))
      .as(file)

  private def writeLine(held: ChildProcess.Held, line: String): ZIO[Any, ChildError, Unit] =
    ZIO
      .attemptBlocking {
        held.in.write((line + "\n").getBytes(StandardCharsets.UTF_8))
        held.in.flush()
      }
      .mapError(_ => ChildError.Start(line))

  private def stdout(worker: Worker): ZIO[Any, Nothing, Unit] =
    lines(worker.held.out)
      .mapZIO: line =>
        worker.inbox.get.flatMap:
          case Some(session) if done(line, session.token) =>
            val code = line.drop(mark(session.token).length).trim.toIntOption.getOrElse(1)
            session.queue.offer(Take.single(ChildEvent.Exited(ProcessExit(code)))) *> session.queue
              .offer(Take.end)
              .unit
          case Some(session) => session.queue.offer(Take.single(ChildEvent.Out(line))).unit
          case None          => ZIO.unit
      .runDrain
      .catchAll(_ => fail(worker))
      *> fail(worker)

  private def stderr(worker: Worker): ZIO[Any, Nothing, Unit] =
    lines(worker.held.err)
      .mapZIO: line =>
        worker.inbox.get.flatMap:
          case Some(session) => session.queue.offer(Take.single(ChildEvent.Err(line))).unit
          case None          => ZIO.unit
      .runDrain
      .ignore

  private def fail(worker: Worker): UIO[Unit] =
    worker.inbox.get.flatMap:
      case Some(session) => session.queue.offer(Take.fail(ChildError.Console)).unit
      case None          => ZIO.unit

  private def done(line: String, token: String): Boolean =
    line.startsWith(mark(token))

  private def mark(token: String): String =
    s"${ProviderRunner.Done} $token "

  private def lines(input: java.io.InputStream): ZStream[Any, ChildError, String] =
    ZStream
      .fromInputStream(input)
      .via(ZPipeline.utf8Decode >>> ZPipeline.splitLines)
      .mapError(_ => ChildError.Console)
end TestWorkers
