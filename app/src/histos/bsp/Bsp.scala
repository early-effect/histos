package histos.bsp

import histos.cache.ContentStore
import histos.schedule.{CacheConfig, Parallelism, RemoteCache}
import histos.jdk.JdkRuntime
import zio.stream.ZStream

import histos.js.ScalaJs
import histos.load.{ApiDep, BuildNotes, LoadError}
import histos.resolve.LockedTools
import histos.toolchain.BuildCompiler
import histos.resolve.{
  BuildResolvers,
  ClasspathScope,
  DependencyLock,
  LockedArtifact,
  Repository,
  ResolutionService,
  Resolve,
  ResolveError,
}
import histos.program.{EntryPoints, Program, ProgramError}
import histos.publish.LauncherPin
import histos.workspace.{IoFailure, IoFault}
import histos.plugin.PluginCoordinate
import histos.testrun.{ModuleTestError, SuiteNames, TestCompile}
import histos.toolchain.Runtimes
import histos.TestProvider
import histos.zinc.{
  CompileError,
  CompileProblem,
  CompileSeverity,
  CompiledCell,
  GraphCompile,
  GraphCompileError,
  JvmCompile,
  PositionBase,
  ScalaSeries,
  SemanticDb,
  UpstreamCells,
}
import histos.{Dep, Module, Platform, PlatformError, ProjectGraph, ProjectName, ScalaVersion, ScalaVersionError}

import java.nio.file.{Files, Path}
import java.util.zip.{ZipException, ZipFile}
import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

import zio.json.*
import zio.{Chunk, IO, Ref, UIO, ZIO, ZLayer}

/** BSP 2.2 for Metals. One target per cell the module builds, a build-file target, and diagnostics.
  */
object Bsp:
  val BspVersion: String = "2.2.0"
  val ServerName: String = "histos"
  private type Environment = Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo &
    ResolutionService

  /** Compiles `histos.scala` against the classpath this session reports to the editor. */
  type BuildFileNotes = List[Path] => IO[LoadError, BuildNotes]

  enum Answer:
    case Reply(line: String)
    case Quiet
    case Stop(code: Int)

  private enum Phase:
    case New, Ready, Shutdown

  /** One BSP method. The wire token stays the protocol string. */
  private[bsp] enum Method:
    case Exit, Initialize, Initialized, Shutdown, Targets, Sources, InverseSources, ScalacOptions, DependencySources,
      Compile, MainClasses, TestClasses, RunEnvironment, TestEnvironment

    def wire: String = this match
      case Exit              => "build/exit"
      case Initialize        => "build/initialize"
      case Initialized       => "build/initialized"
      case Shutdown          => "build/shutdown"
      case Targets           => "workspace/buildTargets"
      case Sources           => "buildTarget/sources"
      case InverseSources    => "buildTarget/inverseSources"
      case ScalacOptions     => "buildTarget/scalacOptions"
      case DependencySources => "buildTarget/dependencySources"
      case Compile           => "buildTarget/compile"
      case MainClasses       => "buildTarget/scalaMainClasses"
      case TestClasses       => "buildTarget/scalaTestClasses"
      case RunEnvironment    => "buildTarget/jvmRunEnvironment"
      case TestEnvironment   => "buildTarget/jvmTestEnvironment"
  end Method

  private[bsp] object Method:
    val all: List[Method] =
      List(
        Method.Exit,
        Method.Initialize,
        Method.Initialized,
        Method.Shutdown,
        Method.Targets,
        Method.Sources,
        Method.InverseSources,
        Method.ScalacOptions,
        Method.DependencySources,
        Method.Compile,
        Method.MainClasses,
        Method.TestClasses,
        Method.RunEnvironment,
        Method.TestEnvironment,
      )

    def from(raw: String): Option[Method] =
      all.find(_.wire == raw)
  end Method

  private[bsp] enum ParamFault:
    case Missing, Rejected

    def message: String = this match
      case Missing  => Rpc.ParamsDecode.Missing.message
      case Rejected => Rpc.ParamsDecode.Rejected.message
  end ParamFault

  private[bsp] enum BspError:
    case Machine(error: histos.jdk.ToolchainError)
    case Parse
    case NotRequest
    case NoMethod
    case NotInitialized
    case ShutDown
    case UnknownMethod(method: String)
    case Params(fault: ParamFault)
    case UnknownTarget
    case Target(fault: TargetFault)
    case Lock(error: ResolveError)
    case LockRead(path: Path)
    case Resolve(error: ResolveError)
    case Toolchain(error: CompileError)
    case Sources(error: GraphCompileError)
    case Tests(error: histos.testrun.ModuleTestError)
    case Run(error: ProgramError)
    case Build(error: LoadError)
    case NotTest
    case NotMain
    case Mains(failure: IoFailure)
    case Shapes(error: histos.native.ClassShapeError)
    case Io(failure: IoFailure)

    def code: Int = this match
      case Parse                                                     => -32700
      case NotRequest | NoMethod | ShutDown                          => -32600
      case UnknownMethod(_)                                          => -32601
      case Params(_) | UnknownTarget | Target(_) | NotTest | NotMain => -32602
      case NotInitialized                                            => -32002
      case Machine(_) | Lock(_) | LockRead(_) | Resolve(_) | Toolchain(_) | Sources(_) | Tests(_) | Run(_) | Build(_) |
          Mains(_) | Shapes(_) | Io(_) =>
        -32603

    def message: String = this match
      case Machine(error)        => error.message
      case Parse                 => "parse error"
      case NotRequest            => "bsp requires a json-rpc object"
      case NoMethod              => "bsp requires a method"
      case NotInitialized        => "bsp is not initialized"
      case ShutDown              => "bsp has shut down"
      case UnknownMethod(method) => s"bsp does not handle $method"
      case Params(fault)         => fault.message
      case UnknownTarget         => "unknown build target"
      case Target(fault)         => fault.message
      case Lock(error)           => error.message
      case LockRead(path)        => s"could not read $path"
      case Resolve(error)        => error.message
      case Toolchain(error)      => error.message
      case Sources(error)        => error.message
      case Tests(error)          => error.message
      case Run(error)            => error.message
      case Build(error)          => error.message
      case NotTest               => "jvmTestEnvironment needs a test target"
      case NotMain               => "jvmRunEnvironment needs a main target"
      case Mains(failure)        => failure.message
      case Shapes(error)         => error.message
      case Io(failure)           => failure.message
  end BspError

  private[bsp] enum TargetFault:
    case BadVersion(error: ScalaVersionError)
    case BadPlatform(error: PlatformError)
    case BadScope(error: ScopeFault)

    def message: String = this match
      case BadVersion(error)  => error.message
      case BadPlatform(error) => error.message
      case BadScope(error)    => error.message
  end TargetFault

  private enum Scope:
    case Main, Test

    def wire: String = this match
      case Main => "main"
      case Test => "test"
  end Scope

  private val scopes: List[Scope] = List(Scope.Main, Scope.Test)

  private[bsp] enum ScopeFault:
    case Unknown(raw: String)

    def message: String = this match
      case Unknown(raw) => s"'$raw' is not a bsp scope (main or test)"
  end ScopeFault

  private[bsp] enum TargetRef:
    case Build
    case Main(name: String, version: ScalaVersion, platform: Platform)
    case Test(name: String, version: ScalaVersion, platform: Platform)
    case Unknown
    case BadVersion(error: ScalaVersionError)
    case BadPlatform(error: PlatformError)
    case BadScope(error: ScopeFault)

  /** Server environment plus `HISTOS_REPO`, unless the server map already names it. The directory is the repo root. */
  private[bsp] def editorEnv(repo: Path, env: Map[String, String]): (String, Map[String, String]) =
    val root      = repo.toAbsolutePath.normalize.toString
    val variables =
      if env.contains("HISTOS_REPO") then env
      else env.updated("HISTOS_REPO", root)
    (root, variables)

  /** `true` only when the build file named an application main. */
  private[bsp] def canRun(module: Module): Boolean =
    module.application.isDefined

  /** First occurrence wins. A repeated compile target is one cell. */
  private[bsp] def once[A](items: List[A]): List[A] =
    items.foldLeft(List.empty[A]): (kept, item) =>
      if kept.contains(item) then kept else kept :+ item

  /** The compiler calls `hear` on its own thread. The chunk is still there when the effect fails. */
  private[bsp] def problems[R, E, A](
      use: (CompileProblem => Unit) => ZIO[R, E, A]
  ): ZIO[R, Nothing, (Either[E, A], Chunk[CompileProblem])] =
    ZIO.succeed(new ConcurrentLinkedQueue[CompileProblem]).flatMap { queue =>
      def hear(problem: CompileProblem): Unit =
        queue.add(problem)
        ()
      use(hear).either.map { result =>
        (result, Chunk.fromIterable(queue.asScala))
      }
    }

  /** `gate` runs a compile under a server's permit, and `shared` is the graph that server reloads. A stdio session
    * passes the compile through and keeps a graph of its own.
    */
  def open(
      repo: Path,
      graph: ProjectGraph,
      jdk: JdkRuntime,
      runtimes: Runtimes,
      buildClasspath: List[Path],
      notify: String => UIO[Unit],
      build: BuildFileNotes,
      gate: ZIO[
        Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
        Nothing,
        Int,
      ] => ZIO[
        Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
        Nothing,
        Int,
      ],
      shared: Option[Ref[ProjectGraph]],
      plugins: Option[histos.load.PluginRuntime] = None,
  ): ZIO[zio.Scope, ResolveError, Session] =
    for
      callerScope <- ZIO.scope
      buildScala  <- BuildCompiler.version
      phase       <- Ref.make[Phase](Phase.New)
      current     <- shared match
        case Some(ref) => ZIO.succeed(ref)
        case None      => Ref.make(graph)
      request  <- Ref.make(graph)
      captured <- Ref.make(Option.empty[DependencyLock])
    yield Session.start(
      buildScala,
      repo,
      jdk,
      runtimes,
      buildClasspath,
      notify,
      build,
      phase,
      gate,
      current,
      request,
      captured,
      callerScope,
      plugins,
    )

  object Session:
    private[Bsp] def start(
        buildScala: ScalaVersion,
        repo: Path,
        jdk: JdkRuntime,
        runtimes: Runtimes,
        buildClasspath: List[Path],
        notify: String => UIO[Unit],
        build: BuildFileNotes,
        phase: Ref[Phase],
        gate: ZIO[
          Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
          Nothing,
          Int,
        ] => ZIO[
          Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
          Nothing,
          Int,
        ],
        current: Ref[ProjectGraph],
        request: Ref[ProjectGraph],
        captured: Ref[Option[DependencyLock]],
        callerScope: zio.Scope,
        plugins: Option[histos.load.PluginRuntime],
    ): Session =
      new Session(
        buildScala,
        repo,
        jdk,
        runtimes,
        buildClasspath,
        notify,
        build,
        phase,
        gate,
        current,
        request,
        captured,
        callerScope,
        plugins,
      )

  final class Session private (
      BuildScala: ScalaVersion,
      repo: Path,
      jdk: JdkRuntime,
      runtimes: Runtimes,
      buildClasspath: List[Path],
      notify: String => UIO[Unit],
      build: BuildFileNotes,
      phase: Ref[Phase],
      gate: ZIO[
        Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
        Nothing,
        Int,
      ] => ZIO[
        Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
        Nothing,
        Int,
      ],
      current: Ref[ProjectGraph],
      request: Ref[ProjectGraph],
      captured: Ref[Option[DependencyLock]],
      callerScope: zio.Scope,
      plugins: Option[histos.load.PluginRuntime],
  ):
    /** Rewrite `.bsp/histos.json` when the build fingerprint changes. The fiber ends with the session scope. */
    def follow: ZIO[zio.Scope, Nothing, Unit] =
      Connection.follow(repo)

    /** One request sees the graph it started with. A later swap does not rewrite it. The JDK and Node are the ones
      * captured when the session opened.
      */
    def answer(
        payload: String
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      current.get.flatMap(graph => answer(graph, buildClasspath, payload))

    /** `classpath` is the build file classpath of the generation this request adopted. */
    def answer(
        seen: ProjectGraph,
        classpath: List[Path],
        payload: String,
        activePlugins: Option[histos.load.PluginRuntime] = plugins,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      for
        requested <- Ref.make(seen)
        lock      <- Ref.make(Option.empty[DependencyLock])
        session = Session.start(
          BuildScala,
          repo,
          jdk,
          runtimes,
          classpath,
          notify,
          build,
          phase,
          gate,
          current,
          requested,
          lock,
          callerScope,
          activePlugins,
        )
        answer <- session.read(payload)
      yield answer

    /** Kinds are BSP's created (1), changed (2), and deleted (3). */
    def changed(
        previous: ProjectGraph,
        next: ProjectGraph,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Unit,
    ] =
      targetUris(previous).either.zip(targetUris(next).either).flatMap {
        case (Right(before), Right(after)) =>
          notify(
            Rpc.note(
              "buildTarget/didChange",
              Rpc.DidChange(Bsp.events(before, after)),
            )
          )
        case _ => ZIO.unit
      }

    private def read(
        payload: String
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      payload.fromJson[zio.json.ast.Json] match
        case Left(_) =>
          ZIO.succeed(Answer.Reply(failure(Rpc.RpcId.Absent, BspError.Parse)))
        case Right(json) =>
          json.as[Rpc.Incoming] match
            case Left(_) =>
              ZIO.succeed(
                Answer.Reply(failure(Rpc.RpcId.Absent, BspError.NotRequest))
              )
            case Right(incoming) =>
              val id = Rpc.idOf(incoming)
              incoming.method match
                case None =>
                  ZIO.succeed(Answer.Reply(failure(id, BspError.NoMethod)))
                case Some(name) =>
                  phase.get.flatMap(current => dispatch(current, id, name, incoming, incoming.id.isEmpty))

    private def dispatch(
        current: Phase,
        id: Rpc.RpcId,
        name: String,
        incoming: Rpc.Incoming,
        notification: Boolean,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      val asked = Method.from(name)
      (current, asked, notification) match
        case (_, Some(Method.Exit), _) =>
          ZIO.succeed(Answer.Stop(if current == Phase.Shutdown then 0 else 1))
        case (Phase.New, Some(Method.Initialize), false) =>
          Connection.version(repo).flatMap {
            case Some(value) =>
              phase.set(Phase.Ready).as(Answer.Reply(Rpc.ok(id, initialize(value))))
            case None =>
              ZIO.succeed(
                Answer.Reply(
                  failure(id, BspError.Io(IoFailure(repo.resolve(LauncherPin.file), IoFault.Read)))
                )
              )
          }
        case (Phase.New, _, true) =>
          ZIO.succeed(Answer.Quiet)
        case (Phase.New, _, _) =>
          ZIO.succeed(Answer.Reply(failure(id, BspError.NotInitialized)))
        case (Phase.Shutdown, _, true) =>
          ZIO.succeed(Answer.Quiet)
        case (Phase.Shutdown, _, _) =>
          ZIO.succeed(Answer.Reply(failure(id, BspError.ShutDown)))
        case (Phase.Ready, Some(Method.Initialized), _) =>
          ZIO.succeed(Answer.Quiet)
        case (Phase.Ready, Some(Method.Shutdown), false) =>
          phase.set(Phase.Shutdown).as(Answer.Reply(Rpc.ok(id, Rpc.NullResult())))
        case (Phase.Ready, Some(Method.Targets), false) =>
          reply(id, targets)
        case (Phase.Ready, Some(Method.Sources), false) =>
          sources(id, incoming)
        case (Phase.Ready, Some(Method.InverseSources), false) =>
          inverseSources(id, incoming)
        case (Phase.Ready, Some(Method.ScalacOptions), false) =>
          options(id, incoming)
        case (Phase.Ready, Some(Method.DependencySources), false) =>
          dependencySources(id, incoming)
        case (Phase.Ready, Some(Method.Compile), false) =>
          compile(id, incoming)
        case (Phase.Ready, Some(Method.MainClasses), false) =>
          mainClasses(id, incoming)
        case (Phase.Ready, Some(Method.TestClasses), false) =>
          testClasses(id, incoming)
        case (Phase.Ready, Some(Method.RunEnvironment), false) =>
          runEnvironment(id, incoming)
        case (Phase.Ready, Some(Method.TestEnvironment), false) =>
          testEnvironment(id, incoming)
        case (Phase.Ready, _, true) =>
          ZIO.succeed(Answer.Quiet)
        case (Phase.Ready, _, false) =>
          ZIO.succeed(Answer.Reply(failure(id, BspError.UnknownMethod(name))))

    private def sources(
        id: Rpc.RpcId,
        incoming: Rpc.Incoming,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      reply(
        id,
        uris(incoming).flatMap(found => ZIO.foreach(found)(sourceItem).map(Rpc.SourcesResult(_))),
      )

    private def inverseSources(
        id: Rpc.RpcId,
        incoming: Rpc.Incoming,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      reply(id, ZIO.fromEither(Rpc.inverseParams(incoming.params).left.map(fault)).flatMap(params => owners(params)))

    private def options(
        id: Rpc.RpcId,
        incoming: Rpc.Incoming,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      reply(
        id,
        uris(incoming).flatMap: found =>
          eachOrDrift(found)(scalac)((_, error) => noteLock(error).as(None)).map(Rpc.ScalacOptionsResult(_)),
      )

    private def dependencySources(
        id: Rpc.RpcId,
        incoming: Rpc.Incoming,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      reply(
        id,
        uris(incoming).flatMap(found => ZIO.foreach(found)(sourceJars).map(Rpc.DependencySourcesResult(_))),
      )

    private def compile(
        id: Rpc.RpcId,
        incoming: Rpc.Incoming,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      ZIO
        .fromEither(Rpc.compileParams(incoming.params).left.map(fault))
        .foldZIO(
          error => ZIO.succeed(Answer.Reply(failure(id, error))),
          params =>
            request.get.flatMap { graph =>
              val found = params.targets.map(_.uri)
              found.foldLeft[Either[BspError, List[Id]]](Right(Nil)) { (acc, uri) =>
                acc.flatMap(ids => named(uri, graph).map(ids :+ _))
              } match
                case Left(error) => ZIO.succeed(Answer.Reply(failure(id, error)))
                case Right(ids)  =>
                  gate(runCompile(ids)).map(status =>
                    Answer.Reply(
                      Rpc.ok(id, Rpc.CompileResult(status, params.originId))
                    )
                  )
            },
        )

    private def runCompile(
        ids: List[Id]
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Int,
    ] =
      val mains  = ids.collect { case id: Id.Main => id }
      val tests  = ids.collect { case id: Id.Test => id }
      val builds = ids.collect { case Id.Build => Id.Build }
      for
        mainStatus <- ZIO
          .foreach(mains.groupBy(_.platform).toList) { case (platform, group) =>
            compileMains(platform, group)
          }
          .map(worst)
        testStatus  <- ZIO.foreach(tests)(compileTest).map(worst)
        buildStatus <- ZIO.foreach(builds)(_ => compileBuild).map(worst)
      yield worst(List(mainStatus, testStatus, buildStatus))

    private def worst(codes: List[Int]): Int =
      if codes.contains(2) then 2 else 1

    private def opened[R, A](body: RemoteCache => ZIO[R, BspError, A]): ZIO[R, BspError, A] =
      ZIO.scoped:
        CacheConfig.processEnv.flatMap: env =>
          CacheConfig
            .open(env)
            .mapError(error => BspError.Toolchain(CompileError.Remote(error)))
            .flatMap(body)

    private def stages(
        graph: ProjectGraph,
        roots: List[histos.build.BuildNode],
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      histos.build.ExecutionProducts,
    ] =
      opened { remote =>
        ZIO.scoped {
          for
            lock    <- readLock
            runtime <- histos.build.BuildRuntime
              .open(plugins, parallelism = Parallelism.of(graph.parallelism))
              .provideSomeLayer(ZLayer.succeed(remote))
            completed <- runtime
              .ensure(
                histos.build.ExecutionRequest(
                  histos.zinc.CompileSession(repo, graph, jdk, runtimes.native, lock),
                  roots,
                  stageReport = (stage, feed) =>
                    feed match
                      case histos.zinc.CompileFeed.Diagnostic(module, version, platform, problem) =>
                        val uri = stage.scope match
                          case histos.plugin.SourceSet.Main => mainUri(repo, module.value, version, platform)
                          case histos.plugin.SourceSet.Test => testUri(repo, module.value, version, platform)
                        publish(uri, problem)
                      case histos.zinc.CompileFeed.Began(_, _, _) | histos.zinc.CompileFeed.Miss(_, _, _, _) |
                          histos.zinc.CompileFeed.Cache(_, _, _, _) | histos.zinc.CompileFeed.Pulse(_, _, _, _) |
                          histos.zinc.CompileFeed.Done(_) | histos.zinc.CompileFeed.Failed(_) =>
                        ZIO.unit,
                )
              )
              .provideEnvironment(zio.ZEnvironment(callerScope))
              .mapError(error => BspError.Tests(histos.testrun.TestFailures(error)))
          yield completed
        }
      }

    private def stage(id: Id.Main | Id.Test): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      histos.build.StageProduct,
    ] =
      val selected = id match
        case id: Id.Main =>
          histos.CompilationStage(histos.Cell(id.module.name, id.version, id.platform), histos.plugin.SourceSet.Main)
        case id: Id.Test =>
          histos.CompilationStage(histos.Cell(id.module.name, id.version, id.platform), histos.plugin.SourceSet.Test)
      request.get
        .flatMap(graph => stages(graph, List(histos.build.BuildNode.Compile(selected))))
        .flatMap(products =>
          ZIO
            .fromEither(products.require(selected))
            .mapError(error => BspError.Tests(histos.testrun.TestFailures(error)))
        )

    private def compileMains(
        platform: Platform,
        group: List[Id.Main],
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Int,
    ] =
      request.get.flatMap { graph =>
        val batches = group
          .groupBy(_.version)
          .toList
          .map:
            case (version, ids) =>
              (Bsp.once(ids.map(id => id.module.name -> version)), ids)
        ZIO
          .foreach(batches): batch =>
            val (cells, ids) = batch
            feed(graph, platform, cells, ids)
          .map(worst)
      }

    /** One platform and one Scala version. Names are already unique, so selection cannot report a duplicate. */
    private def feed(
        graph: ProjectGraph,
        platform: Platform,
        cells: List[(ProjectName, ScalaVersion)],
        ids: List[Id],
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Int,
    ] =
      val roots = cells.map { (module, version) =>
        histos.build.BuildNode.Compile(
          histos.CompilationStage(histos.Cell(module, version, platform), histos.plugin.SourceSet.Main)
        )
      }
      (ZIO.foreachDiscard(ids)(id => clear(targetUri(id))) *> stages(graph, roots).unit).either.flatMap(statusOf)

    private def compileTest(
        id: Id.Test
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Int,
    ] =
      (clear(targetUri(id)) *> stage(id).unit).either.flatMap(statusOf)

    private def compileBuild: ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Int,
    ] =
      val uri = buildUri
      (clear(uri) *> build(buildClasspath).mapError(BspError.Build(_))).either.flatMap {
        case Left(error)  => log(CompileSeverity.Error, error.message).as(2)
        case Right(notes) =>
          ZIO
            .foreachDiscard(notes.problems)(problem => publish(uri, problem))
            .as(if notes.failed then 2 else 1)
      }

    private def statusOf(result: Either[BspError, Unit]): UIO[Int] =
      result match
        case Left(error) => log(CompileSeverity.Error, error.message).as(2)
        case Right(_)    => ZIO.succeed(1)

    private def uris(incoming: Rpc.Incoming): IO[BspError, List[String]] =
      ZIO.fromEither(Rpc.targets(incoming.params).left.map(fault))

    private def fault(decoded: Rpc.ParamsDecode): BspError =
      decoded match
        case Rpc.ParamsDecode.Missing  => BspError.Params(ParamFault.Missing)
        case Rpc.ParamsDecode.Rejected => BspError.Params(ParamFault.Rejected)

    /** One lock drift becomes a diagnostic. Every other fault still fails the batch. */
    private def eachOrDrift[A](
        found: List[String]
    )(
        one: String => ZIO[
          Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
          BspError,
          A,
        ]
    )(
        drifted: (String, BspError) => UIO[Option[A]]
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      List[A],
    ] =
      ZIO.foldLeft(found)(List.empty[A]): (acc, uri) =>
        one(uri)
          .map(acc :+ _)
          .catchSome:
            case error if lockDrift(error) =>
              drifted(uri, error).map(acc ++ _.toList)

    private def lockDrift(error: BspError): Boolean =
      error match
        case BspError.Resolve(ResolveError.LockDrift(_, _, _, _, _))                     => true
        case BspError.Lock(ResolveError.LockDrift(_, _, _, _, _))                        => true
        case BspError.Tests(ModuleTestError.Lock(ResolveError.LockDrift(_, _, _, _, _))) => true
        case BspError.Tests(ModuleTestError.Compile(GraphCompileError.Lock(ResolveError.LockDrift(_, _, _, _, _)))) =>
          true
        case BspError.Sources(GraphCompileError.Lock(ResolveError.LockDrift(_, _, _, _, _)))       => true
        case BspError.Run(histos.program.ProgramError.Lock(ResolveError.LockDrift(_, _, _, _, _))) => true
        case _                                                                                     => false

    private def noteLock(error: BspError): UIO[Unit] =
      val hint    = BspConsent.updateHint
      val text    = error.message
      val message = if text.contains(hint) then text else s"$text Run `$hint`."
      val file    = repo.resolve("histos.scala")
      notify(
        Rpc.note(
          "build/publishDiagnostics",
          Rpc.PublishDiagnostics(
            Rpc.TextDocument(fileUri(file)),
            Rpc.TargetId(buildUri),
            List(
              Rpc.Diagnostic(
                Rpc.Range(Rpc.Position(0, 0), Rpc.Position(0, 1)),
                1,
                ServerName,
                message,
              )
            ),
            false,
          ),
        )
      )

    private def reply[A: JsonCodec](
        id: Rpc.RpcId,
        body: ZIO[
          Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
          BspError,
          A,
        ],
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      body.fold(
        error => Answer.Reply(failure(id, error)),
        value => Answer.Reply(Rpc.ok(id, value)),
      )

    private def scalac(
        uri: String
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      Rpc.ScalacOptionsItem,
    ] =
      parsed(uri) {
        case Id.Build =>
          ZIO.succeed(
            Rpc.ScalacOptionsItem(
              Rpc.TargetId(uri),
              SemanticDb.argv(repo, BuildScala),
              buildClasspath.map(fileUri),
              directoryUri(repo),
            )
          )
        case id: Id.Main =>
          editorClasspath(id.module, id.version, id.platform, ClasspathScope.Compile).map: paths =>
            Rpc.ScalacOptionsItem(
              Rpc.TargetId(uri),
              id.module.flags.argv(Some(id.version)) ++ editorSemantic(id.module, repo, id.version),
              paths.map(fileUri),
              fileUri(
                GraphCompile.classesDir(
                  repo,
                  id.module.name,
                  id.version,
                  id.platform,
                )
              ),
            )
        case id: Id.Test =>
          editorClasspath(id.module, id.version, id.platform, ClasspathScope.Test).map: paths =>
            Rpc.ScalacOptionsItem(
              Rpc.TargetId(uri),
              id.module.flags.argv(Some(id.version)) ++ editorSemantic(id.module, repo, id.version),
              paths.map(fileUri),
              fileUri(
                TestCompile.testClasses(
                  repo,
                  id.module.name,
                  id.version,
                  id.platform,
                )
              ),
            )

      }

    /** The presentation compiler sees the requested JS library tool cell. Compile hashes and test products do not. */
    private def editorClasspath(
        module: Module,
        version: ScalaVersion,
        platform: Platform,
        scope: ClasspathScope,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      List[Path],
    ] =
      for
        paths     <- assembled(module, version, platform, scope)
        libraries <- platform match
          case Platform.Jvm | Platform.Native => ZIO.succeed(Nil)
          case Platform.Js                    =>
            withTools(ScalaJs.libraries(version, module.jsVersion).mapError(BspError.Toolchain(_)))
      yield (paths ++ libraries).distinct

    private def assembled(
        module: Module,
        version: ScalaVersion,
        platform: Platform,
        scope: ClasspathScope,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      List[Path],
    ] =
      for
        graph <- request.get
        lock  <- readLock
        paths <- scope match
          case ClasspathScope.Compile =>
            val modules = modulesOf(graph)
            withTools(
              UpstreamCells
                .read(
                  module,
                  Module.chain(module, modules, platform),
                  version,
                  platform,
                  UpstreamCells.declared(repo, modules, platform),
                )
                .flatMap { upstream =>
                  ZIO.serviceWithZIO[histos.zinc.CompileMemo] { memo =>
                    memo.note(lock).flatMap { stamped =>
                      memo.classpath(
                        repo,
                        module,
                        upstream,
                        version,
                        platform,
                        stamped.lock,
                        BuildResolvers(graph.resolvers),
                        scope,
                        stamped.stamp,
                        ApiDep.modules(graph),
                      )
                    }
                  }
                }
                .mapError(compiled)
                .map(_.paths)
            )
          case ClasspathScope.Test =>
            assembledTest(graph, module, version, platform, lock)
      yield paths

    private def assembledTest(
        graph: ProjectGraph,
        module: Module,
        version: ScalaVersion,
        platform: Platform,
        lock: DependencyLock,
    ): ZIO[Environment, BspError, List[Path]] =
      val stage    = histos.CompilationStage(histos.Cell(module.name, version, platform), histos.plugin.SourceSet.Test)
      val modules  = modulesOf(graph)
      val declared = modules.flatMap { item =>
        for
          scala  <- item.versions.all
          target <- item.platforms.all
        yield (item.name, scala, target) -> TestCompile.testClasses(repo, item.name, scala, target)
      }.toMap
      for
        inherited <- ZIO.fromEither(scopedStages(graph, stage)).mapError(scopedGraph)
        chain = inherited
          .filter(_.scope == histos.plugin.SourceSet.Test)
          .flatMap(stage => modules.find(_.name == stage.cell.module))
          .distinct
        main     <- assembled(module, version, platform, ClasspathScope.Compile)
        selected <- withTools(UpstreamCells.read(module, chain, version, platform, declared).mapError(compiled))
        upstream <- ZIO.foreach(selected) { cell =>
          assembled(cell.module, cell.version, platform, ClasspathScope.Test).map(cell.classes :: _)
        }
        own <- withTools(
          histos.zinc.ScalacClasspath
            .of(
              repo,
              module,
              Nil,
              version,
              platform,
              lock,
              BuildResolvers(graph.resolvers),
              ClasspathScope.Test,
              ApiDep.modules(graph),
            )
            .mapError(compiled)
        )
      yield (GraphCompile.classesDir(repo, module.name, version, platform) ::
        (main ++ upstream.flatten ++ own.paths)).distinct

    private def scopedGraph(error: histos.build.BuildDagError): BspError =
      BspError.Tests(ModuleTestError.Scoped(histos.testrun.TestFailures.graph(error)))

    /** Producer prerequisites are build ordering, not compiler classpath inputs. */
    private def scopedStages(
        graph: ProjectGraph,
        stage: histos.CompilationStage,
    ): Either[histos.build.BuildDagError, List[histos.CompilationStage]] =
      import histos.build.{BuildDag, BuildNode}
      val root = BuildNode.Compile(stage)
      BuildDag.plan(graph, List(root)).flatMap { plan =>
        def visit(
            node: BuildNode,
            seen: List[histos.CompilationStage],
        ): Either[histos.build.BuildDagError, List[histos.CompilationStage]] =
          plan.dependencies(node).flatMap { dependencies =>
            dependencies
              .collect { case BuildNode.Compile(stage) => stage }
              .foldLeft[Either[histos.build.BuildDagError, List[histos.CompilationStage]]](Right(seen)) {
                (acc, child) =>
                  acc.flatMap { found =>
                    if found.contains(child) then Right(found)
                    else visit(BuildNode.Compile(child), found :+ child)
                  }
              }
          }
        visit(root, Nil)
      }

    private def compiled(error: GraphCompileError): BspError =
      error match
        case GraphCompileError.Lock(found)            => BspError.Resolve(found)
        case GraphCompileError.LockRead(path)         => BspError.LockRead(path)
        case GraphCompileError.Failed(_, _, _, found) => BspError.Toolchain(found)
        case found @ (GraphCompileError.Runtime(_) | GraphCompileError.Target(_) | GraphCompileError.UnknownCell(
              _,
              _,
            ) | GraphCompileError.NoRoot(_) | GraphCompileError.NoSources(_, _) | GraphCompileError.MissingUpstream(
              _,
              _,
              _,
              _,
            ) | GraphCompileError.IncompatibleUpstream(_, _, _, _, _) | GraphCompileError.Cycle(_) |
            GraphCompileError.RootRead(_) | GraphCompileError.Output(_) | GraphCompileError.Assets(_, _, _, _) |
            GraphCompileError.Cells(_) | GraphCompileError.Recipe(_) | GraphCompileError.ApiDependency(_)) =>
          BspError.Sources(found)

    private def withTools[A](
        effect: ZIO[
          Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService &
            LockedTools,
          BspError,
          A,
        ]
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      A,
    ] =
      request.get.flatMap(graph =>
        readLock.flatMap(lock =>
          ZIO.serviceWithZIO[histos.resolve.ResolutionService](report =>
            effect.provideSome[
              Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo &
                histos.resolve.ResolutionService
            ](
              zio.ZLayer.fromZIO(LockedTools.make(lock, graph, report))
            )
          )
        )
      )

    private def sourceJars(
        uri: String
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      Rpc.DependencySourcesItem,
    ] =
      parsed(uri) { id =>
        jarsOf(id)
          .flatMap(paths => ZIO.foreach(paths)(oneSource).map(_.flatten))
          .map: sources =>
            Rpc.DependencySourcesItem(Rpc.TargetId(uri), sources.map(fileUri))

      }
    private def jarsOf(
        id: Id
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      List[SourceAsk],
    ] =
      id match
        case Id.Build =>
          ZIO.succeed(buildClasspath.flatMap(runtimeAsk(BuildScala, _)))
        case Id.Main(module, version, platform) =>
          lockedAsks(module, version, platform, test = false)
        case Id.Test(module, version, platform) =>
          lockedAsks(module, version, platform, test = true)

    private def lockedAsks(
        module: Module,
        version: ScalaVersion,
        platform: Platform,
        test: Boolean,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      List[SourceAsk],
    ] =
      for
        lock    <- readLock
        library <- withTools(
          JvmCompile.runtime(version).mapError(BspError.Toolchain(_))
        )
      yield
        val scope =
          if test && Dep.select(module.testDependencies, platform).nonEmpty then ClasspathScope.Test
          else ClasspathScope.Compile
        val locked = lock.cells
          .collectFirst {
            case cell
                if cell.module == module.name && cell.scalaVersion == version && cell.platform == platform && cell.scope == scope =>
              cell.artifacts
          }
          .getOrElse(Nil)
        locked.map(ask) ++ library.flatMap(runtimeAsk(version, _))

    private def ask(artifact: LockedArtifact): SourceAsk =
      SourceAsk(
        artifact.organization,
        artifact.name,
        artifact.revision,
        artifact.repository,
      )

    private def runtimeAsk(
        version: ScalaVersion,
        path: Path,
    ): Option[SourceAsk] =
      Option(path.getFileName).map(_.toString) match
        case Some(name) if name.startsWith("scala3-library") =>
          Some(
            SourceAsk(
              "org.scala-lang",
              "scala3-library_3",
              version.value,
              Repository.Central,
            )
          )
        case Some(name) if name.startsWith("scala-library") =>
          Some(
            SourceAsk(
              "org.scala-lang",
              "scala-library",
              version.value,
              Repository.Central,
            )
          )
        case _ => None

    private def oneSource(
        ask: SourceAsk
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Option[Path],
    ] =
      ZIO
        .serviceWithZIO[Resolve](
          _.sources(ask.organization, ask.name, ask.revision, ask.repository)
        )
        .either
        .map:
          case Right(artifact) => Some(artifact.path)
          case Left(_)         => None

    private def readLock: ZIO[ResolutionService, BspError, DependencyLock] =
      ZIO.serviceWithZIO[ResolutionService](_.current).tap(lock => captured.set(Some(lock)))

    private def mainClasses(
        id: Rpc.RpcId,
        incoming: Rpc.Incoming,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      reply(
        id,
        uris(incoming).flatMap(found => ZIO.foreach(found)(mainClassItem).map(Rpc.ScalaMainClassesResult(_))),
      )

    private def testClasses(
        id: Rpc.RpcId,
        incoming: Rpc.Incoming,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      reply(
        id,
        uris(incoming).flatMap: found =>
          eachOrDrift(found)(testClassItem)((uri, error) =>
            noteLock(error).as(Some(Rpc.ScalaTestClassesItem(Rpc.TargetId(uri), Nil, None)))
          ).map(Rpc.ScalaTestClassesResult(_)),
      )

    private def runEnvironment(
        id: Rpc.RpcId,
        incoming: Rpc.Incoming,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      reply(
        id,
        uris(incoming).flatMap(found => ZIO.foreach(found)(runItem).map(Rpc.JvmEnvironmentResult(_))),
      )

    private def testEnvironment(
        id: Rpc.RpcId,
        incoming: Rpc.Incoming,
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      Nothing,
      Answer,
    ] =
      reply(
        id,
        uris(incoming).flatMap(found => ZIO.foreach(found)(testItem).map(Rpc.JvmEnvironmentResult(_))),
      )

    private def mainClassItem(
        uri: String
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      Rpc.ScalaMainClassesItem,
    ] =
      parsed(uri) {
        case id: Id.Main =>
          val named   = id.module.application.toList.map(_.value)
          val classes = GraphCompile.classesDir(
            repo,
            id.module.name,
            id.version,
            id.platform,
          )
          discovered(classes).map: found =>
            val names = (named ++ found).distinct.sorted
            Rpc.ScalaMainClassesItem(
              Rpc.TargetId(uri),
              names.map(name => Rpc.ScalaMainClass(name, Nil, Nil)),
            )
        case _ =>
          ZIO.succeed(Rpc.ScalaMainClassesItem(Rpc.TargetId(uri), Nil))

      }

    /** A missing classes directory discovers nothing. The build file's main is added by the caller. */
    private def discovered(classes: Path): IO[BspError, List[String]] =
      ZIO
        .attemptBlocking(Files.isDirectory(classes))
        .mapError(_ => BspError.Io(IoFailure(classes, IoFault.Stat)))
        .flatMap:
          case false => ZIO.succeed(Nil)
          case true  => EntryPoints.mains(classes).mapError(BspError.Mains(_))

    private def testClassItem(
        uri: String
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      Rpc.ScalaTestClassesItem,
    ] =
      parsed(uri) {
        case id: Id.Test =>
          suites(id).map: found =>
            Rpc.ScalaTestClassesItem(
              Rpc.TargetId(uri),
              found.names,
              found.framework,
            )
        case _ =>
          ZIO.succeed(Rpc.ScalaTestClassesItem(Rpc.TargetId(uri), Nil, None))

      }
    private def runItem(
        uri: String
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      Rpc.JvmEnvironmentItem,
    ] =
      parsed(uri) {
        case id: Id.Main =>
          val (directory, variables) = Bsp.editorEnv(repo, runtimes.env)
          for
            product <- stage(id)
            lock    <- readLock
            modules <- graphModules
            seen    <- request.get
            paths   <- withTools(
              Program
                .classpath(
                  repo,
                  modules,
                  id.module,
                  product.compiled,
                  lock,
                  BuildResolvers(seen.resolvers),
                )
                .mapError(BspError.Run(_))
            )
          yield Rpc.JvmEnvironmentItem(
            Rpc.TargetId(uri),
            paths.map(fileUri),
            Nil,
            directory,
            variables,
          )
        case _ => ZIO.fail(BspError.NotMain)

      }
    private def testItem(
        uri: String
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      Rpc.JvmEnvironmentItem,
    ] =
      parsed(uri) {
        case id: Id.Test =>
          for
            _       <- ZIO.fromEither(TestCompile.launchProvider(id.module)).mapError(BspError.Tests(_))
            product <- stage(id)
          yield
            val (directory, variables) = Bsp.editorEnv(repo, runtimes.env)
            Rpc.JvmEnvironmentItem(Rpc.TargetId(uri), product.classpath.map(fileUri), Nil, directory, variables)
        case _ => ZIO.fail(BspError.NotTest)
      }

    private final case class Suites(
        names: List[String],
        framework: Option[String],
    )

    /** Compiled suites when the classes directory exists. An uncompiled target is an empty list, not an error.
      */
    private def suites(
        id: Id.Test
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      Suites,
    ] =
      id.module.test match
        case Some(main) => ZIO.succeed(Suites(List(main.value), None))
        case None       =>
          TestCompile.launchProvider(id.module) match
            case Left(_)               => ZIO.succeed(Suites(Nil, None))
            case Right(None)           => ZIO.succeed(Suites(Nil, None))
            case Right(Some(provider)) =>
              stage(id).flatMap { product =>
                SuiteNames
                  .discover(product.classes, product.classpath, provider.framework.value)
                  .mapError(BspError.Shapes(_))
                  .map {
                    case SuiteNames.Found.Suites(names) => Suites(names, Some(frameworkName(provider)))
                    case SuiteNames.Found.Unseen        => Suites(Nil, Some(frameworkName(provider)))
                  }
              }

    private def frameworkName(provider: TestProvider): String =
      if provider.framework.value == TestProvider.Zio.framework.value then "ZIO Test"
      else provider.framework.value

    private def sourceItem(uri: String): ZIO[Environment, BspError, Rpc.SourcesItem] =
      parsed(uri) { id =>
        filesOf(id).map: paths =>
          Rpc.SourcesItem(
            Rpc.TargetId(uri),
            paths.map(path => Rpc.SourceItem(fileUri(path), 1, false)),
          )

      }
    private def owners(params: Rpc.InverseSourcesParams): ZIO[Environment, BspError, Rpc.InverseSourcesResult] =
      documentPath(params.textDocument.uri) match
        case None        => ZIO.succeed(Rpc.InverseSourcesResult(Nil))
        case Some(asked) =>
          request.get.flatMap: graph =>
            val cells = cellsOf(graph)
            val ids   =
              cells.flatMap: cell =>
                List(
                  Id.Main(cell.module, cell.version, cell.platform),
                  Id.Test(cell.module, cell.version, cell.platform),
                )
              :+ Id.Build
            ZIO
              .foldLeft(ids)(List.empty[String]): (acc, id) =>
                filesOf(id).map: paths =>
                  val hit = paths.exists(path => path.toAbsolutePath.normalize == asked)
                  if hit then acc :+ targetUri(id) else acc
              .map(found => Rpc.InverseSourcesResult(found.distinct.map(Rpc.TargetId(_))))

    private def documentPath(uri: String): Option[Path] =
      scala.util
        .Try(java.net.URI.create(uri))
        .toOption
        .flatMap: parsed =>
          if parsed.getScheme == "file" then scala.util.Try(Path.of(parsed).toAbsolutePath.normalize).toOption
          else None

    private def filesOf(id: Id): ZIO[Environment, BspError, List[Path]] =
      def selected(module: Module, version: ScalaVersion, platform: Platform, scope: histos.plugin.SourceSet) =
        request.get.flatMap { graph =>
          val stage = histos.CompilationStage(histos.Cell(module.name, version, platform), scope)
          ZIO.scoped {
            for
              views <- ZIO.foreach(histos.zinc.Emitted.producers(graph, stage)) { task =>
                plugins match
                  case None          => ZIO.succeed(Nil)
                  case Some(runtime) =>
                    runtime
                      .generated(task)
                      .map(_.values.map { location =>
                        histos.zinc.GeneratedLocation(
                          histos.zinc.GeneratedRootId(task, location.output.name),
                          location.output.kind,
                          location.path,
                        )
                      })
                      .catchSome { case histos.load.PluginFault.MissingProduct(_) => ZIO.succeed(Nil) }
                      .mapError(error => BspError.Tests(ModuleTestError.Plugin(error)))
              }
              files <- histos.zinc.StageRoots
                .of(graph)
                .readSources(repo, stage, histos.zinc.GeneratedRoots.Listed(views.flatten))
                .mapError(error => BspError.Tests(ModuleTestError.Scoped(histos.testrun.TestFailures.root(error))))
            yield files.sources.map(_.path)
          }
        }
      id match
        case Id.Build                           => request.get.flatMap(buildSources)
        case Id.Main(module, version, platform) => selected(module, version, platform, histos.plugin.SourceSet.Main)
        case Id.Test(module, version, platform) => selected(module, version, platform, histos.plugin.SourceSet.Test)

    private def buildSources(graph: ProjectGraph): IO[BspError, List[Path]] =
      for
        script     <- presentFile(repo.resolve("histos.scala"))
        catalog    <- presentFile(repo.resolve("histos.plugins.scala"))
        strategies <- presentFile(repo.resolve("histos.strategies.scala"))
        plugins    <- pluginFiles(graph)
      yield (script.toList ++ catalog.toList ++ strategies.toList ++ plugins).distinctBy(
        _.toAbsolutePath.normalize.toString
      )

    private def presentFile(path: Path): IO[BspError, Option[Path]] =
      ZIO
        .attemptBlocking(Option.when(Files.isRegularFile(path))(path))
        .mapError(_ => BspError.Io(IoFailure(path, IoFault.Stat)))

    private def pluginFiles(graph: ProjectGraph): IO[BspError, List[Path]] =
      val modules = modulesOf(graph)
      val roots   = graph.coordinates.collect { case PluginCoordinate.Module(name) => name }.toSet
      if roots.isEmpty then ZIO.succeed(Nil)
      else
        val chosen = Module.closure(modules, roots).filter(_.platforms.all.contains(Platform.Jvm))
        ZIO.foldLeft(chosen)(List.empty[Path]): (acc, module) =>
          pluginVersion(module) match
            case None          => ZIO.succeed(acc)
            case Some(version) =>
              GraphCompile
                .sourceBase(repo, module, modules)
                .mapError(BspError.Sources(_))
                .flatMap:
                  case None       => ZIO.succeed(acc)
                  case Some(base) =>
                    onBoundary(base).flatMap:
                      case true  => ZIO.succeed(acc)
                      case false =>
                        histos.zinc.Sources
                          .select(base, version, Platform.Jvm)
                          .mapError(BspError.Toolchain(_))
                          .map(found => acc ++ found.filter(scalaSource))

    private def pluginVersion(module: Module): Option[ScalaVersion] =
      val versions = module.versions.all
      val host     = scala.util.Properties.versionNumberString
      versions
        .find(_.value == host)
        .orElse:
          versions match
            case only :: Nil => Some(only)
            case _           => None

    private def onBoundary(base: Path): IO[BspError, Boolean] =
      ZIO
        .attemptBlocking(definesHost(base) && buildClasspath.exists(hasHost))
        .mapError(_ => BspError.Io(IoFailure(base, IoFault.Walk)))

    /** A source tree is the host only when it already holds the host class file. A comment that names the trait is not
      * that file.
      */
    private def definesHost(base: Path): Boolean =
      Files.isRegularFile(base.resolve("histos").resolve("HistosBuild.class"))

    private def hasHost(jar: Path): Boolean =
      if !Files.isRegularFile(jar) then false
      else
        try
          val zip = new ZipFile(jar.toFile)
          try Option(zip.getEntry("histos/HistosBuild.class")).isDefined
          finally zip.close()
        catch case _: ZipException => false

    private def scalaSource(path: Path): Boolean =
      Option(path.getFileName).exists(_.toString.endsWith(".scala"))

    private def targets: ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      Rpc.BuildTargetsResult,
    ] =
      request.get.flatMap(graph => targetList(graph))

    private def targetUris(
        graph: ProjectGraph
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      List[String],
    ] =
      targetList(graph).map(_.targets.map(_.id.uri))

    private def targetList(
        graph: ProjectGraph
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      Rpc.BuildTargetsResult,
    ] =
      val cells    = cellsOf(graph)
      val versions = (cells.map(_.version) :+ BuildScala).distinct
      listed(graph, cells, versions)

    private def listed(
        graph: ProjectGraph,
        cells: List[Cell],
        versions: List[ScalaVersion],
    ): ZIO[
      Resolve & ContentStore & histos.zinc.Compilers & histos.zinc.CompileMemo & histos.resolve.ResolutionService,
      BspError,
      Rpc.BuildTargetsResult,
    ] =
      for
        jars <- ZIO
          .foreach(versions)(version =>
            withTools(
              JvmCompile.scalaJars(version).mapError(BspError.Toolchain(_))
            ).map(version.value -> _)
          )
          .mapBoth(
            identity,
            _.toMap,
          )
        tests <- ZIO.foreach(cells) { cell =>
          val stage = histos.CompilationStage(
            histos.Cell(cell.module.name, cell.version, cell.platform),
            histos.plugin.SourceSet.Test,
          )
          val inventory = histos.zinc.StageRoots.of(graph)
          for
            roots <- ZIO
              .fromEither(inventory.inventory(stage))
              .mapError(error => BspError.Tests(ModuleTestError.Scoped(histos.testrun.TestFailures.root(error))))
            emitted = roots.exists(_.origin match
              case histos.zinc.StageOrigin.Generated(_, _) => true
              case _                                       => false)
            eligible <-
              if emitted then ZIO.succeed(true)
              else
                inventory
                  .read(repo, stage, histos.zinc.GeneratedRoots.Provided(Nil))
                  .mapError(error => BspError.Tests(ModuleTestError.Scoped(histos.testrun.TestFailures.root(error))))
                  .map(_.sources.nonEmpty)
          yield Option.when(eligible)(cell)
        }
        targets <- ZIO.foreach(
          cells.map[Id.Main | Id.Test](cell => Id.Main(cell.module, cell.version, cell.platform)) ++
            tests.flatten.map[Id.Main | Id.Test](cell => Id.Test(cell.module, cell.version, cell.platform))
        ) { id =>
          val stage = id match
            case Id.Main(module, version, platform) =>
              histos.CompilationStage(histos.Cell(module.name, version, platform), histos.plugin.SourceSet.Main)
            case Id.Test(module, version, platform) =>
              histos.CompilationStage(histos.Cell(module.name, version, platform), histos.plugin.SourceSet.Test)
          ZIO
            .fromEither(dependencyUris(graph, stage))
            .mapError(scopedGraph)
            .map(dependencies => shown(id, jars, dependencies))
        }
      yield Rpc.BuildTargetsResult(targets :+ shown(Id.Build, jars, Nil))

    private def shown(
        id: Id,
        jars: Map[String, List[Path]],
        dependencies: List[String],
    ): Rpc.BuildTarget =
      val (name, base, tags, version, platform, canTest, canRun) =
        id match
          case Id.Main(module, version, platform) =>
            (
              module.name.value,
              directoryUri(repo.resolve(module.baseDirectory)),
              List("library"),
              version,
              platformCode(platform),
              false,
              Bsp.canRun(module),
            )
          case Id.Test(module, version, platform) =>
            (
              s"${module.name.value}-test",
              directoryUri(repo.resolve(module.baseDirectory)),
              List("test"),
              version,
              platformCode(platform),
              true,
              false,
            )
          case Id.Build =>
            (
              "histos.scala",
              directoryUri(repo),
              List("library"),
              BuildScala,
              1,
              false,
              false,
            )
      Rpc.BuildTarget(
        Rpc.TargetId(targetUri(id)),
        name,
        base,
        tags,
        List("scala"),
        dependencies.map(Rpc.TargetId(_)),
        Rpc.TargetCapabilities(
          canCompile = true,
          canTest = canTest,
          canRun = canRun,
        ),
        "scala",
        Rpc.ScalaBuildTarget(
          "org.scala-lang",
          version.value,
          binary(version),
          platform,
          jars.getOrElse(version.value, Nil).map(fileUri),
        ),
      )

    private def cellsOf(graph: ProjectGraph): List[Cell] =
      val order = List(Platform.Jvm, Platform.Js, Platform.Native)
      graph.projects
        .collect { case module: Module => module }
        .flatMap: module =>
          module.versions.all.flatMap: version =>
            order
              .filter(module.platforms.all.contains)
              .map: platform =>
                Cell(module, version, platform)
        .sortBy(cell => (cell.module.name.value, cell.version.value, cell.platform.token))

    private def dependencyUris(
        graph: ProjectGraph,
        stage: histos.CompilationStage,
    ): Either[histos.build.BuildDagError, List[String]] =
      import histos.build.{BuildDag, BuildNode}
      val root = BuildNode.Compile(stage)
      BuildDag
        .plan(graph, List(root))
        .flatMap(_.dependencies(root))
        .map(_.collect { case BuildNode.Compile(dependency) =>
          dependency.scope match
            case histos.plugin.SourceSet.Main =>
              mainUri(repo, dependency.cell.module.value, dependency.cell.version, dependency.cell.platform)
            case histos.plugin.SourceSet.Test =>
              testUri(repo, dependency.cell.module.value, dependency.cell.version, dependency.cell.platform)
        })

    private def parsed[R, A](uri: String)(use: Id => ZIO[R, BspError, A]): ZIO[R, BspError, A] =
      request.get.flatMap(graph => ZIO.fromEither(named(uri, graph)).flatMap(use))

    private def named(uri: String, graph: ProjectGraph): Either[BspError, Id] =
      val names = modulesOf(graph).map(_.name.value).toSet
      target(repo, uri, names) match
        case TargetRef.Build                         => Right(Id.Build)
        case TargetRef.Main(name, version, platform) =>
          moduleNamed(graph, name).map(module => Id.Main(module, version, platform))
        case TargetRef.Test(name, version, platform) =>
          moduleNamed(graph, name).map(module => Id.Test(module, version, platform))
        case TargetRef.Unknown            => Left(BspError.UnknownTarget)
        case TargetRef.BadVersion(error)  => Left(BspError.Target(TargetFault.BadVersion(error)))
        case TargetRef.BadPlatform(error) => Left(BspError.Target(TargetFault.BadPlatform(error)))
        case TargetRef.BadScope(error)    => Left(BspError.Target(TargetFault.BadScope(error)))

    private def moduleNamed(graph: ProjectGraph, name: String): Either[BspError, Module] =
      modulesOf(graph).find(_.name.value == name) match
        case Some(module) => Right(module)
        case None         => Left(BspError.UnknownTarget)

    private def modulesOf(graph: ProjectGraph): List[Module] =
      graph.projects.collect { case module: Module => module }

    private def graphModules: UIO[List[Module]] =
      request.get.map(modulesOf)

    private def targetUri(id: Id): String =
      id match
        case Id.Main(module, version, platform) =>
          mainUri(repo, module.name.value, version, platform)
        case Id.Test(module, version, platform) =>
          testUri(repo, module.name.value, version, platform)
        case Id.Build => buildUri

    private def buildUri: String =
      Bsp.buildUri(repo)

    private def initialize(version: String): Rpc.InitializeResult =
      Rpc.InitializeResult(
        ServerName,
        version,
        BspVersion,
        Rpc.Capabilities(
          Rpc.CompileProvider(List("scala")),
          dependencySourcesProvider = true,
          inverseSourcesProvider = true,
          jvmRunEnvironmentProvider = true,
          jvmTestEnvironmentProvider = true,
          buildTargetChangedProvider = true,
        ),
      )

    /** Metals rejects a target id as a text document. Reset each source file.
      */
    private def clear(target: String): ZIO[Environment, BspError, Unit] =
      request.get.flatMap { graph =>
        named(target, graph) match
          case Right(id) =>
            filesOf(id).flatMap: files =>
              ZIO.foreachDiscard(files): file =>
                notify(
                  Rpc.note(
                    "build/publishDiagnostics",
                    Rpc.PublishDiagnostics(
                      Rpc.TextDocument(fileUri(file)),
                      Rpc.TargetId(target),
                      Nil,
                      true,
                    ),
                  )
                )
          case Left(BspError.UnknownTarget) => ZIO.unit
          case Left(error)                  => ZIO.fail(error)
      }

    private def publish(target: String, problem: CompileProblem): UIO[Unit] =
      Ranges.of(problem) match
        case None        => log(problem.severity, problem.message)
        case Some(range) =>
          val file = problem.path.map(fileUri).getOrElse(target)
          notify(
            Rpc.note(
              "build/publishDiagnostics",
              Rpc.PublishDiagnostics(
                Rpc.TextDocument(file),
                Rpc.TargetId(target),
                List(
                  Rpc.Diagnostic(
                    range,
                    severityCode(problem.severity),
                    ServerName,
                    problem.message,
                  )
                ),
                false,
              ),
            )
          )

    private def log(severity: CompileSeverity, message: String): UIO[Unit] =
      notify(
        Rpc.note(
          "build/logMessage",
          Rpc.LogMessage(severityCode(severity), message),
        )
      )

    private def severityCode(severity: CompileSeverity): Int =
      severity match
        case CompileSeverity.Error => 1
        case CompileSeverity.Warn  => 2
        case CompileSeverity.Info  => 3

    private def failure(id: Rpc.RpcId, error: BspError): String =
      Rpc.fail(id, error.code, error.message)
  end Session

  private enum Id:
    case Main(module: Module, version: ScalaVersion, platform: Platform)
    case Test(module: Module, version: ScalaVersion, platform: Platform)
    case Build

  private final case class Cell(
      module: Module,
      version: ScalaVersion,
      platform: Platform,
  )

  private final case class SourceAsk(
      organization: String,
      name: String,
      revision: String,
      repository: Repository,
  )

  private object Ranges:
    def of(problem: CompileProblem): Option[Rpc.Range] =
      (problem.path, problem.startLine, problem.startColumn) match
        case (Some(_), Some(line), Some(column)) =>
          val shift = problem.base match
            case PositionBase.Zinc  => 1
            case PositionBase.Dotty => 0
          val startLine   = math.max(0, line - shift)
          val startColumn = math.max(0, column - shift)
          val endLine0    =
            problem.endLine.fold(startLine)(value => math.max(0, value - shift))
          val endColumn0 = problem.endColumn.fold(startColumn)(value => math.max(0, value - shift))
          val samePoint  = endLine0 == startLine && endColumn0 <= startColumn
          val endColumn  = if samePoint then startColumn + 1 else endColumn0
          Some(
            Rpc.Range(
              Rpc.Position(startLine, startColumn),
              Rpc.Position(endLine0, endColumn),
            )
          )
        case _ => None

  /** Created is 1, changed is 2, deleted is 3. An id in both lists is changed.
    */
  def events(
      before: List[String],
      after: List[String],
  ): List[Rpc.BuildTargetEvent] =
    val previous = before.toSet
    val next     = after.toSet
    val created  = (next -- previous).toList.sorted.map(event(_, 1))
    val changed  = previous.intersect(next).toList.sorted.map(event(_, 2))
    val deleted  = (previous -- next).toList.sorted.map(event(_, 3))
    created ++ changed ++ deleted

  private def event(uri: String, kind: Int): Rpc.BuildTargetEvent =
    Rpc.BuildTargetEvent(Rpc.TargetId(uri), kind)

  private[bsp] def fileUri(path: Path): String =
    path.toAbsolutePath.normalize.toUri.toString

  private[bsp] def target(repo: Path, uri: String, modules: Set[String]): TargetRef =
    if uri == buildUri(repo) then TargetRef.Build
    else
      val prefix = directoryUri(repo)
      if !uri.startsWith(prefix) then TargetRef.Unknown
      else
        val rest  = uri.drop(prefix.length)
        val name  = rest.takeWhile(_ != '?')
        val query = queryOf(rest.drop(name.length))
        (query.get("scala"), query.get("platform"), query.get("scope")) match
          case (Some(scalaRaw), Some(platformRaw), Some(scopeRaw)) if modules.contains(name) =>
            ScalaVersion.from(scalaRaw) match
              case Left(error)    => TargetRef.BadVersion(error)
              case Right(version) =>
                Platform.from(platformRaw) match
                  case Left(error)     => TargetRef.BadPlatform(error)
                  case Right(platform) =>
                    scopeOf(scopeRaw) match
                      case Left(error)       => TargetRef.BadScope(error)
                      case Right(Scope.Main) => TargetRef.Main(name, version, platform)
                      case Right(Scope.Test) => TargetRef.Test(name, version, platform)
          case _ => TargetRef.Unknown

  private def scopeOf(raw: String): Either[ScopeFault, Scope] =
    scopes.find(_.wire == raw) match
      case Some(scope) => Right(scope)
      case None        => Left(ScopeFault.Unknown(raw))

  private def queryOf(raw: String): Map[String, String] =
    val text = if raw.startsWith("?") then raw.drop(1) else ""
    text
      .split("&")
      .toList
      .flatMap: part =>
        part.split("=", 2) match
          case Array(key, value) => Some(key -> value)
          case _                 => None
      .toMap

  private[bsp] def mainUri(repo: Path, name: String, version: ScalaVersion, platform: Platform): String =
    cellUri(repo, name, version, platform, Scope.Main)

  private[bsp] def testUri(repo: Path, name: String, version: ScalaVersion, platform: Platform): String =
    cellUri(repo, name, version, platform, Scope.Test)

  private def cellUri(
      repo: Path,
      name: String,
      version: ScalaVersion,
      platform: Platform,
      scope: Scope,
  ): String =
    s"${directoryUri(repo)}$name?scala=${version.value}&platform=${platform.token}&scope=${scope.wire}"

  private[bsp] def buildUri(repo: Path): String =
    s"${directoryUri(repo)}?build=histos.scala"

  private def directoryUri(path: Path): String =
    val text = fileUri(path)
    if text.endsWith("/") then text else s"$text/"

  private def binary(version: ScalaVersion): String =
    ScalaSeries.of(version) match
      case Some(ScalaSeries.Scala3)        => "3"
      case Some(ScalaSeries.Scala2(minor)) => s"2.$minor"
      case None                            => version.value

  private def editorSemantic(module: histos.Module, repo: Path, version: ScalaVersion): List[String] =
    module.semanticdb match
      case histos.SemanticDbMode.On  => SemanticDb.argv(repo, version)
      case histos.SemanticDbMode.Off => Nil

  private def platformCode(platform: Platform): Int =
    platform match
      case Platform.Jvm    => 1
      case Platform.Js     => 2
      case Platform.Native => 3
end Bsp
