package histos.build

import histos.cache.{ContentStore, LinkerStarts}
import histos.js.{JsLinkRequest, JsProducts}
import histos.load.{PluginFault, PluginRuntime, TaskInvocation}
import histos.plugin.{PluginArgs, PluginEvents, SourceSet}
import histos.resolve.{LockedTools, ResolutionService, Resolve}
import histos.schedule.{ActionCache, Histos, Parallelism, Pool, RemoteCache}
import histos.testrun.{ModuleTest, ModuleTestError, SessionFeed, TestCompile, TestFailures, TestRun, TestWorkers}
import histos.zinc.{CompileMemo, CompilerStarts, Compilers, GraphCompile}
import histos.{CompilationStage, Module}
import zio.{Scope, Tag, ZEnvironment, ZIO, ZLayer}
import zio.stream.ZStream

/** One command's compiler services and injectable leaves. Caller scope owns all generated read leases. */
final class BuildRuntime private (
    execution: BuildExecution[BuildRuntime.Env, ExecutionError],
    services: ZEnvironment[BuildRuntime.Env],
    prepared: ExecutionProducts,
):
  def ensure(request: ExecutionRequest): ZIO[Scope, ExecutionError, ExecutionProducts] =
    execution.ensure(request, prepared).provideSomeEnvironment[Scope](scope => services ++ scope)

  private[histos] def prepare(request: ExecutionRequest): ZIO[Scope, ExecutionError, BuildRuntime] =
    ensure(request).map(products => new BuildRuntime(execution, services, products))

  private[histos] def compileTask(
      request: ExecutionRequest,
      stage: CompilationStage,
      imported: List[StageProduct],
  ): ZIO[Scope, ExecutionError, StageProduct] =
    val initial = if imported.isEmpty then prepared else ExecutionProducts.compiled(imported)
    execution
      .ensure(request, initial)
      .provideSomeEnvironment[Scope](scope => services ++ scope)
      .flatMap(products => ZIO.fromEither(products.require(stage)))

  def tests(asked: TestRun): ZStream[Any, ModuleTestError, SessionFeed] =
    ZStream.unwrap:
      for
        lock  <- services.get[ResolutionService].current
        tools <- LockedTools.make(lock, asked.graph, services.get[ResolutionService]).provideEnvironment(services)
      yield ModuleTest
        .sessionWith(execution, asked, prepared)
        .provideEnvironment(services.add(tools))
        .mapError(TestFailures(_))
end BuildRuntime

object BuildRuntime:
  private[build] type Env = GraphCompile.Fed & ActionCache & LinkerStarts & TestWorkers & Pool

  def compileRoots(
      graph: histos.ProjectGraph,
      names: List[histos.ProjectName],
      platforms: histos.PlatformSelection,
      scala: histos.ScalaSelection = histos.ScalaSelection.All,
      sources: histos.CompileExtent = histos.CompileExtent.Main,
  ): Either[ModuleTestError, List[BuildNode]] =
    val selected = if names.isEmpty then Right(graph.projects.collect { case module: Module => module })
    else histos.select.Selection.select(graph, names).left.map(ModuleTestError.Target(_)).map(_.modules)
    selected.flatMap { modules =>
      modules.foldLeft[Either[ModuleTestError, List[BuildNode]]](Right(Nil)) { (acc, module) =>
        acc.flatMap { nodes =>
          val chosen = if names.isEmpty then Right(platforms.selected(module.platforms))
          else
            platforms
              .validate(module.name, module.platforms)
              .left
              .map(error =>
                ModuleTestError.Scoped(
                  histos.testrun.ScopedTestFailure.Selection(histos.testrun.TestSelectionError.Selection(error))
                )
              )
          val versions =
            if names.isEmpty then Right(scala.filter(module.versions.all))
            else
              scala
                .require(module.name, module.versions.all)
                .left
                .map(error =>
                  ModuleTestError.Scoped(
                    histos.testrun.ScopedTestFailure.Selection(histos.testrun.TestSelectionError.Selection(error))
                  )
                )
          val scope = sources match
            case histos.CompileExtent.Main        => SourceSet.Main
            case histos.CompileExtent.MainAndTest => SourceSet.Test
          chosen.flatMap(values =>
            versions.map(picked =>
              nodes ++ (for
                version  <- picked
                platform <- values
              yield BuildNode.Compile(CompilationStage(histos.Cell(module.name, version, platform), scope)))
            )
          )
        }
      }
    }

  /** The daemon's pool and memo, when this command is already inside them. A hit does not open another pool. */
  private def resident(ambient: ZEnvironment[Any], parallelism: Parallelism)(using
      Tag[Compilers],
      Tag[CompileMemo],
      Tag[CompilerStarts],
      Tag[LinkerStarts],
  ): ZLayer[Scope, Nothing, Compilers & CompileMemo & CompilerStarts & LinkerStarts] =
    val pool      = ambient.getDynamic[Compilers]
    val memo      = ambient.getDynamic[CompileMemo]
    val starts    = ambient.getDynamic[CompilerStarts]
    val linker    = ambient.getDynamic[LinkerStarts]
    val compilers = (pool, memo) match
      case (Some(found), Some(remembered)) => ZLayer.succeed(found) ++ ZLayer.succeed(remembered)
      case _                               => Compilers.live(parallelism.width) ++ CompileMemo.live
    val counted = starts match
      case Some(found) => ZLayer.succeed(found)
      case None        => CompilerStarts.live
    val linked = linker match
      case Some(found) => ZLayer.succeed(found)
      case None        => LinkerStarts.live
    compilers ++ counted ++ linked

  def open(
      plugins: Option[PluginRuntime],
      invocation: Option[TaskInvocation] = None,
      cache: Option[ActionCache] = None,
      parallelism: Parallelism = Parallelism.default,
  ): ZIO[Resolve & ContentStore & ResolutionService & RemoteCache & Scope, Nothing, BuildRuntime] =
    for
      resolve    <- ZIO.service[Resolve]
      store      <- ZIO.service[ContentStore]
      resolution <- ZIO.service[ResolutionService]
      remote     <- ZIO.service[RemoteCache]
      ambient    <- ZIO.environment[Any]
      compilers  <- resident(ambient, parallelism).build
      workers    <- ambient.getDynamic[TestWorkers] match
        case Some(found) => ZIO.succeed(found)
        case None        => TestWorkers.make(parallelism.width)
      pool      <- Pool.resident(parallelism)
      scheduler <- (ZLayer.succeed(pool) >>> Histos.live).build
      services = ZEnvironment(
        resolve,
        store,
        resolution,
        remote,
        cache.getOrElse(ContentStore.actions(store)),
      ) ++ ZEnvironment(workers) ++ ZEnvironment(pool) ++ compilers
      leaves = ExecutionLeaves[Env, ExecutionError](
        GraphCompile.stage,
        TestCompile.stage,
        (request, task, completed) =>
          plugins match
            case None          => ZIO.fail(ExecutionError.Plugin(PluginFault.MissingProduct(task)))
            case Some(runtime) =>
              val passed = invocation
                .filter(_.id == task)
                .getOrElse(
                  TaskInvocation(task, PluginArgs.empty, PluginRuntime.standIn(task), PluginEvents.closedInvocation)
                )
              runtime.generate(request, task, completed, passed),
        (request, cell, mode, completed) =>
          for
            product <- ZIO.fromEither(completed.require(CompilationStage(cell, SourceSet.Main)))
            module  <- ZIO
              .fromOption(request.session.graph.projects.collectFirst {
                case module: Module if module.name == cell.module => module
              })
              .orElseFail(ExecutionError.MissingProduct(BuildNode.Compile(CompilationStage(cell, SourceSet.Main))))
            resolution <- ZIO.service[ResolutionService]
            lock       <- resolution.current
            tools      <- LockedTools.make(lock, request.session.graph, resolution)
            main = module.application.fold(histos.pack.MainClass.trusted("histos.Exports"))(value =>
              histos.pack.MainClass.trusted(value.value)
            )
            linked <- JsProducts
              .link(
                JsLinkRequest(
                  cell.version,
                  main,
                  product.classpath,
                  JsProducts.work(request.session.repo, cell, mode),
                  request.session.jdk,
                  module.jsModule,
                  revision = module.jsVersion,
                  initialize = module.application.nonEmpty,
                  optimize = mode,
                )
              )
              .provideSomeLayer[Env](ZLayer.succeed(tools))
              .mapError(ExecutionError.Link(_))
          yield linked,
      )
    yield new BuildRuntime(new BuildExecution(leaves, scheduler.get[Histos]), services, ExecutionProducts.empty)
end BuildRuntime
