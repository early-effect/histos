package histos.cli

import histos.{
  PlannedAction,
  PlannedTask,
  ProjectAction,
  ProjectGraph,
  ProjectTaskJob,
  ProjectTaskPlan,
  Resolution,
  TaskHandoff,
  TaskTransfer,
  VerifyCheck,
  VerifyRun,
}
import histos.build.{
  BuildNode,
  BuildRuntime,
  ExecutionRequest,
  HandoffStore,
  HandoffValue,
  ProjectTaskBuild,
  StageProduct,
}
import histos.cache.ContentStore
import histos.jdk.Sha256
import histos.native.NativeOrigin
import histos.schedule.{CacheConfig, RemoteCache}
import histos.client.CallerFacts
import histos.jdk.Machine
import histos.load.{LoadedBuild, Loader}
import histos.plugin.{JobName, PluginArgs}
import histos.publish.ProofScope
import histos.resolve.{ResolutionService, Resolve, ResolveError}
import histos.schedule.Parallelism
import histos.server.{Call, Calls}
import histos.supply.{CommandRunner, DoctorSurface}
import histos.task.TaskId
import histos.testrun.{TestFilter, TestMode}
import histos.workflow.{DiffBase, WorkflowAction}
import histos.zinc.{CompileFeed, CompileMemo, CompileSession, Compilers, GraphCompile}

import java.nio.file.{Files, Path, StandardOpenOption}

import zio.{Config, IO, Scope, UIO, URIO, ZIO, ZLayer}

private[cli] object Verify:
  type Local             = Loader & Scope & Resolve & ContentStore & Machine & Stdio
  private type Needs     = Local & Compilers & CompileMemo
  private type TaskNeeds = Loader & Resolve & ContentStore & ResolutionService

  def run(repo: Path, apiJar: Path, job: Option[JobName])(using Appearance): URIO[Local, Completed] =
    (for
      loaded   <- ZIO.serviceWithZIO[Loader](_.load(repo, apiJar)).mapError(_.message)
      plan     <- ZIO.fromEither(ProjectTaskPlan(loaded.graph)).mapError(_.message)
      _        <- ZIO.fromEither(ProjectTaskBuild.validate(loaded.graph, plan)).mapError(_.message)
      selected <- ZIO.foreach(job)(name =>
        ZIO.fromOption(plan.jobs.find(_.name.key == name.key)).orElseFail(s"unknown verify job ${name.value}")
      )
      tasks = selected.fold(plan.tasks)(_.tasks)
      result <-
        if tasks.isEmpty then ZIO.succeed(passed("verify: no checks"))
        else
          for
            machine    <- ZIO.service[Machine]
            resolution <- ResolutionService.open(repo, loaded.graph).either
            initial    <- imports(repo, plan, selected)
            prepared   <- ZIO.foreach(Option.when(plan.foldsSuite(loaded.graph))(()))(_ =>
              prepare(repo, loaded, machine, resolution)
            )
            run = new Run(repo, loaded, machine, resolution, prepared)
            compile  <- run.compiler.memoize
            outcomes <- CompileMemo.provide(
              Compilers.provide(Parallelism.of(loaded.graph.parallelism).cpu)(
                schedule(tasks, initial)((task, products) => run.execute(task, products, compile))
              )
            )
            ok = outcomes.values.forall {
              case Outcome.Passed(_)                => true
              case Outcome.Failed | Outcome.Blocked => false
            }
            _ <- ZIO.whenDiscard(ok)(exports(repo, plan, selected, outcomes))
          yield Completed(if ok then CliExit.Success else CliExit.Failed, "", "", Playback.Heard)
    yield result).catchAll(error => ZIO.succeed(failed(error)))

  private def prepare(
      repo: Path,
      loaded: LoadedBuild,
      machine: Machine,
      resolution: Either[ResolveError, ResolutionService],
  ): ZIO[Local, String, BuildRuntime] =
    val graph = loaded.graph
    for
      _       <- zio.Console.printLine("verify: compiling main and test classes").ignore
      service <- ZIO.fromEither(resolution).mapError(_.message)
      jdk     <- GraphCompile.jdk(machine).mapError(_.message)
      roots   <- ZIO
        .fromEither(
          BuildRuntime.compileRoots(
            graph,
            Nil,
            histos.PlatformSelection.All,
            sources = histos.CompileExtent.MainAndTest,
          )
        )
        .mapError(_.message)
      lock    <- service.current
      process <- CacheConfig.processEnv
      remote  <- CacheConfig.open(process).mapError(_.message)
      runtime <- BuildRuntime
        .open(Some(loaded.plugins), parallelism = Parallelism.of(graph.parallelism))
        .provideSomeLayer[Local](ZLayer.succeed(service) ++ ZLayer.succeed(remote))
      session = CompileSession(repo, graph, jdk, NativeOrigin.read(machine.env), lock)
      ready <- runtime
        .prepare(ExecutionRequest(session, roots, reportCompile))
        .mapError(error => histos.testrun.TestFailures(error).message)
    yield ready

  private[cli] enum Outcome:
    case Passed(product: Option[StageProduct])
    case Failed, Blocked

  private[cli] type Outcomes = Map[JobName, Outcome]

  private[cli] def schedule[R](tasks: List[PlannedTask], initial: Outcomes)(
      execute: (PlannedTask, List[StageProduct]) => URIO[R, (Completed, Option[StageProduct])]
  ): URIO[R, Outcomes] =
    ZIO.foldLeft(tasks)(initial): (completed, task) =>
      val blocked = task.needs.filterNot(need =>
        completed.get(need.task.key).exists {
          case Outcome.Passed(product)          => need.handoff != Some(TaskHandoff.Product) || product.nonEmpty
          case Outcome.Failed | Outcome.Blocked => false
        }
      )
      val report = if blocked.nonEmpty then
        zio.Console
          .printLine(s"BLOCKED ${task.id.value}: ${blocked.map(_.task.value).mkString(", ")}")
          .ignore
          .as(Outcome.Blocked)
      else
        val products = task.needs.flatMap: need =>
          completed.get(need.task.key).collect {
            case Outcome.Passed(Some(product)) if need.handoff.contains(TaskHandoff.Product) => product
          }
        execute(task, products).flatMap: (done, product) =>
          val ok     = done.exit == CliExit.Success
          val status = if ok then "PASS" else "FAIL"
          emit(done) *> zio.Console
            .printLine(s"$status ${task.id.value}")
            .ignore
            .as(
              if ok then Outcome.Passed(product) else Outcome.Failed
            )
      report.map(outcome => completed.updated(task.id.key, outcome))

  private def imports(repo: Path, plan: ProjectTaskPlan, job: Option[ProjectTaskJob]): ZIO[Scope, String, Outcomes] =
    val cuts = plan.transfers.filter(transfer => job.exists(selected => transfer.to.contains(selected.name)))
    ZIO.foldLeft(cuts)(Map.empty[JobName, Outcome]): (seen, transfer) =>
      val digest = Config
        .string(HandoffStore.digestConfig(transfer))
        .mapOrFail(raw =>
          Sha256.from(raw).left.map(_ => Config.Error.InvalidData(message = "expected a SHA-256 handoff digest"))
        )
      for
        expected <- ZIO
          .config(digest)
          .mapError(_ => s"missing or malformed manifest digest for ${transfer.producer.id.value}")
        imported <- ZIO
          .serviceWithZIO[HandoffStore](_.open(transfer, repo, expected))
          .provideSomeLayer[Scope](HandoffStore.layer(HandoffStore.backend(transfer)))
          .mapError(error => s"import ${transfer.producer.id.value}: ${error.detail}")
      yield
        val key = transfer.producer.id.key
        imported match
          case HandoffValue.Receipt => if seen.contains(key) then seen else seen.updated(key, Outcome.Passed(None))
          case HandoffValue.Classes(product) => seen.updated(key, Outcome.Passed(Some(product)))
          case HandoffValue.Image(_)         => seen.updated(key, Outcome.Failed)

  private def exports(
      repo: Path,
      plan: ProjectTaskPlan,
      job: Option[ProjectTaskJob],
      outcomes: Outcomes,
  ): IO[String, Unit] =
    val cuts = plan.transfers.filter(transfer => job.exists(_.name == transfer.from))
    ZIO.whenDiscard(cuts.nonEmpty):
      val destination = Config
        .string("GITHUB_OUTPUT")
        .mapOrFail(raw =>
          try Right(Path.of(raw))
          catch
            case _: java.nio.file.InvalidPathException =>
              Left(Config.Error.InvalidData(message = "expected an output file path"))
        )
      for
        output <- ZIO.config(destination).mapError(_ => "project task exports require GITHUB_OUTPUT")
        rows   <- ZIO.foreach(cuts): transfer =>
          val classes = outcomes.get(transfer.producer.id.key).collect { case Outcome.Passed(value) => value }.flatten
          val product = transfer.handoff match
            case TaskHandoff.Receipt => ZIO.succeed(HandoffValue.Receipt)
            case TaskHandoff.Product =>
              ZIO
                .fromOption(classes.map(HandoffValue.Classes(_)))
                .orElseFail(
                  s"missing classes from ${transfer.producer.id.value}"
                )
          product
            .flatMap(value =>
              ZIO
                .serviceWithZIO[HandoffStore](_.stage(transfer, repo, value))
                .provideLayer(HandoffStore.layer(HandoffStore.backend(transfer)))
                .mapError(error => s"export ${transfer.producer.id.value}: ${error.detail}")
            )
            .map(sha => s"${transfer.token}-sha=${sha.value}\n")
        _ <- ZIO
          .attemptBlocking(Files.writeString(output, rows.mkString, StandardOpenOption.APPEND))
          .mapError(error => s"could not write handoff job outputs: $error")
      yield ()

  private def aggregate(results: List[Completed]): Completed =
    val exit = if results.forall(_.exit == CliExit.Success) then CliExit.Success else CliExit.Failed
    Completed(exit, "", "", Playback.Heard)

  private final class Run(
      repo: Path,
      loaded: LoadedBuild,
      machine: Machine,
      resolution: Either[ResolveError, ResolutionService],
      prepared: Option[BuildRuntime],
  )(using appearance: Appearance):
    private val graph: ProjectGraph = loaded.graph

    def stock(check: VerifyCheck): URIO[Needs, Completed] = check match
      case VerifyCheck.SupplyChain => supply
      case VerifyCheck.Workflow    => Cli.recorded(repo, Calls.workflow(repo, loaded, WorkflowAction.Check, _))
      case VerifyCheck.Versions    => task(TaskId.Versions.value)
      case VerifyCheck.SemverCheck => semver
      case VerifyCheck.Scaladoc    => task(TaskId.Doc.value)

    def compiler: ZIO[Local, String, (BuildRuntime, CompileSession)] =
      for
        service <- ZIO.fromEither(resolution).mapError(_.message)
        jdk     <- GraphCompile.jdk(machine).mapError(_.message)
        lock    <- service.current
        runtime <- prepared.fold(
          BuildRuntime
            .open(Some(loaded.plugins), parallelism = Parallelism.of(graph.parallelism))
            .provideSomeLayer[Local](ZLayer.succeed(service) ++ RemoteCache.off)
        )(ZIO.succeed(_))
      yield (runtime, CompileSession(repo, graph, jdk, NativeOrigin.read(machine.env), lock))

    def execute(
        planned: PlannedTask,
        products: List[StageProduct],
        compiler: ZIO[Local, String, (BuildRuntime, CompileSession)],
    ): URIO[Needs, (Completed, Option[StageProduct])] = planned.action match
      case PlannedAction.Stock(check)                          => stock(check).map(_ -> None)
      case PlannedAction.Declared(ProjectAction.Check(check))  => custom(check).map(_ -> None)
      case PlannedAction.Declared(ProjectAction.Compile(cell)) =>
        val stage = ProjectTaskBuild.stage(cell)
        (for
          (runtime, session) <- compiler
          product            <- runtime
            .compileTask(
              ExecutionRequest(session, List(BuildNode.Compile(stage)), reportCompile),
              stage,
              products,
            )
            .mapError(error => histos.testrun.TestFailures(error).message)
        yield (passed(s"compiled ${cell.module.value} ${cell.version.value} ${cell.platform.token}"), Some(product)))
          .catchAll(error => ZIO.succeed(failed(error) -> None))

    def custom(run: VerifyRun): URIO[Needs, Completed] = run match
      case VerifyRun.BuiltIn(name)         => task(name.value)
      case VerifyRun.Plugin(id)            => task(id.render)
      case VerifyRun.PluginBeforeTests(id) => task(id.render)
      case VerifyRun.Tests(selection)      =>
        withResolution: service =>
          withJdk(jdk =>
            Cli.recorded(
              repo,
              Calls.testPrepared(
                repo,
                graph,
                selection,
                Nil,
                TestMode.Run,
                TestFilter.empty,
                jdk,
                machine,
                _,
                loaded.plugins,
                prepared,
              ),
            )
          ).provideSomeLayer(ZLayer.succeed(service))

    private def task(id: String): URIO[Needs, Completed] =
      withResolution: service =>
        val args                                    = PluginArgs.empty
        val run: URIO[TaskNeeds & Stdio, Completed] =
          CallerFacts
            .cli(Call.Task(id, args), None, prompts = false)
            .flatMap: caller =>
              Cli.recorded(
                repo,
                say =>
                  Calls.taskPrepared(
                    repo,
                    graph,
                    loaded.plugins,
                    machine,
                    id,
                    args,
                    say,
                    Some(caller.context),
                    histos.plugin.PluginEvents.closedInvocation,
                    prepared,
                  ),
              )
        run.provideSomeLayer(ZLayer.succeed(service))

    private def semver: URIO[Needs, Completed] =
      withJdk: jdk =>
        DiffBase
          .resolve(repo, None)
          .flatMap: resolved =>
            ZIO
              .foreach(resolved.refName)(ref => Cli.proofScopeFor(repo, graph, ref).option)
              .map(_.flatten.getOrElse(ProofScope.All))
              .flatMap: scope =>
                Cli.recorded(
                  repo,
                  Calls.publishCheckPrepared(
                    repo,
                    graph,
                    machine,
                    jdk,
                    Nil,
                    scope,
                    _,
                    loaded.plugins.launcher,
                    Some(loaded.plugins),
                    prepared,
                  ),
                )

    private def supply: URIO[Needs, Completed] =
      val lock = graph.resolution match
        case Resolution.Solve => Nil
        case Resolution.Lock  =>
          List(Calls.checkLock(repo, graph, machine.native).fold(error => failed(error.message), passed(_)))
      val audit = Cli.depsLoaded(repo, graph, DepsAction.Audit(false)).tap(emit).tap(alertOnFailure)
      ZIO.foreach((doctor :: lock).map(_.tap(emit)) :+ audit)(identity).map(aggregate)

    private def alertOnFailure(result: Completed): URIO[Scope & Resolve & Stdio, Unit] =
      ZIO.whenDiscard(result.exit != CliExit.Success):
        ZIO
          .config(Config.string("GITHUB_EVENT_NAME").optional)
          .orElseSucceed(None)
          .flatMap:
            case Some("push" | "workflow_dispatch") => Cli.depsLoaded(repo, graph, DepsAction.Alert).flatMap(emit)
            case _                                  => ZIO.unit

    private def doctor: URIO[Stdio, Completed] =
      val request = DoctorSurface.Request(None, false, None, false, false, Nil, false)
      ZIO
        .config(Config.string("HISTOS_VERIFY_DOCTOR_TOKEN").optional)
        .orElseSucceed(None)
        .flatMap: token =>
          DoctorSurface
            .run(repo, graph, request, machine, appearance, token.filter(_.nonEmpty))
            .provideSomeLayer[Stdio](DoctorSurface.reads ++ CommandRunner.attached)
            .map: (code, text) =>
              if code == 0 then passed(text) else Completed(CliExit.Failed, text, "", Playback.Held)

    private def withResolution[R](use: ResolutionService => URIO[R, Completed]): URIO[R, Completed] =
      resolution.fold(error => ZIO.succeed(failed(error.message)), use)

    private def withJdk[R](use: histos.jdk.JdkRuntime => URIO[R, Completed]): URIO[R, Completed] =
      GraphCompile.jdk(machine).foldZIO(error => ZIO.succeed(failed(error.message)), use)
  end Run

  private def reportCompile(event: CompileFeed): UIO[Unit] = event match
    case CompileFeed.Diagnostic(_, _, _, problem) =>
      zio.Console.printLineError(histos.cli.Lines.located(problem)).ignore
    case _ => ZIO.unit

  private def failed(text: String): Completed = Completed(CliExit.Failed, "", text, Playback.Held)

  private def passed(text: String): Completed = Completed(CliExit.Success, text, "", Playback.Held)

  private def emit(done: Completed): UIO[Unit] = done.playback match
    case Playback.Heard => ZIO.unit
    case Playback.Held  =>
      ZIO.whenDiscard(done.out.nonEmpty)(zio.Console.printLine(done.out).ignore) *>
        ZIO.whenDiscard(done.err.nonEmpty)(zio.Console.printLineError(done.err).ignore)
end Verify
