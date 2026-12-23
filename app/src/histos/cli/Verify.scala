package histos.cli

import histos.{
  CompileExtent,
  PlannedAction,
  PlannedTask,
  ProjectAction,
  ProjectGraph,
  ProjectTaskJob,
  ProjectTaskPlan,
  Resolution,
  TaskHandoff,
  VerifyClean,
  TaskTransfer,
  TestSelection,
  VerifyCheck,
  VerifyRun,
}
import histos.build.{
  BuildEvent,
  BuildNode,
  BuildRuntime,
  ExecutionRequest,
  HandoffStore,
  HandoffValue,
  ProjectTaskBuild,
  StageProduct,
}
import histos.cache.ContentStore
import histos.jdk.{JdkRuntime, Machine, Sha256}
import histos.native.NativeOrigin
import histos.schedule.CacheConfig
import histos.load.{LoadedBuild, Loader}
import histos.plugin.{JobName, PluginArgs, PluginEvents}
import histos.publish.ProofScope
import histos.report.CallResult
import histos.resolve.{ResolutionService, Resolve}
import histos.schedule.Parallelism
import histos.server.{AliasCalls, Calls, Message, Say, ServerError}
import histos.supply.{CommandRunner, DoctorSurface}
import histos.task.TaskId
import histos.testrun.{TagName, TestEvidence, TestFilter, TestMode, TestStatus}
import histos.workflow.{DiffBase, WorkflowAction}
import histos.zinc.{CompileFeed, CompileMemo, CompileSession, Compilers}

import java.nio.file.{Files, Path, StandardOpenOption}

import zio.{Config, IO, Scope, UIO, URIO, ZIO, ZLayer}

private[histos] object Verify:
  type Local       = Loader & Scope & Resolve & ContentStore & Machine & Stdio
  private type Ran =
    Local & Compilers & CompileMemo & ResolutionService

  private final case class Lines(out: String => UIO[Unit], err: String => UIO[Unit])

  /** Runs the built-in alias in this JVM. One [[Message.Done]] leaves on `say`. The checks are the real commands. */
  def perform(
      repo: Path,
      loaded: LoadedBuild,
      machine: Machine,
      jdk: JdkRuntime,
      job: Option[JobName],
      say: Say,
      caller: Option[histos.plugin.InvocationContext],
      events: PluginEvents.Invocation,
  )(using Appearance): ZIO[Ran, ServerError, Unit] =
    val lines                                 = sayLines(say)
    val attempt: ZIO[Ran, String, CallResult] =
      for
        plan     <- ZIO.fromEither(ProjectTaskPlan(loaded.graph)).mapError(_.message)
        _        <- ZIO.fromEither(ProjectTaskBuild.validate(loaded.graph, plan)).mapError(_.message)
        selected <- ZIO.foreach(job)(name =>
          ZIO.fromOption(plan.jobs.find(_.name.key == name.key)).orElseFail(s"unknown verify job ${name.value}")
        )
        tasks = selected.fold(plan.tasks)(_.tasks)
        prepared <- cleaned(repo, loaded, job, say)
        result   <-
          if CliExit.from(prepared) != CliExit.Success then ZIO.succeed(prepared)
          else if tasks.isEmpty && !plan.foldsSuite(loaded.graph) then ZIO.succeed(prepared)
          else
            for
              initial <- imports(repo, plan, selected)
              prefix  <-
                if plan.foldsSuite(loaded.graph) then
                  AliasCalls
                    .relay(say)(nested =>
                      Calls.compile(
                        repo,
                        loaded.graph,
                        Nil,
                        jdk,
                        machine,
                        nested,
                        loaded.plugins,
                        sources = CompileExtent.MainAndTest,
                      )
                    )
                    .mapError(_.message)
                else ZIO.succeed(CallResult.reported())
              result <-
                if CliExit.from(prefix) != CliExit.Success then ZIO.succeed(prefix)
                else if tasks.isEmpty then ZIO.succeed(prefix)
                else
                  val run = new Run(repo, loaded, machine, jdk, say, caller, events, lines)
                  if compose(job, plan, tasks) then
                    for
                      compiler <- run.compiler.memoize
                      result   <- pipeline(tasks, lines.out, lines.err)(task => run.execute(task, Nil, compiler))
                    yield result
                  else
                    for
                      compile  <- run.compiler.memoize
                      outcomes <- schedule(tasks, initial, lines.out, lines.err)((task, products) =>
                        run.execute(task, products, compile)
                      )
                      ok = outcomes.values.forall {
                        case Outcome.Passed(_)                => true
                        case Outcome.Failed | Outcome.Blocked => false
                      }
                      _ <- ZIO.whenDiscard(ok)(exports(repo, plan, selected, outcomes))
                    yield
                      if ok then CallResult.reported()
                      else
                        val failed = outcomes.collect { case (name, Outcome.Failed | Outcome.Blocked) =>
                          name.value
                        }
                        CallResult.reported(failed.mkString("verify failed: ", ", ", ""))
            yield result
      yield result
    attempt.foldZIO(
      message => say(Message.Done(CallResult.reported(message))),
      result => say(Message.Done(result)),
    )

  /** A full verify honors [[ProjectGraph.verifyClean]]. A `--job` slice leaves products and the store. */
  private def cleaned(
      repo: Path,
      loaded: LoadedBuild,
      job: Option[JobName],
      say: Say,
  ): ZIO[Ran, String, CallResult] =
    if job.isDefined then ZIO.succeed(CallResult.reported())
    else
      loaded.graph.verifyClean match
        case VerifyClean.Off      => ZIO.succeed(CallResult.reported())
        case VerifyClean.Products =>
          AliasCalls
            .relay(say)(nested => Calls.clean(repo, loaded.graph, Nil, nested, loaded.plugins))
            .mapError(_.message)
        case VerifyClean.Full =>
          AliasCalls
            .relay(say)(nested => Calls.cleanFull(repo, nested, Some(loaded)))
            .mapError(_.message)

  private[cli] enum Outcome:
    case Passed(product: Option[StageProduct])
    case Failed, Blocked

  private[cli] type Outcomes = Map[JobName, Outcome]

  /** A full run with no prerequisites. Compile has already finished. Supply-chain, workflow, and versions run together.
    * Semver runs after them, then Scaladoc, because those two compile the same cells. The remaining tasks, including
    * the suite, run only when every earlier command succeeded.
    */
  private def pipeline[R](
      tasks: List[PlannedTask],
      out: String => UIO[Unit],
      err: String => UIO[Unit],
  )(
      execute: PlannedTask => URIO[R, (Completed, Option[StageProduct])]
  ): URIO[R, CallResult] =
    val (parallel, semver, docs, tail)           = arrange(tasks)
    def runOne(task: PlannedTask): URIO[R, Mark] =
      execute(task).flatMap: (done, _) =>
        val ok     = done.exit == CliExit.Success
        val status = if ok then "PASS" else "FAIL"
        emit(out, err)(done) *> out(s"$status ${task.id.value}").as(Mark(task.id.value, done))
    def together(group: List[PlannedTask]): URIO[R, List[Mark]] =
      ZIO
        .foreachPar(group.zipWithIndex)((task, index) => runOne(task).map(index -> _))
        .map(_.sortBy(_._1).map(_._2))
    def sequence(group: List[PlannedTask]): URIO[R, List[Mark]] =
      ZIO.foldLeft(group)(List.empty[Mark]): (done, task) =>
        if done.exists(_.failed) then ZIO.succeed(done)
        else runOne(task).map(done :+ _)
    def gate(prior: List[Mark])(next: URIO[R, List[Mark]]): URIO[R, List[Mark]] =
      if prior.exists(_.failed) then ZIO.succeed(prior) else next.map(prior ++ _)
    for
      checks     <- together(parallel)
      proved     <- gate(checks)(sequence(semver))
      documented <- gate(proved)(sequence(docs))
      rest       <- gate(documented)(sequence(tail))
    yield summarize(rest)

  private def compose(job: Option[JobName], plan: ProjectTaskPlan, tasks: List[PlannedTask]): Boolean =
    job.isEmpty && plan.transfers.isEmpty && tasks.forall(_.needs.isEmpty)

  private def arrange(
      tasks: List[PlannedTask]
  ): (List[PlannedTask], List[PlannedTask], List[PlannedTask], List[PlannedTask]) =
    val buckets = tasks.foldLeft(
      (List.empty[PlannedTask], List.empty[PlannedTask], List.empty[PlannedTask], List.empty[PlannedTask])
    ):
      case ((parallel, semver, docs, tail), task) =>
        task.action match
          case PlannedAction.Stock(VerifyCheck.SupplyChain) => (task :: parallel, semver, docs, tail)
          case PlannedAction.Stock(VerifyCheck.Workflow)    => (task :: parallel, semver, docs, tail)
          case PlannedAction.Stock(VerifyCheck.Versions)    => (task :: parallel, semver, docs, tail)
          case PlannedAction.Stock(VerifyCheck.SemverCheck) => (parallel, task :: semver, docs, tail)
          case PlannedAction.Stock(VerifyCheck.Scaladoc)    => (parallel, semver, task :: docs, tail)
          case _                                            => (parallel, semver, docs, tail :+ task)
    val order                        = List(VerifyCheck.SupplyChain, VerifyCheck.Workflow, VerifyCheck.Versions)
    def rank(task: PlannedTask): Int = task.action match
      case PlannedAction.Stock(check) =>
        val found = order.indexOf(check)
        if found < 0 then order.length else found
      case _ => order.length
    (buckets._1.sortBy(rank), buckets._2.reverse, buckets._3.reverse, buckets._4)

  private final case class Mark(name: String, done: Completed):
    def failed: Boolean = done.exit != CliExit.Success

  private def summarize(marks: List[Mark]): CallResult =
    val failed = marks.collect { case mark if mark.failed => mark.name }
    if failed.isEmpty then CallResult.reported()
    else CallResult.reported(failed.mkString("verify failed: ", ", ", ""))

  private[cli] def schedule[R](
      tasks: List[PlannedTask],
      initial: Outcomes,
      out: String => UIO[Unit] = text => zio.Console.printLine(text).ignore,
      err: String => UIO[Unit] = text => zio.Console.printLineError(text).ignore,
  )(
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
        out(s"BLOCKED ${task.id.value}: ${blocked.map(_.task.value).mkString(", ")}").as(Outcome.Blocked)
      else
        val products = task.needs.flatMap: need =>
          completed.get(need.task.key).collect {
            case Outcome.Passed(Some(product)) if need.handoff.contains(TaskHandoff.Product) => product
          }
        execute(task, products).flatMap: (done, product) =>
          val ok     = done.exit == CliExit.Success
          val status = if ok then "PASS" else "FAIL"
          emit(out, err)(done) *> out(s"$status ${task.id.value}").as(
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

  private final class Run(
      repo: Path,
      loaded: LoadedBuild,
      machine: Machine,
      jdk: JdkRuntime,
      say: Say,
      caller: Option[histos.plugin.InvocationContext],
      events: PluginEvents.Invocation,
      lines: Lines,
  )(using appearance: Appearance):
    private val graph: ProjectGraph = loaded.graph
    private val out                 = lines.out
    private val err                 = lines.err

    def stock(check: VerifyCheck): URIO[Ran, Completed] = check match
      case VerifyCheck.SupplyChain => supply
      case VerifyCheck.Workflow    => command(Calls.workflow(repo, loaded, WorkflowAction.Check, _))
      case VerifyCheck.Versions    => task(TaskId.Versions.value)
      case VerifyCheck.SemverCheck => semver
      case VerifyCheck.Scaladoc    => task(TaskId.Doc.value)

    def compiler: ZIO[Ran, String, (BuildRuntime, CompileSession)] =
      for
        service <- ZIO.service[ResolutionService]
        lock    <- service.current
        process <- CacheConfig.processEnv
        remote  <- CacheConfig.open(process).mapError(_.message)
        runtime <- BuildRuntime
          .open(Some(loaded.plugins), parallelism = Parallelism.of(graph.parallelism))
          .provideSomeLayer[Ran](ZLayer.succeed(service) ++ ZLayer.succeed(remote))
      yield (runtime, CompileSession(repo, graph, jdk, NativeOrigin.read(machine.env), lock))

    def execute(
        planned: PlannedTask,
        products: List[StageProduct],
        compiler: ZIO[Ran, String, (BuildRuntime, CompileSession)],
    ): URIO[Ran, (Completed, Option[StageProduct])] = planned.action match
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

    def custom(run: VerifyRun): URIO[Ran, Completed] = run match
      case VerifyRun.BuiltIn(name)                 => task(name.value)
      case VerifyRun.Plugin(id)                    => task(id.render)
      case VerifyRun.PluginBeforeTests(id)         => task(id.render)
      case VerifyRun.Tests(selection)              => test(selection, None)
      case VerifyRun.RequiredTests(selection, tag) => test(selection, Some(tag))
      case VerifyRun.PrepareToolchain(toolchain)   =>
        command(nested => Calls.assembly(repo, graph, jdk, machine, List(toolchain.launcher.value), nested))
          .flatMap: assembled =>
            if assembled.exit == CliExit.Success then
              command(nested => Calls.client(repo, graph, toolchain.client, jdk, machine, nested))
            else ZIO.succeed(assembled)

    private def test(selection: TestSelection, requiredTag: Option[TagName]): URIO[Ran, Completed] =
      val filter   = requiredTag.fold(TestFilter.empty)(tag => TestFilter(Nil, List(tag), Nil))
      val evidence = requiredTag.fold(TestEvidence.SuiteExit)(_ => TestEvidence.PassingZioTest)
      command(
        nested =>
          Calls.test(repo, graph, selection, Nil, TestMode.Run, filter, jdk, machine, nested, loaded.plugins, evidence),
        result => requiredTag.fold(done(result))(tag => requiredTestResult(tag, result)),
      )

    private def task(id: String): URIO[Ran, Completed] =
      command(nested => Calls.task(repo, graph, loaded.plugins, machine, id, PluginArgs.empty, nested, caller, events))

    private def semver: URIO[Ran, Completed] =
      DiffBase
        .resolve(repo, None)
        .flatMap: resolved =>
          ZIO
            .foreach(resolved.refName)(ref => Cli.proofScopeFor(repo, graph, ref).option)
            .map(_.flatten.getOrElse(ProofScope.All))
            .flatMap: scope =>
              command(nested =>
                Calls.publishCheck(
                  repo,
                  graph,
                  machine,
                  jdk,
                  Nil,
                  scope,
                  nested,
                  loaded.plugins.launcher,
                  Some(loaded.plugins),
                )
              )

    private def command(
        use: Say => ZIO[Ran, ServerError, Unit],
        complete: CallResult => Completed = done,
    ): URIO[Ran, Completed] =
      AliasCalls
        .relay(say)(use)
        .fold(error => failed(error.message), complete)

    private def supply: URIO[Ran, Completed] =
      val lock = graph.resolution match
        case Resolution.Solve => Nil
        case Resolution.Lock  =>
          List(Calls.checkLock(repo, graph, machine.native).fold(error => failed(error.message), passed(_)))
      val audit = Cli.depsLoaded(repo, graph, DepsAction.Audit(false)).tap(emit(out, err)).tap(alertOnFailure)
      ZIO.foreach((doctor :: lock).map(_.tap(emit(out, err))) :+ audit)(identity).map(aggregate)

    private def alertOnFailure(result: Completed): URIO[Scope & Resolve & Stdio, Unit] =
      ZIO.whenDiscard(result.exit != CliExit.Success):
        ZIO
          .config(Config.string("GITHUB_EVENT_NAME").optional)
          .orElseSucceed(None)
          .flatMap:
            case Some("push" | "workflow_dispatch") =>
              Cli.depsLoaded(repo, graph, DepsAction.Alert).flatMap(emit(out, err))
            case _ => ZIO.unit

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

    private def reportCompile(event: CompileFeed): UIO[Unit] = event match
      case CompileFeed.Diagnostic(_, _, _, problem) =>
        err(histos.cli.Lines.located(problem))
      case _ => ZIO.unit
  end Run

  private def sayLines(say: Say): Lines =
    Lines(
      text => if text.isEmpty then ZIO.unit else say(Message.Event(BuildEvent.Out(text))).ignore,
      text => if text.isEmpty then ZIO.unit else say(Message.Event(BuildEvent.Err(text))).ignore,
    )

  private def aggregate(results: List[Completed]): Completed =
    val exit = if results.forall(_.exit == CliExit.Success) then CliExit.Success else CliExit.Failed
    Completed(exit, "", "", Playback.Heard)

  private def done(result: CallResult): Completed =
    val exit = CliExit.from(result)
    if exit == CliExit.Success then passed("")
    else Completed(exit, "", result.message, Playback.Held)

  private def requiredTestResult(tag: TagName, result: CallResult): Completed = result match
    case CallResult.Reported(report)
        if CliExit.from(result) == CliExit.Success && !report.tests.exists(_.status == TestStatus.Passed) =>
      failed(s"no test passed with required tag '${tag.value}'")
    case CallResult.Reported(_) | CallResult.Fault(_) => done(result)

  private def failed(text: String): Completed = Completed(CliExit.Failed, "", text, Playback.Held)

  private def passed(text: String): Completed = Completed(CliExit.Success, text, "", Playback.Held)

  private def emit(out: String => UIO[Unit], err: String => UIO[Unit])(done: Completed): UIO[Unit] =
    done.playback match
      case Playback.Heard => ZIO.unit
      case Playback.Held  =>
        ZIO.whenDiscard(done.out.nonEmpty)(out(done.out)) *>
          ZIO.whenDiscard(done.err.nonEmpty)(err(done.err))
end Verify
