package histos.cli

import histos.{ProjectGraph, Resolution, VerifyCheck, VerifyRun, VerifyTask}
import histos.cache.ContentStore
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
import histos.zinc.{CompileMemo, Compilers, GraphCompile}

import java.nio.file.Path

import zio.{Config, Scope, UIO, URIO, ZIO, ZLayer}

private[cli] object Verify:
  type Local             = Loader & Scope & Resolve & ContentStore & Machine & Stdio
  private type Needs     = Local & Compilers & CompileMemo
  private type TaskNeeds = Loader & Resolve & ContentStore & ResolutionService

  def run(repo: Path, apiJar: Path)(using Appearance): URIO[Local, Completed] =
    ZIO
      .serviceWithZIO[Loader](_.load(repo, apiJar))
      .foldZIO(
        error => ZIO.succeed(failed(error.message)),
        loaded =>
          val checks = loaded.graph.verifyChecks
          if checks.isEmpty then ZIO.succeed(Completed(CliExit.Success, "verify: no checks", "", Playback.Held))
          else
            ZIO.serviceWithZIO[Machine]: machine =>
              ResolutionService
                .open(repo, loaded.graph)
                .either
                .flatMap: resolution =>
                  val run   = new Run(repo, loaded, machine, resolution)
                  val named = checks.map:
                    case check: VerifyCheck         => check.name(loaded.graph) -> run.stock(check)
                    case task: VerifyTask.InProcess => task.name                -> run.custom(task.run)
                  CompileMemo.provide(
                    Compilers.provide(Parallelism.of(loaded.graph.parallelism).cpu)(chain(named))
                  ),
      )

  private[cli] def chain[R](checks: List[(JobName, URIO[R, Completed])]): URIO[R, Completed] =
    ZIO
      .foreach(checks) { (name, check) =>
        check.flatMap: done =>
          val status = if done.exit == CliExit.Success then "PASS" else "FAIL"
          emit(done) *> zio.Console.printLine(s"$status ${name.value}").ignore.as(done)
      }
      .map(aggregate)

  private def aggregate(results: List[Completed]): Completed =
    val exit = if results.forall(_.exit == CliExit.Success) then CliExit.Success else CliExit.Failed
    Completed(exit, "", "", Playback.Heard)

  private final class Run(
      repo: Path,
      loaded: LoadedBuild,
      machine: Machine,
      resolution: Either[ResolveError, ResolutionService],
  )(using appearance: Appearance):
    private val graph: ProjectGraph = loaded.graph

    def stock(check: VerifyCheck): URIO[Needs, Completed] = check match
      case VerifyCheck.SupplyChain => supply
      case VerifyCheck.Workflow    => Cli.recorded(repo, Calls.workflow(repo, loaded, WorkflowAction.Check, _))
      case VerifyCheck.Versions    => task(TaskId.Versions.value)
      case VerifyCheck.SemverCheck => semver
      case VerifyCheck.Scaladoc    => task(TaskId.Doc.value)

    def custom(run: VerifyRun.Local): URIO[Needs, Completed] = run match
      case VerifyRun.BuiltIn(name)    => task(name.value)
      case VerifyRun.Plugin(id)       => task(id.render)
      case VerifyRun.Tests(selection) =>
        withResolution: service =>
          withJdk(jdk =>
            Cli.recorded(
              repo,
              Calls.test(repo, graph, selection, Nil, TestMode.Run, TestFilter.empty, jdk, machine, _, loaded.plugins),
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
                say => Calls.task(repo, graph, loaded.plugins, machine, id, args, say, Some(caller.context)),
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
                  Calls.publishCheck(
                    repo,
                    graph,
                    machine,
                    jdk,
                    Nil,
                    scope,
                    _,
                    loaded.plugins.launcher,
                    Some(loaded.plugins),
                  ),
                )

    private def supply: URIO[Needs, Completed] =
      val lock = graph.resolution match
        case Resolution.Solve => Nil
        case Resolution.Lock  =>
          List(Calls.checkLock(repo, graph, machine.native).fold(error => failed(error.message), passed(_)))
      val audit = Cli.depsLoaded(repo, graph, DepsAction.Audit(false)).tap(emit).tap(alertOnFailure)
      ZIO.foreach((doctor :: lock).map(_.tap(emit)) :+ audit)(identity).map(aggregate)

    private def alertOnFailure(result: Completed): URIO[Scope & Resolve, Unit] =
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

  private def failed(text: String): Completed = Completed(CliExit.Failed, "", text, Playback.Held)

  private def passed(text: String): Completed = Completed(CliExit.Success, text, "", Playback.Held)

  private def emit(done: Completed): UIO[Unit] = done.playback match
    case Playback.Heard => ZIO.unit
    case Playback.Held  =>
      ZIO.whenDiscard(done.out.nonEmpty)(zio.Console.printLine(done.out).ignore) *>
        ZIO.whenDiscard(done.err.nonEmpty)(zio.Console.printLineError(done.err).ignore)
end Verify
