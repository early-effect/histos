package histos.workflow

import histos.build.{ProjectTaskBuild, BuildDag, BuildNode}
import histos.doctor.Suggest
import histos.plugin.{CiExtra, CiHeader, JobCheck}
import histos.publish.DistLayout
import histos.resolve.ArtifactName
import histos.schedule.{CacheConfig, CacheNamespace}
import histos.Promote
import histos.version.Ship
import histos.workspace.{IoFailure, IoFault, ManagedRoots}
import histos.{
  Aggregate,
  Axis,
  BuildError,
  ClientLink,
  CoverageFloors,
  CoverageJob,
  Formatting,
  FollowUp,
  JobTimeout,
  Module,
  NodeFloor,
  Platform,
  PluginGraphFault,
  PlannedAction,
  ProjectAction,
  ProjectGraph,
  ProjectName,
  ScalaVersion,
  ProjectTaskJob,
  ProjectTaskPlan,
  Publishing,
  Resolution,
  RunnerTools,
  ToolRevision,
  VerifyClean,
  VerifyRun,
  VerifyTask,
}

import java.nio.file.{AtomicMoveNotSupportedException, Files, Path, StandardCopyOption}

import zio.{IO, ZIO}
import zio.json.*

/** A pull request names the projects that changed. Anything else runs the full graph. */
enum CiEvent:
  case Other
  case PullRequest(changed: Set[ProjectName])

/** Each rendered request retains the local planner's requested suites and execution groups. */
final case class TestJob(selection: histos.TestSelection, cells: histos.testrun.TestCellPlan)

/** One file `renderAll` emits. `name` is the file name under `.github/workflows`, not a path. */
final case class RenderedWorkflow(name: String, body: String)

object Workflow:
  val fileName: String = "ci.yml"

  /** Owned like a scheduled `histos-*.yml`. An empty catalog does not emit it, so update deletes a stale copy. */
  val releaseName: String = "histos-release.yml"

  /** `histos-` so update deletes a stale copy when no ship names an asset. Dispatch publishes snapshots. On the default
    * branch that command also uploads the dist channel.
    */
  val snapshotsName: String = "histos-snapshots.yml"

  /** `histos-` so update deletes a stale copy when `followUp` is Finished, on the same orphan pass as the release file.
    */
  val promoteName: String = "histos-promote.yml"

  /** `histos-` so update deletes a stale copy when no job asks for a manual deploy. */
  val pagesName: String = "histos-pages.yml"

  def path(repo: Path): Path =
    file(repo, fileName)

  /** A workflow file under `.github/workflows`. `name` is the file name, not a path. */
  def file(repo: Path, name: String): Path =
    repo.resolve(".github").resolve("workflows").resolve(name)

  private def workflowPath(name: String): String =
    s".github/workflows/$name"

  private def unknownProject(graph: ProjectGraph, name: ProjectName): CiError =
    CiError.Unknown(name, Suggest.projects(name, graph.projects.map(_.name)))

  private def firstDiff(rendered: String, committed: String): String =
    val want  = rendered.split("\n", -1).toVector
    val have  = committed.split("\n", -1).toVector
    val index = (0 until want.length.max(have.length)).find(i => want.lift(i) != have.lift(i))
    index match
      case None        => "the files differ"
      case Some(found) =>
        val removed = have.lift(found).getOrElse("")
        val added   = want.lift(found).getOrElse("")
        s"line ${found + 1}\n- $removed\n+ $added"

  /** Axes partition existing execution groups, never a newly focused subset of their members. */
  def plan(graph: ProjectGraph, event: CiEvent): Either[CiError | histos.testrun.TestSelectionError, List[TestJob]] =
    for
      _         <- axes(graph)
      selection <- event match
        case CiEvent.Other                => Right(histos.TestSelection())
        case CiEvent.PullRequest(changed) =>
          affected(graph, changed).map(names => histos.TestSelection(affected = Some(names)))
      initial <- histos.testrun.TestCells.plan(graph, selection)
      rows    <-
        if initial.requestedCells.isEmpty then Right(Nil)
        else if graph.splits.axes.isEmpty then Right(List(TestJob(selection, initial)))
        else partition(graph, selection, initial)
    yield rows

  private def axes(graph: ProjectGraph): Either[CiError, Unit] =
    Right(())

  private def partition(
      graph: ProjectGraph,
      selection: histos.TestSelection,
      initial: histos.testrun.TestCellPlan,
  ): Either[CiError | histos.testrun.TestSelectionError, List[TestJob]] =
    import histos.testrun.TestExecutionGroup
    def platform(group: TestExecutionGroup): Platform = group match
      case TestExecutionGroup.Direct(cell)              => cell.platform
      case TestExecutionGroup.NativeAggregate(owner, _) => owner.platform
    def version(group: TestExecutionGroup): ScalaVersion = group match
      case TestExecutionGroup.Direct(cell)              => cell.version
      case TestExecutionGroup.NativeAggregate(owner, _) => owner.version
    def names(groups: List[TestExecutionGroup]): List[ProjectName] =
      groups.flatMap(_.requestedCells).map(_.module).distinct
    val buckets = initial.executionGroups
      .foldLeft(List.empty[((Option[Platform], Option[ScalaVersion]), List[TestExecutionGroup])]): (rows, group) =>
        val key = (
          Option.when(graph.splits.axes.contains(Axis.Platform))(platform(group)),
          Option.when(graph.splits.axes.contains(Axis.ScalaVersion))(version(group)),
        )
        rows.find(_._1 == key) match
          case None    => rows :+ (key, List(group))
          case Some(_) =>
            rows.map((found, groups) => if found == key then (found, groups :+ group) else (found, groups))
    val components = buckets.flatMap: (key, groups) =>
      val rows = if !graph.splits.axes.contains(Axis.Module) then List(groups)
      else
        groups.foldLeft(List.empty[List[TestExecutionGroup]]): (rows, group) =>
          def overlaps(row: List[TestExecutionGroup]): Boolean = names(row).exists(names(List(group)).contains)
          val index                                            = rows.indexWhere(overlaps)
          if index < 0 then rows :+ List(group)
          else
            val merged = rows.filter(overlaps).flatten :+ group
            rows.take(index) ++ List(merged) ++ rows.drop(index).filterNot(overlaps)
      rows.map(key -> _)
    components.foldLeft[Either[CiError | histos.testrun.TestSelectionError, List[TestJob]]](Right(Nil)): (acc, row) =>
      val ((platformKey, versionKey), groups) = row
      val targets = if graph.splits.axes.contains(Axis.Module) then histos.TestTargets.Filtered(names(groups))
      else selection.targets
      val requested = histos.TestSelection(
        targets,
        platformKey.fold(histos.PlatformSelection.All)(histos.PlatformSelection.only(_)),
        selection.affected,
        versionKey.fold(histos.ScalaSelection.All)(found =>
          histos.ScalaSelection.Only(histos.ScalaToken.Exact(found), Nil)
        ),
      )
      for
        previous <- acc
        planned  <- histos.testrun.TestCells.plan(graph, requested)
        roots = initial.compileStageRoots.filter(stage =>
          groups.exists(group =>
            group.requestedCells.contains(stage.cell) || (group match
              case TestExecutionGroup.Direct(_)                 => false
              case TestExecutionGroup.NativeAggregate(owner, _) => owner == stage.cell)
          )
        )
        _ <-
          if planned.requestedCells.toSet == groups
              .flatMap(_.requestedCells)
              .toSet && planned.executionGroups.toSet == groups.toSet && planned.compileStageRoots.toSet == roots.toSet
          then Right(())
          else Left(CiError.InvalidPartition(requested))
      yield previous :+ TestJob(requested, planned)

  /** The same pure contract used by local execution and rendered argv verification. */
  def cells(
      graph: ProjectGraph,
      selection: histos.TestSelection,
  ): Either[histos.testrun.TestSelectionError, histos.testrun.TestCellPlan] =
    histos.testrun.TestCells.plan(graph, selection)

  /** No names is the whole graph. Names are modules, in the order given, without adding dependents. */
  def target(graph: ProjectGraph, raw: List[String]): Either[CiError, histos.TestTargets] =
    if raw.isEmpty then Right(histos.TestTargets.All)
    else
      raw
        .foldLeft[Either[CiError, List[ProjectName]]](Right(Nil)): (acc, item) =>
          acc.flatMap: seen =>
            ProjectName.from(item) match
              case Left(_)                            => Left(CiError.BadName(item))
              case Right(name) if seen.contains(name) => Left(CiError.Duplicate(name))
              case Right(name)                        =>
                graph.get(name) match
                  case None               => Left(unknownProject(graph, name))
                  case Some(_: Aggregate) => Left(CiError.NotModule(name))
                  case Some(_: Module)    => Right(seen :+ name)
        .flatMap:
          case first :: rest => Right(histos.TestTargets.Named(first, rest))
          case Nil           => Right(histos.TestTargets.All)

  def render(graph: ProjectGraph, lock: NpmLock)(using
      CiBranch,
      RenderingShip,
  ): Either[CiError | BuildError | histos.testrun.TestSelectionError, String] =
    prepared(graph, lock).map(_._1)

  /** `ci.yml`, `histos-release.yml` when the catalog names a ship, `histos-promote.yml` when that release's `followUp`
    * is Deployment, `histos-snapshots.yml` when a ship names an asset, then one file per dispatch, cron, or trigger
    * that must not wake `ci.yml`.
    */
  def renderAll(
      graph: ProjectGraph,
      sona: Publishing,
      lock: NpmLock,
  )(using
      CiBranch,
      RenderingShip,
  ): Either[CiError | BuildError | histos.testrun.TestSelectionError, List[RenderedWorkflow]] =
    for
      (body, files) <- prepared(graph, lock)
      release       <- releaseWorkflow(graph, sona)
      snapshots     <- snapshotWorkflow(graph)
    yield
      val promote =
        release match
          case None => Nil
          case _    => promoteWorkflow(graph, sona).toList
      RenderedWorkflow(fileName, body) :: release.toList ++ promote ++ snapshots.toList ++ SupplyYaml.files(graph) ++
        files

  private def prepared(
      graph: ProjectGraph,
      lock: NpmLock,
  )(using
      branch: CiBranch
  )(using
      RenderingShip
  ): Either[CiError | BuildError | histos.testrun.TestSelectionError, (String, List[RenderedWorkflow])] =
    for
      _        <- axes(graph)
      _        <- limits(graph)
      _        <- llvmPinned(graph)
      taskPlan <- ProjectTaskPlan(graph)
      _        <- ProjectTaskBuild.validate(graph, taskPlan)
      planned  <- JobYaml.render(graph, branch.name)
      _        <- linkedVerifyTasks(graph)
      folded = taskPlan.foldsSuite(graph)
      jobs <- if folded then Right(Nil) else plan(graph, CiEvent.Other)
      client = folded && graph.catalog.ships.exists(_.toolchain.isDefined)
      verify <-
        if client then Right(Nil)
        else
          taskPlan.jobs.foldLeft[Either[histos.testrun.TestSelectionError, List[String]]](Right(Nil)) { (acc, job) =>
            for
              previous <- acc
              stages   <- verifyTestStages(graph, job)
            yield previous :+ verifyJob(graph, taskPlan, job, stages, lock, client = false)
          }
      clientVerify <-
        if client then
          taskPlan.jobs.foldLeft[Either[histos.testrun.TestSelectionError, List[String]]](Right(Nil)): (acc, job) =>
            acc.flatMap: previous =>
              verifyTestStages(graph, job)
                .map(stages => previous :+ verifyJob(graph, taskPlan, job, stages, lock, client = true))
        else Right(Nil)
    yield (
      document(graph, jobs, planned, branch.name, lock, verify ++ clientVerify ++ aggregateVerify(taskPlan), folded),
      planned.files,
    )

  private def verifyTestStages(
      graph: ProjectGraph,
      job: ProjectTaskJob,
  ): Either[histos.testrun.TestSelectionError, List[histos.CompilationStage]] =
    val tests = job.tasks.flatMap(_.action match
      case PlannedAction.Declared(ProjectAction.Check(run))                          => run.testSelection
      case PlannedAction.Stock(_) | PlannedAction.Declared(ProjectAction.Compile(_)) => None)
    tests.foldLeft[Either[histos.testrun.TestSelectionError, List[histos.CompilationStage]]](Right(Nil)) {
      (acc, test) =>
        acc.flatMap(stages => histos.testrun.TestCells.plan(graph, test).map(plan => stages ++ plan.compileStageRoots))
    }

  /** Service-backed tasks attach after the build declares its graph. */
  private def linkedVerifyTasks(graph: ProjectGraph): Either[BuildError, Unit] =
    val declared = graph.plugins
      .flatMap(plugin => plugin.contribution.tasks.map(task => histos.plugin.PluginTaskId(plugin.id, task.name)))
      .toSet
    graph.verify
      .collectFirst {
        case VerifyTask(_, VerifyRun.PluginBeforeTests(id), _) if !declared.contains(id) =>
          BuildError.PluginGraph(PluginGraphFault.UnknownPluginTask(id.plugin, id.name))
        case VerifyTask.InProcess(_, VerifyRun.Plugin(id)) if !declared.contains(id) =>
          BuildError.PluginGraph(PluginGraphFault.UnknownPluginTask(id.plugin, id.name))
      }
      .toLeft(())

  private def limits(graph: ProjectGraph): Either[CiError, Unit] =
    graph.ci.timeout match
      case JobTimeout.Unbounded                                  => Right(())
      case JobTimeout.Minutes(count) if JobTimeout.admits(count) => Right(())
      case JobTimeout.Minutes(count)                             => Left(CiError.JobTimeout(count))

  /** Archives this render will curl. A missing pin fails before any workflow text is built. */
  private def llvmPinned(graph: ProjectGraph): Either[CiError, Unit] =
    llvmArchives(graph).foldLeft[Either[CiError, Unit]](Right(())):
      case (left @ Left(_), _) => left
      case (Right(_), name)    => LlvmDigest.of(name).map(_ => ())

  private def llvmArchives(graph: ProjectGraph): List[String] =
    graph.runnerTools.llvm.toList.flatMap: pinned =>
      val version = pinned.value
      val native  = graph.projects
        .collect { case module: Module => module }
        .exists: module =>
          module.platforms.all.contains(Platform.Native)
      val linux =
        if native then List(s"LLVM-$version-Linux-X64.tar.xz") else Nil
      val release =
        if graph.catalog.ships.exists(_.toolchain.isDefined) then
          List(s"LLVM-$version-Linux-ARM64.tar.xz", s"LLVM-$version-macOS-ARM64.tar.xz")
        else Nil
      (linux ++ release).distinct

  def differs(rendered: String, committed: String): Either[CiError, Unit] =
    differsNamed(fileName, rendered, committed)

  /** `name` is the workflow file, such as `ci.yml`. The error names `.github/workflows/<name>`. */
  def differsNamed(name: String, rendered: String, committed: String): Either[CiError, Unit] =
    if rendered == committed then Right(())
    else Left(CiError.Drift(workflowPath(name), firstDiff(rendered, committed)))

  /** A missing `ci.yml` is reported before git is asked for the default branch. */
  def present(repo: Path): IO[CiError, Unit] =
    val path = file(repo, fileName)
    ZIO
      .attemptBlocking(Files.isRegularFile(path))
      .mapError(_ => CiError.Io(IoFailure(path, IoFault.Stat)))
      .flatMap(found => if found then ZIO.unit else ZIO.fail(CiError.Missing(path)))

  def check(repo: Path, graph: ProjectGraph, sona: Publishing)(using
      CiBranch,
      RenderingShip,
  ): IO[CiError | BuildError | histos.testrun.TestSelectionError, Path] =
    for
      lock     <- npmLock(repo)
      rendered <- ZIO.fromEither(renderAll(graph, sona, lock))
      _        <- ZIO.foreachDiscard(rendered)(compare(repo, _))
      extra    <- orphans(repo, rendered.map(_.name).toSet)
      _        <- ZIO.foreachDiscard(extra.headOption): orphan =>
        ZIO.fail(CiError.Drift(workflowPath(fileNameOf(orphan)), "this file is not rendered by the graph"))
      _ <- PinScan.check(repo, graph)
    yield path(repo)

  def update(repo: Path, graph: ProjectGraph, sona: Publishing)(using
      CiBranch,
      RenderingShip,
  ): IO[CiError | BuildError | histos.testrun.TestSelectionError, Path] =
    for
      lock     <- npmLock(repo)
      rendered <- ZIO.fromEither(renderAll(graph, sona, lock))
      _        <- ZIO.foreachDiscard(rendered)(item => write(file(repo, item.name), item.body))
      extra    <- orphans(repo, rendered.map(_.name).toSet)
      _        <- ZIO.foreachDiscard(extra): orphan =>
        ZIO
          .attemptBlocking(Files.deleteIfExists(orphan))
          .mapError(_ => CiError.Io(IoFailure(orphan, IoFault.Delete)))
    yield path(repo)

  /** The process boundary. The command is `./histos test` plus the cell, nothing else. */
  def argv(job: TestJob): List[String] = selectionArgv(job.selection)

  def selectionArgv(selection: histos.TestSelection): List[String] =
    val names = selection.targets match
      case histos.TestTargets.All                => Nil
      case histos.TestTargets.Named(first, rest) => (first :: rest).map(_.value).distinct
      case histos.TestTargets.Filtered(modules)  => List("--suite", modules.map(_.value).distinct.toJson)
    val platforms = selection.platforms match
      case histos.PlatformSelection.All          => Nil
      case histos.PlatformSelection.Only(chosen) => List("--platform", chosen.all.distinct.map(_.token).mkString(","))
    val versions = selection.scala match
      case histos.ScalaSelection.All               => Nil
      case histos.ScalaSelection.Only(first, rest) =>
        List("--scala", (first :: rest).map(_.label).distinct.mkString(","))
    val mask = selection.affected.toList.flatMap(names => List("--affected", names.map(_.value).distinct.toJson))
    List("./histos", "test") ++ names ++ platforms ++ versions ++ mask

  private def shellArgv(args: List[String]): String =
    args.map(token => if token.startsWith("[") then s"'$token'" else token).mkString(" ")

  private def affected(graph: ProjectGraph, changed: Set[ProjectName]): Either[CiError, List[ProjectName]] =
    val known = graph.projects.map(_.name).toSet
    changed.toList.filter(name => !known.contains(name)).sortBy(_.value) match
      case missing :: _ => Left(unknownProject(graph, missing))
      case Nil          =>
        val modules = graph.projects.collect { case module: Module => module }
        Right(close(modules, changed))

  private def close(modules: List[Module], roots: Set[ProjectName]): List[ProjectName] =
    def step(have: Set[ProjectName]): Set[ProjectName] =
      val extra = modules.collect {
        case module if module.upstreamNames.exists(have.contains) => module.name
      }.toSet
      if extra.subsetOf(have) then have else step(have ++ extra)
    val grown = step(roots)
    modules.collect { case module if grown.contains(module.name) => module.name }

  private def document(
      graph: ProjectGraph,
      jobs: List[TestJob],
      planned: JobYaml.Rendered,
      branch: String,
      lock: NpmLock,
      verification: List[String],
      folded: Boolean,
  )(using RenderingShip): String =
    val test = jobs match
      case Nil => Nil
      case _   => testJob(jobs, graph, lock)
    val coverage = graph.coverage match
      case CoverageJob.Off        => Nil
      case CoverageJob.Ask(asked) => List(coverageJob(graph, asked))
    val format   = if !folded && formatJobName(graph).isDefined then List(formatJob(graph)) else Nil
    val affected = Option.when(!folded || JobCheck.usesAffected(graph))(affectedJob(graph)).toList
    val compile  = if !folded && compiles(graph) then List(compileJob(graph)) else Nil
    val seed     = if !folded && compiles(graph) then List(cacheSeed(jobs, graph)) else Nil
    val body     =
      List(mergeTreeJob(graph)) ++ format ++ affected ++ compile ++ verification ++ test ++ coverage ++
        planned.ci ++ seed ++ SupplyYaml.snapshot(graph).toList
    (header(planned.header, graph, branch) ++ body).mkString("\n") + "\n"

  /** Dispatch only. No tag, no inputs, no `if`. The publish step sets `HISTOS_SESSION` to `release`, then lists
    * `secretNames` in that order. A ship that names `.toolchain` uploads the jar, the shim, and the link kit to the
    * existing `dist` release.
    */
  private def releaseWorkflow(
      graph: ProjectGraph,
      sona: Publishing,
  )(using RenderingShip): Either[CiError, Option[RenderedWorkflow]] =
    graph.catalog.ships match
      case Nil   => Right(None)
      case ships => releaseDocument(graph, ships, sona).map(body => Some(RenderedWorkflow(releaseName, body)))

  /** Every ship publishes snapshots. A graph with no ship emits nothing, so update deletes a stale copy. A toolchain
    * ship also publishes the jar and the link kit. Two toolchain ships fail the render.
    */
  private[workflow] def snapshotWorkflow(
      graph: ProjectGraph
  )(using RenderingShip): Either[CiError, Option[RenderedWorkflow]] =
    toolchain(graph).map: _ =>
      if graph.catalog.ships.nonEmpty then Some(RenderedWorkflow(snapshotsName, snapshotDocument(graph)))
      else None

  private val snapshotAuthorization: List[String] = List(
    "        env:",
    "          GH_TOKEN: ${{ github.token }}",
    "          GH_REPO: ${{ github.repository }}",
    "          CI_SHA: ${{ github.event.workflow_run.head_sha || github.sha }}",
    "          CI_BRANCH: ${{ github.event.workflow_run.head_branch || github.ref_name }}",
    "          DEFAULT_BRANCH: ${{ github.event.repository.default_branch }}",
    "          EVENT: ${{ github.event_name }}",
    "        run: |",
    "          set -euo pipefail",
    "          publish=false",
    "          session=snapshot",
    "          pr=",
    "          if [ \"$EVENT\" = workflow_dispatch ] || [ \"$CI_BRANCH\" = \"$DEFAULT_BRANCH\" ]; then",
    "            current=$(gh api \"repos/$GH_REPO/commits/$CI_BRANCH\" --jq .sha)",
    "            [ \"$current\" = \"$CI_SHA\" ] && publish=true",
    "          else",
    "            owner=${GH_REPO%%/*}",
    "            pulls=$(gh api --method GET \"repos/$GH_REPO/pulls\" -f \"head=$owner:$CI_BRANCH\")",
    "            pr=$(printf '%s' \"$pulls\" | jq -r '[.[] | select(.head.sha == env.CI_SHA and .head.repo.full_name == env.GH_REPO and any(.labels[]; .name == \"snapshots\"))] | first | .number // empty')",
    "            if [ -n \"$pr\" ]; then publish=true; session=pr; fi",
    "          fi",
    "          printf 'publish=%s\\nsession=%s\\npr=%s\\n' \"$publish\" \"$session\" \"$pr\" >> \"$GITHUB_OUTPUT\"",
  )

  /** Recheck the current head and PR label immediately before publication. */
  private def snapshotDocument(graph: ProjectGraph)(using RenderingShip): String =
    val verified =
      "github.event.workflow_run.conclusion == 'success' && github.event.workflow_run.head_repository.full_name == github.repository"
    val eligible = s"github.event_name == 'workflow_dispatch' || ($verified)"
    val lines    = List(
      "name: snapshots",
      "on:",
      "  workflow_dispatch:",
      "  workflow_run:",
      "    workflows: [ci]",
      "    types: [completed]",
      "permissions:",
      "  contents: read",
      "jobs:",
      "  eligibility:",
      "    outputs:",
      "      publish: ${{ steps.eligibility.outputs.publish }}",
      s"    if: ${quote(eligible)}",
      s"    runs-on: $Runner",
    ) ++ jobLimit(graph) ++ List(
      "    permissions:",
      "      contents: read",
      "      pull-requests: read",
      "    steps:",
      "      - id: eligibility",
    ) ++ snapshotAuthorization ++ List(
      "  snapshots:",
      "    needs: eligibility",
      "    if: needs.eligibility.outputs.publish == 'true'",
      s"    runs-on: $Runner",
    ) ++ jobLimit(graph) ++ List(
      "    permissions:",
      "      contents: write",
      "      pull-requests: read",
      "    env:",
      "      SONATYPE_USERNAME: ${{ secrets.SONATYPE_USERNAME }}",
      "      SONATYPE_PASSWORD: ${{ secrets.SONATYPE_PASSWORD }}",
      "    steps:",
      "      - name: Require snapshot credentials",
      "        run: test -n \"$SONATYPE_USERNAME\" && test -n \"$SONATYPE_PASSWORD\"",
      s"      - uses: $Checkout",
      "        with:",
      "          ref: ${{ github.event.workflow_run.head_sha || github.sha }}",
    ) ++ coursierCli(graph, "snapshots") ++ List(
      "      - id: authorized"
    ) ++ snapshotAuthorization ++ histosRun("./histos publish snapshots") ++ List(
      "        if: steps.authorized.outputs.publish == 'true'",
      "        env:",
      "          HISTOS_SESSION: ${{ steps.authorized.outputs.session }}",
      "          HISTOS_PR: ${{ steps.authorized.outputs.pr }}",
      "          HISTOS_SHA: ${{ github.event.workflow_run.head_sha || github.sha }}",
      "          HISTOS_BRANCH: default",
      "          SONATYPE_USERNAME: ${{ secrets.SONATYPE_USERNAME }}",
      "          SONATYPE_PASSWORD: ${{ secrets.SONATYPE_PASSWORD }}",
      "          GITHUB_TOKEN: ${{ github.token }}",
      "          GITHUB_REPOSITORY: ${{ github.repository }}",
    )
    lines.mkString("\n") + "\n"

  /** Promote follows a release file. An empty catalog emits neither, so update deletes a stale copy. */
  private def promoteWorkflow(graph: ProjectGraph, sona: Publishing)(using RenderingShip): Option[RenderedWorkflow] =
    sona.followUp match
      case FollowUp.Finished   => None
      case FollowUp.Deployment => Some(RenderedWorkflow(promoteName, promoteDocument(graph)))

  private def releaseDocument(
      graph: ProjectGraph,
      ships: List[Ship],
      sona: Publishing,
  )(using RenderingShip): Either[CiError, String] =
    toolchain(graph).flatMap: install =>
      val header = List(
        "name: release",
        "on:",
        "  workflow_dispatch:",
        "permissions:",
        "  contents: read",
        "jobs:",
      )
      val clientNeeds = List("client-linux-x86_64", "client-linux-aarch64", "client-macos-aarch64")
      val jobs        = ships.foldLeft[Either[CiError, List[String]]](Right(Nil)): (seen, ship) =>
        seen.flatMap: lines =>
          val needs = install match
            case Some(found) if found.ship.name == ship.name => clientNeeds
            case _                                           => Nil
          releaseJob(graph, ship, sona, needs).map(lines ++ _)
      install match
        case None        => jobs.map(lines => (header ++ lines).mkString("\n") + "\n")
        case Some(found) =>
          for
            lines   <- jobs
            kit     <- kitJob(graph, found)
            clients <- clientJobs(graph)
            install <- installJob(graph, ships, found)
          yield (header ++ kit ++ clients ++ lines ++ install).mkString("\n") + "\n"

  private def releaseJob(
      graph: ProjectGraph,
      ship: Ship,
      sona: Publishing,
      needs: List[String],
  )(using RenderingShip): Either[CiError, List[String]] =
    val name = ship.name.value
    val head = List(
      s"  release-$name:"
    ) ++ (needs match
      case Nil   => Nil
      case names => needsLine(names)) ++ List(
      s"    runs-on: $Runner"
    ) ++ jobLimit(graph) ++ List(
      "    permissions:",
      "      contents: read",
      "    steps:",
      s"      - uses: $Checkout",
    ) ++ coursierCli(graph, s"release-$name")
    val publish = histosRun(s"./histos publish release $name") ++ List(
      "        env:",
      "          HISTOS_SESSION: release",
    ) ++ sona.secretNames.map(secret)
    Right(head ++ publish)

  /** Compile the link kit and the shim before any client job, and before Sonatype. */
  private def kitJob(graph: ProjectGraph, install: Install)(using RenderingShip): Either[CiError, List[String]] =
    Right(
      List(
        "  client-kit:",
        s"    runs-on: $Runner",
      ) ++ jobLimit(graph) ++ List(
        "    permissions:",
        "      actions: write",
        "      contents: read",
        "    steps:",
        s"      - uses: $Checkout",
      ) ++ coursierCli(graph, "client-kit") ++ histosRun(
        s"./histos publish local ${install.ship.name.value}"
      ) ++ kitArtifact ++ shimArtifact
    )

  private def clientJobs(graph: ProjectGraph)(using RenderingShip): Either[CiError, List[String]] =
    graph.runnerTools.llvm match
      case None =>
        Left(CiError.Pins("a toolchain client needs runnerTools.llvm so the release can link histos-client"))
      case Some(llvm) =>
        Right(
          clientJob(graph, DistLayout.ClientHost.LinuxX86_64, Runner, llvm) ++
            clientJob(graph, DistLayout.ClientHost.LinuxAarch64, LinuxArmRunner, llvm) ++
            clientJob(graph, DistLayout.ClientHost.MacosAarch64, MacRunner, llvm)
        )

  private val LinuxArmRunner: String = "ubuntu-26.04-arm"
  private val MacRunner: String      = "macos-15"

  private def clientJob(
      graph: ProjectGraph,
      host: DistLayout.ClientHost,
      runner: String,
      llvm: histos.ToolRevision,
  )(using RenderingShip): List[String] =
    val name    = host.token
    val archive = host match
      case DistLayout.ClientHost.LinuxX86_64  => s"LLVM-${llvm.value}-Linux-X64.tar.xz"
      case DistLayout.ClientHost.LinuxAarch64 => s"LLVM-${llvm.value}-Linux-ARM64.tar.xz"
      case DistLayout.ClientHost.MacosAarch64 => s"LLVM-${llvm.value}-macOS-ARM64.tar.xz"
    val hex = LlvmDigest.of(archive).getOrElse("missing")
    val url = s"https://github.com/llvm/llvm-project/releases/download/llvmorg-${llvm.value}/$archive"
    List(
      s"  client-$name:",
      "    needs: [client-kit]",
      s"    runs-on: $runner",
    ) ++ jobLimit(graph) ++ List(
      "    permissions:",
      "      actions: read",
      "      contents: read",
      "    steps:",
      s"      - uses: $Checkout",
    ) ++ CiInstall.jarSteps(graph) ++ List(
      s"      - uses: ${ActionPins.cache.line}",
      "        with:",
      "          path: ${{ runner.temp }}/llvm",
      s"          key: llvm-${llvm.value}-$${{ runner.os }}-$${{ runner.arch }}",
      "      - run: |",
      "          dir=\"${{ runner.temp }}/llvm\"",
      "          if [ ! -x \"$dir/bin/clang\" ]; then",
      "            mkdir -p \"$dir\"",
      s"            curl -fsSL \"$url\" -o \"$$dir/llvm.tar.xz\"",
      s"            expected=\"$hex\"",
      "            got=$(openssl dgst -sha256 \"$dir/llvm.tar.xz\" | awk '{print $NF}')",
      "            [ \"$got\" = \"$expected\" ] || { echo \"llvm checksum mismatch\" >&2; exit 1; }",
      "            tar -xJf \"$dir/llvm.tar.xz\" -C \"$dir\" --strip-components=1",
      "            rm \"$dir/llvm.tar.xz\"",
      "          fi",
      "          test -x \"$dir/bin/clang\"",
      "          echo \"$dir/bin\" >> \"$GITHUB_PATH\"",
      "          if [ \"$(uname -s)\" = Darwin ]; then",
      "            echo \"SDKROOT=$(xcrun --show-sdk-path)\" >> \"$GITHUB_ENV\"",
      "          fi",
      "          if [ -n \"$LD_LIBRARY_PATH\" ]; then",
      "            echo \"LD_LIBRARY_PATH=$dir/lib:$LD_LIBRARY_PATH\" >> \"$GITHUB_ENV\"",
      "          else",
      "            echo \"LD_LIBRARY_PATH=$dir/lib\" >> \"$GITHUB_ENV\"",
      "          fi",
      s"      - uses: ${ActionPins.downloadArtifact.line}",
      "        with:",
      "          name: client-kit",
      "          path: dist-in/client-kit",
      "      - run: |",
      "          set -eu",
      "          jar=$(find \"$HOME/.histos/toolchains\" -name histos.jar | head -n 1)",
      "          dir=$(dirname \"$jar\")",
      "          cp dist-in/client-kit/client-kit.zip \"$dir/client-kit.zip\"",
      "          java -Xmx4g --enable-native-access=ALL-UNNAMED -jar \"$dir/histos.jar\" toolchain client",
      s"          cp \"$$dir/histos-client\" \"histos-client-$name\"",
      s"      - uses: ${ActionPins.uploadArtifact.line}",
      "        with:",
      s"          name: client-$name",
      s"          path: histos-client-$name",
      "          if-no-files-found: error",
    )

  /** The link kit `publish local` compiled, uploaded beside the shim. */
  private def kitArtifact: List[String] =
    List(
      s"      - uses: ${ActionPins.uploadArtifact.line}",
      "        with:",
      "          name: client-kit",
      s"          path: ${DistLayout.BuiltKit}",
      "          if-no-files-found: error",
    )

  /** The one toolchain ship. None when no ship names a toolchain. Two ships fail. */
  private final case class Install(ship: Ship)

  /** One ship with `.toolchain`. None when no ship names a toolchain. Two ships fail. */
  private def toolchain(graph: ProjectGraph): Either[CiError, Option[Install]] =
    graph.catalog.ships.filter(_.toolchain.isDefined) match
      case Nil         => Right(None)
      case ship :: Nil => Right(Some(Install(ship)))
      case ship :: _   => Left(CiError.SnapshotClients(ship.name))

  private def shipVersion(ship: Ship): String =
    ship match
      case line: Ship.Line => line.number.render

  private def installJob(
      graph: ProjectGraph,
      ships: List[Ship],
      install: Install,
  )(using RenderingShip): Either[CiError, List[String]] =
    val needed = ships.map(row => s"release-${row.name.value}")
    install.ship.toolchain match
      case None         => Left(CiError.SnapshotClients(install.ship.name))
      case Some(linked) =>
        coordinate(graph, linked.launcher).map: (group, artifact) =>
          distJob(
            graph,
            shipVersion(install.ship),
            group,
            artifact,
            needed ++ List("client-linux-x86_64", "client-linux-aarch64", "client-macos-aarch64"),
          )

  /** Organization and published artifact of the launcher. The install manifest names this coordinate. */
  private def coordinate(graph: ProjectGraph, name: ProjectName): Either[CiError, (String, String)] =
    graph.organization match
      case None =>
        Left(CiError.Pins("the build has no organization, so the install manifest cannot name a coordinate"))
      case Some(org) =>
        graph.get(name) match
          case Some(module: Module) =>
            val artifact = ArtifactName.base(module, ArtifactName.owning(graph, name))
            Right(org.value -> artifact)
          case _ => Left(CiError.NotModule(name))

  /** The installer the README curls. A piped `sh` cannot see its own file, so the release publishes this copy. */
  private def shimArtifact: List[String] =
    List(
      s"      - uses: ${ActionPins.uploadArtifact.line}",
      "        with:",
      "          name: shim",
      "          path: install/histos",
      "          if-no-files-found: error",
    )

  private def distJob(
      graph: ProjectGraph,
      version: String,
      group: String,
      artifact: String,
      needed: List[String],
  )(using RenderingShip): List[String] =
    List(
      "  install:",
      s"    needs: [${needed.mkString(", ")}]",
      s"    runs-on: $Runner",
    ) ++ jobLimit(graph) ++ List(
      "    permissions:",
      "      actions: read",
      "      contents: write",
      "    steps:",
      s"      - uses: $Checkout",
    ) ++ CiInstall.steps(graph) ++ SupplyYaml.preflight(graph, "install") ++ List(
      s"      - uses: ${ActionPins.downloadArtifact.line}",
      "        with:",
      "          path: dist-in",
      "      - run: |",
      "          set -eu",
      s"          version=$version",
      s"          group=$group",
      s"          artifact=$artifact",
      "          kit=dist-in/client-kit/client-kit.zip",
      "          linux=dist-in/client-linux-x86_64/histos-client-linux-x86_64",
      "          linux_arm=dist-in/client-linux-aarch64/histos-client-linux-aarch64",
      "          macos=dist-in/client-macos-aarch64/histos-client-macos-aarch64",
      "          sha() { sha256sum \"$1\" | awk '{print $1}'; }",
      "          kit_sha=$(sha \"$kit\")",
      "          linux_sha=$(sha \"$linux\")",
      "          linux_arm_sha=$(sha \"$linux_arm\")",
      "          macos_sha=$(sha \"$macos\")",
      "          kit_name=\"kit-$kit_sha.zip\"",
      "          cp \"$kit\" \"$kit_name\"",
      "          cp \"$linux\" histos-client-linux-x86_64",
      "          cp \"$linux_arm\" histos-client-linux-aarch64",
      "          cp \"$macos\" histos-client-macos-aarch64",
      "          shim_file=dist-in/shim/histos",
      "          shim_sha=$(sha \"$shim_file\")",
      "          cp \"$shim_file\" shim",
      "          cp \"$shim_file\" \"shim-$shim_sha\"",
      "          printf '%s\\n' \"$shim_sha\" > shim.sha256",
      "          cat > \"$version-manifest.json\" <<EOF",
      "          {",
      "            \"version\": \"$version\",",
      "            \"group\": \"$group\",",
      "            \"artifact\": \"$artifact\",",
      "            \"revision\": \"$version\",",
      "            \"clientKit\": \"$kit_name\",",
      "            \"clientKitSha256\": \"$kit_sha\",",
      "            \"clientLinuxX86_64\": \"histos-client-linux-x86_64\",",
      "            \"clientLinuxX86_64Sha256\": \"$linux_sha\",",
      "            \"clientLinuxAarch64\": \"histos-client-linux-aarch64\",",
      "            \"clientLinuxAarch64Sha256\": \"$linux_arm_sha\",",
      "            \"clientMacosAarch64\": \"histos-client-macos-aarch64\",",
      "            \"clientMacosAarch64Sha256\": \"$macos_sha\"",
      "          }",
      "          EOF",
      "          gh release upload dist \"$version-manifest.json\" \"$kit_name\" histos-client-linux-x86_64 histos-client-linux-aarch64 histos-client-macos-aarch64 \"shim-$shim_sha\" shim shim.sha256 --clobber --repo \"$GITHUB_REPOSITORY\"",
      "          snap_kit=",
      "          if gh release download dist --repo \"$GITHUB_REPOSITORY\" --pattern \"$version-SNAPSHOT-manifest.json\" --output snapshot-manifest.json; then",
      "            snap_kit=$(sed -n 's/.*\"clientKit\": \"\\([^\"]*\\)\".*/\\1/p' snapshot-manifest.json)",
      "          fi",
      "          gh api --paginate \"repos/$GITHUB_REPOSITORY/releases/tags/dist\" --jq '.assets[] | \"\\(.id)\\t\\(.name)\"' | while IFS=\"$(printf '\\t')\" read -r id name; do",
      "            keep=no",
      "            case \"$name\" in",
      "              shim|shim.sha256|shim-\"$shim_sha\"|\"$version-manifest.json\"|\"$kit_name\"|histos-client-linux-x86_64|histos-client-linux-aarch64|histos-client-macos-aarch64|\"$version-SNAPSHOT-manifest.json\"|channel-\"$version\"-SNAPSHOT) keep=yes ;;",
      "            esac",
      "            if [ -n \"$snap_kit\" ] && [ \"$name\" = \"$snap_kit\" ]; then keep=yes; fi",
      "            if [ \"$keep\" = no ]; then gh api -X DELETE \"repos/$GITHUB_REPOSITORY/releases/assets/$id\"; fi",
      "          done",
      "        env:",
      "          GH_TOKEN: ${{ github.token }}",
    )

  /** Promote does not sign, so this file does not list `secretNames`. */
  private val promoteSecrets: List[String] =
    List("SONATYPE_USERNAME", "SONATYPE_PASSWORD")

  private def promoteDocument(graph: ProjectGraph)(using RenderingShip): String =
    val lines = List(
      "name: promote",
      "on:",
      "  workflow_dispatch:",
      "    inputs:",
      "      deployment:",
      "        description: deployment id",
      "        required: true",
      "        type: string",
      "permissions:",
      "  contents: read",
      "jobs:",
      "  promote:",
      s"    runs-on: $Runner",
    ) ++ jobLimit(graph) ++ List(
      "    steps:",
      s"      - uses: $Checkout",
    ) ++ coursierCli(graph, "promote") ++ histosRun(
      "./histos publish promote ${{ inputs.deployment }}"
    ) ++ secretEnv(promoteSecrets)
    lines.mkString("\n") + "\n"

  private def secretEnv(names: List[String]): List[String] =
    names match
      case Nil => Nil
      case _   => "        env:" :: names.map(secret)

  private def secret(name: String): String =
    s"          $name: $${{ secrets.$name }}"

  /** A matrix step runs for every cell, or only for the cells that name the tool. */
  private enum MatrixScope:
    case Whole
    case Cell

  /** `npm ci` at the repository root. Not a tool install. */
  private enum NpmInstall:
    case Off
    case On(scope: MatrixScope)

  /** Matrix rows are a name and a command, or those plus the tool flags. */
  private enum ToolColumns:
    case Off
    case On

  /** On a push, `github.ref` is `refs/heads/<branch>` and `repository.default_branch` is the short name. */
  private val OnDefaultBranch: String =
    "github.ref == format('refs/heads/{0}', github.event.repository.default_branch)"

  private val OnDefaultPush: String =
    s"github.event_name == 'push' && $OnDefaultBranch"

  /** Required verification runs on pull requests, main pushes, and manual dispatch. */
  private val OnVerify: String =
    "github.event_name == 'pull_request' || github.event_name == 'workflow_dispatch' || github.event_name == 'push'"

  private val NoneFailed: String =
    "!cancelled() && !contains(needs.*.result, 'failure')"

  private[workflow] def mergeTree: String = JobCheck.MergeTreeJob.value

  private val SkipVerify = s"needs.$mergeTree.result == 'success' && needs.$mergeTree.outputs.skip-verify == 'true'"

  private[workflow] val VerifyJobName: String = "verify"

  private[workflow] val verified: String =
    val job = VerifyJobName
    s"(needs.$job.result == 'success' || ($OnDefaultPush && needs.$job.result == 'skipped' && $SkipVerify))"

  private[workflow] def succeeded(names: List[String]): String =
    ("!cancelled()" :: names.distinct.map(name => s"needs.$name.result == 'success'")).mkString(" && ")

  private def needsLine(names: List[String]): List[String] =
    List(s"    needs: [${names.distinct.mkString(", ")}]")

  private def gatedVerify(upstream: List[String]): List[String] =
    needsLine(upstream :+ mergeTree) ++ List(
      s"    if: ${quote(s"($OnVerify) && ${succeeded(upstream)} && !($OnDefaultPush && $SkipVerify)")}"
    )

  private[workflow] def afterVerify(upstream: List[String], event: String): List[String] =
    needsLine(upstream ++ List(VerifyJobName, mergeTree)) ++ List(
      s"    if: ${quote(s"($event) && ${succeeded(upstream)} && $verified")}"
    )

  private val TreeNotice = "Histos verified tree"

  private def mergeTreeJob(graph: ProjectGraph): String =
    val limit = graph.ci.timeout match
      case JobTimeout.Unbounded      => 3
      case JobTimeout.Minutes(count) => count.min(3)
    (List(
      s"  $mergeTree:",
      s"    if: ${quote(OnDefaultPush)}",
      s"    runs-on: $Runner",
      s"    timeout-minutes: $limit",
      "    permissions:",
      "      contents: read",
      "      pull-requests: read",
      "      checks: read",
      "    outputs:",
      "      skip-verify: ${{ steps.tree.outputs.skip-verify }}",
      "    steps:",
      s"      - uses: $Checkout",
      "        id: checkout",
      "        continue-on-error: true",
      "        with:",
      "          persist-credentials: false",
      "          sparse-checkout: .github/workflows",
      "      - id: tree",
      "        if: steps.checkout.outcome == 'success'",
      "        shell: bash",
      "        env:",
      "          GH_TOKEN: ${{ github.token }}",
      "          DEFAULT_BRANCH: ${{ github.event.repository.default_branch }}",
      "          FORCED_PUSH: ${{ github.event.forced }}",
      s"          TREE_NOTICE: ${quote(TreeNotice)}",
      "        run: |",
      runScript(mergeTreeScript(VerifyJobName)),
    )).mkString("\n")

  private[workflow] def mergeTreeScript(check: String = "verify"): String =
    """export GH_PROMPT_DISABLED=1
      |can_reuse_verify() {
      |  [[ "$FORCED_PUSH" == false ]] || return 1
      |  local pushes pr head tree head_tree check checks annotations
      |  pushes=$(gh api --paginate --slurp "repos/$GITHUB_REPOSITORY/commits/$GITHUB_SHA/pulls") || return 1
      |  pr=$(jq -ce --arg sha "$GITHUB_SHA" --arg base "$DEFAULT_BRANCH" --arg repo "$GITHUB_REPOSITORY" '
      |    [ .[][] | select(.state == "closed" and (.merged_at | type == "string")
      |      and .merge_commit_sha == $sha and .base.ref == $base and .base.repo.full_name == $repo) ]
      |    | if length == 1 then .[0] else empty end' <<< "$pushes") || return 1
      |  head=$(jq -er '.head.sha | select(test("^[0-9a-f]{40}$"))' <<< "$pr") || return 1
      |  tree=$(git rev-parse --verify "$GITHUB_SHA^{tree}") || return 1
      |  head_tree=$(gh api "repos/$GITHUB_REPOSITORY/git/commits/$head" --jq .tree.sha) || return 1
      |  [[ -n "$tree" && "$tree" == "$head_tree" ]] || return 1
      |  checks=$(gh api --paginate --slurp "repos/$GITHUB_REPOSITORY/commits/$head/check-runs?check_name=verify&filter=all") || return 1
      |  check=$(jq -er --arg head "$head" --arg merged "$(jq -r .merged_at <<< "$pr")" '
      |    [ .[].check_runs[] | select(.name == "verify" and .head_sha == $head and .app.slug == "github-actions"
      |      and (.started_at | type == "string") and .started_at <= $merged) ]
      |    | max_by(.id) | select(.status == "completed" and .conclusion == "success"
      |      and (.completed_at | type == "string") and .completed_at <= $merged) | .id' <<< "$checks") || return 1
      |  annotations=$(gh api --paginate --slurp "repos/$GITHUB_REPOSITORY/check-runs/$check/annotations") || return 1
      |  jq -e --arg title "$TREE_NOTICE" --arg proof "PR $(jq -r .number <<< "$pr"): $tree" '
      |    any(.[][]; .annotation_level == "notice" and .title == $title and .message == $proof)' <<< "$annotations" > /dev/null
      |}
      |skip=false
      |if can_reuse_verify; then skip=true; fi
      |printf 'skip-verify=%s\n' "$skip" >> "$GITHUB_OUTPUT"""".stripMargin
      .replace("check_name=verify", s"check_name=$check")
      .replace(".name == \"verify\"", s".name == \"$check\"")

  /** GitHub attaches the check to the head SHA, but checkout tests the pull request's synthetic merge commit. */
  private def recordVerifyTree: List[String] = List(
    "      - name: Record the verified pull request tree",
    "        if: github.event_name == 'pull_request'",
    "        shell: bash",
    "        env:",
    "          PR_NUMBER: ${{ github.event.pull_request.number }}",
    "        run: |",
    "          tree=$(git rev-parse --verify 'HEAD^{tree}')",
    s"          printf '::notice file=.github/workflows/$fileName,line=1,title=$TreeNotice::PR %s: %s\\n' \"$$PR_NUMBER\" \"$$tree\"",
  )

  /** With no explicit status check, GitHub also requires successful dependencies. */
  private def verifyIf: List[String] =
    List(s"    if: ${quote(OnVerify)}")

  private def verifyNeeds: List[String] =
    List(s"    if: ${quote(s"($OnVerify) && ($NoneFailed)")}")

  /** `on.push.branches` is a static glob. GitHub evaluates it before the `github` context exists, so `branch` is the
    * short name resolved when this file is written. `pull_request` still validates every other branch. A push to a
    * feature branch does not start this file, so one commit on an open pull request is one run. Verify jobs repeat
    * [[OnVerify]] on PR, main push, and dispatch. `$default-branch` is a workflow-template token and is not written
    * here. `workflow_dispatch` is on this file because verify accepts it. A label, a path, a cron, or `workflow_run` is
    * not: those are their own files.
    */
  private def header(extra: CiHeader, graph: ProjectGraph, branch: String): List[String] =
    val tags =
      if extra.tags.isEmpty then Nil
      else "    tags:" :: extra.tags.map(tag => s"      - ${quote(tag)}")
    val merge   = if extra.extras.contains(CiExtra.MergeGroup) then List("  merge_group:") else Nil
    val release = if extra.extras.contains(CiExtra.Release) then List("  release:") else Nil
    List(
      "name: ci",
      "on:",
      "  pull_request:",
      "    types: [opened, synchronize, reopened, labeled]",
      "  push:",
      "    branches:",
      s"      - ${quote(branch)}",
    ) ++ tags ++ dispatchInputs(extra.inputs) ++ merge ++ release ++ List(
      "permissions:",
      "  contents: read",
    ) ++ workflowEnv(graph) ++ List(
      "jobs:"
    )

  private def workflowEnv(graph: ProjectGraph): List[String] =
    val plain = graph.ci.env.filter {
      case (_, histos.plugin.EnvValue.Secret(_)) => false
      case _                                     => true
    }
    plain match
      case Nil => Nil
      case _   =>
        "env:" :: plain.map:
          case (name, value) => s"  ${name.value}: ${workflowValue(value)}"

  private def workflowValue(value: histos.plugin.EnvValue): String =
    value match
      case histos.plugin.EnvValue.Plain(text)   => quote(text)
      case histos.plugin.EnvValue.Secret(name)  => s"$${{ secrets.${name.value} }}"
      case histos.plugin.EnvValue.Github(field) =>
        field match
          case histos.plugin.GithubField.Sha     => "${{ github.sha }}"
          case histos.plugin.GithubField.RefName => "${{ github.ref_name }}"
          case histos.plugin.GithubField.Token   => "${{ github.token }}"
      case histos.plugin.EnvValue.Env(name) => s"$${{ env.${name.value} }}"

  private def dispatchInputs(inputs: List[histos.plugin.DispatchInput]): List[String] =
    inputs match
      case Nil => List("  workflow_dispatch:")
      case _   =>
        "  workflow_dispatch:" :: "    inputs:" :: inputs.flatMap: input =>
          val kind = input.kind match
            case histos.plugin.InputKind.Text    => "string"
            case histos.plugin.InputKind.Boolean => "boolean"
            case histos.plugin.InputKind.Choice  => "choice"
          List(
            s"      ${input.name.value}:",
            s"        description: ${input.name.value}",
            "        required: false",
            s"        type: $kind",
          ) ++ input.default.toList.map(value => s"        default: ${quote(value)}")

  /** Job-scoped tools for the selected cells. Verify prepares scaladoc's tools only when requested and shares one
    * restore of the compile store across all checks. Compile saves that store for its readers. Node is installed for a
    * JavaScript module, or when Playwright is installed. `setup-node` does not set `cache: npm`: that key is a package
    * lock, and Chekhov does not read it. The test job runs `npm ci` when it runs a JavaScript module and the repo root
    * has `package-lock.json`. LLVM is installed for a native module. The runner is `ubuntu-26.04`, so a miss downloads
    * `LLVM-<revision>-Linux-X64.tar.xz` from the llvm-project release and unpacks it. A hit does not. The step runs
    * either way: it checks `clang` and puts `bin` on `PATH`. Chekhov reads Playwright from `~/.cache/chekhov`. An unset
    * `PLAYWRIGHT_BROWSERS_PATH` is `~/.cache/ms-playwright` on this runner. A Playwright revision installs the browser
    * even when no module is Firefox, because a JVM suite can launch it. `npm install` and `install firefox` run when
    * that cache misses. The step still runs on a hit, checks the package, and runs `install-deps`: the runner does not
    * cache system packages with the browsers. Coursier is the Linux default of `Resolve.coursier` when `COURSIER_CACHE`
    * is unset. `hashFiles` names the build file while the build resolves, and the pin while it is locked. No step sets
    * `restore-keys`. Every job that runs `./histos` installs Histos the way the build chose and does not install a JDK
    * or the `cs` binary.
    */
  private def steps(
      tools: RunnerTools,
      resolution: Resolution,
      need: ToolNeed,
      scope: MatrixScope,
      install: NpmInstall,
  ): List[String] =
    toolSteps(tools, need, scope, install) ++ coursierStep(resolution)

  private def toolSteps(tools: RunnerTools, need: ToolNeed, scope: MatrixScope, install: NpmInstall): List[String] =
    nodeStep(if need.node then tools.node else None, scope) ++
      npmCi(install) ++
      llvmStep(if need.llvm then tools.llvm else None, scope) ++
      opensslStep(need.openssl, scope) ++
      playwrightStep(if need.playwright then tools.playwright else None, tools.browsers, scope)

  private def npmCi(install: NpmInstall): List[String] =
    install match
      case NpmInstall.Off       => Nil
      case NpmInstall.On(scope) =>
        val guard = cellFlag(scope, "npm").toList.map(text => s"        if: $text")
        List(s"      - run: ${quote("npm ci")}") ++ guard

  private def cellFlag(scope: MatrixScope, flag: String): Option[String] =
    scope match
      case MatrixScope.Whole => None
      case MatrixScope.Cell  => Some(s"matrix.$flag == 'true'")

  /** Current major. v4 still targets Node 20. */
  private val ToolCache = ActionPins.cache.line

  private val CoursierCache = "~/.cache/coursier/v1"

  private val PlaywrightBrowsers = "~/.cache/ms-playwright"

  private def coursierKey(resolution: Resolution): String =
    val named = resolution match
      case Resolution.Solve => "histos.scala"
      case Resolution.Lock  => "dependencies.lock"
    s"coursier-$${{ hashFiles('$named') }}-$${{ runner.os }}-$${{ runner.arch }}"

  private def toolKey(name: String, revision: String): String =
    s"$name-$revision-$${{ runner.os }}-$${{ runner.arch }}"

  private def cacheStep(
      id: Option[String],
      paths: List[String],
      key: String,
      condition: Option[String] = None,
  ): List[String] =
    paths match
      case Nil => Nil
      case _   =>
        val ident = id match
          case None       => Nil
          case Some(name) => List(s"        id: $name")
        val guard = condition.toList.map(text => s"        if: $text")
        List(s"      - uses: $ToolCache") ++ ident ++ guard ++ List("        with:") ++ cachePaths(paths) ++ List(
          s"          key: ${quote(key)}"
        )

  private def cachePaths(paths: List[String]): List[String] =
    paths match
      case path :: Nil => List(s"          path: ${quote(path)}")
      case many        => "          path: |" :: many.map(path => s"            $path")

  private def coursierStep(resolution: Resolution): List[String] =
    cacheStep(None, List(CoursierCache), coursierKey(resolution))

  /** Node first, then Histos, then the job's preflight. A daemon started before `setup-node` keeps the runner's older
    * Node.
    */
  private def coursierCli(graph: ProjectGraph, job: String)(using RenderingShip): List[String] =
    nodeStep(graph.runnerTools.node, MatrixScope.Whole) ++ CiInstall.steps(graph) ++ SupplyYaml.preflight(graph, job)

  private def nodeStep(floor: Option[NodeFloor], scope: MatrixScope): List[String] =
    floor match
      case None        => Nil
      case Some(major) =>
        val guard = cellFlag(scope, "node").toList.map(text => s"        if: $text")
        List(s"      - uses: ${ActionPins.setupNode.line}") ++ guard ++ List(
          "        with:",
          s"          node-version: ${quote(major.value.toString)}",
        )

  private def llvmStep(revision: Option[ToolRevision], scope: MatrixScope): List[String] =
    revision match
      case None         => Nil
      case Some(pinned) =>
        val directory = "${{ runner.temp }}/llvm"
        val version   = pinned.value
        val archive   = s"LLVM-$version-Linux-X64.tar.xz"
        val url       = s"https://github.com/llvm/llvm-project/releases/download/llvmorg-$version/$archive"
        val cell      = cellFlag(scope, "llvm")
        val hex       = LlvmDigest.of(archive).getOrElse("missing")
        cacheStep(Some("llvm"), List(directory), toolKey("llvm", version), cell) ++ List(
          "      - run: |",
          s"          dir=${quote(directory)}",
          "          if [ \"${{ steps.llvm.outputs.cache-hit }}\" != \"true\" ]; then",
          "            mkdir -p \"$dir\"",
          s"            curl -fsSL ${quote(url)} -o \"$$dir/llvm.tar.xz\"",
          s"            expected=${quote(hex)}",
          "            got=$(openssl dgst -sha256 \"$dir/llvm.tar.xz\" | awk '{print $NF}')",
          "            [ \"$got\" = \"$expected\" ] || { echo \"llvm checksum mismatch\" >&2; exit 1; }",
          "            tar -xJf \"$dir/llvm.tar.xz\" -C \"$dir\" --strip-components=1",
          "            rm \"$dir/llvm.tar.xz\"",
          "          fi",
          "          test -x \"$dir/bin/clang\"",
          "          echo \"$dir/bin\" >> \"$GITHUB_PATH\"",
          "          if [ -n \"$LD_LIBRARY_PATH\" ]; then",
          s"""            echo "LD_LIBRARY_PATH=$$dir/lib:$$LD_LIBRARY_PATH" >> "$$GITHUB_ENV"""",
          "          else",
          "            echo \"LD_LIBRARY_PATH=$dir/lib\" >> \"$GITHUB_ENV\"",
          "          fi",
        ) ++ cell.toList.map(text => s"        if: $text")

  /** Native modules that link OpenSSL need the headers and the shared libraries on the runner. */
  private def opensslStep(needed: Boolean, scope: MatrixScope): List[String] =
    if !needed then Nil
    else
      val names = NativeCi.packages.mkString(" ")
      val cell  = cellFlag(scope, "openssl")
      List(
        "      - name: Install native link libraries",
        "        run: |",
        "          sudo apt-get update",
        s"          sudo apt-get install -y $names",
      ) ++ cell.toList.map(text => s"        if: $text")

  private def playwrightStep(
      revision: Option[ToolRevision],
      browsers: Set[histos.Browser],
      scope: MatrixScope,
  ): List[String] =
    revision match
      case None         => Nil
      case Some(pinned) =>
        val version = pinned.value
        val named   = browsers.toList.map(_.token).sorted.mkString(" ")
        val cell    = cellFlag(scope, "playwright")
        cacheStep(
          Some("playwright"),
          List(s"~/.cache/chekhov/playwright/$version", PlaywrightBrowsers),
          toolKey("playwright", version),
          cell,
        ) ++ script(
          raw"""dir="$$HOME/.cache/chekhov/playwright/$version"
               |if [ "$${{ steps.playwright.outputs.cache-hit }}" != "true" ]; then
               |  mkdir -p "$$dir"
               |  npm install --prefix "$$dir" --no-fund --no-audit --no-progress playwright@$version
               |  node "$$dir/node_modules/playwright/cli.js" install $named
               |fi
               |test -d "$$dir/node_modules/playwright"
               |
               |apt=$$(mktemp -d)
               |trap 'rm -rf "$$apt"' EXIT
               |sudo_path=$$(command -v sudo)
               |sourceparts=
               |# Playwright elevates only apt. Match its request without executing its shell text as root.
               |cat > "$$apt/sudo" <<'SUDO'
               |#!/bin/bash
               |prefix='apt-get update&& apt-get install -y --no-install-recommends '
               |package='[a-z0-9]([a-z0-9.+-]*[a-z0-9])?'
               |if [[ $$# != 4 || $$1 != -- || $$2 != sh || $$3 != -c || $$4 != "$$prefix"* ]]; then
               |  echo 'Unexpected Playwright sudo request' >&2
               |  exit 1
               |fi
               |names=$${4#"$$prefix"}
               |if [[ ! $$names =~ ^$$package(\ $$package)*$$ ]]; then
               |  echo 'Unexpected Playwright apt package list' >&2
               |  exit 1
               |fi
               |IFS=' ' read -r -a packages <<< "$$names"
               |exec "$$HISTOS_PLAYWRIGHT_SUDO" -n -- /usr/bin/timeout --kill-after=5s 180s /bin/bash -c '
               |  opts=(-o Acquire::Retries=1 -o Acquire::http::Timeout=10 -o Acquire::https::Timeout=10
               |        -o APT::Update::Error-Mode=any)
               |  if [[ -n $$1 ]]; then opts+=(-o "Dir::Etc::sourceparts=$$1"); fi
               |  shift
               |  apt-get "$${opts[@]}" update && apt-get "$${opts[@]}" install -y --no-install-recommends "$$@"
               |' histos-playwright "$$HISTOS_PLAYWRIGHT_SOURCEPARTS" "$${packages[@]}"
               |SUDO
               |chmod +x "$$apt/sudo"
               |install_deps() {
               |  PATH="$$apt:$$PATH" HISTOS_PLAYWRIGHT_SUDO="$$sudo_path" HISTOS_PLAYWRIGHT_SOURCEPARTS="$$sourceparts" \
               |    node "$$dir/node_modules/playwright/cli.js" install-deps $named
               |}
               |if install_deps; then
               |  exit 0
               |else
               |  status=$$?
               |fi
               |
               |# Bypass the runner's mirror list without editing the installed sources or their signing keys.
               |sourceparts="$$apt/sources.list.d"
               |cp -R /etc/apt/sources.list.d "$$sourceparts"
               |cp "$$sourceparts/ubuntu.sources" "$$apt/ubuntu.sources"
               |for mirror in azure.archive.ubuntu.com archive.ubuntu.com; do
               |  echo "Playwright dependency install exited $$status; retrying with https://$$mirror/ubuntu" >&2
               |  sed -E "/^URIs:/ s#(mirror\+file:/etc/apt/apt-mirrors\.txt|https?://(azure\.archive|archive|security)\.ubuntu\.com/ubuntu/?)([[:space:]]|$$)#https://$$mirror/ubuntu/\3#g" \
               |    "$$apt/ubuntu.sources" > "$$apt/sources.list.d/ubuntu.sources"
               |  if install_deps; then
               |    exit 0
               |  else
               |    status=$$?
               |  fi
               |done
               |exit "$$status"""".stripMargin
        ) ++ cell.toList.map(text => s"        if: $text")

  private val prBaseEnv = "          PR_BASE: ${{ github.event.pull_request.base.sha }}"

  private val diffBaseEnv = List("        env:", SupplyYaml.jobTokenEnv, prBaseEnv)

  private def affectedJob(graph: ProjectGraph)(using RenderingShip): String =
    val script = runScript(
      """modules=$(./histos affected || echo '["all"]')
        |echo "modules=$modules" >> "$GITHUB_OUTPUT"""".stripMargin
    )
    (List(
      "  affected:"
    ) ++ formatJobName(graph)
      .filterNot(_ => ProjectTaskPlan.foldsSuite(graph))
      .map(name => s"    needs: [$name]")
      .toList ++ List(
      s"    runs-on: $Runner"
    ) ++ jobLimit(graph) ++ List(
      "    permissions:",
      "      actions: read",
      "      contents: read",
      "    outputs:",
      "      modules: ${{ steps.affected.outputs.modules }}",
      "    steps:",
    ) ++ fullGitCheckout() ++ CiInstall.prepare(graph) ++ SupplyYaml.preflight(graph, "affected") ++ List(
      "      - id: affected"
    ) ++ diffBaseEnv ++ List(
      "        run: |",
      """          if modules=$(./histos affected); then""",
      """            :""",
      """          else""",
      """            modules='["all"]'""",
      """          fi""",
      """          echo "modules=$modules" >> "$GITHUB_OUTPUT"""",
    )).mkString("\n")

  /** A push to the default branch fills `main` and saves the store. Rebuild compiles. CopyIndex copies the pull-request
    * index alongside required main verification.
    */
  private def cacheSeed(jobs: List[TestJob], graph: ProjectGraph)(using RenderingShip): String =
    val needs   = jobs.map(job => toolNeed(graph, stagesOf(job), graph.runnerTools))
    val any     = needs.foldLeft(ToolNeed(Set.empty))(_ || _)
    val prepare = steps(graph.runnerTools, graph.resolution, any, MatrixScope.Whole, NpmInstall.Off)
    (List(
      "  cache-seed:"
    ) ++ afterVerify("affected" :: compileGate(graph), OnDefaultPush) ++ List(
      s"    runs-on: $Runner"
    ) ++ jobLimit(graph) ++ List(
      "    permissions:",
      "      actions: write",
      "      contents: read",
      "    steps:",
      s"      - uses: $Checkout",
    ) ++ coursierCli(graph, "cache-seed") ++ prepare ++ storeRestore ++ cacheWrite(
      "main",
      seedCommand(graph.promote),
    ) ++ storeSave).mkString("\n")

  private def testJob(jobs: List[TestJob], graph: ProjectGraph, lock: NpmLock)(using RenderingShip): List[String] =
    val needs     = jobs.map(job => toolNeed(graph, stagesOf(job), graph.runnerTools))
    val any       = needs.foldLeft(ToolNeed(Set.empty))(_ || _)
    val matrix    = jobs.size > 1
    val scope     = if matrix then MatrixScope.Cell else MatrixScope.Whole
    val install   = npmInstall(jobs, graph, lock, scope)
    val prepare   = steps(graph.runnerTools, graph.resolution, any, scope, install)
    val columns   = if matrix && any.any then ToolColumns.On else ToolColumns.Off
    val installed = coursierCli(graph, "test")
    jobs match
      case aggregate :: Nil =>
        List(
          "  test:"
        ) ++ afterVerify("affected" :: compileGate(graph), OnVerify) ++ List(
          s"    runs-on: $Runner"
        ) ++ jobLimit(graph) ++ List(
          "    permissions:",
          "      contents: read",
          "    steps:",
          s"      - uses: $Checkout",
        ) ++ installed ++ prepare ++ storeRestore ++ testRun(
          shellArgv(argv(aggregate))
        )
      case _ =>
        List(
          "  test:"
        ) ++ afterVerify("affected" :: compileGate(graph), OnVerify) ++ List(
          s"    runs-on: $Runner"
        ) ++ jobLimit(graph) ++ List(
          "    permissions:",
          "      contents: read",
          "    strategy:",
          "      fail-fast: false",
          "      matrix:",
          "        include:",
        ) ++ jobs.flatMap(job => include(job, graph, columns, install)) ++ List(
          "    steps:",
          s"      - uses: $Checkout",
        ) ++ installed ++ prepare ++ storeRestore ++ testRun("${{ matrix.command }}")

  private def include(
      job: TestJob,
      graph: ProjectGraph,
      columns: ToolColumns,
      install: NpmInstall,
  ): List[String] =
    val rows = List(
      s"          - name: ${quote(slug(job))}",
      s"            command: ${quote(shellArgv(argv(job)))}",
    )
    val flags = columns match
      case ToolColumns.Off => Nil
      case ToolColumns.On  =>
        val need = toolNeed(graph, stagesOf(job), graph.runnerTools)
        List(
          s"            node: ${quote(need.node.toString)}",
          s"            llvm: ${quote(need.llvm.toString)}",
          s"            openssl: ${quote(need.openssl.toString)}",
          s"            playwright: ${quote(need.playwright.toString)}",
        )
    rows ++ flags ++ npmColumn(job, install)

  /** True only for a cell whose modules contain JavaScript. The column exists only when the job installs from the
    * lockfile, so the node floor and the lock are already decided.
    */
  private def npmColumn(job: TestJob, install: NpmInstall): List[String] =
    install match
      case NpmInstall.On(MatrixScope.Cell) =>
        val runsJs = stagesOf(job).exists(_.cell.platform == Platform.Js)
        List(s"            npm: ${quote(runsJs.toString)}")
      case NpmInstall.On(MatrixScope.Whole) => Nil
      case NpmInstall.Off                   => Nil

  private def npmInstall(
      jobs: List[TestJob],
      graph: ProjectGraph,
      lock: NpmLock,
      scope: MatrixScope,
  ): NpmInstall =
    npmForStages(jobs.flatMap(stagesOf), graph, lock, scope)

  private def npmForStages(
      stages: List[histos.CompilationStage],
      graph: ProjectGraph,
      lock: NpmLock,
      scope: MatrixScope,
  ): NpmInstall =
    val runsJs = stages.exists(_.cell.platform == Platform.Js)
    if lock == NpmLock.Present && graph.runnerTools.node.isDefined && runsJs then NpmInstall.On(scope)
    else NpmInstall.Off

  enum Tool:
    case Node, Llvm, Playwright, OpenSsl

  final case class ToolNeed(required: Set[Tool]):
    def ||(other: ToolNeed): ToolNeed = ToolNeed(required ++ other.required)
    def node: Boolean                 = required.contains(Tool.Node)
    def llvm: Boolean                 = required.contains(Tool.Llvm)
    def playwright: Boolean           = required.contains(Tool.Playwright)
    def openssl: Boolean              = required.contains(Tool.OpenSsl)
    def any: Boolean                  = required.nonEmpty

  /** `stages` is the planned stage closure, including producer inputs when supplied by BuildDag. */
  def toolNeed(graph: ProjectGraph, stages: List[histos.CompilationStage], tools: RunnerTools): ToolNeed =
    val cells         = stages.map(_.cell).distinct
    val native        = cells.exists(_.platform == Platform.Native)
    val javascript    = cells.exists(_.platform == Platform.Js)
    val browser       = tools.playwright.isDefined && stages.exists(_.scope == histos.plugin.SourceSet.Test)
    val nativeModules = cells
      .filter(_.platform == Platform.Native)
      .flatMap(cell =>
        graph
          .get(cell.module)
          .collect:
            case module: Module => module
      )
    ToolNeed(
      List(
        Option.when(tools.node.isDefined && (javascript || browser))(Tool.Node),
        Option.when(tools.llvm.isDefined && native)(Tool.Llvm),
        Option.when(browser)(Tool.Playwright),
        Option.when(NativeCi.openssl(nativeModules))(Tool.OpenSsl),
      ).flatten.toSet
    )

  def toolSteps(graph: ProjectGraph, stages: List[histos.CompilationStage]): List[String] =
    steps(
      graph.runnerTools,
      graph.resolution,
      toolNeed(graph, stages, graph.runnerTools),
      MatrixScope.Whole,
      NpmInstall.Off,
    )

  private def stagesOf(job: TestJob): List[histos.CompilationStage] = job.cells.compileStageRoots

  private def slug(job: TestJob): String =
    val names = job.selection.targets match
      case histos.TestTargets.All                => Nil
      case histos.TestTargets.Named(first, rest) => (first :: rest).map(_.value).distinct
      case histos.TestTargets.Filtered(modules)  => modules.map(_.value).distinct
    val platforms = job.selection.platforms match
      case histos.PlatformSelection.All          => Nil
      case histos.PlatformSelection.Only(chosen) => chosen.all.map(_.token).distinct
    (names ++ platforms).mkString("-") match
      case ""   => "all"
      case name => name

  /** The job that owns compilation saves the store for later jobs. GitHub cache keys are immutable, so a writer deletes
    * an exact hit before replacing it. Fork pull requests lack the write token to delete caches.
    */
  private val StorePath = "~/.cache/histos"

  private val StoreRestore = s"actions/cache/restore@${ActionPins.cache.pin.sha.value} # ${ActionPins.cache.pin.tag}"

  private val StoreSave = s"actions/cache/save@${ActionPins.cache.pin.sha.value} # ${ActionPins.cache.pin.tag}"

  private def storeKey: String =
    val namespace =
      "${{ case(github.event_name == 'pull_request', format('pr-{0}', github.event.pull_request.number), 'main') }}"
    s"histos-store-$namespace-$${{ runner.os }}-$${{ runner.arch }}"

  private[workflow] def storeRestore: List[String] =
    List(
      s"      - uses: $StoreRestore",
      "        id: store",
      "        with:",
      s"          path: ${quote(StorePath)}",
      s"          key: ${quote(storeKey)}",
    )

  private def storeSave: List[String] = saveStore("always()", "always()")

  private def foldedStoreSave: List[String] =
    val canReplace =
      "github.event_name != 'pull_request' || github.event.pull_request.head.repo.full_name == github.repository"
    saveStore(s"success() && ($canReplace)", s"success() && (steps.store.outputs.cache-hit != 'true' || $canReplace)")

  private def saveStore(deleteWhen: String, saveWhen: String): List[String] =
    List(
      s"      - if: ${quote(deleteWhen)}",
      "        env:",
      "          GH_TOKEN: ${{ github.token }}",
      s"          STORE_KEY: ${quote(storeKey)}",
      "        run: |",
      "          if [ \"${{ steps.store.outputs.cache-hit }}\" = \"true\" ]; then",
      "            gh api --method DELETE /repos/${GITHUB_REPOSITORY}/actions/caches?key=${STORE_KEY}",
      "          fi",
      s"      - if: ${quote(saveWhen)}",
      s"        uses: $StoreSave",
      "        with:",
      s"          path: ${quote(StorePath)}",
      s"          key: ${quote(storeKey)}",
    )

  /** A pull request writes to `pr/<n>`; other runs use `CacheNamespace.Main`. */
  private val cacheNamespace: String =
    "${{ case(github.event_name == 'pull_request', format('pr/{0}', github.event.pull_request.number), 'main') }}"

  /** `Rebuild` compiles into `main`. `CopyIndex` copies the pull-request index and does not compile. */
  private def seedCommand(promote: Promote): String =
    promote match
      case Promote.Rebuild   => "./histos compile"
      case Promote.CopyIndex =>
        "./histos cache promote --from pr/${{ github.event.pull_request.number }} --to main"

  /** A writing step. The namespace is the caller's and the mode is write. */
  private def cacheWrite(namespace: String, command: String): List[String] =
    histosRun(command) ++ List(
      "        env:",
      s"          ${CacheNamespace.Key}: ${quote(namespace)}",
      s"          ${CacheConfig.ModeKey}: ${quote("write")}",
    )

  private def testRun(command: String): List[String] =
    val narrowed = s"$command --affected '$${{ needs.affected.outputs.modules }}'"
    cacheWrite(cacheNamespace, narrowed)

  /** Pinned image. `ubuntu-latest` moves, and this render should not move with it. */
  private val Runner = "ubuntu-26.04"

  /** One foreground command. Backgrounding it makes GitHub signal the shell and leave the command running. */
  private[workflow] def histosRun(command: String): List[String] =
    List(s"      - run: ${quote(command)}")

  /** The command line for a step that already opened its own `run` key. */
  private[workflow] def histosBody(command: String): List[String] =
    List(s"          ${command}")

  /** `timeout-minutes` for one job. Unbounded emits nothing. An out-of-range count emits nothing and [[limits]] fails
    * the render.
    */
  private[workflow] def jobLimit(graph: ProjectGraph): List[String] =
    graph.ci.timeout match
      case JobTimeout.Unbounded                                  => Nil
      case JobTimeout.Minutes(count) if JobTimeout.admits(count) => List(s"    timeout-minutes: $count")
      case JobTimeout.Minutes(_)                                 => Nil

  /** The whole history and the tags, the way zipx checks out. `fetch-depth: 0` is all branches and tags. A fetch still
    * does not write `refs/remotes/origin/HEAD`, so a job that renders a workflow follows this with
    * [[CiInstall.originHead]].
    */
  private[workflow] def fullGitCheckout(persistCredentials: Boolean = true): List[String] =
    val creds =
      if persistCredentials then Nil else List("          persist-credentials: false")
    List(
      s"      - uses: ${ActionPins.checkout.line}",
      "        with:",
      s"          fetch-depth: ${quote("0")}",
      s"          fetch-tags: ${quote("true")}",
    ) ++ creds

  /** Current major. v4 still targets Node 20, which the runner rewrites to Node 24. */
  private val Checkout = ActionPins.checkout.line

  private[workflow] def runner: String = Runner

  private[workflow] def onDefaultPush: String = OnDefaultPush

  private def verifyTools(
      graph: ProjectGraph,
      job: ProjectTaskJob,
      testStages: List[histos.CompilationStage],
      lock: NpmLock,
  ): List[String] =
    val doc = job.tasks.exists(_.action match
      case PlannedAction.Stock(histos.VerifyCheck.Scaladoc)                     => true
      case PlannedAction.Declared(ProjectAction.Check(VerifyRun.BuiltIn(name))) =>
        name.value == histos.task.TaskId.Doc.value
      case _ => false)
    val published = graph.catalog.ships.flatMap(_.members.toList).toSet
    val docStages = for
      case module: Module <- graph.projects if doc && published.contains(module.name)
      version  <- module.versions.all
      platform <- module.platforms.all
    yield histos.CompilationStage(histos.Cell(module.name, version, platform), histos.plugin.SourceSet.Main)
    val clientStages = job.tasks.flatMap(_.action match
      case PlannedAction.Declared(ProjectAction.Check(VerifyRun.PrepareToolchain(toolchain))) =>
        for
          case module: Module <- graph.get(toolchain.client).toList if module.platforms.all.contains(Platform.Native)
          version <- module.versions.all
        yield ProjectTaskBuild.stage(histos.Cell(module.name, version, Platform.Native))
      case _ => Nil)
    val compileStages = (job.tasks.flatMap(ProjectTaskBuild.compileOf) ++ clientStages)
      .flatMap: stage =>
        BuildDag
          .plan(graph, List(BuildNode.Compile(stage)))
          .toOption
          .toList
          .flatMap(_.nodes.collect { case BuildNode.Compile(cell) =>
            cell
          })
    val need   = toolNeed(graph, docStages ++ testStages ++ compileStages, graph.runnerTools)
    val client = if job.tasks.exists(_.link == ClientLink.Native) && !need.llvm then
      llvmStep(graph.runnerTools.llvm, MatrixScope.Whole)
    else Nil
    toolSteps(
      graph.runnerTools,
      need,
      MatrixScope.Whole,
      npmForStages(testStages, graph, lock, MatrixScope.Whole),
    ) ++ client

  /** Beside the suite. It does not wait for the suite. A floor on the ask is a flag. Excludes recorded on the build are
    * flags too. No floor does not fail on a rate.
    */
  private def coverageJob(graph: ProjectGraph, floors: CoverageFloors)(using RenderingShip): String =
    val command = ("./histos coverage" :: (floors.argv ++ graph.coverageExcludes.argv)).mkString(" ")
    val prepare =
      steps(
        graph.runnerTools,
        graph.resolution,
        ToolNeed(Set.empty),
        MatrixScope.Whole,
        NpmInstall.Off,
      )
    val lines = List(
      "  coverage:"
    ) ++ (if ProjectTaskPlan.foldsSuite(graph) then afterVerify(Nil, OnVerify)
          else afterCompile(graph) ++ verifyNeeds) ++ List(
      s"    runs-on: $Runner"
    ) ++ jobLimit(graph) ++ List(
      "    permissions:"
    ) ++ List(
      "      contents: read",
      "    steps:",
      s"      - uses: $Checkout",
    ) ++ coursierCli(graph, "coverage") ++ prepare ++ storeRestore ++ histosRun(command)
    lines.mkString("\n")

  /** Affected needs format even on events that do not run verification. */
  private def formatJob(graph: ProjectGraph)(using RenderingShip): String =
    (List(
      "  format:",
      s"    runs-on: $Runner",
    ) ++ jobLimit(graph) ++ List(
      "    permissions:",
      "      contents: read",
      "    steps:",
      s"      - uses: $Checkout",
    ) ++ script(scalaCliCheck(graph))).mkString("\n")

  private val ScalaCliRelease = "1.14.0"

  private val ScalaCliX64 =
    "7a55547894ecbc9cbf8682c5b2eb3680df0a305dc490e80a491ab873601baaa7"

  private val ScalaCliArm =
    "cccd7f0226118c5ee84435d5760c58c12c08972f15f70c528592cb638d83c5ee"

  /** `scala-cli fmt` reads `.scalafmt.conf`, including a configuration that is not at the repository root. */
  private def scalaCliCheck(graph: ProjectGraph): String =
    val conf = graph.formatting match
      case Formatting.Scalafmt(histos.ScalafmtConf.At(path)) => s" --scalafmt-conf ${path.value}"
      case Formatting.Scalafmt(histos.ScalafmtConf.Root)     => ""
      case Formatting.Off                                    => ""
    s"""set -euo pipefail
       |case "$${{ runner.arch }}" in
       |  X64) asset=scala-cli-x86_64-pc-linux; expected=$ScalaCliX64 ;;
       |  ARM64) asset=scala-cli-aarch64-pc-linux; expected=$ScalaCliArm ;;
       |  *) echo "scala-cli has no binary for $${{ runner.arch }}" >&2; exit 1 ;;
       |esac
       |dir="$${{ runner.temp }}/scala-cli"
       |mkdir -p "$$dir"
       |url="https://github.com/VirtusLab/scala-cli/releases/download/v$ScalaCliRelease/$$asset.gz"
       |curl -fsSL "$$url" -o "$$dir/scala-cli.gz"
       |got=$$(openssl dgst -sha256 "$$dir/scala-cli.gz" | awk '{print $$NF}')
       |[ "$$got" = "$$expected" ] || { echo "scala-cli checksum mismatch" >&2; exit 1; }
       |gzip -dc "$$dir/scala-cli.gz" > "$$dir/scala-cli"
       |chmod +x "$$dir/scala-cli"
       |"$$dir/scala-cli" fmt --check$conf .""".stripMargin

  /** Every module, main and test. The saved store is what test, docs, coverage, and verify restore. */
  private def compileJob(graph: ProjectGraph)(using RenderingShip): String =
    val modules = graph.projects.collect { case module: Module => module }
    val stages  = modules.flatMap: module =>
      module.versions.all.flatMap: version =>
        module.platforms.all.map: platform =>
          histos.CompilationStage(histos.Cell(module.name, version, platform), histos.plugin.SourceSet.Main)
    val prepare = steps(
      graph.runnerTools,
      graph.resolution,
      toolNeed(graph, stages, graph.runnerTools),
      MatrixScope.Whole,
      NpmInstall.Off,
    )
    (List(
      s"  $compileJobName:"
    ) ++ afterAffected(formatJobName(graph).toList) ++ verifyIf ++ List(
      s"    runs-on: $Runner"
    ) ++ jobLimit(graph) ++ List(
      "    permissions:",
      "      actions: write",
      "      contents: read",
      "    steps:",
      s"      - uses: $Checkout",
    ) ++ coursierCli(graph, compileJobName) ++ prepare ++ storeRestore ++ cacheWrite(
      cacheNamespace,
      "./histos compile --tests",
    ) ++ storeSave).mkString("\n")

  private def verifyJob(
      graph: ProjectGraph,
      plan: ProjectTaskPlan,
      job: ProjectTaskJob,
      testStages: List[histos.CompilationStage],
      lock: NpmLock,
      client: Boolean,
  )(using RenderingShip): String =
    val supply  = job.tasks.exists(_.action == PlannedAction.Stock(histos.VerifyCheck.SupplyChain))
    val semver  = job.tasks.exists(_.action == PlannedAction.Stock(histos.VerifyCheck.SemverCheck))
    val exports = plan.transfers.filter(_.from == job.name)
    val imports = plan.transfers.filter(_.to.contains(job.name))
    val folded  = plan.foldsSuite(graph)
    val actions = if folded then List("      actions: write") else if semver then List("      actions: read") else Nil
    val issues  = if supply then SupplyYaml.verifyPermissions(graph) else Nil
    val store   = if compiles(graph) then storeRestore else Nil
    val prepare =
      if supply then SupplyYaml.advisoryCache ++ SupplyYaml.verifyCredentials(graph.supply.updates.author) else Nil
    val cacheEnv = if folded then
      List(
        s"          ${CacheNamespace.Key}: ${quote(cacheNamespace)}",
        s"          ${CacheConfig.ModeKey}: ${quote("write")}",
      )
    else Nil
    val env = (if supply then SupplyYaml.verifyEnv(graph.supply.updates.author)
               else if semver then List(SupplyYaml.jobTokenEnv)
               else Nil) ++
      (if semver then List(prBaseEnv) else Nil) ++ cacheEnv ++ HandoffYaml.environment(imports)
    val cli   = if plan.together then "./histos verify" else s"./histos verify --job ${job.name.value}"
    val clean =
      if plan.together then
        graph.verifyClean match
          case VerifyClean.Off      => Nil
          case VerifyClean.Products => histosRun("./histos clean")
          case VerifyClean.Full     => histosRun("./histos clean --full")
      else Nil
    val base   = if folded then Nil else "affected" :: (compileGate(graph) ++ job.needs.map(_.value)).distinct
    val format = if folded && formatJobName(graph).isDefined then script(scalaCliCheck(graph)) else Nil
    val deps   = if folded then coursierStep(graph.resolution) else Nil
    val save   = if folded then foldedStoreSave else Nil
    val proof  = if plan.together then recordVerifyTree else Nil
    val setup  =
      if !client && graph.catalog.ships.exists(_.toolchain.isDefined) then CiInstall.jarSteps(graph)
      else CiInstall.steps(graph)
    (List(s"  ${job.name.value}:") ++ gatedVerify(base) ++ List(s"    runs-on: $Runner") ++ jobLimit(graph) ++
      HandoffYaml.outputs(exports) ++ List(
        "    permissions:",
        "      contents: read",
      ) ++ actions ++ issues ++ List("    steps:") ++ fullGitCheckout() ++ format ++ CiInstall.originHead ++ setup ++
      verifyTools(graph, job, testStages, lock) ++ deps ++ store ++ prepare ++ imports.flatMap(
        HandoffYaml.download
      ) ++
      clean ++ histosRun(cli) ++ HandoffYaml.step(exports) ++
      (if env.nonEmpty then "        env:" :: env else Nil) ++ proof ++ exports.flatMap(HandoffYaml.upload) ++ save)
      .mkString("\n")

  private def aggregateVerify(plan: ProjectTaskPlan): List[String] =
    if plan.together then Nil
    else
      val jobs       = plan.separateJobs.map(_.value)
      val condition  = s"always() && ($OnVerify) && !($OnDefaultPush && $SkipVerify)"
      val successful = jobs.map(job => s"needs.$job.result == 'success'").mkString(" && ")
      List(
        (List("  verify:") ++ needsLine(jobs :+ mergeTree) ++ List(
          s"    if: ${quote(condition)}",
          s"    runs-on: $Runner",
          "    permissions:",
          "      contents: read",
          "    steps:",
          "      - name: Require every projected verification job",
          "        run: test \"$HISTOS_VERIFY_PASSED\" = true",
          "        env:",
          s"          HISTOS_VERIFY_PASSED: $${{ $successful }}",
          s"      - uses: $Checkout",
          "        if: github.event_name == 'pull_request'",
          "        with:",
          "          persist-credentials: false",
          "          sparse-checkout: .github/workflows",
        ) ++ recordVerifyTree).mkString("\n")
      )

  def requiredJobs(graph: ProjectGraph): List[String] =
    if ProjectTaskPlan.foldsSuite(graph) then List(VerifyJobName) ++ coverageJobNames(graph)
    else separateRequiredJobs(graph)

  private def separateRequiredJobs(graph: ProjectGraph): List[String] =
    val suite = if graph.projects.exists:
        case module: Module => module.lane == histos.TestLane.Suite
        case _: Aggregate   => false
    then List("test")
    else Nil
    val format = graph.formatting match
      case Formatting.Off         => Nil
      case Formatting.Scalafmt(_) => List("format")
    val compiled = if compiles(graph) then List(compileJobName) else Nil
    List("affected") ++ compiled ++ List("verify") ++ suite ++ format ++ coverageJobNames(graph)

  private def coverageJobNames(graph: ProjectGraph): List[String] = graph.coverage match
    case CoverageJob.Off    => Nil
    case CoverageJob.Ask(_) => List("coverage")

  /** `affected` installs the toolchain. Every later job in this workflow waits for that install. */
  private def afterAffected(extra: List[String]): List[String] =
    val names = "affected" :: extra
    List(s"    needs: [${names.mkString(", ")}]")

  /** Compile has saved the store. Format is a need when this graph checks it, so a format failure is a failure these
    * jobs can see. A custom `if` would otherwise start them after a skipped compile.
    */
  private def afterCompile(graph: ProjectGraph): List[String] =
    afterAffected(compileGate(graph))

  /** Format, then compile. Empty when this graph has neither. */
  private[workflow] def buildGate(graph: ProjectGraph): List[String] =
    if ProjectTaskPlan.foldsSuite(graph) then List(VerifyJobName)
    else compileGate(graph)

  private def compileGate(graph: ProjectGraph): List[String] =
    val compiled = if compiles(graph) then List(compileJobName) else Nil
    formatJobName(graph).toList ++ compiled

  private def formatJobName(graph: ProjectGraph): Option[String] =
    graph.formatting match
      case Formatting.Off         => None
      case Formatting.Scalafmt(_) => Some("format")

  private[workflow] val compileJobName = "compile"

  private[workflow] def compiles(graph: ProjectGraph): Boolean =
    graph.projects.exists:
      case _: Module    => true
      case _: Aggregate => false

  private def script(body: String): List[String] =
    List("      - run: |") ++ body.linesIterator.map(line => "          " + line).toList

  private def runScript(body: String): String =
    body.linesIterator.map(line => "          " + line).mkString("\n")

  private def quote(text: String): String =
    "\"" + text.replace("\\", "\\\\").replace("\"", "\\\"") + "\""

  /** A regular file is present. A missing path or a directory of that name is absent. A failed stat is an io error. */
  private def npmLock(repo: Path): IO[CiError, NpmLock] =
    val path = repo.resolve("package-lock.json")
    ZIO
      .attemptBlocking(Files.isRegularFile(path))
      .mapError(_ => CiError.Io(IoFailure(path, IoFault.Stat)))
      .map(found => if found then NpmLock.Present else NpmLock.Absent)

  private def compare(repo: Path, rendered: RenderedWorkflow): IO[CiError, Unit] =
    read(file(repo, rendered.name)).foldZIO(
      {
        case CiError.Missing(_) if rendered.name != fileName =>
          ZIO.fail(CiError.Drift(workflowPath(rendered.name), "the file is missing"))
        case other => ZIO.fail(other)
      },
      committed => ZIO.fromEither(differsNamed(rendered.name, rendered.body, committed)),
    )

  /** `histos-*.yml` files this graph did not emit. Other workflow names stay. */
  private def orphans(repo: Path, emitted: Set[String]): IO[CiError, List[Path]] =
    val dir = repo.resolve(".github").resolve("workflows")
    (for
      managed   <- ManagedRoots.project(repo, Set.empty, Set(dir))
      directory <- ZIO.fromEither(managed.at(dir))
      present   <- directory.stat
      entries   <- if present.exists(_.attributes.isDirectory) then directory.list else ZIO.succeed(Nil)
    yield entries.map(_.path))
      .mapError(CiError.Io(_))
      .map(_.filter: path =>
        val name = fileNameOf(path)
        name.startsWith("histos-") && name.endsWith(".yml") && !emitted.contains(name))

  private def fileNameOf(path: Path): String =
    Option(path.getFileName).map(_.toString).getOrElse("")

  private def read(file: Path): IO[CiError, String] =
    ZIO
      .attemptBlocking {
        if Files.isRegularFile(file) then Right(Files.readString(file)) else Left(CiError.Missing(file))
      }
      .mapError(_ => CiError.Io(IoFailure(file, IoFault.Read)))
      .flatMap(ZIO.fromEither)

  private def write(file: Path, text: String): IO[CiError, Unit] =
    Option(file.getParent) match
      case None         => ZIO.fail(CiError.Io(IoFailure(file, IoFault.Write)))
      case Some(parent) =>
        ZIO
          .attemptBlocking(replace(parent, file, text))
          .mapError(_ => CiError.Io(IoFailure(file, IoFault.Write)))

  private def replace(parent: Path, file: Path, text: String): Unit =
    Files.createDirectories(parent)
    val name = Option(file.getFileName).map(_.toString).getOrElse(fileName)
    val temp = parent.resolve(s"$name.tmp")
    Files.writeString(temp, text)
    try Files.move(temp, file, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
    catch
      case _: AtomicMoveNotSupportedException =>
        Files.move(temp, file, StandardCopyOption.REPLACE_EXISTING)
end Workflow
