package histos

import histos.plugin.{ContentHash, JobName}

final case class ProjectTaskId(name: JobName):
  def value: String                = name.value
  private[histos] def key: JobName = name.key

object ProjectTaskId:
  inline def named(inline name: String): ProjectTaskId = ProjectTaskId(JobName(name))

enum ProjectAction:
  case Check(run: VerifyRun)
  case Compile(cell: Cell)

enum HandoffBackend:
  case ActionsArtifacts, OciRegistry

final case class OciImageDigest(repository: String, sha256: ContentHash):
  def reference: String = s"$repository@sha256:${sha256.value}"

enum ProjectProduct:
  case Classes(store: HandoffBackend = HandoffBackend.ActionsArtifacts)
  case OciImage(image: OciImageDigest, store: HandoffBackend = HandoffBackend.OciRegistry)

enum TaskHandoff:
  case Receipt, Product

final case class ProjectNeed(task: ProjectTaskId, handoff: Option[TaskHandoff] = None)

final case class ProjectTask(
    id: ProjectTaskId,
    action: ProjectAction,
    needs: List[ProjectNeed] = Nil,
    product: Option[ProjectProduct] = None,
)

enum TaskProjection:
  /** Groups tasks in `verify`. Only a final unrestricted `Tests` check can absorb the stock suite. */
  case Together
  case Split
  case Mixed(groups: List[TaskGroup])

  /** Groups tasks in `verify` and delegates the stock suite to the declared test policy. The final planned task must be
    * `RequiredTests` or unrestricted `Tests`. Requires at least one module, all modules in `TestLane.Suite`, no matrix
    * splits, and `Promote.Rebuild`.
    */
  case TogetherReplacingStockSuite
end TaskProjection

final case class TaskGroup(job: JobName, tasks: List[ProjectTaskId])

private[histos] enum PlannedAction:
  case Stock(check: VerifyCheck)
  case Declared(action: ProjectAction)

private[histos] final case class PlannedTask(
    id: ProjectTaskId,
    action: PlannedAction,
    needs: List[ProjectNeed],
    product: Option[ProjectProduct],
    link: ClientLink = ClientLink.Skip,
)

private[histos] final case class ProjectTaskJob(name: JobName, tasks: List[PlannedTask], needs: List[JobName])

private[histos] final case class TaskTransfer(
    index: Int,
    producer: PlannedTask,
    from: JobName,
    to: List[JobName],
    handoff: TaskHandoff,
):
  def token: String = s"handoff-$index"

private[histos] final case class ProjectTaskPlan(
    tasks: List[PlannedTask],
    jobs: List[ProjectTaskJob],
    transfers: List[TaskTransfer],
):
  def together: Boolean                            = jobs.map(_.name) == List(JobName("verify"))
  def separateJobs: List[JobName]                  = if together then Nil else jobs.map(_.name)
  def byId(id: ProjectTaskId): Option[PlannedTask] = tasks.find(_.id.key == id.key)

  def foldsSuite(graph: ProjectGraph): Boolean = suiteProjection(graph).contains(true)

  private def suiteProjection(graph: ProjectGraph): Either[CiFault, Boolean] =
    import CiFault.StockSuiteRequirement

    val terminal     = tasks.lastOption.map(_.action)
    val unrestricted = terminal.contains(PlannedAction.Declared(ProjectAction.Check(VerifyRun.Tests(TestSelection()))))

    def unsupported: Option[StockSuiteRequirement] =
      val modules = graph.projects.collect { case module: Module => module }
      if graph.splits.axes.nonEmpty then Some(StockSuiteRequirement.UnsplitMatrix)
      else if graph.promote != Promote.Rebuild then Some(StockSuiteRequirement.RebuildPromotion)
      else if modules.isEmpty || modules.exists(_.lane != TestLane.Suite) then Some(StockSuiteRequirement.SuiteModules)
      else None

    graph.taskProjection match
      case Some(TaskProjection.Together)                    => Right(unrestricted && unsupported.isEmpty)
      case Some(TaskProjection.TogetherReplacingStockSuite) =>
        val required = terminal.exists:
          case PlannedAction.Declared(ProjectAction.Check(VerifyRun.RequiredTests(_, _))) => true
          case _                                                                          => false
        unsupported
          .orElse(Option.unless(unrestricted || required)(StockSuiteRequirement.TerminalTests))
          .map(CiFault.StockSuiteReplacement(_))
          .toLeft(true)
      case Some(TaskProjection.Split | TaskProjection.Mixed(_)) | None => Right(false)
  end suiteProjection
end ProjectTaskPlan

private[histos] object ProjectTaskPlan:
  def foldsSuite(graph: ProjectGraph): Boolean = apply(graph).exists(_.foldsSuite(graph))

  private val Verify       = JobName("verify")
  private val DefaultGroup = JobName("verify-checks")

  def apply(graph: ProjectGraph): Either[BuildError, ProjectTaskPlan] =
    val stock = graph.verifyChecks.collect { case check: VerifyCheck =>
      PlannedTask(ProjectTaskId(check.name(graph)), PlannedAction.Stock(check), Nil, None)
    }
    val old = graph.verify.map: task =>
      val link = task match
        case job: VerifyTask         => job.link
        case _: VerifyTask.InProcess => ClientLink.Skip
      PlannedTask(ProjectTaskId(task.name), PlannedAction.Declared(ProjectAction.Check(task.run)), Nil, None, link)
    val custom = graph.projectTasks.map: task =>
      PlannedTask(task.id, PlannedAction.Declared(task.action), task.needs, task.product)
    val tasks = stock ++ old ++ custom
    val byKey = tasks.map(task => task.id.key -> task).toMap
    for
      _       <- duplicate(tasks.map(_.id.name)).map(name => BuildError.Ci(CiFault.DuplicateVerify(name))).toLeft(())
      _       <- validateNeeds(tasks, byKey)
      ordered <- order(tasks.map(_.id.key), key => byKey(key).needs.map(_.task.key), "task")
      groups  <- assign(graph, tasks)
      planned = ordered.map(byKey)
      jobs      <- project(planned, groups)
      transfers <- cuts(planned, groups, byKey)
      plan = new ProjectTaskPlan(planned, jobs, transfers)
      _ <- plan.suiteProjection(graph).left.map(BuildError.Ci(_))
    yield plan

  private def validateNeeds(tasks: List[PlannedTask], byKey: Map[JobName, PlannedTask]): Either[BuildError, Unit] =
    val problem = tasks.iterator.flatMap: task =>
      duplicate(task.needs.map(_.task.name)).map(id => s"task ${task.id.value} needs ${id.value} twice").iterator ++
        task.needs.iterator.collect {
          case need if !byKey.contains(need.task.key) =>
            s"task ${task.id.value} needs unknown or disabled task ${need.task.value}"
          case need if need.handoff.contains(TaskHandoff.Product) && byKey(need.task.key).product.isEmpty =>
            s"task ${task.id.value} needs a product from ${need.task.value}, which declares none"
        }
    problem.nextOption().map(error).toLeft(())

  private def assign(graph: ProjectGraph, tasks: List[PlannedTask]): Either[BuildError, Map[JobName, JobName]] =
    val groups = graph.taskProjection match
      case Some(TaskProjection.Together | TaskProjection.TogetherReplacingStockSuite) => Nil
      case Some(TaskProjection.Split)                                                 =>
        tasks.map(task => TaskGroup(JobName.trusted(s"verify-${task.id.value}"), List(task.id)))
      case Some(TaskProjection.Mixed(groups)) => groups
      case None => graph.verifyJobs.map(task => TaskGroup(task.name, List(ProjectTaskId(task.name))))
    val assignments = groups.flatMap(group => group.tasks.map(_.name -> group.job))
    val assigned    = assignments.map((task, job) => task.key -> job).toMap
    val known       = tasks.map(_.id.key).toSet
    val violations  = groups
      .collectFirst {
        case group if group.job.key == Verify => BuildError.Ci(CiFault.VerifyJobTaken(group.job))
        case group if !group.job.value.matches("[A-Za-z][A-Za-z0-9-]*") =>
          error(s"verify group ${group.job.value} is not a GitHub Actions job ID")
        case group if group.tasks.isEmpty => error(s"verify group ${group.job.value} has no tasks")
      }
      .orElse(duplicate(groups.map(_.job)).map(name => error(s"verify group ${name.value} is declared twice")))
      .orElse(
        duplicate(assignments.map(_._1)).map(name => error(s"task ${name.value} is assigned to multiple verify groups"))
      )
      .orElse(assignments.collectFirst {
        case (task, _) if !known(task.key) => error(s"verify group assigns unknown or disabled task ${task.value}")
      })
    val default   = if groups.isEmpty then Verify else DefaultGroup
    val remaining = tasks.filterNot(task => assigned.contains(task.id.key))
    val collision = Option.when(remaining.nonEmpty && groups.exists(_.job.key == DefaultGroup))(
      error(s"${DefaultGroup.value} is reserved for tasks without a group assignment")
    )
    violations.orElse(collision).toLeft(assigned ++ remaining.map(task => task.id.key -> default))

  private def project(
      tasks: List[PlannedTask],
      assigned: Map[JobName, JobName],
  ): Either[BuildError, List[ProjectTaskJob]] =
    val names = tasks.map(task => assigned(task.id.key)).distinct
    val deps  = names.map: name =>
      val needed = tasks.filter(task => assigned(task.id.key) == name).flatMap(_.needs)
      name -> needed.map(need => assigned(need.task.key)).filterNot(_ == name).distinct
    val edges = deps.toMap
    if names.isEmpty then Right(List(ProjectTaskJob(Verify, Nil, Nil)))
    else
      order(names, edges.apply, "verify job").map(_.map: name =>
        ProjectTaskJob(name, tasks.filter(task => assigned(task.id.key) == name), edges(name)))

  private def cuts(
      tasks: List[PlannedTask],
      assigned: Map[JobName, JobName],
      byKey: Map[JobName, PlannedTask],
  ): Either[BuildError, List[TaskTransfer]] =
    val edges = for
      consumer <- tasks
      need     <- consumer.needs if assigned(consumer.id.key) != assigned(need.task.key)
    yield (consumer, need)
    val missing = edges.collectFirst {
      case (consumer, need) if need.handoff.isEmpty =>
        error(
          s"task ${consumer.id.value} needs ${need.task.value} in another job; declare a receipt or product handoff"
        )
    }
    missing.toLeft:
      edges
        .flatMap((consumer, need) => need.handoff.map(kind => (need.task.key, kind) -> assigned(consumer.id.key)))
        .groupMap(_._1)(_._2)
        .toList
        .sortBy { case ((id, kind), _) => (id.value, kind.ordinal) }
        .zipWithIndex
        .map { case (((id, kind), readers), index) =>
          TaskTransfer(index, byKey(id), assigned(id), readers.distinct, kind)
        }

  private def order(
      ids: List[JobName],
      needs: JobName => List[JobName],
      kind: String,
  ): Either[BuildError, List[JobName]] =
    def visit(id: JobName, path: List[JobName], seen: List[JobName]): Either[BuildError, List[JobName]] =
      if seen.contains(id) then Right(seen)
      else if path.contains(id) then
        Left(
          error(
            s"$kind dependency cycle: ${(id :: path.takeWhile(_ != id) ::: List(id)).reverse.map(_.value).mkString(" -> ")}"
          )
        )
      else
        needs(id)
          .foldLeft[Either[BuildError, List[JobName]]](Right(seen)) { (acc, child) =>
            acc.flatMap(visit(child, id :: path, _))
          }
          .map(_ :+ id)
    ids.foldLeft[Either[BuildError, List[JobName]]](Right(Nil))((acc, id) => acc.flatMap(visit(id, Nil, _)))

  private def duplicate(names: List[JobName]): Option[JobName] =
    names.zipWithIndex.collectFirst { case (name, index) if names.take(index).exists(_.key == name.key) => name }

  private def error(message: String): BuildError = BuildError.Ci(CiFault.TaskPlan(message))
end ProjectTaskPlan
