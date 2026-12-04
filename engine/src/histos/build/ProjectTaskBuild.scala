package histos.build

import histos.{
  BuildError,
  Cell,
  CiFault,
  CompilationStage,
  HandoffBackend,
  PlannedAction,
  PlannedTask,
  Platform,
  ProjectAction,
  ProjectGraph,
  ProjectProduct,
  ProjectTaskPlan,
  TaskHandoff,
}
import histos.plugin.SourceSet

/** Validates edges that cross from the project-task graph into the compiler graph. */
private[histos] object ProjectTaskBuild:
  def stage(cell: Cell): CompilationStage = CompilationStage(cell, SourceSet.Main)

  def compileOf(task: PlannedTask): Option[CompilationStage] = task.action match
    case PlannedAction.Declared(ProjectAction.Compile(cell)) => Some(stage(cell))
    case _                                                   => None

  def validate(graph: ProjectGraph, plan: ProjectTaskPlan): Either[BuildError, Unit] =
    val declared    = plan.tasks.flatMap(task => compileOf(task).map(_ -> task))
    val repeated    = declared.groupBy(_._1).valuesIterator.find(_.size > 1).map(_.map(_._2.id.value).mkString(", "))
    val unsupported = plan.tasks.collectFirst {
      case task if task.product.exists {
            case ProjectProduct.Classes(HandoffBackend.ActionsArtifacts) =>
              !compileOf(task).exists(_.cell.platform == Platform.Jvm)
            case ProjectProduct.Classes(HandoffBackend.OciRegistry) | ProjectProduct.OciImage(_, _) => true
          } =>
        s"unsupported product or backend for task ${task.id.value}; only JVM main classes on Actions artifacts are available"
    }
    for
      _ <- repeated.map(names => problem(s"multiple project tasks compile the same cell: $names")).toLeft(())
      _ <- unsupported.map(problem).toLeft(())
      _ <- plan.tasks.foldLeft[Either[BuildError, Unit]](Right(())) { (ok, task) =>
        ok.flatMap(_ => validateTask(graph, plan, task, declared))
      }
    yield ()

  private def validateTask(
      graph: ProjectGraph,
      plan: ProjectTaskPlan,
      task: PlannedTask,
      declared: List[(CompilationStage, PlannedTask)],
  ): Either[BuildError, Unit] =
    val producers = task.needs.filter(_.handoff.contains(TaskHandoff.Product)).flatMap(need => plan.byId(need.task))
    compileOf(task) match
      case None => Either.cond(producers.isEmpty, (), problem(s"task ${task.id.value} cannot consume compiled classes"))
      case Some(stage) =>
        val root = BuildNode.Compile(stage)
        for
          execution <- BuildDag.plan(graph, List(root)).left.map(error => problem(s"task ${task.id.value}: $error"))
          ancestors <- execution.prerequisites(root).left.map(error => problem(s"task ${task.id.value}: $error"))
          needed = producers.flatMap(compileOf).map(BuildNode.Compile(_)).toSet
          _ <- Either.cond(
            needed.size == producers.size && needed.forall(ancestors.contains),
            (),
            problem(s"task ${task.id.value} can only consume products of its prerequisite compile cells"),
          )
          _ <- declared
            .collectFirst {
              case (upstream, producer)
                  if ancestors.contains(BuildNode.Compile(upstream)) && !needed.contains(BuildNode.Compile(upstream)) =>
                problem(s"task ${task.id.value} must declare a product need on compile task ${producer.id.value}")
            }
            .toLeft(())
          _ <- needed.toList.foldLeft[Either[BuildError, Unit]](Right(())) { (ok, upstream) =>
            ok.flatMap: _ =>
              execution
                .prerequisites(upstream)
                .left
                .map(error => problem(s"task ${task.id.value}: $error"))
                .flatMap: children =>
                  Either.cond(
                    children.subsetOf(needed),
                    (),
                    problem(
                      s"task ${task.id.value} needs the complete upstream class closure of $upstream; generated prerequisites cannot cross a class product edge"
                    ),
                  )
          }
        yield ()

  private def problem(message: String): BuildError = BuildError.Ci(CiFault.TaskPlan(message))
end ProjectTaskBuild
