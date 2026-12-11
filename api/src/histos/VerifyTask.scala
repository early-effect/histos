package histos

import histos.plugin.{JobName, PluginTaskId, TaskName}

/** One task or test selection declared in the graph's verify section. */
sealed trait Verification:
  def name: JobName
  def run: VerifyRun

/** A separate CI lane, with its own runner and required check. */
final case class VerifyTask(
    name: JobName,
    run: VerifyRun,
    link: ClientLink = ClientLink.Skip,
) extends Verification

object VerifyTask:
  /** A check that shares the `histos verify` process and the `verify` CI job. */
  final case class InProcess(name: JobName, run: VerifyRun.Local) extends Verification

/** What a full `histos verify` deletes before it compiles. Off unless the build asks. `verify --job` does not clean. */
enum VerifyClean:
  /** Leave products and the content store. */
  case Off

  /** `histos clean`: delete `.histos` products. The content store stays. */
  case Products

  /** `histos clean --full`: delete products and forget this repository in the content store. */
  case Full
end VerifyClean

enum VerifyCheck:
  case SupplyChain, Versions, Workflow, SemverCheck, Scaladoc

  def name(graph: ProjectGraph): JobName = this match
    case SupplyChain => graph.supply.checkName
    case Workflow    => JobName("workflow")
    case Versions    => JobName("versions")
    case SemverCheck => JobName("semver-check")
    case Scaladoc    => JobName("scaladoc")

  private[histos] def enabled(graph: ProjectGraph): Boolean = this match
    case SupplyChain | Workflow => true
    case Versions | SemverCheck => graph.catalog.ships.nonEmpty
    case Scaladoc               => graph.docCheck == DocCheck.On
end VerifyCheck

enum VerifyRun:
  /** `./histos run <name>` for a built-in task. `doc` stays [[DocCheck]]. */
  case BuiltIn(name: TaskName)

  /** A typed test selection; generation renders `./histos test`, not a built-in run task. */
  case Tests(selection: TestSelection)

  /** `./histos run plugin/task`. */
  case Plugin(id: PluginTaskId)

  /** Runs the plugin task after affected detection and requires its success before CI test jobs. */
  case PluginBeforeTests(id: PluginTaskId)

  def command: String = this match
    case BuiltIn(name)         => name.value
    case Plugin(id)            => id.render
    case PluginBeforeTests(id) => id.render
    case Tests(selection)      =>
      val modules = selection.targets match
        case TestTargets.All                => Nil
        case TestTargets.Named(first, rest) => (first :: rest).map(_.value).distinct
        case TestTargets.Filtered(modules)  => List("--suite", jsonModules(modules))
      val platforms = selection.platforms match
        case PlatformSelection.All          => Nil
        case PlatformSelection.Only(chosen) =>
          List("--platform", chosen.all.distinct.map(_.token).mkString(","))
      val versions = selection.scala match
        case ScalaSelection.All               => Nil
        case ScalaSelection.Only(first, rest) =>
          List("--scala", (first :: rest).map(_.label).mkString(","))
      val affected = selection.affected.toList.flatMap(names => List("--affected", jsonModules(names)))
      (List("test") ++ modules ++ platforms ++ versions ++ affected).mkString(" ")

  private def jsonModules(modules: List[ProjectName]): String =
    "'[" + modules.distinct.map(name => "\"" + name.value + "\"").mkString(",") + "]'"
end VerifyRun

object VerifyRun:
  type Local = BuiltIn | Tests | Plugin

/** Whether that verify job links the native client before the task. */
enum ClientLink:
  case Skip
  case Native
