package histos

import histos.plugin.{JobName, PluginTaskId, TaskName}
import histos.testrun.TagName
import histos.version.ShipToolchain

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

  /** A test selection with the same pass and fail rules as `histos test`. */
  case Tests(selection: TestSelection)

  /** Verification fails unless at least one test with this exact ZIO Test tag passes. */
  case RequiredTests(selection: TestSelection, tag: TagName)

  /** `./histos run plugin/task`. */
  case Plugin(id: PluginTaskId)

  /** Runs the plugin task after affected detection and requires its success before CI test jobs. */
  case PluginBeforeTests(id: PluginTaskId)

  /** Assembles the launcher at its normal assembly path, then links the native client to `dist/histos-client`. */
  case PrepareToolchain(toolchain: ShipToolchain)

  private[histos] def testSelection: Option[TestSelection] = this match
    case Tests(selection)                                                    => Some(selection)
    case RequiredTests(selection, _)                                         => Some(selection)
    case BuiltIn(_) | Plugin(_) | PluginBeforeTests(_) | PrepareToolchain(_) => None
end VerifyRun

object VerifyRun:
  type Local = BuiltIn | Tests | RequiredTests | Plugin | PrepareToolchain

/** Whether that verify job links the native client before the task. */
enum ClientLink:
  case Skip
  case Native
