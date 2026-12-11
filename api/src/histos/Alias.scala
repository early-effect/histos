package histos

import histos.plugin.{CommandName, PluginTaskId, TaskName}

/** One command an alias runs. The steps run in order, in one JVM, as those commands. A [[AliasStep.group]] runs its
  * members together, and the next step waits until every member has finished.
  */
enum AliasStep:
  /** `histos compile`. `MainAndTest` is `compile --tests`. */
  case Compile(
      projects: List[ProjectName] = Nil,
      platforms: PlatformSelection = PlatformSelection.All,
      scala: ScalaSelection = ScalaSelection.All,
      sources: CompileExtent = CompileExtent.Main,
  )

  /** `histos test` for this selection. */
  case Test(selection: TestSelection = TestSelection())

  /** `histos fmt --check`. */
  case Format

  /** `histos workflow --check`. */
  case Workflow

  /** `histos publish check`. */
  case PublishCheck

  /** `histos run <name>` for a built-in task. */
  case Task(name: TaskName)

  /** `histos run <plugin>/<task>`. */
  case Plugin(id: PluginTaskId)

  /** The built-in `verify` alias. */
  case Verify

  /** Another alias declared on this build. */
  case Alias(name: CommandName)

  /** Members run together. One member's failure does not cancel the others. The steps after the group run only when
    * every member succeeded.
    */
  case Group(steps: List[AliasStep])
end AliasStep

object AliasStep:
  /** A parallel group. `histos <alias>` runs these steps together, then continues with the next step. */
  def group(steps: AliasStep*): AliasStep = Group(steps.toList)

/** A name the build gives to a sequence of commands. `histos <name>` runs it. `verify` is the built-in alias and is not
  * declared this way.
  */
final case class BuildAlias(name: CommandName, steps: List[AliasStep])
