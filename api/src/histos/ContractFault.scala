package histos

import histos.plugin.{OutputKind, OutputName, PluginTaskId, RepoPath}

enum BuildNode:
  case Compile(stage: CompilationStage)
  case Link(cell: Cell)
  case Task(id: PluginTaskId)

enum ContractFault:
  case RunDefault(module: ProjectName, platform: Platform)
  case RootPlatform(module: ProjectName, platform: Platform)
  case AggregateOverlap(first: ProjectName, second: ProjectName, member: ProjectName)
  case DuplicateOutput(task: PluginTaskId, name: OutputName)
  case OutputOverlap(first: PluginTaskId, second: PluginTaskId, path: RepoPath)
  case EmittedOutput(task: PluginTaskId, name: OutputName)
  case EmittedOutputKind(task: PluginTaskId, name: OutputName, expected: OutputKind, actual: OutputKind)
  case Cycle(path: List[BuildNode])
  case TestModule(name: ProjectName)
  case TestPlatform(module: ProjectName, platform: Platform)
  case TestSelection(error: SelectionError)
  case Parallelism(max: Int)
  case DuplicateAlias(name: histos.plugin.CommandName)
  case ReservedAlias(name: histos.plugin.CommandName)
  case EmptyAlias(name: histos.plugin.CommandName)
  case EmptyGroup(name: histos.plugin.CommandName)
  case PluginAlias(name: histos.plugin.CommandName)
  case UnknownAlias(name: histos.plugin.CommandName, step: histos.plugin.CommandName)
  case AliasCycle(path: List[histos.plugin.CommandName])

  def message: String = this match
    case RunDefault(module, platform)            => s"${module.value} does not build its default run platform $platform"
    case RootPlatform(module, platform)          => s"${module.value} does not build root platform $platform"
    case AggregateOverlap(first, second, member) =>
      s"native test aggregates ${first.value} and ${second.value} both include ${member.value}"
    case DuplicateOutput(task, name)        => s"${task.render} declares output ${name.value} twice"
    case OutputOverlap(first, second, path) =>
      s"${first.render} and ${second.render} overlap output ownership at ${path.value}"
    case EmittedOutput(task, name) => s"${task.render} emitted output ${name.value} is not declared"
    case EmittedOutputKind(task, name, expected, actual) =>
      s"${task.render} emitted output ${name.value} is $actual, not $expected"
    case Cycle(path)                    => s"build stage cycle ${path.mkString(" -> ")}"
    case TestModule(name)               => s"test selection ${name.value} is not a module"
    case TestPlatform(module, platform) => s"test selection ${module.value} does not build $platform"
    case TestSelection(error)           => error.message
    case Parallelism(max)               => s"a parallelism max is at least 1, not $max"
    case DuplicateAlias(name)           => s"alias ${name.value} is declared twice"
    case ReservedAlias(name)            => s"alias ${name.value} uses a built-in command name"
    case EmptyAlias(name)               => s"alias ${name.value} has no commands"
    case EmptyGroup(name)               => s"alias ${name.value} has an empty group"
    case PluginAlias(name)              => s"alias ${name.value} uses a plugin command name"
    case UnknownAlias(name, step)       => s"alias ${name.value} calls ${step.value}, which is not an alias"
    case AliasCycle(path)               => s"alias cycle ${path.map(_.value).mkString(" -> ")}"
end ContractFault
