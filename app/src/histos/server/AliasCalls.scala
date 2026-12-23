package histos.server

import histos.cli.CliExit
import histos.format.{FormatMode, FormatTargets}
import histos.plugin.{CommandName, PluginArgs}
import histos.publish.ProofScope
import histos.server.ProofAsk
import histos.report.CallResult
import histos.testrun.{TestFilter, TestMode}
import histos.workflow.WorkflowAction
import histos.{AliasStep, ProjectGraph}

import zio.{Exit, Ref, ZIO}

/** Runs a declared alias in the caller's JVM. A step is one command. A group runs its members together, and every
  * member finishes. The next step runs only when that group succeeded.
  */
private[histos] object AliasCalls:
  def load(graph: ProjectGraph, name: CommandName): Either[String, List[AliasStep]] =
    graph.alias(name) match
      case None        => Left(s"unknown alias ${name.value}")
      case Some(alias) => Right(alias.steps)

  /** Each command's [[Message.Done]] stays inside that command. The returned result is the first failure, or success. A
    * group returns the first member failure after every member has finished.
    */
  def run[R](graph: ProjectGraph, steps: List[AliasStep], say: Say)(
      invoke: (Call, Say) => ZIO[R, ServerError, Unit]
  ): ZIO[R, ServerError, CallResult] =
    run(graph, steps, say, Set.empty)(invoke)

  /** Forwards everything except [[Message.Done]], which this call keeps. */
  def relay[R](say: Say)(use: Say => ZIO[R, ServerError, Unit]): ZIO[R, ServerError, CallResult] =
    for
      slot <- Ref.make[Option[CallResult]](None)
      nested = new Say({
        case Message.Done(result) => slot.set(Some(result))
        case other                => say(other)
      })
      _    <- use(nested)
      done <- slot.get
    yield done.getOrElse(CallResult.reported("the call did not finish"))

  private def run[R](graph: ProjectGraph, steps: List[AliasStep], say: Say, stack: Set[CommandName])(
      invoke: (Call, Say) => ZIO[R, ServerError, Unit]
  ): ZIO[R, ServerError, CallResult] =
    ZIO.foldLeft(steps)(CallResult.reported()): (soFar, step) =>
      if CliExit.from(soFar) != CliExit.Success then ZIO.succeed(soFar)
      else one(graph, step, say, stack)(invoke)

  private def one[R](graph: ProjectGraph, step: AliasStep, say: Say, stack: Set[CommandName])(
      invoke: (Call, Say) => ZIO[R, ServerError, Unit]
  ): ZIO[R, ServerError, CallResult] =
    step match
      case AliasStep.Group(members) =>
        ZIO
          .foreachPar(members)(member => one(graph, member, say, stack)(invoke).exit)
          .flatMap: exits =>
            exits.collectFirst { case Exit.Failure(cause) => cause } match
              case Some(cause) => ZIO.failCause(cause)
              case None        =>
                val results = exits.collect { case Exit.Success(result) => result }
                ZIO.succeed(combine(results))
      case AliasStep.Alias(name) if name.value == "verify" =>
        relay(say)(nested => invoke(Call.Verify(None), nested))
      case AliasStep.Alias(name) if stack.contains(name) =>
        ZIO.succeed(CallResult.reported(s"alias ${name.value} calls itself"))
      case AliasStep.Alias(name) =>
        graph.alias(name) match
          case None        => ZIO.succeed(CallResult.reported(s"unknown alias ${name.value}"))
          case Some(alias) => run(graph, alias.steps, say, stack + name)(invoke)
      case AliasStep.Verify =>
        relay(say)(nested => invoke(Call.Verify(None), nested))
      case other =>
        command(other) match
          case Some(call) => relay(say)(nested => invoke(call, nested))
          case None       => ZIO.succeed(CallResult.reported("alias step is not a command"))

  /** The first failure, after every member of a group has finished. An empty member list is success. */
  private def combine(results: List[CallResult]): CallResult =
    val failed = results.filter(result => CliExit.from(result) != CliExit.Success)
    failed.headOption match
      case None        => CallResult.reported()
      case Some(first) =>
        val text = failed.map(_.message).filter(_.nonEmpty).mkString("\n")
        if text.isEmpty then first else CallResult.reported(text)

  private def command(step: AliasStep): Option[Call] = step match
    case AliasStep.Compile(projects, platforms, versions, sources) =>
      Some(Call.Compile(projects, platforms, versions, sources))
    case AliasStep.Test(selection) =>
      Some(Call.Test(selection, Nil, TestMode.Run, TestFilter.empty))
    case AliasStep.Format =>
      Some(Call.Format(FormatTargets.Build, FormatMode.Check))
    case AliasStep.Workflow =>
      Some(Call.Workflow(WorkflowAction.Check))
    case AliasStep.PublishCheck =>
      Some(Call.PublishCheck(Nil, ProofAsk.Scope(ProofScope.All)))
    case AliasStep.Task(name) =>
      Some(Call.Task(name.value, PluginArgs.empty))
    case AliasStep.Plugin(id) =>
      Some(Call.Task(id.render, PluginArgs.empty))
    case AliasStep.Verify | AliasStep.Alias(_) | AliasStep.Group(_) =>
      None
end AliasCalls
