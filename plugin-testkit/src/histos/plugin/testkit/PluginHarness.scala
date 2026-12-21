package histos.plugin.testkit

import histos.lock.{LockContext, LockDecision, LockStrategy, LockStrategyError}
import histos.plugin.{
  ActivatedBuildServices,
  ApiDigest,
  BuildContext,
  ContentHash,
  GenerationId,
  GenerationPluginEvent,
  HistosPlugin,
  InvocationContext,
  InvocationPluginEvent,
  MaterialInput,
  ModuleView,
  OutputDestinations,
  Plan,
  PluginArgs,
  PluginLoading,
  PluginEventError,
  PluginEvents,
  PluginOutput,
  PluginRunError,
  PluginScopes,
  PluginTaskId,
  ResourceLife,
  RunRequest,
  Seal,
  ServiceActivationError,
  ServiceSetupError,
  TaskName,
}

import java.nio.file.Path

import zio.{IO, Queue, Ref, Scope, UIO, ZEnvironment, ZIO, ZLayer}

/** One generation, then one caller at a time. Construction does not see the caller. */
object PluginHarness:
  def caller(context: InvocationContext): UIO[Caller] =
    Queue.unbounded[InvocationPluginEvent].map(Caller(context, _))

  def activate[S, E <: ServiceSetupError](
      plan: Plan[S, E]
  ): ZIO[Scope, ServiceActivationError | E, ActivatedBuildServices] =
    ZIO.serviceWithZIO[Scope]: scope =>
      plan.activate.provide(
        ZLayer.succeed[BuildContext](generation),
        ZLayer.succeed[PluginEvents.Generation](GenerationSink),
        ZLayer.succeed[LockStrategy](CoreLocks),
        PluginLoading.exactOrRebuild,
        ZLayer.succeed(scope),
      )

  def run(plugin: HistosPlugin, caller: Caller): ZIO[Scope, PluginRunError, PluginOutput] =
    run(plugin, caller, TaskName("run"))

  def run(
      plugin: HistosPlugin,
      caller: Caller,
      task: TaskName,
      repo: Path = Path.of("."),
      modules: List[ModuleView] = Nil,
      args: PluginArgs = PluginArgs.empty,
      inputs: List[MaterialInput] = Nil,
      destinations: OutputDestinations = OutputDestinations.empty,
  ): ZIO[Scope, PluginRunError, PluginOutput] =
    ZIO.serviceWithZIO[Scope]: generationScope =>
      ZIO.scoped:
        ZIO.serviceWithZIO[Scope]: invocation =>
          val scopes  = Scopes(invocation, generationScope)
          val request = RunRequest(
            id = PluginTaskId(plugin.id, task),
            repo = repo,
            modules = modules,
            args = args,
            inputs = inputs,
            invocation = caller.context,
            events = caller.events,
            compiled = Nil,
            linked = Nil,
            destinations = destinations,
          )
          plugin.run(request).provideEnvironment(ZEnvironment[Scope](invocation).add[PluginScopes](scopes))

  /** A hermetic task with the same inputs returns the stored output. An open task always runs. */
  def cached(
      plugin: HistosPlugin,
      caller: Caller,
      task: TaskName,
      store: Ref[Map[String, PluginOutput]],
      repo: Path = Path.of("."),
      modules: List[ModuleView] = Nil,
      args: PluginArgs = PluginArgs.empty,
      inputs: List[MaterialInput] = Nil,
      destinations: OutputDestinations = OutputDestinations.empty,
  ): ZIO[Scope, PluginRunError, Cached] =
    val key =
      s"${plugin.id.value}/${task.value}/${args.texts.map(text => s"${text.name.value}=${text.value}").mkString(",")}"
    val hermetic = plugin.contribute.tasks.exists(declared => declared.name == task && declared.seal == Seal.Hermetic)
    store.get.flatMap: held =>
      held.get(key) match
        case Some(output) if hermetic => ZIO.succeed(Cached(output, hit = true))
        case _                        =>
          run(plugin, caller, task, repo, modules, args, inputs, destinations).flatMap: output =>
            ZIO.when(hermetic)(store.update(_ + (key -> output))).as(Cached(output, hit = false))

  final case class Cached(output: PluginOutput, hit: Boolean)

  final class Caller(val context: InvocationContext, queue: Queue[InvocationPluginEvent]):
    val events: PluginEvents.Invocation = new PluginEvents.Invocation:
      def emit(event: InvocationPluginEvent): IO[PluginEventError, Unit] =
        queue.offer(event).unit

    def recorded: UIO[List[InvocationPluginEvent]] =
      queue.takeAll.map(_.toList)
  end Caller

  private inline val digest = "0000000000000000000000000000000000000000000000000000000000000000"

  private val generation: BuildContext = new BuildContext:
    def generation: GenerationId  = GenerationId(digest)
    def repository: String        = "fixture"
    def declarations: ContentHash = ContentHash(digest)
    def host: ApiDigest           = ApiDigest(digest)

  private object GenerationSink extends PluginEvents.Generation:
    def emit(event: GenerationPluginEvent): IO[PluginEventError, Unit] =
      ZIO.unit

  private final class Scopes(invocation: Scope, generation: Scope) extends PluginScopes:
    def apply(life: ResourceLife): Scope = life match
      case ResourceLife.Invocation => invocation
      case ResourceLife.Generation => generation

  private object CoreLocks extends LockStrategy:
    def decide(context: LockContext): IO[LockStrategyError, LockDecision] =
      ZIO.succeed(LockDecision.UsePinned)
end PluginHarness
