package histos.server

import histos.format.FormatMode
import histos.workflow.WorkflowAction

import zio.{UIO, ZIO}
import zio.stm.{STM, TReentrantLock}

/** Shared readers may overlap. An exclusive holder waits for every other holder of that resource. */
enum Access:
  case Shared
  case Exclusive

/** The resources one call needs. `None` leaves that resource untouched. */
final case class SessionClaim(
    generation: Option[Access],
    outputs: Option[Access],
    lock: Option[Access],
    sources: Option[Access],
    cache: Option[Access],
    workflows: Option[Access],
)

object SessionClaim:
  val none: SessionClaim = SessionClaim(None, None, None, None, None, None)

  val readGeneration: SessionClaim = none.copy(generation = Some(Access.Shared))

  val bspCompile: SessionClaim =
    none.copy(generation = Some(Access.Shared), outputs = Some(Access.Exclusive), lock = Some(Access.Shared))

  /** A production writer boots or attaches. A query may still run locally when no server is up. */
  def boots(call: Call): Boolean =
    exclusive(of(call))

  def exclusive(claim: SessionClaim): Boolean =
    List(claim.generation, claim.outputs, claim.lock, claim.sources, claim.cache, claim.workflows)
      .contains(Some(Access.Exclusive))

  def of(call: Call): SessionClaim =
    call match
      case Call.Compile(_, _, _, _) | Call.Test(_, _, _, _) | Call.PublishCheck(_, _) | Call.PublishLocal(_, _) |
          Call.PublishSnapshots(_) | Call.PublishGithub(_) | Call.PublishRelease(_, _) | Call.Verify(_) |
          Call.Alias(_) | Call.Run(_, _, _, _, _, _) | Call.Assembly(_) | Call.CacheVerify(_) | Call.Coverage(_) |
          Call.Contributed(_) =>
        bspCompile
      case Call.Clean(_, CleanExtent.Full) =>
        none.copy(
          generation = Some(Access.Shared),
          outputs = Some(Access.Exclusive),
          cache = Some(Access.Exclusive),
        )
      case Call.Clean(_, _) =>
        none.copy(generation = Some(Access.Shared), outputs = Some(Access.Exclusive))
      case Call.Format(_, FormatMode.Write) =>
        none.copy(
          generation = Some(Access.Shared),
          outputs = Some(Access.Exclusive),
          sources = Some(Access.Exclusive),
        )
      case Call.Format(_, FormatMode.Check) =>
        none.copy(generation = Some(Access.Shared), sources = Some(Access.Shared))
      case Call.Resolve(ResolveAction.Update) | Call.Resolve(ResolveAction.Refresh(_)) =>
        none.copy(generation = Some(Access.Shared), lock = Some(Access.Exclusive))
      case Call.Resolve(ResolveAction.Verify) | Call.Resolve(ResolveAction.Check) =>
        none.copy(generation = Some(Access.Shared), lock = Some(Access.Shared))
      case Call.Task(_, _) =>
        none.copy(generation = Some(Access.Shared), outputs = Some(Access.Exclusive))
      case Call.Workflow(WorkflowAction.Update) =>
        none.copy(generation = Some(Access.Shared), workflows = Some(Access.Exclusive))
      case Call.Workflow(WorkflowAction.Check) =>
        readGeneration
      case Call.PublishWithdraw | Call.PublishPromote(_) | Call.PublishDrop(_) | Call.PublishAssets(_) =>
        none.copy(cache = Some(Access.Exclusive))
      case Call.CacheClean(_) | Call.CachePromote(_, _) =>
        none.copy(cache = Some(Access.Exclusive))
      case Call.CacheForget(ForgetTarget.Module(_)) =>
        none.copy(outputs = Some(Access.Exclusive), cache = Some(Access.Exclusive))
      case Call.CacheForget(ForgetTarget.Namespace(_)) =>
        none.copy(cache = Some(Access.Exclusive))
      case Call.Reload | Call.Reboot(_) | Call.Stop =>
        none.copy(generation = Some(Access.Exclusive))
      case Call.Watch(inner, _) =>
        of(inner)
      // The session stays open for the editor lifetime. Compiles take bspCompile themselves.
      case Call.Bsp =>
        none
      case Call.PreviewCompile(_, _, _) | Call.PreviewTest(_, _, _, _) | Call.PreviewPublishLocal(_) |
          Call.PreviewPublishSnapshots(_) | Call.PreviewClean(_, _) | Call.PreviewRun(_, _, _, _) =>
        readGeneration
      case Call.Graph | Call.Cancel(_) | Call.Version | Call.CachePath | Call.CacheList | Call.Catalog(_) |
          Call.Affected(_) | Call.Observe =>
        readGeneration
      case Call.Scalafix(true) =>
        none.copy(generation = Some(Access.Shared), sources = Some(Access.Shared))
      case Call.Scalafix(false) =>
        none.copy(generation = Some(Access.Shared), sources = Some(Access.Exclusive))
      case Call.Doctor(DoctorAsk(_, _, _, true, _, _, _)) =>
        none.copy(generation = Some(Access.Shared), sources = Some(Access.Exclusive))
      case Call.Doctor(_) =>
        readGeneration
      case Call.Deps(DepsAsk.Update(true, _)) =>
        none.copy(
          generation = Some(Access.Shared),
          sources = Some(Access.Exclusive),
          lock = Some(Access.Exclusive),
        )
      case Call.Deps(_) =>
        none.copy(generation = Some(Access.Shared), lock = Some(Access.Shared))
      case Call.Setup(SetupAsk(_, true, _)) =>
        none.copy(generation = Some(Access.Shared), sources = Some(Access.Exclusive))
      case Call.Setup(_) =>
        readGeneration
      case Call.Bump(_) =>
        none.copy(generation = Some(Access.Shared), sources = Some(Access.Exclusive))
end SessionClaim

enum SessionFault:
  case Closed

  def message: String = this match
    case Closed => "the session gate is closed"
end SessionFault

/** One daemon owns these locks. A claim takes every named resource in one STM transaction. */
trait SessionGate:
  def hold[R, E, A](claim: SessionClaim)(body: ZIO[R, E, A]): ZIO[R, E, A]

object SessionGate:
  def make: UIO[SessionGate] =
    for
      generation <- TReentrantLock.make.commit
      lock       <- TReentrantLock.make.commit
      sources    <- TReentrantLock.make.commit
      outputs    <- TReentrantLock.make.commit
      cache      <- TReentrantLock.make.commit
      workflows  <- TReentrantLock.make.commit
    yield Live(generation, lock, sources, outputs, cache, workflows)

  /** A gate that runs the body and takes nothing. Tests that do not share a daemon use this. */
  val open: SessionGate = new SessionGate:
    def hold[R, E, A](claim: SessionClaim)(body: ZIO[R, E, A]): ZIO[R, E, A] =
      val _ = claim
      body

  final private class Live(
      generation: TReentrantLock,
      lock: TReentrantLock,
      sources: TReentrantLock,
      outputs: TReentrantLock,
      cache: TReentrantLock,
      workflows: TReentrantLock,
  ) extends SessionGate:
    def hold[R, E, A](claim: SessionClaim)(body: ZIO[R, E, A]): ZIO[R, E, A] =
      ZIO.acquireReleaseWith(acquire(claim))(_ => release(claim))(_ => body)

    private def acquire(claim: SessionClaim): UIO[Unit] =
      STM.atomically(
        take(generation, claim.generation) *>
          take(lock, claim.lock) *>
          take(sources, claim.sources) *>
          take(outputs, claim.outputs) *>
          take(cache, claim.cache) *>
          take(workflows, claim.workflows)
      )

    private def release(claim: SessionClaim): UIO[Unit] =
      STM.atomically(
        drop(workflows, claim.workflows) *>
          drop(cache, claim.cache) *>
          drop(outputs, claim.outputs) *>
          drop(sources, claim.sources) *>
          drop(lock, claim.lock) *>
          drop(generation, claim.generation)
      )

    private def take(resource: TReentrantLock, access: Option[Access]): STM[Nothing, Unit] =
      access match
        case None                   => STM.unit
        case Some(Access.Shared)    => resource.acquireRead.unit
        case Some(Access.Exclusive) => resource.acquireWrite.unit

    private def drop(resource: TReentrantLock, access: Option[Access]): STM[Nothing, Unit] =
      access match
        case None                   => STM.unit
        case Some(Access.Shared)    => resource.releaseRead.unit
        case Some(Access.Exclusive) => resource.releaseWrite.unit
  end Live
end SessionGate
