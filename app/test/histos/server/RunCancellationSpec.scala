package histos.server

import histos.build.BuildEvent
import histos.report.{BuildFault, CallResult}
import histos.suite.HistosSpec
import histos.task.{RunId, TaskError}

import zio.*
import zio.test.*

object RunCancellationSpec extends HistosSpec:
  def spec =
    val cancellation = suite("run cancellation")(
      test("cancel reaches an advertised compile, releases its resources and retires its id") {
        ZIO.scoped:
          for
            gate     <- SessionGate.make
            runs     <- Ref.make(Map.empty[RunId, Fiber[ServerError, Unit]])
            entered  <- Promise.make[Nothing, Chunk[Message]]
            releases <- Ref.make(0)
            started  <- Ref.make(Chunk.empty[Message])
            replies  <- Ref.make(Chunk.empty[(Message, Int)])
            runSay    = new Say(message => started.update(_ :+ message))
            cancelSay = new Say(message => releases.get.flatMap(count => replies.update(_ :+ (message, count))))
            compile   = Call.Compile(Nil)
            body      = ZIO.acquireReleaseWith(ZIO.unit)(_ => releases.update(_ + 1))(_ =>
              started.get.flatMap(entered.succeed) *> ZIO.never
            )
            running  <- Daemon.occupy(gate, compile)(Calls.tracked(runs, runSay)(body)).forkScoped
            notice   <- entered.await
            raw      <- runSay.run.someOrFail(TaskError.EmptyId)
            id       <- ZIO.fromEither(RunId.from(raw))
            active   <- runs.get
            _        <- Daemon.occupy(gate, Call.Cancel(id))(Calls.cancel(runs, id, cancelSay))
            _        <- running.join
            _        <- Calls.cancel(runs, id, cancelSay)
            tracked  <- started.get
            answered <- replies.get
            remain   <- runs.get
          yield assertTrue(
            notice == Chunk(Message.Event(BuildEvent.Out(s"run ${id.value}"))),
            active.keySet == Set(id),
            remain.isEmpty,
            tracked == Chunk(
              Message.Event(BuildEvent.Out(s"run ${id.value}")),
              Message.Done(CallResult.Fault(BuildFault.Interrupted)),
            ),
            answered == Chunk(
              (Message.Event(BuildEvent.Out("cancelled")), 1),
              (Message.Done(CallResult.reported()), 1),
              (Message.Done(CallResult.Fault(BuildFault.Task(TaskError.UnknownRun(id)))), 1),
            ),
          )
      }
    )
    cancellation @@ TestAspect.tag("unit") @@ TestAspect.timeout(15.seconds)
