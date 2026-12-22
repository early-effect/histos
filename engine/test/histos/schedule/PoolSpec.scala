package histos.schedule

import histos.step.{Need, Step, StepId, StepInfo}
import histos.suite.HistosSpec

import zio.{Chunk, Promise, Ref, ZIO, ZLayer}
import zio.test.*

object PoolSpec extends HistosSpec:
  def spec = suite("pool")(
    test("a cpu step and an io step share one permit") {
      held(width = 1).map: peak =>
        assertTrue(peak == 1)
    },
    test("two permits let a cpu step and an io step overlap") {
      held(width = 2).map: peak =>
        assertTrue(peak == 2)
    },
  ) @@ TestAspect.withLiveClock

  private def held(width: Int) =
    ZIO.scoped:
      for
        pool    <- Pool.make(width)
        histos  <- (ZLayer.succeed(pool) >>> Histos.live).build.map(_.get[Histos])
        running <- Ref.make(0)
        peak    <- Ref.make(0)
        entered <- Promise.make[Nothing, Unit]
        hold    <- Promise.make[Nothing, Unit]
        step = (id: String, need: Need) =>
          Step.local[Unit](StepInfo(StepId.Work(id), Chunk.empty, Set(need)))(
            for
              now <- running.updateAndGet(_ + 1)
              _   <- peak.update(_ max now)
              _   <- ZIO.when(now == width)(entered.succeed(())).unit
              _   <- hold.await
              _   <- running.update(_ - 1)
            yield ()
          )
        fiber <- histos.start(step("cpu", Need.Cpu).zip(step("io", Need.Io))).flatMap(_.outcome.forkScoped)
        _     <- entered.await
        seen  <- peak.get
        _     <- hold.succeed(())
        _     <- fiber.join
      yield seen
end PoolSpec
