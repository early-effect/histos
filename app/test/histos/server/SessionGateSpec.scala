package histos.server

import histos.suite.HistosSpec
import histos.ProjectName
import histos.testrun.{TestFilter, TestMode}

import zio.{Promise, Ref, ZIO, durationInt}
import zio.test.*

object SessionGateSpec extends HistosSpec:
  def spec = suite("session gate")(
    test("two exclusive output claims run one after the other") {
      for
        gate    <- SessionGate.make
        order   <- Ref.make(List.empty[String])
        entered <- Promise.make[Nothing, Unit]
        release <- Promise.make[Nothing, Unit]
        first   <- gate
          .hold(SessionClaim.of(Call.Compile(Nil)))(
            entered.succeed(()) *> release.await *> order.update(_ :+ "compile")
          )
          .fork
        _      <- entered.await
        second <- gate.hold(SessionClaim.of(Call.Clean(Nil, CleanExtent.Full)))(order.update(_ :+ "clean")).fork
        _      <- release.succeed(())
        _      <- first.join
        _      <- second.join
        seen   <- order.get
      yield assertTrue(seen == List("compile", "clean"))
    },
    test("a shared generation read overlaps another shared read") {
      for
        gate    <- SessionGate.make
        entered <- Promise.make[Nothing, Unit]
        release <- Promise.make[Nothing, Unit]
        first   <- gate.hold(SessionClaim.of(Call.Graph))(entered.succeed(()) *> release.await).fork
        _       <- entered.await
        second  <- gate.hold(SessionClaim.of(Call.Version))(ZIO.unit).timeout(2.seconds)
        _       <- release.succeed(())
        _       <- first.join
      yield assertTrue(second.isDefined)
    },
    test("reload waits for a compile") {
      for
        gate    <- SessionGate.make
        order   <- Ref.make(List.empty[String])
        entered <- Promise.make[Nothing, Unit]
        release <- Promise.make[Nothing, Unit]
        compile <- gate
          .hold(SessionClaim.of(Call.Compile(List(ProjectName("app")))))(
            entered.succeed(()) *> release.await *> order.update(_ :+ "compile")
          )
          .fork
        _      <- entered.await
        reload <- gate.hold(SessionClaim.of(Call.Reload))(order.update(_ :+ "reload")).fork
        _      <- release.succeed(())
        _      <- compile.join
        _      <- reload.join
        seen   <- order.get
      yield assertTrue(seen == List("compile", "reload"))
    },
    test("stop does not wait for an idle BSP session") {
      for
        gate    <- SessionGate.make
        entered <- Promise.make[Nothing, Unit]
        release <- Promise.make[Nothing, Unit]
        bsp     <- gate.hold(SessionClaim.of(Call.Bsp))(entered.succeed(()) *> release.await).fork
        _       <- entered.await
        stopped <- gate.hold(SessionClaim.of(Call.Stop))(ZIO.succeed(true)).timeout(2.seconds)
        _       <- release.succeed(())
        _       <- bsp.join
      yield assertTrue(stopped.contains(true))
    },
    test("compile and resolve update do not overlap") {
      for
        gate    <- SessionGate.make
        order   <- Ref.make(List.empty[String])
        entered <- Promise.make[Nothing, Unit]
        release <- Promise.make[Nothing, Unit]
        compile <- gate
          .hold(SessionClaim.of(Call.Compile(Nil)))(
            entered.succeed(()) *> release.await *> order.update(_ :+ "compile")
          )
          .fork
        _      <- entered.await
        update <- gate
          .hold(SessionClaim.of(Call.Resolve(ResolveAction.Update)))(order.update(_ :+ "update"))
          .fork
        _    <- release.succeed(())
        _    <- compile.join
        _    <- update.join
        seen <- order.get
      yield assertTrue(seen == List("compile", "update"))
    },
    test("an interrupted holder releases the claim") {
      for
        gate    <- SessionGate.make
        entered <- Promise.make[Nothing, Unit]
        fiber   <- gate
          .hold(SessionClaim.of(Call.Compile(Nil)))(entered.succeed(()) *> ZIO.never)
          .fork
        _     <- entered.await
        _     <- fiber.interrupt
        after <- gate.hold(SessionClaim.of(Call.Compile(Nil)))(ZIO.succeed(true))
      yield assertTrue(after)
    },
    test("writer calls boot a missing daemon") {
      val compile  = Call.Compile(Nil)
      val clean    = Call.Clean(Nil, CleanExtent.Full)
      val update   = Call.Resolve(ResolveAction.Update)
      val graph    = Call.Graph
      val testCall =
        Call.Test(histos.TestSelection(), Nil, TestMode.Quick, TestFilter.empty)
      assertTrue(
        SessionClaim.boots(compile),
        SessionClaim.boots(clean),
        SessionClaim.boots(update),
        SessionClaim.boots(testCall),
        SessionClaim.boots(Call.Stop),
        SessionClaim.boots(Call.Scalafix(false)),
        SessionClaim.boots(Call.Bump(histos.server.BumpAsk(histos.version.BumpPart.Patch, Nil))),
        SessionClaim.boots(Call.Setup(SetupAsk(None, write = true, confirmDelete = false))),
        !SessionClaim.boots(Call.Scalafix(true)),
        !SessionClaim.boots(Call.Setup(SetupAsk(None, write = false, confirmDelete = false))),
        !SessionClaim.boots(graph),
        !SessionClaim.boots(Call.Version),
        !SessionClaim.boots(Call.Observe),
      )
    },
  ) @@ TestAspect.withLiveClock
