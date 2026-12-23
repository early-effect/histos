package histos.suite

import zio.*
import zio.internal.stacktracer.SourceLocation
import zio.test.*

trait HistosSpec extends ZIOSpecDefault:
  override def aspects: Chunk[TestAspectAtLeastR[Environment & TestEnvironment]] =
    super.aspects :+ TestAspect.timed

  override def suite[In](label: String)(specs: In*)(using
      constructor: SuiteConstructor[In],
      location: SourceLocation,
      trace: Trace,
  ): Spec[constructor.OutEnvironment, constructor.OutError] =
    val wall = TestAspect.aroundAllWith(Clock.nanoTime.withClock(Clock.ClockLive)): start =>
      Clock.nanoTime
        .withClock(Clock.ClockLive)
        .flatMap: end =>
          Console
            .printLine(s"suite $label ${Duration.fromNanos(end - start).render}")
            .withConsole(Console.ConsoleLive)
            .orDie
    zio.test.suite(label)(specs*) @@ wall
end HistosSpec
