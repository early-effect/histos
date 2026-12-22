package histos.schedule

import histos.ParallelismMax
import histos.suite.HistosSpec

import zio.test.*

object ParallelismSpec extends HistosSpec:
  private val processors = java.lang.Runtime.getRuntime.availableProcessors.max(1)

  def spec = suite("parallelism")(
    test("omission is one permit per core") {
      val open = Parallelism.of(None)
      assertTrue(
        open.width == processors,
        open == Parallelism.default,
      )
    },
    test("a ceiling lowers the pool and does not raise it past the core count") {
      val low  = Parallelism.of(Some(ParallelismMax.trusted(1)))
      val high = Parallelism.of(Some(ParallelismMax.trusted(processors + 8)))
      assertTrue(
        low.width == 1,
        high.width == processors,
      )
    },
  )
end ParallelismSpec
