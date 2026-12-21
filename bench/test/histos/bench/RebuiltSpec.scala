package histos.bench

import histos.suite.HistosSpec

import zio.test.*

object RebuiltSpec extends HistosSpec:
  def spec = suite("rebuilt parse")(
    test("a Histos compile line names the module that wrote classes") {
      assertTrue(
        Rebuilt.parse("lib 3.10.1 jvm files compiled: 1 skipped: 0 classes: 2") == List("lib")
      )
    },
    test("a Histos skip line is not a rebuild") {
      assertTrue(
        Rebuilt.parse("lib 3.10.1 jvm skipped unchanged files compiled: 0 skipped: 1 classes: 0").isEmpty
      )
    },
    test("an sbt 2 compile line names the module even when the line continues") {
      assertTrue(
        Rebuilt.parse(
          "[info] [lib] compiling 1 Scala source to /tmp/lib-zio/target/out/jvm/scala-3.10.1/lib/classes ..."
        ) == List("lib")
      )
    },
    test("an sbt 2 cache hit with no compile line rebuilds nothing") {
      assertTrue(
        Rebuilt.parse("[success] elapsed time: 0 s, cache 100%, 10 disk cache hits").isEmpty
      )
    },
  )
