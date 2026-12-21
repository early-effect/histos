package histos.server

import histos.suite.HistosSpec
import zio.test.*

object ServerPidSpec extends HistosSpec:
  def spec = suite("server pid")(
    test("a decimal pid greater than 1 is the recorded process") {
      assertTrue(
        ServerPid.parse("42\n").contains(42),
        ServerPid.parse("1").isEmpty,
        ServerPid.parse("0").isEmpty,
        ServerPid.parse("-4").isEmpty,
        ServerPid.parse("").isEmpty,
        ServerPid.parse("12a").isEmpty,
      )
    }
  )
