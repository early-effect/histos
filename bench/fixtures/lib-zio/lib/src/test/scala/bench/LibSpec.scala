package bench

import zio.test.*

object LibSpec extends ZIOSpecDefault:
  def spec = suite("lib")(
    test("value") {
      assertZIO(Lib.value)(Assertion.equalTo(1))
    }
  )
