package histos.native

import histos.suite.HistosSpec

import zio.test.*

object NativeLinkSpec extends HistosSpec:
  def spec =
    suite("native link")(
      test("the linker child keeps PATH and the Darwin SDK variables clang needs") {
        val env = NativeLink.linkerEnv(
          Map(
            "PATH"          -> "/tmp/llvm/bin:/usr/bin",
            "SDKROOT"       -> "/SDK",
            "DEVELOPER_DIR" -> "/Xcode",
            "HOME"          -> "/Users/runner",
            "JAVA_HOME"     -> "/jdk",
          )
        )
        assertTrue(
          env == Map(
            "PATH"          -> "/tmp/llvm/bin:/usr/bin",
            "SDKROOT"       -> "/SDK",
            "DEVELOPER_DIR" -> "/Xcode",
          )
        )
      },
      test("an empty SDKROOT is omitted") {
        val env = NativeLink.linkerEnv(Map("PATH" -> "/usr/bin", "SDKROOT" -> ""))
        assertTrue(env == Map("PATH" -> "/usr/bin"))
      },
      test("the linker child gets a 4g heap") {
        assertTrue(NativeLink.linkerOptions.arguments == List("-Xmx4g"))
      },
    )
