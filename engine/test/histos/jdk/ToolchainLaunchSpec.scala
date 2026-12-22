package histos.jdk

import histos.suite.HistosSpec

import java.nio.file.Path

import zio.test.*

object ToolchainLaunchSpec extends HistosSpec:
  def spec = suite("toolchain JVM launch")(
    test("the jar command gives scalac a 16m thread stack") {
      val command = Toolchain.command(Path.of("/jdk/bin/java"), Path.of("/histos.jar"), List("server"))
      assertTrue(
        command.contains(Toolchain.CompilerStack),
        command.indexOf(Toolchain.CompilerStack) < command.indexOf("-jar"),
      )
    }
  )
