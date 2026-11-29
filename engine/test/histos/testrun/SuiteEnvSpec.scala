package histos.testrun

import histos.suite.HistosSpec

import java.nio.file.Path

import zio.test.*

object SuiteEnvSpec extends HistosSpec:
  private val repo = Path.of("/repo")
  private val root = repo.toAbsolutePath.normalize.toString

  def spec = suite("suite environment")(
    test("temp folders and JDK launcher options are kept when set") {
      val env = TestCompile.suiteEnv(
        repo,
        Map(
          "TMPDIR"           -> "/session/tmp",
          "TMP"              -> "/session/tmp",
          "TEMP"             -> "/session/tmp",
          "JDK_JAVA_OPTIONS" -> "-Djava.io.tmpdir=/session/tmp",
        ),
      )
      assertTrue(
        env.get("TMPDIR").contains("/session/tmp"),
        env.get("TMP").contains("/session/tmp"),
        env.get("TEMP").contains("/session/tmp"),
        env.get("JDK_JAVA_OPTIONS").contains("-Djava.io.tmpdir=/session/tmp"),
      )
    },
    test("unset or empty temp settings stay out of the suite") {
      val missing = TestCompile.suiteEnv(repo, Map.empty)
      val empty   = TestCompile.suiteEnv(
        repo,
        Map("TMPDIR" -> "", "TMP" -> "", "TEMP" -> "", "JDK_JAVA_OPTIONS" -> ""),
      )
      assertTrue(
        !missing.contains("TMPDIR"),
        !missing.contains("TEMP"),
        !empty.contains("TMP"),
        !empty.contains("JDK_JAVA_OPTIONS"),
      )
    },
    test("JAVA_TOOL_OPTIONS is never kept") {
      val set = TestCompile.suiteEnv(
        repo,
        Map("JAVA_TOOL_OPTIONS" -> "-javaagent:/agent.jar", "TMPDIR" -> "/session/tmp"),
      )
      val only = TestCompile.suiteEnv(repo, Map("JAVA_TOOL_OPTIONS" -> "-Djava.io.tmpdir=/elsewhere"))
      assertTrue(
        !set.contains("JAVA_TOOL_OPTIONS"),
        set.get("TMPDIR").contains("/session/tmp"),
        set.get("HISTOS_REPO").contains(root),
        !only.contains("JAVA_TOOL_OPTIONS"),
      )
    },
  )
end SuiteEnvSpec
