package histos.cli

import heddle.mcp.protocol.ToolName
import histos.mcp.{CommandParity, HistosMcp}
import histos.report.Rejection
import histos.suite.HistosSpec
import histos.testrun.TestMode

import zio.test.*

object McpParitySpec extends HistosSpec:
  def spec = suite("CLI / MCP parity")(
    test("every grammar leaf is a registered MCP name or has a reason for exclusion"):
      val grammar    = Grammar.commandPaths
      val tools      = HistosMcp.toolNames
      val exclusions = CommandParity.exclusions
      val unmapped   = grammar.filter(path => CommandParity.toolFor(path).forall(name => !tools.contains(name)))
      val mapped     = grammar.flatMap(CommandParity.toolFor)
      assertTrue(
        unmapped == exclusions.keySet,
        exclusions.values.forall(_.nonEmpty),
        CommandParity.aliasPaths.subsetOf(grammar),
        mapped == tools,
        grammar.contains("publish release"),
        grammar.contains("preview publish snapshots"),
        grammar.contains("toolchain install"),
        grammar.contains("update"),
      )
    ,
    test("test eligibility, affected modules and filters match the CLI call"):
      val mcp = HistosMcp.testCall(
        Nil,
        List("*Spec"),
        TestMode.Run,
        tests = List("round"),
        tags = List("fast"),
        suite = Some(List("engine", "wire")),
        affected = Some(List("wire")),
      )
      for
        cli <- Grammar.parse(
          List(
            "test",
            "--suite",
            "[\"engine\",\"wire\"]",
            "--affected",
            "[\"wire\"]",
            "--only",
            "*Spec",
            "--test",
            "round",
            "--tag",
            "fast",
          )
        )
        call <- Operation.call(cli)
      yield assertTrue(
        mcp.contains(call),
        HistosMcp.testCall(List("engine"), Nil, TestMode.Run, suite = Some(Nil)) == Left(Rejection.TestEligibility),
      )
    ,
    test("retired launcher names direct callers to the registered update tool"):
      assertTrue(
        HistosMcp.toolNames.contains(ToolName("update")),
        List("launcher", "launcherUpdate").forall(name =>
          HistosMcp.removed(name).contains(histos.report.Rejection.Retired(name, "update"))
        ),
      ),
  )
