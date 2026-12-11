package histos

import histos.plugin.{CommandName, TaskName}
import histos.suite.HistosSpec

import zio.test.*

object AliasSpec extends HistosSpec:
  private val api = module("api", Jvm)(scala"3.10.1")

  private def built(steps: AliasStep*) =
    Projects.alias(CommandName("ci-checks"))(steps*).apply(api)

  def spec = suite("aliases")(
    test("a declared alias is a command on the graph") {
      val graph = built(AliasStep.Compile(sources = CompileExtent.MainAndTest), AliasStep.Test(), AliasStep.Format)
      assertTrue(
        graph.exists(_.alias(CommandName("ci-checks")).exists { alias =>
          alias.steps == List(
            AliasStep.Compile(sources = CompileExtent.MainAndTest),
            AliasStep.Test(),
            AliasStep.Format,
          )
        })
      )
    },
    test("an alias cannot take a built-in command name, be empty, or call itself") {
      val reserved = Projects.alias(CommandName("compile"))(AliasStep.Test()).apply(api)
      val empty    = Projects.alias(CommandName("ci-checks"))().apply(api)
      val cycle    = Projects.alias(CommandName("ci-checks"))(AliasStep.Alias(CommandName("ci-checks"))).apply(api)
      assertTrue(
        reserved == Left(BuildError.Contract(ContractFault.ReservedAlias(CommandName("compile")))),
        empty == Left(BuildError.Contract(ContractFault.EmptyAlias(CommandName("ci-checks")))),
        cycle == Left(
          BuildError.Contract(ContractFault.AliasCycle(List(CommandName("ci-checks"), CommandName("ci-checks"))))
        ),
      )
    },
    test("an alias can run verify and another declared alias") {
      val graph = Projects
        .alias(CommandName("checks"))(AliasStep.Format)
        .alias(CommandName("ci-checks"))(AliasStep.Alias(CommandName("checks")), AliasStep.Verify)
        .apply(api)
      assertTrue(graph.exists(_.aliases.map(_.name) == List(CommandName("checks"), CommandName("ci-checks"))))
    },
    test("a group is a step that runs its members together") {
      val graph = built(
        AliasStep.Compile(sources = CompileExtent.MainAndTest),
        AliasStep.group(AliasStep.Format, AliasStep.Workflow),
        AliasStep.Test(),
      )
      assertTrue(
        graph.exists(_.alias(CommandName("ci-checks")).exists { alias =>
          alias.steps == List(
            AliasStep.Compile(sources = CompileExtent.MainAndTest),
            AliasStep.Group(List(AliasStep.Format, AliasStep.Workflow)),
            AliasStep.Test(),
          )
        })
      )
    },
    test("an empty group is rejected, and a group still names real aliases") {
      val empty = Projects.alias(CommandName("ci-checks"))(AliasStep.group()).apply(api)
      val named = Projects
        .alias(CommandName("ci-checks"))(
          AliasStep.group(AliasStep.Alias(CommandName("missing")))
        )
        .apply(api)
      val cycle = Projects
        .alias(CommandName("checks"))(AliasStep.group(AliasStep.Alias(CommandName("ci-checks"))))
        .alias(CommandName("ci-checks"))(AliasStep.Alias(CommandName("checks")))
        .apply(api)
      assertTrue(
        empty == Left(BuildError.Contract(ContractFault.EmptyGroup(CommandName("ci-checks")))),
        named == Left(
          BuildError.Contract(ContractFault.UnknownAlias(CommandName("ci-checks"), CommandName("missing")))
        ),
        cycle == Left(
          BuildError.Contract(
            ContractFault.AliasCycle(List(CommandName("checks"), CommandName("ci-checks"), CommandName("checks")))
          )
        ),
      )
    },
    test("an alias step must name an alias this build declares") {
      val graph = Projects.alias(CommandName("ci-checks"))(AliasStep.Alias(CommandName("missing"))).apply(api)
      assertTrue(
        graph == Left(
          BuildError.Contract(ContractFault.UnknownAlias(CommandName("ci-checks"), CommandName("missing")))
        )
      )
    },
  )
end AliasSpec
