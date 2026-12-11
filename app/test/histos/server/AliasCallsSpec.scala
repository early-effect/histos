package histos.server

import histos.*
import histos.cli.CliExit
import histos.report.CallResult
import histos.suite.HistosSpec

import zio.{Ref, ZIO}
import zio.test.*

object AliasCallsSpec extends HistosSpec:
  private val api = module("api", Jvm)(scala"3.10.1")

  def spec = suite("alias calls")(
    test("a group runs every member, and a failure skips the next step") {
      val steps = List(AliasStep.group(AliasStep.Format, AliasStep.Workflow), AliasStep.Test())
      ran(steps, fail = Set("format")).map { (order, result) =>
        assertTrue(
          order.toSet == Set("format", "workflow"),
          CliExit.from(result) == CliExit.Failed,
          result.message.contains("format"),
        )
      }
    },
    test("the step after a successful group runs") {
      val steps = List(AliasStep.group(AliasStep.Format, AliasStep.Workflow), AliasStep.Test())
      ran(steps, fail = Set.empty).map { (order, result) =>
        assertTrue(
          order.toSet == Set("format", "workflow", "test"),
          order.lastOption.contains("test"),
          CliExit.from(result) == CliExit.Success,
        )
      }
    },
  )

  private def ran(steps: List[AliasStep], fail: Set[String]) =
    for
      graph <- ZIO.fromEither(Projects(api)).mapError(_.message)
      seen  <- Ref.make(List.empty[String])
      say = new Say(_ => ZIO.unit)
      result <- AliasCalls.run(graph, steps, say) { (call, nested) =>
        val name = label(call)
        seen.update(_ :+ name) *> nested(Message.Done(if fail.contains(name) then CallResult.reported(name)
        else CallResult.reported()))
      }
      order <- seen.get
    yield (order, result)

  private def label(call: Call): String = call match
    case Call.Format(_, _)     => "format"
    case Call.Workflow(_)      => "workflow"
    case Call.Test(_, _, _, _) => "test"
    case _                     => "other"
end AliasCallsSpec
