package histos.server

import histos.client.CallerFacts
import histos.lock.InvocationEnvelope
import histos.report.WireJson.given
import histos.suite.HistosSpec

import zio.ZIO
import zio.json.*
import zio.test.*

object CallerEnvSpec extends HistosSpec:
  def spec =
    val checks = suite("caller environment")(
      test("the CLI and native envelopes carry the invoking process environment") {
        val call = Call.Deps(DepsAsk.Snapshot(submit = true))
        val env  = Map("GH_TOKEN" -> "step-token", "GITHUB_SHA" -> "abc")
        for
          cli    <- CallerFacts.cli(call, None, prompts = false)
          native <- CallerFacts.native(call, env, prompts = false)
          live   <- ZIO.systemWith(_.envs).orElseSucceed(Map.empty)
        yield
          val decoded = InvocationEnvelope.decode(cli.toJson)
          assertTrue(
            native.env == env,
            cli.env == live,
            decoded.exists(_.env == live),
            decoded.exists(_.call == call),
          )
      },
      test("the daemon reads GH_TOKEN from the caller environment") {
        val caller = Map("GH_TOKEN" -> "from-caller")
        CallerSystem
          .use(caller)(ZIO.systemWith(_.env("GH_TOKEN")).orElseSucceed(None))
          .map(token => assertTrue(token.contains("from-caller")))
      },
      test("an envelope without env still decodes") {
        val call = Call.Deps(DepsAsk.Snapshot(submit = true))
        for
          envelope <- CallerFacts.cli(call, None, prompts = false)
          json = envelope.toJsonAST.toOption.collect { case obj: zio.json.ast.Json.Obj =>
            zio.json.ast.Json.Obj(obj.fields.filter(_._1 != "env")).toJson
          }
        yield assertTrue(
          json.exists(payload => InvocationEnvelope.decode(payload).exists(_.env.isEmpty)),
          json.exists(payload => InvocationEnvelope.decode(payload).exists(_.call == call)),
        )
      },
      test("an empty caller environment keeps the daemon environment") {
        for
          live <- ZIO.systemWith(_.envs).orElseSucceed(Map.empty)
          kept <- CallerSystem.use(Map.empty)(ZIO.systemWith(_.envs).orElseSucceed(Map.empty))
        yield assertTrue(kept == live)
      },
    )
    checks @@ TestAspect.tag("unit")
