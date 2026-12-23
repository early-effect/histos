package histos.plugin.testkit

import histos.lock.ExecutionKind
import histos.plugin.*
import histos.suite.HistosSpec

import zio.{Ref, ZIO}
import zio.test.*

object PluginHarnessScopeSpec extends HistosSpec:
  def spec =
    val scopes = suite("plugin test harness scopes")(
      test("an invocation releases its own resource while its generation resource survives until retirement") {
        for
          released <- Ref.make(List.empty[ResourceLife])
          during   <- ZIO.scoped:
            for
              caller <- PluginHarness.caller(context)
              _      <- PluginHarness.run(ScopedPlugin(released), caller)
              seen   <- released.get
            yield seen
          after <- released.get
        yield assertTrue(
          during == List(ResourceLife.Invocation),
          after == List(ResourceLife.Invocation, ResourceLife.Generation),
        )
      }
    )
    scopes @@ TestAspect.tag("unit")

  private val context = InvocationContext(
    InvocationId("0000000000000000000000000000000000000000000000000000000000000000"),
    ClientId("scope-fixture"),
    CommandIdentity.Other(CommandToken("scope")),
    ExecutionKind.Local,
    Interaction.Unattended,
    OfflineSelection.Online,
  )

  private final class ScopedPlugin(released: Ref[List[ResourceLife]]) extends HistosPlugin:
    def id: PluginId             = PluginId("fixture.scopes")
    def contribute: Contribution = Contribution(Nil, Nil, Nil)

    def run(request: RunRequest) =
      ZIO.serviceWithZIO[PluginScopes]: scopes =>
        val register = ZIO.foreachDiscard(List(ResourceLife.Invocation, ResourceLife.Generation)): life =>
          scopes(life).addFinalizer(released.update(_ :+ life))
        register.as(PluginOutput(request.id.render, Nil))
  end ScopedPlugin
end PluginHarnessScopeSpec
