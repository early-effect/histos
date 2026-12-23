package histos.publish

import histos.{Organization, PluginPublication, ProjectName, PublishFault, PublishRequest, StagedModule}
import histos.central.{
  Artifact,
  ArtifactId,
  DeploymentId,
  DeploymentName,
  Fingerprint,
  Gav,
  Portal,
  PortalError,
  Preflight,
  PreflightError,
  PublishError,
  Publisher,
  ReleaseMode,
  Revision as MavenRevision,
}
import histos.plugin.RecipeNodeId
import histos.suite.HistosSpec
import histos.version.{ReleaseVersion, Revision, ShipName, ShipNumber}
import histos.workspace.Workspace
import histos.zinc.CompilationCapture

import slayer.{any, stub, stubbed}
import zio.{Chunk, ZIO, ZLayer}
import zio.test.*

object PublicationFailureSpec extends HistosSpec:
  private val group   = Organization("tests.histos")
  private val ship    = ShipName("library")
  private val version = ReleaseVersion(ShipNumber("1.0.0"))

  def spec =
    val failure = suite("publication failure")(
      test("a rejected plugin artifact has no publication result") {
        val run =
          for
            name <- ZIO.fromEither(ArtifactId.from("library"))
            failure = PublishError.Status(503)
            _ <- stub[Publisher](_.publish(any[Artifact]))(ZIO.fail(failure))
            request = PluginPublishRequest(
              PluginPublication.BinaryOnly,
              RecipeNodeId("library"),
              CompilationCapture.Unrecorded,
              Nil,
              Nil,
              None,
              Nil,
              group,
              name,
              MavenRevision.Release(version),
            )
            result <- PluginBundle.publish(request).either
          yield assertTrue(result == Left(PluginPublishFault.Publish(failure)))
        run.provide(stubbed[Publisher])
      },
      test("a failed portal deployment stays an upload error through release preflight") {
        val run =
          val failed   = PortalError.Failed(DeploymentId("test-deployment"))
          val name     = DeploymentName.of(group, ship, version.render)
          val gavs     = Chunk.single(Gav(group.value, "library", version.render))
          val loopback = "http://127.0.0.1:1"
          for
            registry <- ZIO.fromEither(Preflight.Registry.from(loopback))
            _ <- stub[Portal](_.upload(any[Chunk[Byte]], any[ReleaseMode], any[DeploymentName]))(ZIO.fail(failed))
            upload = ZIO.serviceWithZIO[Portal](_.upload(Chunk.single(1.toByte), ReleaseMode.Automatic, name))
            result <- Preflight
              .release(
                Map("HISTOS_PORTAL" -> loopback),
                gavs,
                Fingerprint("0123456789ABCDEF"),
                upload,
                Preflight.Hosts(registry, registry),
              )
              .either
          yield assertTrue(result == Left(PreflightError.Upload(failed)))
        run.provide(stubbed[Portal])
      },
      test("a missing staged jar does not produce a successful local publication receipt") {
        ZIO.scoped:
          for
            root <- Workspace.work("histos-publish-failure")
            stage = root.resolve("stage")
            jar   = stage.resolve("library.jar")
            pom   = stage.resolve("library.pom")
            _ <- Workspace.writeString(pom, "<project/>\n")
            staged = StagedModule(
              ProjectName("library"),
              ship,
              group,
              "library",
              version.render,
              jar,
              pom,
              None,
              None,
              Chunk.empty,
            )
            request = PublishRequest(Revision.Release(version), automatic = false, stage, root, Chunk.single(staged))
            stock   = ZLayer.succeed(IvyRoot.at(root.resolve("ivy"))) >>> LocalStock.layer(_ => ZIO.unit)
            result <- ZIO.serviceWithZIO[histos.LocalPublish](_.publish(request)).provideLayer(stock).either
          yield assertTrue(result == Left(PublishFault.Write(jar.toString)))
      },
    )
    failure @@ TestAspect.tag("unit")
end PublicationFailureSpec
