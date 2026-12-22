package histos.cli

import histos.central.{MavenModule, ReleaseFeed}
import histos.resolve.Resolve
import histos.suite.HistosSpec
import histos.workspace.ManagedRoots

import java.nio.file.Files

import zio.{Scope, ZIO, ZLayer}
import zio.test.*

object ProjectRootSpec extends HistosSpec:
  private val feed: ReleaseFeed = new ReleaseFeed:
    def newest(module: MavenModule) = ZIO.none

  def spec = suite("CLI project ownership")(
    test("a project command fails before creating workspace state when neither marker exists") {
      ZIO.scoped:
        for
          dir <- ZIO.acquireRelease(ManagedRoots.temporaryDirectory("histos-cli-root"))(dir =>
            ZIO.attemptBlocking(Files.delete(dir.path)).ignore
          )
          result <- Cli
            .launch(List("compile"), dir.path)
            .provideSomeLayer[Scope](
              ZLayer.succeed(feed) ++ Resolve.offline(dir.path.resolve("cache")) ++ ZLayer.succeed(Stdio.redirected)
            )
          contents <- dir.list
        yield assertTrue(
          result.exit == CliExit.Failed,
          result.err.contains("no histos project found"),
          result.err.contains("histos.scala or build.properties"),
          contents.isEmpty,
        )
    }
  )
end ProjectRootSpec
