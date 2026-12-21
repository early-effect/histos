package histos.publish

import histos.suite.HistosSpec
import histos.version.Revision
import histos.{PublishFault, PublishRequest}

import java.nio.file.Path

import zio.{Chunk, ZIO}
import zio.test.*

object GithubStockSpec extends HistosSpec:
  def spec = suite("github packages")(
    test("missing credentials refuse the publish") {
      ZIO.scoped {
        for
          revision <- ZIO.fromEither(Revision.parse("0.0.1-SNAPSHOT")).mapError(error => error.message)
          request = PublishRequest(revision, false, Path.of("."), Path.of("."), Chunk.empty)
          stock <- GithubStock.layer(Map.empty, _ => zio.ZIO.unit).build
          exit  <- stock.get[histos.GithubPublish].publish(request).either
        yield assertTrue(
          exit == Left(PublishFault.Refused("GITHUB_ACTOR, GITHUB_TOKEN, and GITHUB_REPOSITORY are required"))
        )
      }
    },
    test("a partial credential set still refuses the publish") {
      ZIO.scoped {
        for
          revision <- ZIO.fromEither(Revision.parse("0.0.1-SNAPSHOT")).mapError(error => error.message)
          request = PublishRequest(revision, false, Path.of("."), Path.of("."), Chunk.empty)
          stock <- GithubStock.layer(Map("GITHUB_ACTOR" -> "russ"), _ => zio.ZIO.unit).build
          exit  <- stock.get[histos.GithubPublish].publish(request).either
        yield assertTrue(
          exit == Left(PublishFault.Refused("GITHUB_ACTOR, GITHUB_TOKEN, and GITHUB_REPOSITORY are required"))
        )
      }
    },
  )
