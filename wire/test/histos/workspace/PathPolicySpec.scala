package histos.workspace

import histos.suite.HistosSpec

import java.nio.file.{Files, LinkOption, Path}

import scala.jdk.CollectionConverters.*

import zio.{Scope, ZIO}
import zio.test.*

object PathPolicySpec extends HistosSpec:
  def spec = suite("managed filesystem paths")(
    test("walk and list refuse ancestors, siblings, and an escaped relative path") {
      ZIO.scoped:
        for
          repo <- work
          source  = repo.resolve("module/src")
          outside = repo.resolve("unrelated")
          _      <- write(source.resolve("a.txt"))
          _      <- write(source.resolve("nested/b.txt"))
          _      <- write(outside.resolve("secret.txt"))
          roots  <- ManagedRoots.project(repo, Set.empty, Set(source))
          root   <- ZIO.fromEither(roots.at(source))
          walked <- root.walk()
          listed <- root.list
          denied <- ZIO.foreach(List(repo, source.getParent, outside, source.resolve("../../unrelated"))): path =>
            val target = ZIO.fromEither(roots.at(path))
            target.flatMap(_.walk()).either.zip(target.flatMap(_.list).either)
        yield assertTrue(
          walked.map(_.path).toSet == Set(
            source,
            source.resolve("a.txt"),
            source.resolve("nested"),
            source.resolve("nested/b.txt"),
          ),
          listed.map(_.path).toSet == Set(source.resolve("a.txt"), source.resolve("nested")),
          denied.forall { case (walk, list) =>
            walk.left.exists(_.fault == IoFault.Refused) && list.left.exists(_.fault == IoFault.Refused)
          },
        )
    },
    test("exact file grants never expand into a directory at that path") {
      ZIO.scoped:
        for
          repo <- work
          marker = repo.resolve(ProjectRoot.Marker)
          _      <- write(marker.resolve("unexpected.txt"))
          roots  <- ManagedRoots.project(repo, Set(marker), Set.empty)
          file   <- ZIO.fromEither(roots.at(marker))
          walked <- file.walk()
          listed <- file.list.either
        yield assertTrue(walked.map(_.path) == List(marker), listed == Left(IoFailure(marker, IoFault.Refused)))
    },
    test("symlink roots and nested symlinks cannot expand the allowlist") {
      ZIO.scoped:
        for
          repo    <- work
          outside <- work
          source = repo.resolve("src")
          alias  = repo.resolve("alias")
          nested = source.resolve("nested")
          _            <- write(source.resolve("Main.scala"))
          _            <- write(outside.resolve("secret.txt"))
          _            <- ZIO.attemptBlocking(Files.createSymbolicLink(alias, outside)).orDie
          _            <- ZIO.attemptBlocking(Files.createSymbolicLink(nested, outside)).orDie
          roots        <- ManagedRoots.project(repo, Set.empty, Set(source, alias.resolve("child")))
          rejected     <- ZIO.fromEither(roots.at(alias.resolve("child"))).flatMap(_.walk()).either
          rejectedList <- ZIO.fromEither(roots.at(nested)).flatMap(_.list).either
          walked       <- ZIO.fromEither(roots.at(source)).flatMap(_.walk())
        yield assertTrue(
          rejected == Left(IoFailure(alias, IoFault.Link)),
          rejectedList == Left(IoFailure(nested, IoFault.Link)),
          walked.map(_.path).toSet == Set(source, source.resolve("Main.scala"), nested),
        )
    },
    test("project discovery requires a marker and returns the nearest ancestor") {
      ZIO.scoped:
        for
          repo <- work
          nested = repo.resolve("module/src")
          _          <- ZIO.attemptBlocking(Files.createDirectories(nested)).orDie
          missing    <- ProjectRoot.require(nested).either
          _          <- write(repo.resolve(ProjectRoot.Marker))
          fromSource <- ProjectRoot.require(nested)
          _          <- write(nested.getParent.resolve(ProjectRoot.Pin))
          fromPin    <- ProjectRoot.require(nested)
        yield assertTrue(
          missing == Left(ProjectRoot.Error.NotFound(nested)),
          fromSource == repo,
          fromPin == nested.getParent,
        )
    },
  )

  /** The JDK temp directory keeps the `/var` spelling on macOS. The real path is `/private/var`. */
  private def work: ZIO[Scope, Nothing, Path] =
    ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("histos-path-policy")).orDie)(root =>
      ZIO.attemptBlocking(remove(root)).orDie
    )

  private def remove(root: Path): Unit =
    if Files.exists(root, LinkOption.NOFOLLOW_LINKS) then
      val walk  = ManagedRoots.walkDirectory(ManagedRoots.Origin.Fixture, root)
      val paths =
        try walk.iterator.asScala.toList
        finally walk.close()
      paths.sortBy(_.getNameCount).reverse.foreach(path => Files.deleteIfExists(path))

  private def write(path: Path): ZIO[Any, Nothing, Unit] =
    ZIO
      .attemptBlocking {
        Files.createDirectories(path.getParent)
        Files.writeString(path, "example")
      }
      .orDie
      .unit
end PathPolicySpec
