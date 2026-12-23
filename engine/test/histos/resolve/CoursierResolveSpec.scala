package histos.resolve

import histos.{Dep, Platform, ProjectName, Resolution, ScalaVersion}
import histos.jdk.{Sha256, Sha256Digest}
import histos.suite.HistosSpec
import histos.workspace.{IoFailure, IoFault, Workspace}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipOutputStream}

import scala.util.Using

import zio.{Chunk, IO, ZIO}
import zio.test.*

object CoursierResolveSpec extends HistosSpec:
  private val library = Dep("tests.histos:library:1.0.0")

  def spec =
    val local = suite("Coursier file Maven resolution")(
      test("records the repository that supplied the jar and replays its pin even after search policy changes") {
        ZIO.scoped:
          for
            root  <- Workspace.work("histos-coursier-local")
            maven <- Workspace.createDirectories(root.resolve("maven"))
            found  = Repository.Maven(RepoUrl.file(maven))
            absent = Repository.Maven(RepoUrl.file(root.resolve("missing")))
            cell   = ResolveCell(
              ProjectName("example"),
              List(library),
              ScalaVersion("3.10.1"),
              Platform.Jvm,
              Repositories(absent, List(found)),
            )
            base = maven.resolve("tests/histos/library/1.0.0/library-1.0.0")
            jar  = base.resolveSibling("library-1.0.0.jar")
            pom  = base.resolveSibling("library-1.0.0.pom")
            _        <- Workspace.writeString(pom, descriptor)
            expected <- writeJar(jar, "original")
            solved   <- ZIO
              .serviceWithZIO[Resolve](_.resolve(cell))
              .provideLayer(Resolve.retained(root.resolve("solve-cache")))
            lock     = DependencyLock(List(Resolve.lockCell(cell, solved)))
            original = DependencyLock.render(lock)
            path     = Resolve.lockPath(root)
            _ <- Workspace.writeString(path, original)
            replay = cell.copy(repositories = Repositories(absent, Nil))
            restored <- locked(root, replay, "replay-cache")
            actual   <- writeJar(jar, "changed")
            rejected <- locked(root, replay, "changed-cache").either
            after    <- Workspace.readString(path)
          yield
            val pin      = LockedArtifact(library.organization, library.name, library.revision.value, expected, found)
            val mismatch = rejected match
              case Left(ResolveError.Checksum(_, wanted, obtained)) => Some(wanted -> obtained)
              case _                                                => None
            assertTrue(
              lock.cells.flatMap(_.artifacts) == List(pin),
              restored.artifacts.map(artifact => (artifact.repository, artifact.sha256)) == List(found -> expected),
              mismatch.contains(expected -> actual),
              after == original,
            )
      }
    )
    local @@ TestAspect.tag("integration")

  private def locked(root: Path, cell: ResolveCell, cache: String): IO[ResolveError, Classpath] =
    ResolutionService
      .open(root, Resolution.Lock)
      .flatMap(_.module(cell))
      .provideLayer(Resolve.retained(root.resolve(cache)))

  private val descriptor =
    """<project xmlns="http://maven.apache.org/POM/4.0.0">
      |  <modelVersion>4.0.0</modelVersion>
      |  <groupId>tests.histos</groupId>
      |  <artifactId>library</artifactId>
      |  <version>1.0.0</version>
      |</project>
      |""".stripMargin

  private def writeJar(path: Path, text: String): IO[IoFailure, Sha256] =
    ZIO
      .attemptBlocking:
        Using.resource(new ZipOutputStream(Files.newOutputStream(path))): zip =>
          zip.putNextEntry(new ZipEntry("message.txt"))
          zip.write(text.getBytes(UTF_8))
          zip.closeEntry()
        Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(path)))
      .mapError(IoFailure.causedBy(path, IoFault.Write))
end CoursierResolveSpec
