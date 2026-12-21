package histos.testrun

import histos.*
import histos.suite.HistosSpec
import histos.workspace.Workspace

import java.nio.file.Files

import zio.{ZIO, durationInt}
import zio.test.*

object ProviderInstallSpec extends HistosSpec:
  private val tests = suite("provider install")(
    test("a compiled runner is reused and is not written again") {
      val version = TestExecutionFixtures.version
      val lib     = module("lib", Jvm)(version)
      ZIO
        .fromEither(Projects(lib))
        .flatMap: graph =>
          TestExecutionFixtures.withGraph(graph): fixture =>
            val classpath = List(fixture.repo.resolve("missing-test-interface.jar"))
            val digest    = ProviderInstall.digest(version, classpath)
            val classes   = fixture.repo
              .resolve(".histos")
              .resolve("provider")
              .resolve(version.value)
              .resolve(digest.value)
              .resolve("classes")
            val mark   = classes.resolve("subprocess").resolve("Provider.class")
            val worker = classes.resolve("subprocess").resolve("Worker.class")
            for
              install <- ProviderInstall.make
              _       <- ZIO
                .attemptBlocking:
                  Files.createDirectories(mark.getParent)
                  Files.write(mark, Array[Byte](1, 2, 3))
                  Files.write(worker, Array[Byte](4, 5, 6))
                .orDie
              first <- ZIO.attemptBlocking(Files.getLastModifiedTime(mark).toMillis).orDie
              path  <- install.classes(
                fixture.repo,
                ProjectName("lib"),
                version,
                fixture.session.jdk,
                classpath,
              )
              second <- ZIO.attemptBlocking(Files.getLastModifiedTime(mark).toMillis).orDie
              bytes  <- ZIO.attemptBlocking(Files.readAllBytes(mark).toList).orDie
            yield assertTrue(path == classes, first == second, bytes == List[Byte](1, 2, 3))
    },
    test("fresh keeps the JVM bootstrap and drops the rest of the suite scratch") {
      ZIO.scoped:
        for
          work <- Workspace.work("histos-test-fresh")
          mark = work.resolve("bootstrap").resolve("classes").resolve("subprocess").resolve("Entry.class")
          junk = work.resolve("scratch.txt")
          _ <- ZIO
            .attemptBlocking:
              Files.createDirectories(mark.getParent)
              Files.write(mark, Array[Byte](9))
              Files.writeString(junk, "gone")
            .orDie
          _       <- TestCompile.fresh(work)
          kept    <- ZIO.attemptBlocking(Files.isRegularFile(mark)).orDie
          dropped <- ZIO.attemptBlocking(Files.exists(junk)).orDie
        yield assertTrue(kept, !dropped)
    },
  )

  def spec =
    (tests @@ TestAspect.withLiveClock @@ TestAspect.timeout(3.minutes)).provideShared(histos.zinc.Compilers.owned)
end ProviderInstallSpec
