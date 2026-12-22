package histos.scalafix

import histos.resolve.{CachedResolve, ResolutionService, Resolve}
import histos.scalafix.ScalafixError
import histos.suite.HistosSpec
import histos.workspace.Workspace
import histos.*

import java.nio.file.{Files, Path}

import zio.{ZIO, durationInt}
import zio.test.*

object ScalafixRunSpec extends HistosSpec:
  def spec = suite("scalafix")(
    test("a build that never declared scalafix refuses the command") {
      val graph = Projects(module("core", Jvm)(scala"3.10.1"))
      ZIO.scoped {
        for
          repo <- Workspace.work("histos-scalafix-off").foldZIO(failure => ZIO.dieMessage(failure.message), ZIO.succeed)
          built <- ZIO.fromEither(graph).mapError(_.toString)
          exit  <- ScalafixRun.run(repo, built, check = true).provide(CachedResolve.layer).either
        yield assertTrue(exit == Left(ScalafixError.NotDeclared))
      }
    },
    test("a declared scalafix check runs the locked CLI") {
      val core  = module("core", Jvm)(scala"3.10.1")
      val graph = Projects.scalafix(core)
      ZIO.scoped {
        for
          repo <- Workspace.work("histos-scalafix-on").foldZIO(failure => ZIO.dieMessage(failure.message), ZIO.succeed)
          _    <- ZIO.attemptBlocking {
            Files.createDirectories(repo.resolve("core/src/main/scala/bench"))
            Files.writeString(
              repo.resolve("core/src/main/scala/bench/Core.scala"),
              "package bench\n\nobject Core:\n  def value: Int = 1\n",
            )
            Files.writeString(repo.resolve(".scalafix.conf"), "rules = []\n")
            Files.writeString(repo.resolve("histos.scala"), "unused\n")
          }.orDie
          built <- ZIO.fromEither(graph).mapError(_.toString)
          _     <- ResolutionService.open(repo, built).provide(CachedResolve.layer).mapError(_.message)
          text  <- ScalafixRun.run(repo, built, check = true).provide(CachedResolve.layer).mapError(_.message)
        yield assertTrue(text == "scalafix check passed")
      }
    },
  ) @@ TestAspect.withLiveClock @@ TestAspect.timeout(5.minutes)
