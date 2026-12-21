package histos.resolve

import histos.suite.HistosSpec
import histos.workspace.Workspace

import java.nio.file.Files

import zio.ZIO
import zio.test.*

object GuardedCommitSpec extends HistosSpec:
  def spec = suite("guarded commit")(
    test("a concurrent writer loses and the file stays one document") {
      ZIO.scoped:
        for
          root <- Workspace.work("histos-guard-").orDieWith(error => new RuntimeException(error.message))
          path = root.resolve("dependencies.lock")
          _      <- GuardedCommit.replace(path, "first\n")
          base   <- GuardedCommit.revision(path)
          leftF  <- GuardedCommit.commit(path, base, "left\n").either.fork
          rightF <- GuardedCommit.commit(path, base, "right\n").either.fork
          left   <- leftF.join
          right  <- rightF.join
          text   <- ZIO.attemptBlocking(Files.readString(path)).orDie
        yield
          val wins  = List(left, right).count(_.isRight)
          val stale = List(left, right).count(_ == Left(GuardedFault.Stale))
          assertTrue(wins == 1, stale == 1, text == "left\n" || text == "right\n")
    },
    test("an absent file is a revision, and a later write of that revision succeeds") {
      ZIO.scoped:
        for
          root <- Workspace.work("histos-guard-absent-").orDieWith(error => new RuntimeException(error.message))
          path = root.resolve("dependencies.lock")
          base <- GuardedCommit.revision(path)
          _    <- GuardedCommit.commit(path, base, "created\n")
          text <- ZIO.attemptBlocking(Files.readString(path)).orDie
        yield assertTrue(base.isEmpty, text == "created\n")
    },
  )
