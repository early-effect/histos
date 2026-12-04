package histos.watch

import histos.suite.HistosSpec
import histos.workspace.{ManagedRoots, ProjectRoot}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

import zio.ZIO
import zio.test.*

object DirectoryCapabilitySpec extends HistosSpec:
  private val capability  = Path.of("wire/src/histos/workspace/PathPolicy.scala")
  private val methods     = List("walk", "list", "newDirectoryStream", "find", "walkFileTree")
  private val names       = methods.mkString("(?:", "|", ")")
  private val filesCall   = ("\\bFiles\\s*\\.\\s*" + names + "\\b").r
  private val filesImport = ("(?s)\\bFiles\\s*\\.\\s*\\{[^}]*\\b" + names + "\\b[^}]*\\}").r
  private val otherCall   = ("\\b" + "list" + "Files\\s*\\(|\\.\\s*" + "register" + "\\s*\\(").r

  def spec = suite("directory capability boundary")(
    test("working tree sources use managed traversal") {
      for
        start      <- zio.System.env("HISTOS_REPO").map(_.fold(Path.of(""))(Path.of(_)))
        repo       <- ProjectRoot.require(start)
        files      <- paths(repo)
        managed    <- ManagedRoots.project(repo, files.map(repo.resolve).toSet, Set.empty)
        violations <- ZIO.foreach(files): file =>
          for
            path   <- ZIO.fromEither(managed.at(repo.resolve(file)))
            status <- path.stat
            text   <- ZIO.foreach(status.filter(_.attributes.isRegularFile))(entry =>
              ZIO.attemptBlocking(Files.readString(entry.path, UTF_8))
            )
          yield text.toList.flatMap(body =>
            List(filesCall, filesImport, otherCall).flatMap(_.findAllMatchIn(body).map { hit =>
              s"$file:${body.iterator.take(hit.start).count(_ == '\n') + 1}: ${hit.matched}"
            })
          )
      yield assertTrue(violations.flatten.isEmpty)
    }
  )

  private def paths(repo: Path): ZIO[Any, Throwable, List[Path]] = ZIO.attemptBlocking:
    val process = new ProcessBuilder("git", "ls-files", "--cached", "--others", "--exclude-standard", "-z")
      .directory(repo.toFile)
      .redirectError(ProcessBuilder.Redirect.INHERIT)
      .start()
    val text = new String(process.getInputStream.readAllBytes(), UTF_8)
    if process.waitFor() != 0 then throw new java.io.IOException("git ls-files failed")
    text
      .split('\u0000')
      .iterator
      .filter(name => name.endsWith(".scala") || name.endsWith(".java"))
      .map(Path.of(_))
      .filterNot(_ == capability)
      .toList
      .distinct
end DirectoryCapabilitySpec
