package histos.watch

import histos.{Cell, CompilationStage, Module, Platform, ProjectGraph, ProjectName, ScalaVersion}
import histos.build.BuildNode
import histos.plugin.{OutputKind, RepoPath, SourceSet}
import histos.suite.HistosSpec
import histos.workspace.{IoFailure, ManagedRoots}

import java.nio.file.{Files, Path}

import zio.{Scope, ZIO}
import zio.test.*

object SourceWatchPolicySpec extends HistosSpec:
  private val version = ScalaVersion("3.10.1")
  private val app     = ProjectName("app")
  private val stage   = CompilationStage(Cell(app, version, Platform.Jvm), SourceSet.Main)
  private val graph   = ProjectGraph.trusted(
    List(
      Module(
        app,
        histos.Platforms(Platform.Jvm, Nil),
        histos.ScalaVersions(version, Nil),
        Nil,
        Nil,
        histos.SourcePos("test", 1, 1),
        sources = List(histos.ProjectPath("shared-src")),
        roots = List(
          histos.ScopedRoot(
            RepoPath("shared-resources"),
            SourceSet.Main,
            histos.PlatformSelection.All,
            histos.RootKind.Resources,
          )
        ),
      )
    )
  )

  def spec = suite("watcher path ownership")(
    test("the snapshot uses exactly the declared directories and known build files") {
      ZIO.scoped:
        for
          repo       <- work
          _          <- write(repo.resolve("app/src/Main.scala"))
          _          <- write(repo.resolve("shared-src/Shared.scala"))
          _          <- write(repo.resolve("shared-resources/config.txt"))
          _          <- write(repo.resolve("histos.scala"))
          _          <- write(repo.resolve("unrelated/Other.scala"))
          _          <- write(repo.resolve(".histos/generated/Output.scala"))
          projection <- ZIO.fromEither(SourceWatch.project(repo, graph, List(BuildNode.Compile(stage))))
          snapshot   <- SourceWatch.take(projection)
        yield assertTrue(
          projection.inputs.filter(_.extent == OutputKind.Directory).map(_.path).toSet == Set(
            repo.resolve("app/src"),
            repo.resolve("src"),
            repo.resolve("shared-src"),
            repo.resolve("shared-resources"),
          ),
          snapshot.entries.map(entry => repo.relativize(Path.of(entry.path)).toString).toSet == Set(
            "app/src/Main.scala",
            "shared-src/Shared.scala",
            "shared-resources/config.txt",
            "histos.scala",
          ),
        )
    },
    test("a declared root cannot expand via a symbolic link") {
      ZIO.scoped:
        for
          repo    <- work
          outside <- work
          alias = repo.resolve("shared-src")
          _          <- write(outside.resolve("Other.scala"))
          _          <- ZIO.attemptBlocking(Files.createSymbolicLink(alias, outside)).orDie
          projection <- ZIO.fromEither(SourceWatch.project(repo, graph, List(BuildNode.Compile(stage))))
          result     <- SourceWatch.take(projection).either
        yield assertTrue(result == Left(WatchError.Link(alias)))
    },
  )

  private def work: ZIO[Scope, IoFailure, Path] =
    ZIO
      .acquireRelease(ManagedRoots.temporaryDirectory("histos-watch-policy"))(dir =>
        dir
          .walk()
          .flatMap(entries => ZIO.attemptBlocking(entries.reverse.foreach(entry => Files.delete(entry.path))))
          .ignore
      )
      .map(_.path)

  private def write(path: Path): ZIO[Any, Nothing, Unit] =
    ZIO
      .attemptBlocking {
        Files.createDirectories(path.getParent)
        Files.writeString(path, "example")
      }
      .orDie
      .unit
end SourceWatchPolicySpec
