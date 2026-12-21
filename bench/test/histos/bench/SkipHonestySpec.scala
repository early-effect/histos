package histos.bench

import histos.suite.HistosSpec
import histos.workspace.Workspace
import histos.ProjectName

import java.nio.file.Path

import zio.{ZIO, durationInt}
import zio.test.*

object SkipHonestySpec extends HistosSpec:
  def spec = suite("skip honesty")(
    test("a second compile of an unchanged graph rebuilds nothing") {
      graphWork: work =>
        for
          graph <- EngineCompile.graphJvm
          names = namesOf(graph)
          first  <- EngineCompile.run(work, graph, names)
          second <- EngineCompile.run(work, graph, names)
        yield assertTrue(
          first.cells.nonEmpty,
          first.cells.forall(_.changed),
          second.cells.forall(!_.changed),
        )
    },
    test("a comment in core rebuilds core and leaves dependents and idle unchanged") {
      graphWork: work =>
        for
          graph <- EngineCompile.graphJvm
          names = namesOf(graph)
          _ <- EngineCompile.run(work, graph, names)
          _ <- Copy.write(
            work.resolve("core/src/main/scala/bench/Core.scala"),
            """package bench
              |
              |object Core:
              |  def value: Int = 1
              |  // comment
              |""".stripMargin,
          )
          next <- EngineCompile.run(work, graph, names)
        yield assertTrue(
          next.changed("core"),
          next.unchanged("service"),
          next.unchanged("app"),
          next.unchanged("idle"),
        )
    },
    test("a public signature in core rebuilds core and its dependents, not idle") {
      graphWork: work =>
        for
          graph <- EngineCompile.graphJvm
          names = namesOf(graph)
          _ <- EngineCompile.run(work, graph, names)
          _ <- Copy.write(
            work.resolve("core/src/main/scala/bench/Core.scala"),
            """package bench
              |
              |object Core:
              |  def value: Int = 1
              |  def extra: Int = 2
              |""".stripMargin,
          )
          next <- EngineCompile.run(work, graph, names)
        yield assertTrue(
          next.changed("core"),
          next.changed("service"),
          next.changed("app"),
          next.unchanged("idle"),
        )
    },
    test("an echo source edit does not rebuild an unrelated application cell") {
      pluginWork: work =>
        for
          graph <- EngineCompile.pluginLab
          names = namesOf(graph)
          _ <- EngineCompile.run(work, graph, names)
          _ <- Copy.write(
            work.resolve("echo/src/main/scala/bench/Echo.scala"),
            """package bench
              |
              |object Echo:
              |  def value: String = "pong-2"
              |""".stripMargin,
          )
          next <- EngineCompile.run(work, graph, List(ProjectName("app")))
        yield assertTrue(next.unchanged("app"))
    },
  ) @@ TestAspect.withLiveClock @@ TestAspect.timeout(10.minutes)

  private def namesOf(graph: histos.ProjectGraph): List[ProjectName] =
    graph.projects.collect { case module: histos.Module => module.name }

  private def graphWork[E, A](body: Path => ZIO[Any, E, A]): ZIO[Any, BenchError | E, A] =
    copyFixture("graph", body)

  private def pluginWork[E, A](body: Path => ZIO[Any, E, A]): ZIO[Any, BenchError | E, A] =
    copyFixture("plugin-lab", body)

  private def copyFixture[E, A](name: String, body: Path => ZIO[Any, E, A]): ZIO[Any, BenchError | E, A] =
    ZIO.scoped:
      for
        source <- Repo.fixture(name)
        work   <- Workspace.work(s"histos-bench-$name").mapError(err => BenchError.Io(source, err.toString))
        _      <- Copy.tree(source, work)
        result <- body(work)
      yield result
end SkipHonestySpec
