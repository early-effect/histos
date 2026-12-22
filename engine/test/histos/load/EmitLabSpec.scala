package histos.load

import histos.cache.ContentStore
import histos.plugin.{PluginArgs, PluginId, PluginTaskId, TaskDep, TaskName}
import histos.resolve.{CachedResolve, ResolutionService, Resolve}
import histos.schedule.ActionCache
import histos.suite.HistosSpec
import histos.workspace.{ManagedRoots, Workspace}

import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipOutputStream}

import scala.jdk.CollectionConverters.*

import zio.test.*
import zio.{Scope, ZIO, ZLayer, durationInt}

object EmitLabSpec extends HistosSpec:
  def spec = suite("emit lab")(
    test("the generator fixture registers an emit task for the consuming module") {
      ZIO.scoped {
        (for
          _       <- hostFacts
          work    <- Workspace.work("histos-emit-lab").foldZIO(failure => ZIO.dieMessage(failure.message), ZIO.succeed)
          source  <- fixture
          _       <- copy(source, work)
          api     <- apiJar(work.resolve("api.jar"))
          resolve <- ZIO.service[Resolve]
          loaded  <- BootstrapLoad
            .prepare(resolve, BootstrapLoad.Prepare(work, api))
            .mapError(error => error.message)
          resolution <- ResolutionService.open(work, loaded.graph).mapError(_.message)
          emitted    <- loaded.plugins
            .run(PluginTaskId(PluginId("bench.gen"), TaskName("emit")), PluginArgs.empty)
            .provideSome[ContentStore & histos.schedule.RemoteCache & Resolve](
              ZLayer.succeed(resolution),
              ZLayer.succeed(ActionCache.miss),
            )
            .mapError(_.message)
        yield assertTrue(
          loaded.graph.plugins.map(_.id.value) == List("bench.gen"),
          loaded.graph.plugins.exists(
            _.contribution.tasks.exists(_.dependsOn.exists {
              case TaskDep.Emit(module) => module.value == "app"
              case _                    => false
            })
          ),
          emitted.text == "generated",
        )).provideSome[Scope & Resolve](
          BuildCache.ephemeral ++ PluginProducts.live ++ ZLayer.succeed(ActionCache.miss)
        )
      }
    }
  ).provide(CachedResolve.layer) @@ TestAspect.withLiveClock @@ TestAspect.timeout(10.minutes)

  private def hostFacts: zio.UIO[Unit] =
    ZIO.foreachDiscard(List("user.home", "os.name", "os.arch", "java.home")): key =>
      Option(System.getProperty(key)) match
        case Some(value) if value.nonEmpty => zio.test.TestSystem.putProperty(key, value)
        case _                             => ZIO.dieMessage(s"the test JVM has no $key")

  private def fixture: ZIO[Any, Nothing, Path] =
    ZIO.succeed {
      val here = Path.of("").toAbsolutePath.normalize
      Iterator
        .iterate(Option(here))(_.flatMap(dir => Option(dir.getParent)))
        .takeWhile(_.isDefined)
        .flatten
        .map(_.resolve("bench/fixtures/emit-lab"))
        .find(Files.isDirectory(_)) match
        case Some(found) => found
        case None        => here.resolve("bench/fixtures/emit-lab")
    }

  private def copy(from: Path, to: Path): ZIO[Any, Nothing, Unit] =
    ZIO.attemptBlocking {
      val walk = ManagedRoots.walkDirectory(ManagedRoots.Origin.Fixture, from)
      try
        walk.iterator.asScala.foreach { source =>
          val relative = from.relativize(source)
          val target   = to.resolve(relative.toString)
          if Files.isDirectory(source) then Files.createDirectories(target)
          else
            Files.createDirectories(target.getParent)
            Files.copy(source, target)
            ()
        }
      finally walk.close()
    }.orDie

  private def apiJar(destination: Path): ZIO[Any, Nothing, Path] =
    ZIO.attemptBlocking {
      val located = Path.of(classOf[histos.HistosBuild].getProtectionDomain.getCodeSource.getLocation.toURI)
      if Files.isRegularFile(located) then located
      else
        Files.createDirectories(destination.getParent)
        val out  = new ZipOutputStream(Files.newOutputStream(destination))
        val walk = ManagedRoots.walkDirectory(ManagedRoots.Origin.Fixture, located)
        try
          walk.iterator.asScala.foreach { path =>
            if Files.isRegularFile(path) then
              val name = located.relativize(path).toString.replace('\\', '/')
              out.putNextEntry(new ZipEntry(name))
              out.write(Files.readAllBytes(path))
              out.closeEntry()
          }
        finally
          walk.close()
          out.close()
        destination
    }.orDie
end EmitLabSpec
