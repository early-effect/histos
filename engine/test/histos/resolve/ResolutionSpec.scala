package histos.resolve

import histos.{Dep, Jvm, Js, Platform, ProjectName, Projects, Resolution, ScalaVersion, module}
import histos.jdk.{Sha256, Sha256Digest}
import histos.suite.HistosSpec
import histos.workspace.Workspace

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path

import slayer.{Stubbed, any, stub, stubbedTraced}
import zio.{Chunk, ZIO}
import zio.test.*

object ResolutionSpec extends HistosSpec:
  private val version = ScalaVersion("3.10.1")
  private val project = ProjectName("example")
  private val library = Dep("tests.histos:library:1.0.0")

  def spec =
    val resolution = suite("dependency resolution")(
      test("solves compile and test requests with only the dependencies for their platform and scope") {
        val run = ZIO.scoped:
          val testOnly = Dep("tests.histos:test-support:1.0.0").on(Platform.Jvm)
          val graph    = Projects(
            module("example", Jvm, Js)(version).libraryDependencies(library).testDependencies(testOnly)
          )
          for
            root  <- Workspace.work("histos-resolve-scope")
            build <- ZIO.fromEither(graph)
            repositories = Repositories(localRepository(root.resolve("maven")), Nil)
            _       <- stub[Resolve](_.resolve(any[ResolveCell]))(ZIO.succeed(Classpath(Nil, Nil)))
            service <- ResolutionService.open(root, build)
            _       <- ZIO.foreachDiscard(Resolve.cells(build, repositories))(service.module)
            calls   <- ZIO.serviceWith[Stubbed[Resolve]](_.calls)
          yield
            val expected = List(
              ResolveCell(project, List(library), version, Platform.Jvm, repositories),
              ResolveCell(project, List(library, testOnly), version, Platform.Jvm, repositories, ClasspathScope.Test),
              ResolveCell(project, List(library), version, Platform.Js, repositories),
            )
            assertTrue(
              calls.map(call => (call.id.jvmName, call.args)).toList == expected.map(cell => ("resolve", List(cell)))
            )
        run.provide(stubbedTraced[Resolve])
      },
      test("replays the recorded origin per scope even when both scopes have identical direct dependencies") {
        val run = ZIO.scoped:
          for
            root <- Workspace.work("histos-resolve-origins")
            preferred   = localRepository(root.resolve("preferred-now"))
            compile     = artifact(localRepository(root.resolve("compile-origin")), digest("compile"))
            tests       = artifact(localRepository(root.resolve("test-origin")), digest("test"))
            lock        = DependencyLock(List(held(compile), held(tests, ClasspathScope.Test)))
            compilePath = root.resolve("compile.jar")
            testPath    = root.resolve("test.jar")
            cell        = ResolveCell(project, List(library), version, Platform.Jvm, Repositories(preferred, Nil))
            _ <- Workspace.writeString(compilePath, "compile")
            _ <- Workspace.writeString(testPath, "test")
            _ <- Workspace.writeString(Resolve.lockPath(root), DependencyLock.render(lock))
            _ <- stub[Resolve](_.fetch(any[LockedArtifact])) { (requested: LockedArtifact) =>
              val path = if requested.repository == compile.repository then compilePath else testPath
              ZIO.succeed(
                ResolvedArtifact(
                  requested.organization,
                  requested.name,
                  requested.revision,
                  path,
                  requested.sha256,
                  requested.repository,
                  requested.classifier,
                )
              )
            }
            service <- ResolutionService.open(root, Resolution.Lock)
            runtime <- service.module(cell)
            testing <- service.module(cell.copy(scope = ClasspathScope.Test))
            calls   <- ZIO.serviceWith[Stubbed[Resolve]](_.calls)
          yield assertTrue(
            runtime.artifacts.map(_.path) == List(compilePath),
            testing.artifacts.map(_.path) == List(testPath),
            calls.map(call => (call.id.jvmName, call.args)).toList ==
              List("fetch" -> List(compile), "fetch" -> List(tests)),
          )
        run.provide(stubbedTraced[Resolve])
      },
      test("adopt keeps the recorded resolution writable for the next solve") {
        val run = ZIO.scoped:
          val graph = Projects(module("example", Jvm)(version).libraryDependencies(library))
          for
            root  <- Workspace.work("histos-resolve-adopt")
            build <- ZIO.fromEither(graph)
            repositories = Repositories(localRepository(root.resolve("maven")), Nil)
            cell         = ResolveCell(project, List(library), version, Platform.Jvm, repositories)
            _       <- stub[Resolve](_.resolve(any[ResolveCell]))(ZIO.succeed(Classpath(Nil, Nil)))
            service <- ResolutionService.open(root, build)
            _       <- service.module(cell)
            _       <- service.adopt(build)
            again   <- service.module(cell).either
            report  <- Workspace.readIfPresent(ResolutionService.reportPath(root))
          yield assertTrue(again.isRight, report.isDefined)
        run.provide(stubbedTraced[Resolve])
      },
      test("a resolution report written before the next solve does not make that solve stale") {
        val run = ZIO.scoped:
          val graph = Projects(module("example", Jvm)(version).libraryDependencies(library))
          for
            root  <- Workspace.work("histos-resolve-remembered")
            build <- ZIO.fromEither(graph)
            repositories = Repositories(localRepository(root.resolve("maven")), Nil)
            cell         = ResolveCell(project, List(library), version, Platform.Jvm, repositories)
            heldLock     = DependencyLock(List(Resolve.lockCell(cell, Classpath(Nil, Nil))))
            _       <- stub[Resolve](_.resolve(any[ResolveCell]))(ZIO.succeed(Classpath(Nil, Nil)))
            service <- ResolutionService.open(root, build)
            _       <- Workspace.writeString(ResolutionService.reportPath(root), DependencyLock.render(heldLock))
            solved  <- service.module(cell).either
            report  <- Workspace.readString(ResolutionService.reportPath(root))
          yield assertTrue(solved.isRight, report == DependencyLock.render(heldLock))
        run.provide(stubbedTraced[Resolve])
      },
      test("a locked checksum mismatch fails without solving again or rewriting the lock") {
        val run = ZIO.scoped:
          for
            root <- Workspace.work("histos-resolve-mismatch")
            origin   = localRepository(root.resolve("maven"))
            pinned   = artifact(origin, digest("expected"))
            lock     = DependencyLock(List(held(pinned)))
            path     = Resolve.lockPath(root)
            original = s"# Keep the reviewed lock bytes\n${DependencyLock.render(lock)}"
            mismatch = ResolveError.Checksum(root.resolve("library.jar"), pinned.sha256, digest("changed"))
            cell     = ResolveCell(project, List(library), version, Platform.Jvm, Repositories(origin, Nil))
            _       <- Workspace.writeString(path, original)
            _       <- stub[Resolve](_.fetch(any[LockedArtifact]))(ZIO.fail(mismatch))
            _       <- stub[Resolve](_.resolve(any[ResolveCell]))(ZIO.succeed(Classpath(Nil, Nil)))
            service <- ResolutionService.open(root, Resolution.Lock)
            result  <- service.module(cell).either
            current <- service.current
            after   <- Workspace.readString(path)
            report  <- Workspace.readIfPresent(ResolutionService.reportPath(root))
            calls   <- ZIO.serviceWith[Stubbed[Resolve]](_.calls)
          yield assertTrue(
            result == Left(mismatch),
            calls.map(call => (call.id.jvmName, call.args)).toList == List("fetch" -> List(pinned)),
            current == lock,
            after == original,
            report.isEmpty,
          )
        run.provide(stubbedTraced[Resolve])
      },
    )
    resolution @@ TestAspect.tag("unit")

  private def localRepository(path: Path): Repository = Repository.Maven(RepoUrl.file(path))

  private def digest(text: String): Sha256 = Sha256Digest.of(Chunk.fromArray(text.getBytes(UTF_8)))

  private def artifact(origin: Repository, sha: Sha256): LockedArtifact =
    LockedArtifact(library.organization, library.name, library.revision.value, sha, origin)

  private def held(pinned: LockedArtifact, scope: ClasspathScope = ClasspathScope.Compile): LockedCell =
    val direct = LockedDirect(library.organization, library.name, library.revision.value, library.kind)
    LockedCell(project, version, Platform.Jvm, List(direct), List(pinned), Nil, scope)
end ResolutionSpec
