package histos.build

import histos.{BuildNode as _, *}
import histos.plugin.{JobName, TaskName}
import histos.suite.HistosSpec
import histos.testrun.TestExecutionFixtures
import histos.workspace.{ManagedRoots, Workspace}
import histos.zinc.{CompileFeed, Compilers, GraphCompile}

import java.io.IOException
import java.nio.file.{Files, Path}

import zio.{Ref, ZIO, durationInt}
import zio.test.*

object HandoffStoreSpec extends HistosSpec:
  private val version     = ScalaVersion("3.10.1")
  private val lib         = module("lib", Jvm)(version)
  private val app         = module("app", Jvm)(version).dependsOn(lib)
  private val producer    = ProjectTaskId.named("producer")
  private val consumer    = ProjectTaskId.named("consumer")
  private val libStage    = ProjectTaskBuild.stage(Cell(ProjectName("lib"), version, Jvm))
  private val appStage    = ProjectTaskBuild.stage(Cell(ProjectName("app"), version, Jvm))
  private val declaration = Projects
    .withoutVerify(VerifyCheck.values*)
    .projectTasksIn(TaskProjection.Split)
    .projectTask(ProjectTask(producer, ProjectAction.Compile(libStage.cell), product = Some(ProjectProduct.Classes())))
    .projectTask(
      ProjectTask(
        consumer,
        ProjectAction.Compile(appStage.cell),
        List(ProjectNeed(producer, Some(TaskHandoff.Product))),
      )
    )

  def spec = suite("Actions handoff store")(
    test("verified compile classes relocate to another checkout, while corrupt or missing imports fail closed") {
      for
        graph  <- ZIO.fromEither(declaration(lib, app))
        plan   <- ZIO.fromEither(ProjectTaskPlan(graph))
        _      <- ZIO.fromEither(ProjectTaskBuild.validate(graph, plan))
        cut    <- ZIO.fromOption(plan.transfers.headOption).orElseFail(new IOException("no class handoff"))
        store  <- ZIO.service[HandoffStore]
        result <- TestExecutionFixtures.withGraph(graph): upstream =>
          for
            _ <- Workspace.writeString(
              upstream.repo.resolve("lib/src/Lib.scala"),
              "package demo\nobject Lib { def value: Int = 7 }\n",
            )
            finished <- upstream.ensure(List(BuildNode.Compile(libStage)))
            product  <- ZIO.fromEither(finished.require(libStage))
            sha      <- store.stage(cut, upstream.repo, HandoffValue.Classes(product))
            result   <- TestExecutionFixtures.withGraph(graph): downstream =>
              val downloaded = downstream.repo.resolve(HandoffStore.downloaded(cut))
              val from       = upstream.repo.resolve(HandoffStore.exported(cut))
              val filename   = "payload/.histos/classes/lib/3.10.1/jvm/demo/Lib.class"
              for
                _ <- Workspace.writeString(
                  downstream.repo.resolve("app/src/App.scala"),
                  "package demo\nobject App { def use = Lib.value }\n",
                )
                _        <- copyTree(from, downloaded)
                imported <- store
                  .open(cut, downstream.repo, sha)
                  .flatMap:
                    case HandoffValue.Classes(product)                => ZIO.succeed(product)
                    case HandoffValue.Receipt | HandoffValue.Image(_) =>
                      ZIO.fail(new IOException("expected class product"))
                seen <- Ref.make(List.empty[ProjectName])
                report = (event: CompileFeed) =>
                  event match
                    case CompileFeed.Began(name, _, _) => seen.update(_ :+ name)
                    case _                             => ZIO.unit
                completed <- downstream.execution.ensure(
                  ExecutionRequest(downstream.session, List(BuildNode.Compile(appStage)), report),
                  ExecutionProducts.compiled(List(imported)),
                )
                built <- ZIO.fromEither(completed.require(appStage))
                read  <- seen.get
                cold  <- ZIO.attemptBlocking(
                  Files.notExists(GraphCompile.classesDir(downstream.repo, libStage.cell.module, version))
                )
                builtClass <- ZIO.attemptBlocking(Files.isRegularFile(built.classes.resolve("demo/App.class")))
                _ <- copyTree(product.classes, GraphCompile.classesDir(downstream.repo, libStage.cell.module, version))
                _ <- Workspace.writeString(downloaded.resolve(filename), "tampered")
                tampered <- ZIO.scoped(store.open(cut, downstream.repo, sha)).either
                _        <- Workspace.delete(downloaded.resolve(filename))
                missing  <- ZIO.scoped(store.open(cut, downstream.repo, sha)).either
                _        <- Workspace.delete(downloaded)
                absent   <- ZIO.scoped(store.open(cut, downstream.repo, sha)).either
              yield assertTrue(
                imported.classes != product.classes,
                imported.api == product.api,
                builtClass,
                cold,
                read == List(ProjectName("app")),
                tampered.isLeft,
                missing.isLeft,
                absent.isLeft,
              )
          yield result
      yield result
    },
    test("an upload is bound to its producer, schema, digest and exact file set") {
      val task = PlannedTask(
        producer,
        PlannedAction.Declared(ProjectAction.Check(VerifyRun.BuiltIn(TaskName("doc")))),
        Nil,
        None,
      )
      val cut = TaskTransfer(0, task, JobName("first"), List(JobName("second")), TaskHandoff.Receipt)
      ZIO.scoped:
        for
          store <- ZIO.service[HandoffStore]
          repo  <- Workspace.work("histos-handoff-receipt")
          hash  <- store.stage(cut, repo, HandoffValue.Receipt)
          into = repo.resolve(HandoffStore.downloaded(cut))
          _             <- copyTree(repo.resolve(HandoffStore.exported(cut)), into)
          good          <- store.open(cut, repo, hash)
          wrongProducer <- store.open(cut.copy(producer = task.copy(id = consumer)), repo, hash).either
          _             <- Workspace.writeString(into.resolve("extra"), "foreign")
          extra         <- store.open(cut, repo, hash).either
          _             <- Workspace.delete(into.resolve("extra"))
          _      <- ZIO.attemptBlocking(Files.createSymbolicLink(into.resolve("link"), into.resolve("manifest.json")))
          link   <- store.open(cut, repo, hash).either
          _      <- Workspace.delete(into.resolve("link"))
          _      <- Workspace.writeString(into.resolve("manifest.json"), "{}")
          digest <- store.open(cut, repo, hash).either
        yield assertTrue(
          good == HandoffValue.Receipt,
          wrongProducer.isLeft,
          extra.isLeft,
          link.isLeft,
          digest.isLeft,
        )
    },
  ).provideShared(Compilers.owned, ActionsArtifacts.live) @@ TestAspect.withLiveClock @@ TestAspect.timeout(2.minutes)

  private def copyTree(source: Path, target: Path) =
    for
      directory <- ManagedRoots.directoryIO(ManagedRoots.Origin.Fixture, source)
      entries   <- directory.walk()
      _         <- ZIO.foreachDiscard(entries): entry =>
        val path = target.resolve(source.relativize(entry.path))
        if entry.attributes.isDirectory then Workspace.createDirectories(path).unit
        else ZIO.attemptBlocking(Files.copy(entry.path, path)).unit
    yield ()
end HandoffStoreSpec
