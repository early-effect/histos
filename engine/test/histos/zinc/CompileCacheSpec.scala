package histos.zinc

import histos.cache.ContentStore
import histos.jdk.{JdkRuntime, Sha256, Sha256Digest, Toolchain}
import histos.resolve.{DependencyLock, LockedArtifact, LockedTool, LockedTools, Repositories, Resolve, ResolvedArtifact}
import histos.schedule.RemoteCache
import histos.suite.HistosSpec
import histos.toolchain.RuntimeIdentity
import histos.workspace.{IoFailure, IoFault, Workspace}
import histos.{Platform, ScalaVersion, ScalacFlags, ToolCatalog}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipOutputStream}

import scala.util.Using

import org.objectweb.asm.{ClassWriter, Opcodes}
import sbt.internal.inc.{Analysis, CompileOutput as ZincOutput, FileAnalysisStore, Stamper, Stamps}
import slayer.{Stubbed, any, stub, stubbed, stubbedTraced}
import xsbti.compile.{AnalysisContents, CompileOrder, MiniOptions, MiniSetup}
import zio.{Chunk, IO, UIO, ZIO, ZLayer}
import zio.test.*

object CompileCacheSpec extends HistosSpec:
  private val version = ScalaVersion("3.10.1")
  private val before  = "class Example { val value = 1 }\n"
  private val after   = "class Example { val value = 2 }\n"

  def spec =
    val cache = suite("JVM compile cache")(
      test("restores the same source's class bytes without starting a compiler and rebuilds after an edit") {
        val run = ZIO.scoped:
          for
            root   <- Workspace.work("histos-cache-unit")
            tools  <- lockedTools(root)
            starts <- ZIO.service[CompilerStarts]
            calls  <- ZIO.service[Stubbed[Compilers]]
            _      <- stubCompiler
            source = root.resolve("Example.scala")
            first  = request(root, source, "cold")
            replay = request(root, source, "warm")
            inputs = ZLayer.succeed(tools) ++ ZLayer.succeed(ContentStore.in(root.resolve("store")))
            _          <- Workspace.writeString(source, before)
            cold       <- compile(first).provideSomeLayer(inputs)
            coldStarts <- starts.get
            coldCalls  <- ZIO.succeed(calls.calls.count(_.id.jvmName == "compile"))
            warm       <- compile(replay).provideSomeLayer(inputs)
            warmBytes  <- product(warm.classes)
            warmStarts <- starts.get
            warmCalls  <- ZIO.succeed(calls.calls.count(_.id.jvmName == "compile"))
            _          <- Workspace.writeString(source, after)
            changed    <- compile(replay).provideSomeLayer(inputs)
            newBytes   <- product(changed.classes)
            newStarts  <- starts.get
            newCalls   <- ZIO.succeed(calls.calls.count(_.id.jvmName == "compile"))
          yield assertTrue(
            cold.note == CacheNote.Miss(CacheLookup.NoBlob, KeyMiss.NoPrior, CacheSave.Stored),
            coldStarts == 1,
            coldCalls == 1,
            warm.note == CacheNote.Store,
            warm.key == cold.key,
            warm.classes == replay.classes,
            warm.classFiles == 1,
            warmBytes == classBytes(before),
            warmStarts == coldStarts,
            warmCalls == coldCalls,
            changed.changed,
            changed.key != warm.key,
            newBytes == classBytes(after),
            newStarts == warmStarts + 1,
            newCalls == warmCalls + 1,
          )
        run.provide(stubbed[Resolve], stubbedTraced[Compilers], CompilerStarts.live, RemoteCache.off)
      }
    )
    cache @@ TestAspect.tag("unit")

  private def compile(input: CompileRequest) =
    JvmCompile.compilePooled(input, Nil, _ => (), ZIO.unit, _ => ())

  private def request(root: Path, source: Path, name: String): CompileRequest =
    val cell = root.resolve(name)
    val jdk  = JdkRuntime(root, Toolchain.Floor, RuntimeIdentity.Local(root, Sha256Digest.of(Chunk.empty)))
    CompileRequest(
      CompileToolchain(version, Platform.Jvm, jdk, ScalacFlags.empty),
      sources = List(source),
      classpath = Nil,
      classes = cell.resolve("classes"),
      analysis = cell.resolve("analysis"),
      artifactHashes = Nil,
      upstreamApis = Nil,
      checkout = root,
    )

  private def lockedTools(root: Path): ZIO[Resolve & Stubbed[Resolve], IoFailure, LockedTools] =
    val repositories = Repositories.central
    val compiler     = CompilerRequests.compiler(version, repositories)
    val library      = ("org.scala-lang", "scala-library", version.value)
    val coordinates  = library :: compiler.roots.map(item => (item.organization, item.name, item.revision))
    for
      artifacts <- ZIO.foreach(coordinates): (organization, name, revision) =>
        val path    = root.resolve(s"$name.jar")
        val entries = name match
          case "scala3-compiler_3" => List(ClassMarker.DottyDriver.entry -> "")
          case "scala3-sbt-bridge" => List(ClassMarker.DottyBridge.entry -> "")
          case "scala-library"     =>
            List(
              "scala/collection/immutable/List.class" -> "",
              "scala/runtime/Scala3RunTime.class"     -> "",
              "library.properties"                    -> s"version.number=${version.value}\n",
            )
          case _ => Nil
        disk(path, IoFault.Write):
          Using.resource(new ZipOutputStream(Files.newOutputStream(path))): zip =>
            entries.foreach: (entry, body) =>
              zip.putNextEntry(new ZipEntry(entry))
              zip.write(body.getBytes(UTF_8))
              zip.closeEntry()
          LockedArtifact(
            organization,
            name,
            revision,
            Sha256Digest.of(Chunk.fromArray(Files.readAllBytes(path))),
            repositories.first,
          )
      _ <- stub[Resolve](_.fetch(any[LockedArtifact])) { (artifact: LockedArtifact) =>
        ZIO.succeed(
          ResolvedArtifact(
            artifact.organization,
            artifact.name,
            artifact.revision,
            root.resolve(s"${artifact.name}.jar"),
            artifact.sha256,
            artifact.repository,
          )
        )
      }
      resolve <- ZIO.service[Resolve]
      cell = LockedTool(compiler.id, compiler.roots, repositories.all, artifacts, Nil)
    yield LockedTools(DependencyLock(Nil, tools = List(cell)), ToolCatalog.default, repositories, resolve)

  private def stubCompiler =
    stub[Compilers](
      _.compile(
        any[CompileRequest],
        any[CompilerArtifacts],
        any[List[String]],
        any[CompileProblem => Unit],
        any[CompilePulse => Unit],
        any[Sha256],
        any[UIO[Unit]],
      )
    ) {
      (
          input: CompileRequest,
          tools: CompilerArtifacts,
          _: List[String],
          _: CompileProblem => Unit,
          _: CompilePulse => Unit,
          key: Sha256,
          admitted: UIO[Unit],
      ) =>
        admitted *> emit(input, tools, key)
    }

  private def emit(input: CompileRequest, tools: CompilerArtifacts, key: Sha256): IO[CompileError, CompileOutput] =
    val zip   = input.analysis.resolve("inc.zip")
    val write = disk(zip, IoFault.Write):
      val _      = Files.createDirectories(input.classes)
      val _      = Files.createDirectories(input.analysis)
      val text   = input.sources.map(Files.readString(_)).mkString
      val _      = Files.write(input.classes.resolve("Example.class"), classBytes(text).toArray)
      val stamps = SourceRef
        .files(input)
        .foldLeft(Stamps.empty): (stamps, file) =>
          stamps.markSource(file, Stamper.forContentHash(file))
      val setup = MiniSetup.of(
        ZincOutput(input.classes),
        MiniOptions.of(Array.empty, Array.empty, Array.empty),
        input.toolchain.version.value,
        CompileOrder.Mixed,
        false,
        Array.empty,
      )
      FileAnalysisStore.binary(zip.toFile).set(AnalysisContents.create(Analysis.empty.copy(stamps = stamps), setup))
    write
      .mapError(CompileError.Io(_))
      .as(
        CompileOutput(
          input.classes,
          1,
          key,
          changed = true,
          sources = Some(SourceCount(1, 0)),
          classesWritten = Some(1),
          miss = None,
          tools.runtime,
          tools.compiler,
          tools.bridge,
          CacheNote.Vacant,
        )
      )

  private def product(classes: Path): IO[IoFailure, Chunk[Byte]] =
    val path = classes.resolve("Example.class")
    disk(path, IoFault.Read)(Chunk.fromArray(Files.readAllBytes(path)))

  private def classBytes(source: String): Chunk[Byte] =
    import Opcodes.*
    val writer = new ClassWriter(0)
    writer.visit(V17, ACC_PUBLIC | ACC_SUPER, "Example", null, "java/lang/Object", Array.empty[String])
    writer.visitSource(source, null)
    writer.visitEnd()
    Chunk.fromArray(writer.toByteArray)

  private def disk[A](path: Path, fault: IoFault)(run: => A): IO[IoFailure, A] =
    ZIO.attemptBlocking(run).mapError(IoFailure.causedBy(path, fault))
end CompileCacheSpec
