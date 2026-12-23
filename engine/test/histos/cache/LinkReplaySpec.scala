package histos.cache

import histos.{JsModuleKind, JsOptimize, JsVersion, ScalaVersion}
import histos.jdk.{Sha256, Sha256Digest}
import histos.js.JsKey
import histos.native.{ClangTarget, ClangVersion, NativeError, NativeKey, NativeLink}
import histos.pack.MainClass
import histos.suite.HistosSpec
import histos.workspace.{IoFailure, IoFault, Workspace}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}

import zio.{Chunk, IO, ZIO}
import zio.test.*

object LinkReplaySpec extends HistosSpec:
  private val version = ScalaVersion("3.10.1")
  private val main    = MainClass.trusted(histos.MainClass("example.Main").value)

  def spec =
    val cache = suite("link products")(
      test(
        "a changed NIR body misses and each native link key replays its own executable into the same work directory"
      ) {
        ZIO.scoped:
          for
            root  <- Workspace.work("histos-link-unit")
            clang <- ZIO.fromEither(ClangVersion.from("21.1.8"))
            classes  = root.resolve("classes")
            nir      = classes.resolve("Helper.nir")
            binary   = root.resolve("cold/launcher")
            work     = root.resolve("warm")
            restored = work.resolve("linked/launcher")
            store    = ContentStore.in(root.resolve("store"))
            _           <- Workspace.writeString(nir, "helper body one")
            first       <- nativeKey(clang, classes)
            _           <- emit(binary, "linked product one")
            _           <- LinkReplay.save(store, first, binary)
            hit         <- LinkReplay.load(store, first, work)
            warm        <- Workspace.readString(restored)
            _           <- Workspace.writeString(nir, "helper body two")
            changed     <- nativeKey(clang, classes)
            miss        <- LinkReplay.load(store, changed, work)
            _           <- emit(binary, "linked product two")
            _           <- LinkReplay.save(store, changed, binary)
            changedHit  <- LinkReplay.load(store, changed, work)
            updated     <- Workspace.readString(restored)
            originalHit <- LinkReplay.load(store, first, work)
            original    <- Workspace.readString(restored)
            executable  <- ZIO
              .attemptBlocking(Files.isExecutable(restored))
              .mapError(IoFailure.causedBy(restored, IoFault.Stat))
          yield assertTrue(
            hit.contains(restored),
            warm == "linked product one",
            changed != first,
            miss.isEmpty,
            changedHit.contains(restored),
            updated == "linked product two",
            originalHit.contains(restored),
            original == "linked product one",
            executable,
          )
      },
      test("Scala.js identity distinguishes classpath order, tool content, optimization, and argument boundaries") {
        val first  = digest("first classpath entry")
        val second = digest("second classpath entry")
        val base   = jsKey(List(first, second), digest("tool"), JsOptimize.Fast, List("a\nb"))
        assertTrue(
          base != jsKey(List(second, first), digest("tool"), JsOptimize.Fast, List("a\nb")),
          base != jsKey(List(first, second), digest("edited tool"), JsOptimize.Fast, List("a\nb")),
          base != jsKey(List(first, second), digest("tool"), JsOptimize.Full, List("a\nb")),
          base != jsKey(List(first, second), digest("tool"), JsOptimize.Fast, List("a", "b")),
        )
      },
    )
    cache @@ TestAspect.tag("unit")

  private def nativeKey(clang: ClangVersion, classes: Path): IO[NativeError, Sha256] =
    NativeLink
      .inputDigests(List(classes))
      .map: products =>
        NativeKey.of(version, clang, ClangTarget("x86_64-unknown-linux-gnu"), main, products, Nil, optimize = false)

  private def jsKey(classpath: List[Sha256], tool: Sha256, mode: JsOptimize, arguments: List[String]): Sha256 =
    JsKey.of(
      version,
      JsVersion("1.23.0"),
      JsModuleKind.NoModule,
      main,
      Nil,
      arguments = arguments,
      optimize = mode,
      classpath = classpath,
      tools = List(tool),
    )

  private def digest(text: String): Sha256 =
    Sha256Digest.of(Chunk.fromArray(text.getBytes(UTF_8)))

  private def emit(binary: Path, body: String): IO[IoFailure, Unit] =
    Workspace.writeString(binary, body) *>
      ZIO
        .attemptBlocking(Files.setPosixFilePermissions(binary, PosixFilePermissions.fromString("rwx------")))
        .mapError(IoFailure.causedBy(binary, IoFault.Write))
        .unit
end LinkReplaySpec
