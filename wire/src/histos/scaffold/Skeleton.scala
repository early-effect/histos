package histos.scaffold

import histos.jdk.Sha256
import histos.workspace.{IoFailure, IoFault, ManagedRoots}
import histos.workspace.ManagedRoots.Origin
import histos.ProjectName

import java.nio.file.{Files, Path}

import zio.{IO, ZIO}

enum SkeletonError:
  case Name(raw: String)
  case Exists(path: Path)
  case NotEmpty(path: Path)
  case Version
  case Io(failure: IoFailure)

  /** A full scaffold needs the rendering ship's shim digest. */
  case Shim

  def message: String = this match
    case Name(raw)      => s"'$raw' is not a project name"
    case Exists(path)   => s"refusing to overwrite $path"
    case NotEmpty(path) => s"$path is not an empty directory"
    case Version        => "histos version is unknown"
    case Io(failure)    => failure.message
    case Shim           => "the rendering ship has no shim digest"
end SkeletonError

/** The one-module project `histos new` and `histos init` write. The pin is the toolchain that wrote it. `scalaVersion`
  * and `zioVersion` are the versions this repository builds with.
  */
object Skeleton:
  val scalaVersion: String = "3.10.1"
  val zioVersion: String   = "2.1.27"

  val ignoreLines: List[String] = List(".histos/", "out/", ".bsp/")

  def create(
      parent: Path,
      raw: String,
      version: String,
      kind: ScaffoldKind = ScaffoldKind.Full,
      shim: Option[Sha256] = None,
      plugin: Boolean = false,
  ): IO[SkeletonError, Path] =
    for
      name <- ZIO.fromEither(ProjectName.from(raw)).mapError(_ => SkeletonError.Name(raw))
      dir = parent.resolve(name.value)
      _ <- empty(dir)
      _ <- write(dir, packageName(name.value), version, kind, None, shim, plugin)
    yield dir

  def init(
      dir: Path,
      version: String,
      kind: ScaffoldKind = ScaffoldKind.Full,
      draft: Option[String] = None,
      shim: Option[Sha256] = None,
  ): IO[SkeletonError, Path] =
    val raw = Option(dir.getFileName).fold("")(_.toString)
    for
      name <- ZIO.fromEither(ProjectName.from(raw)).mapError(_ => SkeletonError.Name(raw))
      _    <- absent(dir)
      _    <- write(dir, packageName(name.value), version, kind, draft, shim)
    yield dir

  def versionOf(raw: Option[String]): Either[SkeletonError, String] =
    raw.map(_.trim).filter(_.nonEmpty) match
      case Some(s"histos $version") if version.nonEmpty   => Right(version)
      case Some(version) if !version.startsWith("histos") => Right(version)
      case _                                              => Left(SkeletonError.Version)

  private def packageName(name: String): String =
    val stripped = name.replace("-", "")
    if stripped.nonEmpty then stripped else name

  private def empty(dir: Path): IO[SkeletonError, Unit] =
    for
      directory <- ManagedRoots.directoryIO(Origin.Scaffold, dir).mapError(SkeletonError.Io(_))
      entry     <- directory.stat.mapError(SkeletonError.Io(_))
      _         <- entry match
        case None                                        => ZIO.unit
        case Some(found) if found.attributes.isDirectory =>
          directory.list
            .mapError(SkeletonError.Io(_))
            .flatMap: children =>
              ZIO.whenDiscard(children.nonEmpty)(ZIO.fail(SkeletonError.NotEmpty(dir)))
        case Some(_) => ZIO.fail(SkeletonError.NotEmpty(dir))
      _ <- absent(dir)
    yield ()

  private def absent(dir: Path): IO[SkeletonError, Unit] =
    ZIO
      .foreachDiscard(List(dir.resolve("histos.scala"), dir.resolve("build.properties"))): path =>
        ZIO.attemptBlocking(Files.exists(path)).mapError(_ => SkeletonError.Io(IoFailure(path, IoFault.Stat))).flatMap {
          exists =>
            if exists then ZIO.fail(SkeletonError.Exists(path)) else ZIO.unit
        }

  private def write(
      dir: Path,
      pkg: String,
      version: String,
      kind: ScaffoldKind,
      draft: Option[String],
      shim: Option[Sha256],
      plugin: Boolean = false,
  ): IO[SkeletonError, Unit] =
    val sources = draft match
      case Some(text) =>
        List(
          dir.resolve("build.properties") -> s"histos.version=$version\n",
          dir.resolve("histos.scala")     -> text,
        )
      case None if plugin =>
        List(
          dir.resolve("build.properties")                             -> s"histos.version=$version\n",
          dir.resolve("histos.plugins.scala")                         -> pluginCatalog(pkg),
          dir.resolve("histos.scala")                                 -> pluginBuild(pkg),
          dir.resolve(s"plugin/src/main/scala/$pkg/EchoPlugin.scala") -> pluginSource(pkg),
          dir.resolve(s"app/src/main/scala/$pkg/Main.scala")          -> mainSource(pkg),
          dir.resolve(s"app/src/test/scala/$pkg/MainSpec.scala")      -> specSource(pkg),
        )
      case None =>
        List(
          dir.resolve("build.properties")                        -> s"histos.version=$version\n",
          dir.resolve("histos.scala")                            -> buildFile(pkg),
          dir.resolve(s"app/src/main/scala/$pkg/Main.scala")     -> mainSource(pkg),
          dir.resolve(s"app/src/test/scala/$pkg/MainSpec.scala") -> specSource(pkg),
        )
    ZIO.foreachDiscard(sources): (path, text) =>
      writeString(path, text) *>
        ZIO.whenDiscard(kind == ScaffoldKind.Full)(gitignore(dir) *> script(dir, shim))

  private def gitignore(dir: Path): IO[SkeletonError, Unit] =
    val path = dir.resolve(".gitignore")
    readIfPresent(path).flatMap {
      case None =>
        writeString(path, ignoreLines.mkString("", "\n", "\n"))
      case Some(text) =>
        val have    = text.linesIterator.map(_.trim).toSet
        val missing = ignoreLines.filterNot(have.contains)
        if missing.isEmpty then ZIO.unit
        else
          val gap    = if text.endsWith("\n") || text.isEmpty then "" else "\n"
          val suffix = gap + missing.mkString("", "\n", "\n")
          writeString(path, text + suffix)
    }

  private def script(dir: Path, shim: Option[Sha256]): IO[SkeletonError, Unit] =
    shim match
      case None      => ZIO.fail(SkeletonError.Shim)
      case Some(sha) =>
        val path = dir.resolve("histos")
        ZIO.attemptBlocking(Files.exists(path)).mapError(_ => SkeletonError.Io(IoFailure(path, IoFault.Stat))).flatMap {
          exists =>
            if exists then ZIO.unit
            else
              writeString(path, Wrapper.posix(sha)) *>
                ZIO
                  .attemptBlocking(path.toFile.setExecutable(true))
                  .mapError(_ => SkeletonError.Io(IoFailure(path, IoFault.Write)))
                  .unit
        }

  private def buildFile(pkg: String): String =
    s"""import histos.*
       |
       |object build extends HistosBuild:
       |  def graph =
       |    val app = module("app", Jvm)(scala"$scalaVersion")
       |      .libraryDependencies(dep"dev.zio::zio:$zioVersion")
       |      .testDependencies(
       |        dep"dev.zio::zio-test:$zioVersion",
       |        dep"dev.zio::zio-test-sbt:$zioVersion",
       |      )
       |      .main(MainClass("$pkg.Main"))
       |    Projects(app)
       |""".stripMargin

  private def mainSource(pkg: String): String =
    s"""package $pkg
       |
       |import zio.*
       |
       |object Main extends ZIOAppDefault:
       |  val hello: String = "hello"
       |
       |  def run = Console.printLine(hello)
       |""".stripMargin

  private def pluginCatalog(pkg: String): String =
    s"""import histos.*
       |import histos.plugin.*
       |
       |object plugins extends HistosPlugins:
       |  val plugin = module("plugin", Jvm)(scala"$scalaVersion")
       |    .libraryDependencies(dep"dev.zio::zio:$zioVersion")
       |    .pluginLibrary
       |  def sources = PluginCatalog(PluginSources.module(plugin))
       |""".stripMargin

  private def pluginBuild(pkg: String): String =
    s"""import $pkg.EchoPlugin
       |import histos.*
       |import histos.plugin.*
       |import zio.*
       |
       |object build extends HistosBuild:
       |  def graph =
       |    val plugin = module("plugin", Jvm)(scala"$scalaVersion")
       |      .libraryDependencies(dep"dev.zio::zio:$zioVersion")
       |      .pluginLibrary
       |    val app = module("app", Jvm)(scala"$scalaVersion")
       |      .libraryDependencies(dep"dev.zio::zio:$zioVersion")
       |      .testDependencies(
       |        dep"dev.zio::zio-test:$zioVersion",
       |        dep"dev.zio::zio-test-sbt:$zioVersion",
       |      )
       |      .main(MainClass("$pkg.Main"))
       |    Projects(plugin, app)
       |
       |  override def services =
       |    BuildServices.default.plugin[EchoPlugin](ZLayer.succeed(EchoPlugin()))
       |""".stripMargin

  private def pluginSource(pkg: String): String =
    s"""package $pkg
       |
       |import histos.plugin.*
       |
       |import zio.{Scope, ZIO}
       |
       |final case class EchoPlugin() extends HistosPlugin:
       |  val id: PluginId = PluginId("$pkg.echo")
       |  def contribute: Contribution =
       |    Contribution(
       |      List(DeclaredTask(TaskName("ping"), Seal.Hermetic, Set.empty, Nil, Nil, Nil)),
       |      Nil,
       |      Nil,
       |    )
       |  def run(request: RunRequest): ZIO[Scope & PluginScopes, PluginRunError, PluginOutput] =
       |    ZIO.succeed(PluginOutput("pong", Nil))
       |""".stripMargin

  private def writeString(path: Path, text: String): IO[SkeletonError, Unit] =
    ZIO
      .attemptBlocking:
        Option(path.getParent).foreach(parent => Files.createDirectories(parent))
        Files.writeString(path, text)
      .mapError(_ => SkeletonError.Io(IoFailure(path, IoFault.Write)))
      .unit

  private def readIfPresent(path: Path): IO[SkeletonError, Option[String]] =
    ZIO
      .attemptBlocking:
        if Files.isRegularFile(path) then Some(Files.readString(path)) else None
      .mapError(_ => SkeletonError.Io(IoFailure(path, IoFault.Read)))

  private def specSource(pkg: String): String =
    s"""package $pkg
       |
       |import zio.test.*
       |
       |object MainSpec extends ZIOSpecDefault:
       |  def spec = suite("Main")(
       |    test("hello")(assertTrue(Main.hello == "hello"))
       |  )
       |""".stripMargin
end Skeleton
