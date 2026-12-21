package histos.scaffold

import histos.jdk.Sha256
import histos.workspace.ManagedRoots
import histos.ProjectName

import java.nio.file.{Files, Path}
import java.security.MessageDigest

import scala.jdk.CollectionConverters.*

import zio.{IO, ZIO}

/** `histos new` and `histos init` on a process that does not load the graph. Full writes the wrapper. */
object Fresh:
  final case class Report(dir: Path, out: String)

  def create(parent: Path, args: List[String], version: Option[String]): IO[String, Report] =
    parsedNew(args).flatMap: request =>
      pin(version).flatMap: text =>
        shim(request.kind).flatMap: sha =>
          Skeleton
            .create(parent, request.name, text, request.kind, sha, request.plugin)
            .mapError(_.message)
            .map(dir => Report(dir, s"${dir.toAbsolutePath.normalize}\nhistos test"))

  def init(dir: Path, args: List[String], version: Option[String]): IO[String, Report] =
    parsedInit(args).flatMap: request =>
      pin(version).flatMap: text =>
        draft(dir, request.source).flatMap: body =>
          shim(request.kind).flatMap: sha =>
            Skeleton
              .init(dir, text, request.kind, body, sha)
              .mapError(_.message)
              .map(written => Report(written, s"${written.toAbsolutePath.normalize}\nhistos test"))

  private final case class NewAsk(name: String, kind: ScaffoldKind, plugin: Boolean)
  private final case class InitAsk(kind: ScaffoldKind, source: Option[ImportSource])

  private def parsedNew(args: List[String]): IO[String, NewAsk] =
    flags(args, plugin = true).flatMap: (kind, _, _, plugin, rest) =>
      rest match
        case name :: Nil =>
          ZIO.fromEither(ProjectName.from(name).left.map(_.message)).as(NewAsk(name, kind, plugin))
        case Nil => ZIO.fail("new needs a project name")
        case _   => ZIO.fail("new takes one project name")

  private def parsedInit(args: List[String]): IO[String, InitAsk] =
    flags(args, plugin = false).flatMap: (kind, source, _, _, rest) =>
      if rest.nonEmpty then ZIO.fail("init takes no project name")
      else ZIO.succeed(InitAsk(kind, source))

  private def flags(
      args: List[String],
      plugin: Boolean,
  ): IO[String, (ScaffoldKind, Option[ImportSource], Option[String], Boolean, List[String])] =
    def loop(
        rest: List[String],
        bare: Boolean,
        from: Option[String],
        branch: Option[String],
        wantsPlugin: Boolean,
        kept: List[String],
    ): IO[String, (ScaffoldKind, Option[ImportSource], Option[String], Boolean, List[String])] =
      rest match
        case Nil =>
          val source = from match
            case None      => Right(None)
            case Some(raw) => ImportSource.from(raw).toRight("init --from is sbt or zipx").map(Some(_))
          ZIO
            .fromEither(source)
            .map: imported =>
              val kind = if bare then ScaffoldKind.Bare else ScaffoldKind.Full
              (kind, imported, branch, wantsPlugin, kept.reverse)
        case "--bare" :: tail                  => loop(tail, bare = true, from, branch, wantsPlugin, kept)
        case "--yes" :: tail                   => loop(tail, bare, from, branch, wantsPlugin, kept)
        case "--plugin" :: tail if plugin      => loop(tail, bare, from, branch, wantsPlugin = true, kept)
        case "--plugin" :: _                   => ZIO.fail("only new takes --plugin")
        case "--branch" :: Nil                 => ZIO.fail("--branch needs a name")
        case "--branch" :: value :: tail       => loop(tail, bare, from, Some(value), wantsPlugin, kept)
        case "--from" :: Nil                   => ZIO.fail("--from needs sbt or zipx")
        case "--from" :: value :: tail         => loop(tail, bare, Some(value), branch, wantsPlugin, kept)
        case flag :: _ if flag.startsWith("-") => ZIO.fail(s"'$flag' is not a flag this command takes")
        case token :: tail                     => loop(tail, bare, from, branch, wantsPlugin, token :: kept)
    loop(args, bare = false, None, None, wantsPlugin = false, Nil)

  private def pin(version: Option[String]): IO[String, String] =
    ZIO.fromEither(Skeleton.versionOf(version).left.map(_.message))

  private def shim(kind: ScaffoldKind): IO[String, Option[Sha256]] =
    kind match
      case ScaffoldKind.Bare => ZIO.succeed(None)
      case ScaffoldKind.Full =>
        installed.flatMap:
          case Some(sha) => ZIO.succeed(Some(sha))
          case None      => ZIO.fail(SkeletonError.Shim.message)

  private def installed: IO[String, Option[Sha256]] =
    ZIO
      .attemptBlocking {
        val home = Option(System.getenv("HISTOS_HOME")).filter(_.nonEmpty).map(Path.of(_)).getOrElse {
          Path.of(Option(System.getProperty("user.home")).getOrElse("")).resolve(".histos")
        }
        val shim = home.resolve("bin").resolve("histos")
        if !Files.isRegularFile(shim) then None
        else
          val digest = MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(shim))
          Some(Sha256.fromDigest(digest))
      }
      .mapError(_ => SkeletonError.Shim.message)

  private def draft(dir: Path, source: Option[ImportSource]): IO[String, Option[String]] =
    source match
      case None                   => ZIO.succeed(None)
      case Some(ImportSource.Sbt) =>
        read(dir.resolve("build.sbt"), "no build.sbt").flatMap: build =>
          readOptional(dir.resolve("project").resolve("plugins.sbt")).map: plugins =>
            Some(ImportDraft.sbt(build, plugins, directoryName(dir)))
      case Some(ImportSource.Zipx) =>
        read(dir.resolve("project").resolve("ZipxVersions.scala"), "no project/ZipxVersions.scala").flatMap: versions =>
          modulesOf(dir).map(names => Some(ImportDraft.zipx(versions, names, directoryName(dir))))

  private def directoryName(dir: Path): String =
    val raw = Option(dir.getFileName).fold("app")(_.toString)
    if ProjectName.from(raw).isRight then raw else "app"

  private def modulesOf(dir: Path): IO[String, List[String]] =
    ZIO
      .attemptBlocking:
        if !Files.isDirectory(dir) then Nil
        else
          val children = ManagedRoots.listDirectory(ManagedRoots.Origin.Scaffold, dir)
          try
            val names = children.iterator.asScala.toList.flatMap: child =>
              val name = child.getFileName.toString
              Option.when(
                Files.isDirectory(child) && !name.startsWith(".") && name != "project" && name != "target" &&
                  ProjectName.from(name).isRight && Files.isDirectory(child.resolve("src"))
              )(name)
            if names.nonEmpty then names.sorted
            else if Files.isDirectory(dir.resolve("src")) then List(directoryName(dir))
            else Nil
          finally children.close()
      .mapError(_ => s"could not read $dir")

  private def read(path: Path, missing: String): IO[String, String] =
    ZIO
      .attemptBlocking:
        if Files.isRegularFile(path) then Right(Files.readString(path)) else Left(missing)
      .mapError(_ => s"could not read $path")
      .flatMap(ZIO.fromEither)

  private def readOptional(path: Path): IO[String, String] =
    ZIO
      .attemptBlocking:
        if Files.isRegularFile(path) then Files.readString(path) else ""
      .mapError(_ => s"could not read $path")
end Fresh
