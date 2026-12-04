package histos.build

import histos.{HandoffBackend, OciImageDigest, ProjectProduct, TaskHandoff, TaskTransfer}
import histos.jdk.{Sha256, Sha256Digest}
import histos.workspace.{IoFailure, IoFault, ManagedRoots, Workspace}
import histos.zinc.{ApiDigest, CellCapture, CompiledCell, GraphCompile}

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path}
import java.security.MessageDigest

import scala.jdk.CollectionConverters.*

import zio.{Chunk, IO, Scope, ZIO, ZLayer}
import zio.json.*

private[histos] enum HandoffError:
  case Io(failure: IoFailure)
  case Invalid(message: String)

  def detail: String = this match
    case Io(failure)      => failure.message
    case Invalid(message) => message
end HandoffError

private[histos] enum HandoffValue:
  case Receipt
  case Classes(product: StageProduct)
  case Image(digest: OciImageDigest)

private[histos] trait HandoffStore:
  def stage(transfer: TaskTransfer, repo: Path, product: HandoffValue): IO[HandoffError, Sha256]
  def open(transfer: TaskTransfer, repo: Path, expected: Sha256): ZIO[Scope, HandoffError, HandoffValue]

private[histos] object HandoffStore:
  def backend(transfer: TaskTransfer): HandoffBackend = (transfer.handoff, transfer.producer.product) match
    case (TaskHandoff.Product, Some(ProjectProduct.Classes(store)))     => store
    case (TaskHandoff.Product, Some(ProjectProduct.OciImage(_, store))) => store
    case _                                                              => HandoffBackend.ActionsArtifacts

  def layer(store: HandoffBackend): ZLayer[Any, HandoffError, HandoffStore] = store match
    case HandoffBackend.ActionsArtifacts => ActionsArtifacts.live
    case HandoffBackend.OciRegistry      => ZLayer.fail(HandoffError.Invalid("OCI registry handoffs are not available"))

  def exported(transfer: TaskTransfer): String     = s".histos/task-exports/${transfer.token}"
  def downloaded(transfer: TaskTransfer): String   = s".histos/task-imports/${transfer.token}"
  def digestConfig(transfer: TaskTransfer): String = s"HISTOS_HANDOFF_SHA_${transfer.index}"
end HandoffStore

private[histos] object ActionsArtifacts:
  val live: ZLayer[Any, Nothing, HandoffStore] = ZLayer.succeed(Live)

  private val ManifestName        = "manifest.json"
  private val Schema              = 1
  private val Payload             = "payload"
  private val IncrementalAnalysis = "inc.zip"

  private final case class Entry(path: String, sha256: String) derives JsonCodec
  private final case class Manifest(schema: Int, producer: String, product: String, files: List[Entry])
      derives JsonCodec

  private enum Expected:
    case Receipt
    case Classes(stage: histos.CompilationStage)

    def identity: String = this match
      case Receipt        => "receipt"
      case Classes(stage) =>
        s"classes/${stage.cell.module.value}/${stage.cell.version.value}/${stage.cell.platform.token}"

    def locations(root: Path): Option[(Path, Path)] = this match
      case Receipt        => None
      case Classes(stage) =>
        val cell    = stage.cell
        val classes = GraphCompile.classesDir(root.resolve(Payload), cell.module, cell.version, cell.platform)
        GraphCompile.analysisDirOf(classes).map(classes -> _)
  end Expected

  private def expect(transfer: TaskTransfer): IO[HandoffError, Expected] = transfer.handoff match
    case TaskHandoff.Receipt => ZIO.succeed(Expected.Receipt)
    case TaskHandoff.Product =>
      ZIO
        .fromOption(ProjectTaskBuild.compileOf(transfer.producer))
        .orElseFail(HandoffError.Invalid(s"${transfer.producer.id.value} has no class product"))
        .map(Expected.Classes(_))

  private object Live extends HandoffStore:
    def stage(transfer: TaskTransfer, repo: Path, product: HandoffValue): IO[HandoffError, Sha256] =
      val root = repo.resolve(HandoffStore.exported(transfer))
      for
        wanted <- expect(transfer)
        _      <- confined(repo, root)
        _      <- Workspace.recreate(root).mapError(HandoffError.Io(_))
        hash   <- io(root, IoFault.Write):
          (wanted, product) match
            case (Expected.Receipt, HandoffValue.Receipt)                                       => ()
            case (Expected.Classes(stage), HandoffValue.Classes(value)) if value.stage == stage =>
              val (classes, analysis) = wanted.locations(root).getOrElse(refuse("invalid class product layout"))
              for case (path, false) <- contents(value.classes) do
                copy(path, classes.resolve(value.classes.relativize(path)))
              copy(value.analysis.resolve(ApiDigest.fileName), analysis.resolve(ApiDigest.fileName))
              val zinc = value.analysis.resolve(IncrementalAnalysis)
              if Files.exists(zinc, LinkOption.NOFOLLOW_LINKS) then copy(zinc, analysis.resolve(IncrementalAnalysis))
              else if value.api != ApiDigest.empty then refuse("nonempty class product has no Zinc analysis")
            case _ => refuse(s"wrong or missing product from ${transfer.producer.id.value}")
          val files = inventory(root)
          checkLayout(root, wanted, files)
          val bytes = Manifest(Schema, transfer.producer.id.value, wanted.identity, files).toJson.getBytes(UTF_8)
          val _     = Files.write(root.resolve(ManifestName), bytes)
          Sha256Digest.of(Chunk.fromArray(bytes))
      yield hash

    def open(transfer: TaskTransfer, repo: Path, expected: Sha256): ZIO[Scope, HandoffError, HandoffValue] =
      val downloaded = repo.resolve(HandoffStore.downloaded(transfer))
      for
        wanted <- expect(transfer)
        _      <- confined(repo, downloaded)
        lease  <- Workspace.work("histos-handoff-").mapError(HandoffError.Io(_))
        _      <- io(downloaded, IoFault.Read):
          val entries = contents(downloaded)
          val files   = entries.collect { case (path, false) => path }
          if entries.exists { case (path, directory) => directory && !files.exists(_.startsWith(path)) } then
            refuse("handoff contains unexpected empty directories")
          files.foreach(path => copy(path, lease.resolve(downloaded.relativize(path))))
          val manifest = lease.resolve(ManifestName)
          val bytes    =
            scala.util.Using.resource(Files.newInputStream(manifest, LinkOption.NOFOLLOW_LINKS))(_.readAllBytes())
          if Sha256Digest.of(Chunk.fromArray(bytes)) != expected then refuse("handoff manifest digest mismatch")
          val body = new String(bytes, UTF_8).fromJson[Manifest].fold(refuse, identity)
          if body.schema != Schema || body.producer != transfer.producer.id.value || body.product != wanted.identity
          then refuse("handoff manifest schema or product identity mismatch")
          val actual = inventory(lease)
          if body.files != actual then refuse("handoff files are missing, unexpected, or do not match their digests")
          checkLayout(lease, wanted, actual)
        value <- wanted match
          case Expected.Receipt        => ZIO.succeed(HandoffValue.Receipt)
          case Expected.Classes(stage) =>
            for
              paths <- ZIO
                .fromOption(wanted.locations(lease))
                .orElseFail(HandoffError.Invalid("invalid class product layout"))
              (classes, analysis) = paths
              _   <- Workspace.createDirectories(classes).mapError(HandoffError.Io(_))
              api <- ZIO.fromEither(ApiDigest.read(analysis)).mapError(error => HandoffError.Invalid(error.message))
              _   <- ZIO
                .fail(HandoffError.Invalid("nonempty class product has no Zinc analysis"))
                .whenZIO(
                  io(analysis, IoFault.Stat)(
                    api != ApiDigest.empty && Files.notExists(analysis.resolve(IncrementalAnalysis))
                  )
                )
              implementation <- CellCapture
                .implementation(classes)
                .mapError(error => HandoffError.Invalid(error.message))
              cell     = stage.cell
              compiled = CompiledCell(cell.module, cell.version, cell.platform, classes, 0, None, false, None, None)
            yield HandoffValue.Classes(StageProduct(stage, compiled, analysis, api, implementation, List(classes)))
      yield value
  end Live

  private def confined(repo: Path, path: Path): IO[HandoffError, Unit] =
    (for
      grants <- ManagedRoots.project(repo, Set.empty, Set(path))
      dir    <- ZIO.fromEither(grants.at(path))
      _      <- dir.stat
    yield ()).mapError(HandoffError.Io(_))

  private def checkLayout(root: Path, wanted: Expected, files: List[Entry]): Unit = wanted.locations(root) match
    case None                      => if files.nonEmpty then refuse("a completion receipt cannot contain files")
    case Some((classes, analysis)) =>
      val prefix = relative(root, classes) + "/"
      val api    = relative(root, analysis.resolve(ApiDigest.fileName))
      val zinc   = relative(root, analysis.resolve(IncrementalAnalysis))
      if !files.exists(_.path == api) || files.exists(file =>
          file.path != api && file.path != zinc && !file.path.startsWith(prefix)
        )
      then refuse("handoff contains unexpected paths or no API digest")

  private def contents(root: Path): List[(Path, Boolean)] =
    val managed =
      ManagedRoots.directory(ManagedRoots.Origin.BuildProducts, root).fold(error => refuse(error.message), identity)
    val entries = managed.walkEntries().fold(error => refuse(error.message), identity)
    if entries.headOption.forall(!_.attributes.isDirectory) then refuse(s"missing handoff directory: $root")
    entries.map: entry =>
      if !entry.attributes.isDirectory && !entry.attributes.isRegularFile then
        refuse(s"unsupported handoff entry: ${entry.path}")
      val path = entry.path
      if path != root then
        val _ = histos.plugin.ArtifactPath.from(relative(root, path)).fold(error => refuse(error.message), identity)
      (path, entry.attributes.isDirectory)

  private def inventory(root: Path): List[Entry] =
    contents(root)
      .collect {
        case (file, false) if file != root.resolve(ManifestName) =>
          Entry(relative(root, file), digest(file))
      }
      .sortBy(_.path)

  private def relative(root: Path, path: Path): String = root.relativize(path).iterator.asScala.mkString("/")

  private def copy(from: Path, to: Path): Unit =
    if !Files.isRegularFile(from, LinkOption.NOFOLLOW_LINKS) then refuse(s"missing regular handoff file: $from")
    val _ = Files.createDirectories(to.getParent)
    val _ = Files.copy(from, to, LinkOption.NOFOLLOW_LINKS)

  private def digest(file: Path): String =
    val sha = MessageDigest.getInstance("SHA-256")
    scala.util.Using.resource(Files.newInputStream(file, LinkOption.NOFOLLOW_LINKS)): in =>
      val buffer = new Array[Byte](65536)
      var count  = in.read(buffer)
      while count >= 0 do
        sha.update(buffer, 0, count)
        count = in.read(buffer)
    java.util.HexFormat.of().formatHex(sha.digest())

  private def refuse(reason: String): Nothing = throw new IOException(reason)

  private def io[A](path: Path, fault: IoFault)(run: => A): IO[HandoffError, A] =
    ZIO.attemptBlocking(run).mapError(error => HandoffError.Io(IoFailure.causedBy(path, fault)(error)))
end ActionsArtifacts
