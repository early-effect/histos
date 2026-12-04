package histos.workflow

import histos.plugin.{ActionName, ActionPin, RepoPath}
import histos.supply.SupplyFault
import histos.version.CommitSha
import histos.workspace.{IoFailure, IoFault, ManagedRoots}
import histos.workspace.ManagedRoots.{Entry, ManagedPath}
import histos.ProjectGraph

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import zio.{IO, ZIO}

/** Offline scan of every workflow and composite action. Local `./` and `docker://...@sha256:` are allowed. */
object PinScan:
  def check(repo: Path, graph: ProjectGraph): IO[CiError, Unit] =
    faults(repo, graph)
      .mapError(CiError.Io(_))
      .flatMap:
        case Nil   => ZIO.unit
        case found => ZIO.fail(CiError.Pins(report(found)))

  def faults(repo: Path, graph: ProjectGraph): IO[IoFailure, List[SupplyFault]] =
    val pins = ActionPins.catalog(graph.supply.extraActions)
    files(repo).flatMap(paths => ZIO.foreach(paths)(file => scan(repo, file, pins))).map(_.flatten)

  def report(faults: List[SupplyFault]): String =
    val body  = faults.map(fault => s"workflow: ${fault.message}")
    val count = faults.length
    val noun  = if count == 1 then "1 pin fault" else s"$count pin faults"
    (body :+ s"$noun. Fix with './histos workflow --update' or add the action to SupplyChain.extraActions.")
      .mkString("\n")

  private[histos] def files(repo: Path): IO[IoFailure, List[Path]] =
    val workflows = repo.resolve(".github").resolve("workflows")
    val actions   = repo.resolve(".github").resolve("actions")
    for
      managed <- ManagedRoots.project(repo, Set.empty, Set(workflows, actions))
      yml     <- under(managed, workflows, _.list)(_.endsWith(".yml"))
      nested  <- under(managed, actions, _.walk())(_ == "action.yml")
    yield yml ++ nested

  private def under(managed: ManagedRoots, dir: Path, open: ManagedPath => IO[IoFailure, List[Entry]])(
      keep: String => Boolean
  ): IO[IoFailure, List[Path]] =
    for
      directory <- ZIO.fromEither(managed.at(dir))
      present   <- directory.stat
      entries   <- if present.exists(_.attributes.isDirectory) then open(directory) else ZIO.succeed(Nil)
    yield entries
      .collect {
        case entry if entry.attributes.isRegularFile && keep(entry.path.getFileName.toString) =>
          dir.resolve(directory.path.relativize(entry.path))
      }
      .sortBy(_.toString)

  private def scan(repo: Path, file: Path, catalog: Map[String, ActionPin]): IO[IoFailure, List[SupplyFault]] =
    val relative = repo.relativize(file).toString.replace('\\', '/')
    val path     = RepoPath.from(relative).fold(_ => RepoPath.trusted(relative), identity)
    ZIO
      .attemptBlocking(Files.readAllLines(file).asScala.toList)
      .mapError(_ => IoFailure(file, IoFault.Read))
      .map(_.zipWithIndex.flatMap: (text, index) =>
        useOf(text).flatMap((ref, tag) => fault(path, index + 1, ref, tag, catalog)))

  private def useOf(text: String): Option[(String, Option[String])] =
    val trimmed = text.trim
    val marker  = "uses:"
    val at      = trimmed.indexOf(marker)
    if at < 0 then None
    else
      val rest = trimmed.drop(at + marker.length).trim
      val ref  = rest.takeWhile(char => !char.isWhitespace)
      if ref.isEmpty then None
      else
        val after = rest.drop(ref.length).trim
        val tag   =
          if after.startsWith("#") then
            val body = after.drop(1).trim
            if body.isEmpty then None else Some(body.takeWhile(char => !char.isWhitespace))
          else None
        Some((ref, tag))

  private def fault(
      file: RepoPath,
      line: Int,
      ref: String,
      tag: Option[String],
      catalog: Map[String, ActionPin],
  ): Option[SupplyFault] =
    if ref.startsWith("./") then None
    else if ref.startsWith("docker://") && ref.contains("@sha256:") then None
    else
      val hash = ref.indexOf('@')
      if hash < 0 then Some(SupplyFault.UnpinnedUses(file, line, ref))
      else
        val name = ref.take(hash)
        val pin  = ref.drop(hash + 1)
        if !sha(pin) then Some(SupplyFault.UnpinnedUses(file, line, ref))
        else
          val action = ActionName.from(name).fold(_ => ActionName.trusted(name), identity)
          tag match
            case None      => Some(SupplyFault.PinWithoutTag(file, line, action))
            case Some(tag) => mismatch(file, line, action, pin, tag, catalog)

  private def mismatch(
      file: RepoPath,
      line: Int,
      action: ActionName,
      pin: String,
      tag: String,
      catalog: Map[String, ActionPin],
  ): Option[SupplyFault] =
    ActionPins.lookup(catalog, action.value) match
      case None           => None
      case Some(expected) =>
        val found = ActionPin(CommitSha.trusted(pin), tag)
        if found == expected then None else Some(SupplyFault.PinMismatch(file, line, action, found, expected))

  private def sha(raw: String): Boolean =
    raw.length == 40 && raw.forall(char => char.isDigit || (char >= 'a' && char <= 'f'))
end PinScan
