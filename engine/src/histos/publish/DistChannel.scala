package histos.publish

import histos.plugin.RepoPath
import histos.version.{Revision, ShipName}
import histos.{Module, ProjectGraph, ProjectName}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import zio.{Chunk, IO, ZIO}

/** One snapshot coordinate whose channel file and manifest go on the `dist` release. `asset` names the launcher module.
  * The file is not uploaded.
  */
final case class ChannelPlan(
    ship: ShipName,
    module: ProjectName,
    group: String,
    artifact: String,
    revision: String,
    asset: RepoPath,
    kit: Boolean,
)

/** The shim reads `channel-<version>` from the existing `dist` release for a line pointer. The body is the timestamp
  * Maven stored. The snapshot manifest is `<ship>-SNAPSHOT-manifest.json` and names that timestamp. The link kit is
  * `kit-<sha256>.zip`. A commit coordinate stays on Maven and does not add a dist channel. A ship that names
  * `.toolchain` uploads [[DistLayout.BuiltKit]]. A missing kit is refused before a token. After the upload, names that
  * are not the live set are deleted.
  */
object DistChannel:
  val Tag: String = "dist"

  /** The line pointer `<ship>-SNAPSHOT`. A commit coordinate does not get a dist channel. A ship with two assets is
    * refused when one of those modules published the pointer.
    */
  def plan(graph: ProjectGraph, modules: List[PublishedModule]): Either[LocalPublishError, List[ChannelPlan]] =
    val ships = modules.foldLeft(List.empty[ShipName]): (seen, module) =>
      if seen.contains(module.ship) then seen else seen :+ module.ship
    ships.foldLeft[Either[LocalPublishError, List[ChannelPlan]]](Right(Nil)): (acc, ship) =>
      acc.flatMap: seen =>
        one(graph, ship, modules.filter(_.ship == ship)).map(seen ++ _)

  /** The asset file and the link kit, then GitHub credentials. An empty plan checks neither and does not read `gh` or
    * `origin`.
    */
  def prepare(
      repo: Path,
      env: Map[String, String],
      plans: List[ChannelPlan],
      readToken: zio.UIO[Option[String]] = AssetAccess.ghToken,
      remote: Path => Option[String] = AssetAccess.origin,
  ): zio.IO[LocalPublishError, Map[String, String]] =
    if plans.isEmpty then ZIO.succeed(env)
    else
      ZIO
        .fromEither(assets(repo, plans))
        .flatMap: _ =>
          AssetAccess
            .complete(repo, env, readToken, remote)
            .mapError(error => LocalPublishError.Stock(error.message))

  /** The asset file, the link kit, and the release credentials. An empty plan checks neither. */
  def ready(repo: Path, env: Map[String, String], plans: List[ChannelPlan]): Either[LocalPublishError, Unit] =
    val files = assets(repo, plans)
    files.flatMap: _ =>
      if plans.isEmpty then Right(())
      else
        for
          _ <- AssetAccess.access(env).left.map(error => LocalPublishError.Stock(error.message))
          _ <- AssetAccess.bases(env).left.map(error => LocalPublishError.Stock(error.message))
        yield ()

  /** Replace the timestamped files, then the channel. The receipt line is `group artifact revision unique`. */
  def upload(
      repo: Path,
      env: Map[String, String],
      plans: List[ChannelPlan],
      lines: List[String],
  ): IO[LocalPublishError, List[String]] =
    plans match
      case Nil => ZIO.succeed(Nil)
      case _   =>
        for
          access <- ZIO.fromEither(AssetAccess.access(env).left.map(error => LocalPublishError.Stock(error.message)))
          bases  <- ZIO.fromEither(AssetAccess.bases(env).left.map(error => LocalPublishError.Stock(error.message)))
          noted  <- ZIO.foreach(plans)(plan => send(repo, access, bases, plan, lines))
        yield noted

  /** The link kit, the snapshot manifest, and last the channel body, in upload order. `coordinate` is the line pointer
    * `<ship>-SNAPSHOT`. The kit name is its sha256. The channel goes last so it never names a manifest that is not up
    * yet. `pin.revision` is the timestamp Maven stored.
    */
  def files(
      coordinate: String,
      revision: String,
      pin: DistLayout.MavenPin,
      kit: Option[Chunk[Byte]],
  ): List[(String, Chunk[Byte])] =
    val named = kit.map: bytes =>
      val sha = DistLayout.sha256(bytes.toArray)
      DistLayout.kit(sha) -> sha
    val manifest = DistLayout.manifestJson(revision, pin, named)
    val packed   = kit.toList.flatMap: bytes =>
      named.toList.map((name, _) => name -> bytes)
    packed ++ List(
      DistLayout.manifest(coordinate) -> text(manifest),
      DistLayout.channel(coordinate)  -> text(revision + "\n"),
    )

  /** Names `dist` keeps: this upload, the current shim, and the newest stable ship already on the release. */
  def keep(uploaded: Set[String], existing: List[String], shimSha: String): Set[String] =
    uploaded ++ Set(DistLayout.Shim, DistLayout.ShimSha, DistLayout.pinnedShim(shimSha)) ++ stable(existing)

  def stale(existing: List[String], kept: Set[String]): List[String] =
    existing.filterNot(kept.contains).distinct

  /** [[files]] plus `shim-<sha256>`, `shim`, and `shim.sha256` when this repository publishes a shim. The channel stays
    * last. No shim leaves the list alone.
    */
  def payload(
      coordinate: String,
      revision: String,
      pin: DistLayout.MavenPin,
      kit: Option[Chunk[Byte]],
      shim: Option[Chunk[Byte]],
  ): List[(String, Chunk[Byte])] =
    attach(files(coordinate, revision, pin, kit), shim)

  private def attach(
      listed: List[(String, Chunk[Byte])],
      shim: Option[Chunk[Byte]],
  ): List[(String, Chunk[Byte])] =
    shim match
      case None        => listed
      case Some(bytes) =>
        val sha     = DistLayout.sha256(bytes.toArray)
        val pinned  = DistLayout.pinnedShim(sha) -> bytes
        val pointer = DistLayout.Shim            -> bytes
        val digest  = DistLayout.ShimSha         -> text(sha + "\n")
        val at      = listed.length - 1
        if at < 0 then List(pinned, pointer, digest)
        else listed.take(at) ++ List(pinned, pointer, digest) ++ listed.drop(at)

  private def readShim(repo: Path): IO[LocalPublishError, Option[Chunk[Byte]]] =
    val path = repo.resolve("install").resolve("histos")
    ZIO.attemptBlocking(Files.isRegularFile(path)).mapError(_ => LocalPublishError.Read(path)).flatMap { present =>
      if present then bytes(path).map(Some(_)) else ZIO.succeed(None)
    }

  private def one(
      graph: ProjectGraph,
      ship: ShipName,
      modules: List[PublishedModule],
  ): Either[LocalPublishError, List[ChannelPlan]] =
    val assets   = assetMembers(graph, ship)
    val kit      = wantsKit(graph, ship)
    val channels = modules.filter(module => channel(module.revision))
    assets match
      case Nil                 => Right(Nil)
      case (name, path) :: Nil =>
        channels
          .filter(_.module == name)
          .foldLeft[Either[LocalPublishError, List[ChannelPlan]]](Right(Nil)): (acc, hit) =>
            acc.flatMap: seen =>
              if seen.exists(_.revision == hit.revision) then
                Left(
                  LocalPublishError.Stock(
                    s"${ship.value} ${hit.module.value} published more than one ${hit.revision}"
                  )
                )
              else Right(seen :+ ChannelPlan(ship, name, hit.group.value, hit.artifact, hit.revision, path, kit))
      case _ =>
        val named = assets.map(_._1).toSet
        if channels.exists(module => named.contains(module.module)) then
          Left(LocalPublishError.Stock(s"${ship.value} names two assets"))
        else Right(Nil)

  private def assetMembers(graph: ProjectGraph, ship: ShipName): List[(ProjectName, RepoPath)] =
    graph.catalog.get(ship) match
      case None      => Nil
      case Some(row) =>
        row.members.toList.flatMap: name =>
          graph.get(name) match
            case Some(module: Module) => module.asset.toList.map(name -> _)
            case _                    => Nil

  private def wantsKit(graph: ProjectGraph, ship: ShipName): Boolean =
    graph.catalog.get(ship).flatMap(_.toolchain).isDefined

  private def channel(revision: String): Boolean =
    Revision.parse(revision) match
      case Right(Revision.Pointer(_)) => true
      case _                          => false

  private def stable(existing: List[String]): Set[String] =
    newest(existing) match
      case None          => Set.empty
      case Some(version) =>
        existing
          .filter: name =>
            name == DistLayout.manifest(version) ||
              name == s"$version-client-kit.zip" ||
              name.startsWith(s"$version-histos-client-") ||
              name == DistLayout.client(DistLayout.ClientHost.LinuxX86_64) ||
              name == DistLayout.client(DistLayout.ClientHost.LinuxAarch64) ||
              name == DistLayout.client(DistLayout.ClientHost.MacosAarch64)
          .toSet

  private def stableKit(assets: Assets, existing: List[String]): IO[AssetError, Set[String]] =
    newest(existing) match
      case None          => ZIO.succeed(Set.empty)
      case Some(version) =>
        assets
          .download(Tag, DistLayout.manifest(version))
          .map:
            case None        => Set.empty
            case Some(bytes) =>
              val text = new String(bytes.toArray, StandardCharsets.UTF_8)
              jsonField(text, "clientKit").toSet

  private def jsonField(body: String, name: String): Option[String] =
    val key = s""""$name""""
    val at  = body.indexOf(key)
    if at < 0 then None
    else
      val rest  = body.substring(at + key.length).dropWhile(char => char.isWhitespace || char == ':')
      val start = rest.stripPrefix("\"")
      val end   = start.indexOf('"')
      if rest.startsWith("\"") && end >= 0 then Some(start.take(end)) else None

  private def newest(existing: List[String]): Option[String] =
    existing.flatMap(stableVersion).maxByOption(rank)

  private def stableVersion(name: String): Option[String] =
    val suffix = "-manifest.json"
    if !name.endsWith(suffix) then None
    else
      val version = name.dropRight(suffix.length)
      version.split('.') match
        case Array(major, minor, patch)
            if major.forall(_.isDigit) && minor.forall(_.isDigit) && patch.forall(_.isDigit) =>
          Some(version)
        case _ => None

  private def rank(version: String): (Int, Int, Int) =
    version.split('.') match
      case Array(major, minor, patch) =>
        (major.toIntOption.getOrElse(0), minor.toIntOption.getOrElse(0), patch.toIntOption.getOrElse(0))
      case _ => (0, 0, 0)

  private def pruneBefore(
      access: AssetAccess.Access,
      bases: AssetAccess.Bases,
      files: List[(String, Chunk[Byte])],
  ): IO[LocalPublishError, Unit] =
    val uploaded = files.map(_._1).toSet
    val shimSha  = uploaded.collectFirst:
      case name if name.startsWith("shim-") && name != DistLayout.ShimSha => name.drop(5)
    ZIO
      .serviceWithZIO[Assets]: assets =>
        assets
          .names(Tag)
          .flatMap: existing =>
            stableKit(assets, existing).flatMap: kits =>
              val kept = keep(uploaded, existing, shimSha.getOrElse("")) ++ kits
              ZIO.foreachDiscard(stale(existing, kept))(assets.delete(Tag, _))
      .provide(Assets.layer(bases.api, bases.uploads, access.token, access.repository))
      .mapError(error => LocalPublishError.Stock(error.message))

  private def assets(repo: Path, plans: List[ChannelPlan]): Either[LocalPublishError, Unit] =
    plans.foldLeft[Either[LocalPublishError, Unit]](Right(())): (acc, plan) =>
      acc.flatMap(_ => present(repo, plan))

  private def present(repo: Path, plan: ChannelPlan): Either[LocalPublishError, Unit] =
    kitPresent(repo, plan)

  private def kitPresent(repo: Path, plan: ChannelPlan): Either[LocalPublishError, Unit] =
    if plan.kit then
      val path = repo.resolve(DistLayout.BuiltKit).normalize
      isFile(path).flatMap: exists =>
        if exists then Right(())
        else
          Left(
            LocalPublishError.Stock(
              s"${plan.ship.value} did not compile ${DistLayout.BuiltKit}"
            )
          )
    else Right(())

  private def isFile(path: Path): Either[LocalPublishError, Boolean] =
    try Right(Files.isRegularFile(path))
    catch case _: java.io.IOException => Left(LocalPublishError.Read(path))

  private def send(
      repo: Path,
      access: AssetAccess.Access,
      bases: AssetAccess.Bases,
      plan: ChannelPlan,
      lines: List[String],
  ): IO[LocalPublishError, String] =
    for
      unique <- ZIO.fromEither(timestamp(plan, lines))
      kit    <- kitBytes(repo, plan)
      shim   <- readShim(repo)
      pin   = DistLayout.MavenPin(plan.group, plan.artifact, unique)
      files = payload(plan.revision, unique, pin, kit, shim)
      _ <- pruneBefore(access, bases, files)
      _ <- replace(access, bases, plan, files)
    yield s"${plan.ship.value} dist ${DistLayout.channel(plan.revision)} $unique"

  private def timestamp(plan: ChannelPlan, lines: List[String]): Either[LocalPublishError, String] =
    lines.iterator.flatMap(line => receipt(plan, line)).nextOption() match
      case Some(unique) if LauncherPin.validRevision(plan.revision, unique) => Right(unique)
      case Some(unique)                                                     =>
        Left(LocalPublishError.Stock(s"$unique is not a timestamp of ${plan.revision}"))
      case None =>
        Left(LocalPublishError.Stock(s"${plan.artifact} ${plan.revision} did not publish a timestamp"))

  /** `group artifact revision unique`, the snapshot receipt from [[PublishedModule.rendered]]. */
  private def receipt(plan: ChannelPlan, line: String): Option[String] =
    line.split(" ", -1) match
      case Array(group, artifact, revision, unique)
          if group == plan.group && artifact == plan.artifact && revision == plan.revision =>
        Some(unique)
      case _ => None

  private def kitBytes(repo: Path, plan: ChannelPlan): IO[LocalPublishError, Option[Chunk[Byte]]] =
    if plan.kit then bytes(repo.resolve(DistLayout.BuiltKit).normalize).map(Some(_))
    else ZIO.succeed(None)

  private def bytes(path: Path): IO[LocalPublishError, Chunk[Byte]] =
    ZIO
      .attemptBlocking(Chunk.fromArray(Files.readAllBytes(path)))
      .mapError(_ => LocalPublishError.Read(path))

  private def replace(
      access: AssetAccess.Access,
      bases: AssetAccess.Bases,
      plan: ChannelPlan,
      files: List[(String, Chunk[Byte])],
  ): IO[LocalPublishError, Unit] =
    ZIO
      .serviceWithZIO[Assets](assets => ZIO.foreachDiscard(files)((name, bytes) => assets.replace(Tag, name, bytes)))
      .provide(Assets.layer(bases.api, bases.uploads, access.token, access.repository))
      .mapError(error => LocalPublishError.Stock(s"${plan.ship.value} ${error.message}"))

  private def text(value: String): Chunk[Byte] =
    Chunk.fromArray(value.getBytes(StandardCharsets.UTF_8))
end DistChannel
