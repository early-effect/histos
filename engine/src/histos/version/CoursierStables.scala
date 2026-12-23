package histos.version

import histos.central.MavenModule
import histos.format.FormatError
import histos.resolve.{BuildResolvers, MavenCentral, Repository, ResolveError}
import histos.Resolver

import zio.{IO, ZIO}

/** `coursier.Versions` lists each repository beside the versions it found. The repositories are the ones a resolve
  * searches. Metadata is downloaded on every lookup; a failed refresh cannot answer with stale cached metadata.
  *
  * `eitherResult` blocks on Coursier's `Task`, which is a `Future`. The failure becomes [[BumpFault]] here.
  */
object CoursierStables:
  def list(module: MavenModule, resolvers: List[Resolver]): IO[BumpFault, List[ListedStable]] =
    repositories(resolvers).flatMap: repos =>
      list(
        module,
        coursier.cache.FileCache().withLocation(coursier.cache.CacheDefaults.location.toString),
        repos,
      )

  private[version] def list(
      module: MavenModule,
      cache: => coursier.cache.FileCache[coursier.util.Task],
      repositories: => Seq[coursier.core.Repository],
  ): IO[BumpFault, List[ListedStable]] =
    ZIO
      .attemptBlockingInterrupt(ask(module, cache, repositories))
      .mapError(_ => BumpFault.Unanswered(coordinate(module)))
      .flatMap:
        case Left(_)       => ZIO.fail(BumpFault.Unanswered(coordinate(module)))
        case Right(result) => ZIO.fromEither(fromResult(coordinate(module), result))

  /** Line pointers (`<ship>-SNAPSHOT`) from the same `Versions` lookup. A release, a timestamp, and a commit coordinate
    * are not pointers. A failed repository is skipped.
    */
  def pointers(module: MavenModule, resolvers: List[Resolver]): IO[BumpFault, List[SnapshotPointer]] =
    repositories(resolvers).flatMap: repos =>
      pointers(
        module,
        coursier.cache.FileCache().withLocation(coursier.cache.CacheDefaults.location.toString),
        repos,
      )

  private[version] def pointers(
      module: MavenModule,
      cache: => coursier.cache.FileCache[coursier.util.Task],
      repositories: => Seq[coursier.core.Repository],
  ): IO[BumpFault, List[SnapshotPointer]] =
    ZIO
      .attemptBlockingInterrupt(ask(module, cache, repositories))
      .mapError(_ => BumpFault.Unanswered(coordinate(module)))
      .flatMap:
        case Left(_)       => ZIO.fail(BumpFault.Unanswered(coordinate(module)))
        case Right(result) => ZIO.fromEither(pointersFrom(coordinate(module), result))

  /** Stable ship numbers from a `Versions` result. A snapshot is not one. A failed repository is skipped. */
  def fromResult(coordinate: String, result: coursier.Versions.Result): Either[BumpFault, List[ListedStable]] =
    val answered = result.results.collect { case (repo, Right(versions)) => repo -> versions }
    if answered.isEmpty then Left(BumpFault.Unanswered(coordinate))
    else Right(stables(answered.toList))

  def stables(rows: List[(coursier.core.Repository, coursier.core.Versions)]): List[ListedStable] =
    rows.flatMap: (repo, versions) =>
      val place = placeOf(repo)
      versions.available0.flatMap: version =>
        ShipNumber.from(version.asString).toOption.map(number => ListedStable(number, place))

  def pointersFrom(coordinate: String, result: coursier.Versions.Result): Either[BumpFault, List[SnapshotPointer]] =
    val answered = result.results.collect { case (_, Right(versions)) => versions }
    if answered.isEmpty then Left(BumpFault.Unanswered(coordinate))
    else
      Right:
        answered.toList.flatMap: versions =>
          versions.available0.flatMap(version => linePointer(version.asString))

  /** `<ship>-SNAPSHOT` only. A commit coordinate ends in `-SNAPSHOT` and is not this line. */
  def linePointer(raw: String): Option[SnapshotPointer] =
    Revision.parse(raw) match
      case Right(Revision.Pointer(pointer)) => Some(pointer)
      case _                                => None

  def placeOf(repository: coursier.core.Repository): StablePlace =
    if repository == coursier.LocalRepositories.ivy2Local then StablePlace.Local else StablePlace.Remote

  private def ask(
      module: MavenModule,
      cache: coursier.cache.FileCache[coursier.util.Task],
      repositories: Seq[coursier.core.Repository],
  ): Either[coursier.error.CoursierError, coursier.Versions.Result] =
    coursier
      .Versions(
        cache.copy(cachePolicies = Seq(coursier.cache.CachePolicy.ForceDownload), allowCacheSubstitution = false)
      )
      .withModule(
        coursier.Module(coursier.Organization(module.group.value), coursier.ModuleName(module.artifact.value))
      )
      .copy(repositories = repositories)
      .noMirrors
      .eitherResult()

  /** The repositories a resolve searches, in that order. */
  def repositories(declared: List[Resolver]): IO[BumpFault, Seq[coursier.core.Repository]] =
    ZIO.foreach(BuildResolvers(declared).all)(toCoursier)

  private def toCoursier(repository: Repository): IO[BumpFault, coursier.core.Repository] =
    repository match
      case Repository.Central                 => ZIO.succeed(coursier.MavenRepository(MavenCentral.root))
      case Repository.IvyLocal                => ZIO.succeed(coursier.LocalRepositories.ivy2Local)
      case Repository.Maven(url, credentials) =>
        credentials match
          case None       => ZIO.succeed(coursier.MavenRepository(url.value))
          case Some(auth) =>
            (sys.env.get(auth.user.value), sys.env.get(auth.password.value)) match
              case (Some(name), Some(secret)) =>
                ZIO.succeed(
                  coursier.MavenRepository(url.value, Some(coursier.core.Authentication(name, secret)))
                )
              case _ => ZIO.fail(BumpFault.Unanswered(s"${auth.user.value}/${auth.password.value}"))

  private def coordinate(module: MavenModule): String =
    s"${module.group.value}:${module.artifact.value}"
end CoursierStables

enum BumpFault:
  case Unanswered(coordinate: String)
  case Rewrite(error: ShipBump.Rewrite)
  case MissingShip(name: ShipName)
  case Formatted(error: FormatError)
  case Unresolved(error: ResolveError)

  def message: String = this match
    case Unanswered(coordinate) => s"$coordinate did not answer"
    case Rewrite(error)         => error.message
    case MissingShip(name)      => s"${name.value} is not a ship in this catalog"
    case Formatted(error)       => error.message
    case Unresolved(error)      => error.message
end BumpFault
