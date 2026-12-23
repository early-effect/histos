package histos.central

import heddle.client.Client

import histos.Organization
import histos.version.ShipNumber

import zio.{durationInt, IO, ZIO, ZLayer}

/** One Maven artifact whose releases a registry lists. */
final case class MavenModule(group: Organization, artifact: ArtifactId):
  def metadata: String =
    s"${ReleaseFeed.Central}/${group.segments.mkString("/")}/${artifact.value}/maven-metadata.xml"

enum FeedError:
  case Unreachable(url: String)
  case Status(url: String, code: Int)

  def message: String = this match
    case Unreachable(url)  => s"$url did not answer"
    case Status(url, code) => s"$url answered $code"
end FeedError

/** The releases a registry lists for one artifact. Snapshots and other versions are not releases. */
trait ReleaseFeed:
  /** The newest release. `None` when the artifact is not published or lists no release. */
  def newest(module: MavenModule): IO[FeedError, Option[ShipNumber]]

object ReleaseFeed:
  def Central: String = _root_.histos.resolve.MavenCentral.root

  /** The Histos launcher a `histos.version` pin selects. */
  val histos: MavenModule = MavenModule(Organization("rocks.earlyeffect"), ArtifactId.trusted("histos"))

  /** Reads Maven Central. A slow answer is unreachable well inside a doctor check's limit. */
  val live: ZLayer[Any, Nothing, ReleaseFeed] =
    ZLayer.succeed(Live())

  def newest(xml: String): Option[ShipNumber] =
    Version
      .findAllMatchIn(xml)
      .flatMap(hit => ShipNumber.from(hit.group(1)).toOption)
      .maxOption

  private val Version = "<version>([^<]+)</version>".r

  private final class Live extends ReleaseFeed:
    def newest(module: MavenModule): IO[FeedError, Option[ShipNumber]] =
      val url    = module.metadata
      val config = Client.Config.default.copy(connectTimeout = 2.seconds)
      Client
        .get(url, config)
        .mapError(_ => FeedError.Unreachable(url))
        .timeoutFail(FeedError.Unreachable(url))(5.seconds)
        .flatMap: response =>
          response.status.code match
            case 200  => ZIO.succeed(ReleaseFeed.newest(response.body.text.getOrElse("")))
            case 404  => ZIO.none
            case code => ZIO.fail(FeedError.Status(url, code))
end ReleaseFeed
