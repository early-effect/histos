package histos.publish

import histos.central.{TransportFault, TransportFaults}

import scala.annotation.tailrec

import heddle.client.Client
import heddle.http.{Body, MediaType, Method, QueryParams, Request, Response, Scheme, Url}
import heddle.http.header.Headers

import zio.{Chunk, Config, IO, ZIO, ZLayer}

/** Why an asset upload did not start, or did not finish. The token is not in the message. */
enum AssetError:
  case Credentials
  case Host(detail: String)
  case Repository(raw: String)
  case UnknownShip(name: String)
  case Duplicate(name: String)
  case Transport(fault: TransportFault)
  case Unauthorized
  case Status(code: Int)
  case Missing(tag: String)
  case Report
  case Inventory

  def message: String = this match
    case Credentials       => "GITHUB_TOKEN and GITHUB_REPOSITORY are required"
    case Host(detail)      => detail
    case Repository(raw)   => s"'$raw' is not a repository"
    case UnknownShip(name) => s"ship '$name' is not in the catalog"
    case Duplicate(name)   => s"ship '$name' is named twice"
    case Transport(fault)  => AssetError.transport(fault)
    case Unauthorized      => "the release host rejected the credentials"
    case Status(code)      => s"the release host failed with HTTP $code"
    case Missing(tag)      => s"the release $tag was not found"
    case Report            => "the release did not name an upload"
    case Inventory         => "the release asset list could not be read"
end AssetError

object AssetError:
  private def transport(fault: TransportFault): String = fault match
    case TransportFault.Target(raw)                => s"could not reach the release host: '$raw' is not a target"
    case TransportFault.Connect(host, port)        => s"could not connect to the release host at $host:$port"
    case TransportFault.ConnectTimeout(host, port) => s"the release host at $host:$port did not accept a connection"
    case TransportFault.Tls(host, port)            => s"tls failed with the release host at $host:$port"
    case TransportFault.ReadTimeout(host, port)    => s"the release host at $host:$port stopped answering"
    case TransportFault.Io(host, port)             => s"the release host at $host:$port closed the exchange"
    case TransportFault.Protocol(host, port)       => s"the release host at $host:$port sent an invalid response"
    case TransportFault.Pool(host, port)           => s"no free connection to the release host at $host:$port"
    case TransportFault.Trust                      => "the release host trust material is unusable"
    case TransportFault.Body                       => "the release host response body failed"

/** `https` anywhere. `http` only on loopback. Unset is GitHub. */
opaque type AssetBase = Url

object AssetBase:
  val github: AssetBase =
    Url(heddle.http.Path.root, scheme = Some(Scheme.Https), host = Some("api.github.com"))

  val uploads: AssetBase =
    Url(heddle.http.Path.root, scheme = Some(Scheme.Https), host = Some("uploads.github.com"))

  def from(raw: String): Either[AssetError, AssetBase] =
    histos.central.PortalBase.from(raw) match
      case Right(base)                                           => Right(base.root)
      case Left(histos.central.PortalBase.Error.Malformed(text)) =>
        Left(AssetError.Host(s"'$text' is not a release host"))
      case Left(histos.central.PortalBase.Error.Insecure(host)) =>
        Left(AssetError.Host(s"http release host '$host' is not loopback"))

  extension (base: AssetBase) def root: Url = base
end AssetBase

/** `owner/name`. Not a git remote. */
opaque type AssetRepo = String

object AssetRepo:
  def from(raw: String): Either[AssetError, AssetRepo] =
    raw.split("/", -1) match
      case Array(owner, name) if part(owner) && part(name) => Right(raw)
      case _                                               => Left(AssetError.Repository(raw))

  extension (repo: AssetRepo)
    def owner: String =
      val at = repo.indexOf('/')
      if at < 0 then repo else repo.substring(0, at)

    def name: String =
      val at = repo.indexOf('/')
      if at < 0 then "" else repo.substring(at + 1)
  end extension

  private def part(raw: String): Boolean =
    raw.nonEmpty &&
      raw.charAt(0).isLetterOrDigit &&
      raw.forall(char => char.isLetterOrDigit || char == '.' || char == '_' || char == '-')
end AssetRepo

/** The bearer token. `toString` stays redacted. */
opaque type AssetToken = Config.Secret

object AssetToken:
  def apply(raw: String): AssetToken =
    Config.Secret(Chunk.fromArray(raw.toCharArray))

  extension (token: AssetToken) def render: String = new String(token.value.toArray)
end AssetToken

/** Upload one file to the release for a tag. The layer does not read the environment. */
trait Assets:
  def upload(tag: String, name: String, bytes: Chunk[Byte]): IO[AssetError, Unit]

  /** Delete one asset by file name. A missing release or a missing name was not uploaded. The name is sought on every
    * page of the asset list.
    */
  def delete(tag: String, name: String): IO[AssetError, Unit]

  /** Every asset name on the release. The list walks every page. */
  def names(tag: String): IO[AssetError, List[String]]

  /** The bytes of one asset. None when that name is not on the release. */
  def download(tag: String, name: String): IO[AssetError, Option[Chunk[Byte]]]

  /** Delete the name when it is already on the release, then upload. GitHub answers 422 when that name is still there.
    * One refusal is deleted and uploaded once more. A name past the first page is still that asset.
    */
  def replace(tag: String, name: String, bytes: Chunk[Byte]): IO[AssetError, Unit] =
    delete(tag, name) *> upload(tag, name, bytes).catchSome { case AssetError.Status(422) =>
      delete(tag, name) *> upload(tag, name, bytes)
    }
end Assets

object Assets:
  def layer(
      api: AssetBase,
      uploads: AssetBase,
      token: AssetToken,
      repository: AssetRepo,
  ): ZLayer[Any, AssetError, Assets] =
    val http =
      ZLayer.succeed(Client.Config.default) >>>
        Client.layer.mapError(error => AssetError.Transport(TransportFaults.from(error)))
    http >>> ZLayer.fromFunction((client: Client) => AssetClient(api, uploads, token, repository, client))

private final class AssetClient(
    api: AssetBase,
    uploads: AssetBase,
    token: AssetToken,
    repository: AssetRepo,
    client: Client,
) extends Assets:
  private val bearer = "Bearer " + token.render

  /** GitHub's maximum page, and how many of those pages a replace will read. */
  private val PageSize  = 100
  private val PageLimit = 100

  def upload(tag: String, name: String, bytes: Chunk[Byte]): IO[AssetError, Unit] =
    lookup(tag).flatMap(id => post(id, name, bytes))

  def delete(tag: String, name: String): IO[AssetError, Unit] =
    lookup(tag).foldZIO(
      {
        case AssetError.Missing(_) => ZIO.unit
        case other                 => ZIO.fail(other)
      },
      id =>
        listed(id, name).flatMap:
          case Some(asset) => erase(asset)
          case None        => ZIO.unit,
    )

  def names(tag: String): IO[AssetError, List[String]] =
    lookup(tag).flatMap(id => namesPage(id, 1, Nil))

  def download(tag: String, name: String): IO[AssetError, Option[Chunk[Byte]]] =
    lookup(tag).flatMap: id =>
      listed(id, name).flatMap:
        case None        => ZIO.succeed(None)
        case Some(asset) => fetch(asset).map(Some(_))

  private def namesPage(id: String, number: Int, seen: List[String]): IO[AssetError, List[String]] =
    if number > PageLimit then ZIO.fail(AssetError.Inventory)
    else
      val url = (api.root / "repos" / repository.owner / repository.name / "releases" / id / "assets")
        .copy(query = QueryParams.of("per_page" -> PageSize.toString, "page" -> number.toString))
      exchange(Method.GET, url, Body.empty).flatMap: response =>
        response.status.code match
          case 200 =>
            pageNames(response).flatMap: (found, count) =>
              nextPage(response.header("Link"), number, count) match
                case Some(page) => namesPage(id, page, seen ++ found)
                case None       => ZIO.succeed(seen ++ found)
          case 404       => ZIO.succeed(seen)
          case 401 | 403 => ZIO.fail(AssetError.Unauthorized)
          case code      => ZIO.fail(AssetError.Status(code))

  private def pageNames(response: Response): IO[AssetError, (List[String], Int)] =
    response.body.strict match
      case Some(bytes) =>
        val body = new String(bytes.toArray, java.nio.charset.StandardCharsets.UTF_8)
        val rows = objects(body)
        ZIO.succeed(rows.flatMap(obj => field(obj, "name")) -> rows.length)
      case None => ZIO.fail(AssetError.Inventory)

  private def lookup(tag: String): IO[AssetError, String] =
    val url = api.root / "repos" / repository.owner / repository.name / "releases" / "tags" / tag
    exchange(Method.GET, url, Body.empty).flatMap: response =>
      response.status.code match
        case 200       => named(response)
        case 404       => ZIO.fail(AssetError.Missing(tag))
        case 401 | 403 => ZIO.fail(AssetError.Unauthorized)
        case code      => ZIO.fail(AssetError.Status(code))

  /** The id is the `/releases/<id>/` segment of `upload_url`. The post uses the configured upload host. */
  private def named(response: Response): IO[AssetError, String] =
    response.body.strict match
      case Some(bytes) =>
        val body = new String(bytes.toArray, java.nio.charset.StandardCharsets.UTF_8)
        releaseId(body) match
          case Some(id) => ZIO.succeed(id)
          case None     => ZIO.fail(AssetError.Report)
      case None => ZIO.fail(AssetError.Report)

  /** `GET` each page and keep the numeric `id` whose `name` matches. GitHub returns thirty names unless `per_page` is
    * set, and one hundred is the most one page holds. `channel-0.2.0-SNAPSHOT` on `dist` sits past that first page.
    */
  private def listed(id: String, name: String): IO[AssetError, Option[String]] =
    listedPage(id, name, 1)

  private def listedPage(id: String, name: String, number: Int): IO[AssetError, Option[String]] =
    if number > PageLimit then ZIO.fail(AssetError.Inventory)
    else
      val url = (api.root / "repos" / repository.owner / repository.name / "releases" / id / "assets")
        .copy(query = QueryParams.of("per_page" -> PageSize.toString, "page" -> number.toString))
      exchange(Method.GET, url, Body.empty).flatMap: response =>
        response.status.code match
          case 200 =>
            readPage(response, name).flatMap { (found, count) =>
              found match
                case Some(_) => ZIO.succeed(found)
                case None    =>
                  nextPage(response.header("Link"), number, count) match
                    case Some(page) => listedPage(id, name, page)
                    case None       => ZIO.succeed(None)
            }
          case 404       => ZIO.succeed(None)
          case 401 | 403 => ZIO.fail(AssetError.Unauthorized)
          case code      => ZIO.fail(AssetError.Status(code))

  private def readPage(response: Response, name: String): IO[AssetError, (Option[String], Int)] =
    response.body.strict match
      case Some(bytes) =>
        val body = new String(bytes.toArray, java.nio.charset.StandardCharsets.UTF_8)
        val rows = objects(body)
        val hit  = rows.iterator
          .flatMap { obj =>
            if field(obj, "name").contains(name) then numberField(obj, "id") else None
          }
          .nextOption()
        ZIO.succeed((hit, rows.length))
      case None => ZIO.fail(AssetError.Inventory)

  /** `rel="next"` when the host sends it. A full page with no link is still followed. A short page is the end. */
  private def nextPage(link: Option[String], number: Int, count: Int): Option[Int] =
    val linked = link.flatMap(pageLink).filter(_ > number)
    val full   = Option.when(count >= PageSize)(number + 1)
    linked.orElse(full)

  private def pageLink(header: String): Option[Int] =
    header
      .split(",", -1)
      .iterator
      .map(_.trim)
      .collectFirst {
        case part if part.contains("rel=\"next\"") || part.contains("rel=next") =>
          val open  = part.indexOf('<')
          val close = part.indexOf('>')
          if open >= 0 && close > open then pageQuery(part.substring(open + 1, close)) else None
      }
      .flatten

  private def pageQuery(url: String): Option[Int] =
    val at = url.indexOf('?')
    if at < 0 then None
    else
      url
        .substring(at + 1)
        .split("&", -1)
        .iterator
        .collectFirst {
          case pair if pair.startsWith("page=") => pair.drop(5).toIntOption
        }
        .flatten

  /** `DELETE /repos/{owner}/{repo}/releases/assets/{id}` on the API host. `404` is already gone. */
  private def erase(id: String): IO[AssetError, Unit] =
    val url = api.root / "repos" / repository.owner / repository.name / "releases" / "assets" / id
    exchange(Method.DELETE, url, Body.empty).flatMap: response =>
      response.status.code match
        case 204 | 404 => ZIO.unit
        case 401 | 403 => ZIO.fail(AssetError.Unauthorized)
        case code      => ZIO.fail(AssetError.Status(code))

  private def fetch(asset: String): IO[AssetError, Chunk[Byte]] =
    val url     = api.root / "repos" / repository.owner / repository.name / "releases" / "assets" / asset
    val headers = Headers.empty
      .add("Authorization", bearer)
      .add("User-Agent", "histos")
      .add("Accept", "application/octet-stream")
    client
      .batched(Request(Method.GET, url, headers, Body.empty))
      .mapError(error => AssetError.Transport(TransportFaults.from(error)))
      .flatMap: response =>
        response.status.code match
          case 200 =>
            response.body.strict match
              case Some(bytes) => ZIO.succeed(bytes)
              case None        => ZIO.fail(AssetError.Report)
          case 302 =>
            response.header("Location") match
              case Some(location) => fetchRedirect(location)
              case None           => ZIO.fail(AssetError.Status(302))
          case 401 | 403 => ZIO.fail(AssetError.Unauthorized)
          case code      => ZIO.fail(AssetError.Status(code))

  private def fetchRedirect(location: String): IO[AssetError, Chunk[Byte]] =
    val headers = Headers.empty
      .add("User-Agent", "histos")
      .add("Accept", "application/octet-stream")
    client
      .batched(Request(Method.GET, Url.parse(location), headers, Body.empty))
      .mapError(error => AssetError.Transport(TransportFaults.from(error)))
      .flatMap: response =>
        response.status.code match
          case 200 =>
            response.body.strict match
              case Some(bytes) => ZIO.succeed(bytes)
              case None        => ZIO.fail(AssetError.Report)
          case code => ZIO.fail(AssetError.Status(code))

  private def post(id: String, name: String, bytes: Chunk[Byte]): IO[AssetError, Unit] =
    val url = (uploads.root / "repos" / repository.owner / repository.name / "releases" / id / "assets")
      .copy(query = QueryParams.of("name" -> name))
    val body = Body.fromBytes(bytes, Some(MediaType.OctetStream))
    exchange(Method.POST, url, body).flatMap: response =>
      response.status.code match
        case 201       => ZIO.unit
        case 401 | 403 => ZIO.fail(AssetError.Unauthorized)
        case code      => ZIO.fail(AssetError.Status(code))

  private def exchange(method: Method, url: Url, body: Body): IO[AssetError, Response] =
    val headers = Headers.empty
      .add("Authorization", bearer)
      .add("User-Agent", "histos")
      .add("Accept", "application/vnd.github+json")
    client
      .batched(Request(method, url, headers, body))
      .mapError(error => AssetError.Transport(TransportFaults.from(error)))

  /** The first `"upload_url"` that is a key. A mention inside another string is skipped. */
  private def releaseId(body: String): Option[String] =
    field(body, "upload_url").flatMap(idAt)

  @tailrec
  private def field(body: String, name: String, from: Int = 0): Option[String] =
    val key = s""""$name""""
    val at  = body.indexOf(key, from)
    if at < 0 then None
    else
      quoted(body.substring(at + key.length)) match
        case None   => field(body, name, at + key.length)
        case parsed => parsed

  private def quoted(afterKey: String): Option[String] =
    val colon = afterKey.dropWhile(_.isWhitespace)
    if !colon.startsWith(":") then None
    else
      val opened = colon.drop(1).dropWhile(_.isWhitespace)
      if !opened.startsWith("\"") then None
      else
        val rest = opened.drop(1)
        val end  = rest.indexOf('"')
        if end < 0 then None else Some(rest.substring(0, end))

  /** Top-level objects. A string may contain braces. The asset list is one array of those objects. */
  private def objects(body: String): List[String] =
    def scan: List[String] =
      val found  = List.newBuilder[String]
      var index  = 0
      var depth  = 0
      var start  = 0
      var quoted = false
      var escape = false
      while index < body.length do
        val char = body.charAt(index)
        if quoted then
          if escape then escape = false
          else if char == '\\' then escape = true
          else if char == '"' then quoted = false
        else if char == '"' then quoted = true
        else if char == '{' then
          if depth == 0 then start = index
          depth += 1
        else if char == '}' && depth > 0 then
          depth -= 1
          if depth == 0 then found += body.substring(start, index + 1)
        index += 1
      found.result()
    scan

  @tailrec
  private def numberField(body: String, name: String, from: Int = 0): Option[String] =
    val key = s""""$name""""
    val at  = body.indexOf(key, from)
    if at < 0 then None
    else
      val after = body.substring(at + key.length).dropWhile(_.isWhitespace)
      if !after.startsWith(":") then numberField(body, name, at + key.length)
      else
        val digits = after.drop(1).dropWhile(_.isWhitespace).takeWhile(_.isDigit)
        if digits.nonEmpty then Some(digits) else numberField(body, name, at + key.length)

  private def idAt(url: String): Option[String] =
    val marker = "/releases/"
    val at     = url.indexOf(marker)
    if at < 0 then None
    else
      val rest = url.substring(at + marker.length)
      val id   = rest.takeWhile(_.isDigit)
      if id.nonEmpty && rest.drop(id.length).startsWith("/") then Some(id) else None
end AssetClient
