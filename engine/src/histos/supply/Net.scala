package histos.supply

import heddle.client.Client
import heddle.http.{Body, Method}
import heddle.http.header.Headers

import zio.{durationInt, IO, ZIO}

/** One HTTP exchange. Tests supply a [[Net]] that never opens a socket. */
final case class Exchange(method: String, url: String, body: String)

final case class Reply(status: Int, body: String)

trait Net:
  def send(
      method: String,
      url: String,
      body: String,
      headers: List[(String, String)],
  ): IO[SupplyFault, Reply]

object Net:
  def live: Net = Live

  private object Live extends Net:
    def send(
        method: String,
        url: String,
        body: String,
        headers: List[(String, String)],
    ): IO[SupplyFault, Reply] =
      val verb    = Method.parse(method).getOrElse(Method.GET)
      val heading = headers.foldLeft(Headers.empty)((acc, pair) => acc.add(pair._1, pair._2))
      val payload = if body.isEmpty then Body.empty else Body.text(body)
      val config  = Client.Config.default.copy(connectTimeout = 5.seconds, idleTimeout = 8.seconds)
      Client
        .request(verb, url, heading, payload, config)
        .map(response => Reply(response.status.code, response.body.text.getOrElse("")))
        .mapError(error => SupplyFault.Lookup(error.message))
        .timeoutFail(SupplyFault.Lookup("timed out"))(8.seconds)
end Net

/** Pull quoted JSON strings and integers out of a document. The engine does not depend on a JSON library. */
object Scan:
  def strings(body: String, key: String): List[String] =
    val mark = s""""$key":""""
    Iterator
      .unfold(0): at =>
        val next = body.indexOf(mark, at)
        if next < 0 then None
        else
          val start = next + mark.length
          val end   = body.indexOf('"', start)
          if end < 0 then None else Some((body.substring(start, end), end + 1))
      .toList

  def longs(body: String, key: String): List[Long] =
    val mark = s""""$key":"""
    Iterator
      .unfold(0): at =>
        val next = body.indexOf(mark, at)
        if next < 0 then None
        else
          val start = skipSpace(body, next + mark.length)
          val end   = start + body.drop(start).takeWhile(_.isDigit).length
          body.substring(start, end).toLongOption match
            case Some(value) => Some((value, end))
            case None        => None
      .toList

  def bool(body: String, key: String): Option[Boolean] =
    val mark = s""""$key":"""
    val next = body.indexOf(mark)
    if next < 0 then None
    else
      val start = skipSpace(body, next + mark.length)
      if body.startsWith("true", start) then Some(true)
      else if body.startsWith("false", start) then Some(false)
      else None

  def array(body: String, key: String): List[String] =
    val mark = s""""$key":["""
    val next = body.indexOf(mark)
    if next < 0 then Nil
    else
      val close = body.indexOf(']', next)
      if close < 0 then Nil
      else
        body
          .substring(next + mark.length, close)
          .split(",")
          .toList
          .map(_.trim.stripPrefix("\"").stripSuffix("\""))
          .filter(_.nonEmpty)

  private def skipSpace(body: String, at: Int): Int =
    at + body.drop(at).takeWhile(_.isWhitespace).length
end Scan
