package com.example.webdav.protocol

import cats.effect.IO
import com.example.webdav.error.WebDavError
import com.example.webdav.xml.{XmlNode, XmlWriter}
import fs2.Stream
import org.http4s.{Header, Response, Status}
import org.typelevel.ci.CIStringSyntax

import java.nio.charset.StandardCharsets

object Responses:

  val XmlContentType = "application/xml; charset=utf-8"

  /** 定长响应体：Content-Length 显式写出，Ember 不会退化成 chunked。 */
  def bytes(status: Status, body: Array[Byte], contentType: String, headers: Header.Raw*): Response[IO] =
    Response[IO](status = status)
      .withBodyStream(Stream.emits(body.toVector))
      .withHeaders(
        Header.Raw(ci"Content-Type", contentType) ::
          Header.Raw(ci"Content-Length", body.length.toString) ::
          headers.toList
      )

  def xml(status: Status, node: XmlNode, headers: Header.Raw*): Response[IO] =
    bytes(status, XmlWriter.render(node).getBytes(StandardCharsets.UTF_8), XmlContentType, headers*)

  def multistatus(node: XmlNode, headers: Header.Raw*): Response[IO] =
    xml(Status.MultiStatus, node, headers*)

  def empty(status: Status, headers: Header.Raw*): Response[IO] =
    Response[IO](status = status).withHeaders(headers.toList)

  /** 流式响应体；length 已知时必须显式写 Content-Length，Windows 资源管理器依赖它判断下载是否完整。 */
  def stream(
      status: Status,
      body: Stream[IO, Byte],
      length: Option[Long],
      contentType: String,
      headers: Header.Raw*
  ): Response[IO] =
    val base = Header.Raw(ci"Content-Type", contentType) ::
      length.map(size => Header.Raw(ci"Content-Length", size.toString)).toList
    Response[IO](status = status).withBodyStream(body).withHeaders(base ++ headers.toList)

  /** HEAD 与 GET 共用同一套头，只把响应体清空。 */
  def withoutBody(response: Response[IO]): Response[IO] =
    response.withBodyStream(Stream.empty.covary[IO])

  def fromError(error: WebDavError): Response[IO] =
    val extra = error match
      case WebDavError.Unauthorized(_, realm) =>
        List(Header.Raw(ci"WWW-Authenticate", s"""Basic realm="$realm", charset="UTF-8""""))
      case WebDavError.MethodNotAllowed(_, allowed) =>
        List(Header.Raw(ci"Allow", allowed.toList.sorted.mkString(", ")))
      case _ => Nil

    error.condition match
      case Some(condition) => xml(error.status, XmlCodec.error(condition), extra*)
      case None            => empty(error.status, extra*)

  def contentLength(size: Long): Header.Raw = Header.Raw(ci"Content-Length", size.toString)

  def etag(value: String): Header.Raw = Header.Raw(ci"ETag", value)

  def lastModified(instant: java.time.Instant): Header.Raw =
    Header.Raw(ci"Last-Modified", HttpDates.rfc1123(instant))

  def lockToken(token: String): Header.Raw = Header.Raw(ci"Lock-Token", s"<$token>")

object HttpDates:

  private val Formatter = java.time.format.DateTimeFormatter.RFC_1123_DATE_TIME

  def rfc1123(instant: java.time.Instant): String =
    Formatter.format(java.time.ZonedDateTime.ofInstant(instant, java.time.ZoneOffset.UTC))

  /** 解析 HTTP-date；格式非法时按 RFC 9110 忽略该条件头。 */
  def parse(raw: String): Option[java.time.Instant] =
    try Some(java.time.ZonedDateTime.parse(raw.trim, Formatter).toInstant)
    catch case _: java.time.format.DateTimeParseException => None
