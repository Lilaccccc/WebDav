package com.example.webdav.protocol

import cats.effect.IO
import cats.syntax.all.*
import com.example.webdav.error.WebDavError
import com.example.webdav.lock.Depth
import org.http4s.Request
import org.typelevel.ci.{CIString, CIStringSyntax}

import java.time.Instant
import scala.util.Try

final case class ParsedHeaders(
    depth: Option[Depth],
    destination: Option[String],
    overwrite: Option[Boolean],
    timeout: Option[TimeoutRequest],
    ifHeader: Option[IfHeader],
    lockToken: Option[String],
    ifMatch: Option[Set[String]],
    ifNoneMatch: Option[Set[String]],
    range: Option[RangeSpec],
    contentType: Option[String],
    ifModifiedSince: Option[Instant] = None,
    ifUnmodifiedSince: Option[Instant] = None,
    ifRange: Option[IfRange] = None
):
  /** 已提交的锁令牌：If 头里出现的 + Lock-Token 头。 */
  def submittedTokens: Set[String] =
    ifHeader.map(_.submittedTokens).getOrElse(Set.empty) ++ lockToken.toSet

enum TimeoutRequest:
  case Seconds(value: Long)
  case Infinite

enum RangeSpec:
  case FromTo(start: Long, end: Long)
  case From(start: Long)
  case Suffix(length: Long)

final case class ByteRange(start: Long, end: Long):
  def length: Long = end - start + 1

object RangeSpec:

  private val Pattern = """^bytes=(\d*)-(\d*)$""".r

  /** 只识别单个 bytes 区间；单位不支持或写成多段时返回 None，按 RFC 7233 忽略该头并返回完整内容。 */
  def parse(raw: String): Option[RangeSpec] =
    raw.trim match
      case Pattern(start, end) =>
        (Try(start.toLong).toOption, Try(end.toLong).toOption) match
          case (Some(s), Some(e)) if s <= e => Some(RangeSpec.FromTo(s, e))
          case (Some(s), None) if start.nonEmpty => Some(RangeSpec.From(s))
          case (None, Some(e)) if end.nonEmpty => Some(RangeSpec.Suffix(e))
          case _ => None
      case _ => None

  def resolve(spec: RangeSpec, size: Long): Either[WebDavError, ByteRange] =
    def unsatisfiable = WebDavError.RangeNotSatisfiable(s"区间超出资源大小 $size")
    spec match
      case RangeSpec.FromTo(start, end) =>
        if start >= size then Left(unsatisfiable) else Right(ByteRange(start, math.min(end, size - 1)))
      case RangeSpec.From(start) =>
        if start >= size then Left(unsatisfiable) else Right(ByteRange(start, size - 1))
      case RangeSpec.Suffix(length) =>
        if length <= 0 || size <= 0 then Left(unsatisfiable)
        else Right(ByteRange(math.max(0L, size - length), size - 1))

object WebDavHeaders:

  def parse(request: Request[IO]): Either[WebDavError, ParsedHeaders] =
    val headers = request.headers

    def raw(name: String): Option[String] =
      headers.get(CIString(name)).map(_.head.value.trim).filter(_.nonEmpty)

    for
      depth <- raw("Depth").traverse(parseDepth)
      overwrite <- raw("Overwrite").traverse(parseOverwrite)
      ifHeader <- raw("If").traverse(value => IfHeader.parse(value).left.map(WebDavError.BadRequest(_)))
    yield ParsedHeaders(
      depth = depth,
      destination = raw("Destination"),
      overwrite = overwrite,
      timeout = raw("Timeout").flatMap(parseTimeout),
      ifHeader = ifHeader,
      lockToken = raw("Lock-Token").map(stripAngles),
      ifMatch = raw("If-Match").map(ConditionalHeaders.parseEntityTags),
      ifNoneMatch = raw("If-None-Match").map(ConditionalHeaders.parseEntityTags),
      range = raw("Range").flatMap(RangeSpec.parse),
      contentType = raw("Content-Type"),
      ifModifiedSince = raw("If-Modified-Since").flatMap(HttpDates.parse),
      ifUnmodifiedSince = raw("If-Unmodified-Since").flatMap(HttpDates.parse),
      ifRange = raw("If-Range").flatMap(parseIfRange)
    )

  private def parseIfRange(raw: String): Option[IfRange] =
    val trimmed = raw.trim
    if trimmed.startsWith("W/") || trimmed.startsWith("\"") then Some(IfRange.EntityTag(trimmed))
    else HttpDates.parse(trimmed).map(IfRange.Date.apply)

  private def parseDepth(raw: String): Either[WebDavError, Depth] =
    Depth.parse(raw).toRight(WebDavError.BadRequest(s"非法的 Depth 头: $raw"))

  private def parseOverwrite(raw: String): Either[WebDavError, Boolean] =
    raw.toUpperCase match
      case "T" => Right(true)
      case "F" => Right(false)
      case _   => Left(WebDavError.BadRequest(s"非法的 Overwrite 头: $raw"))

  private def parseTimeout(raw: String): Option[TimeoutRequest] =
    raw.split(",").iterator.map(_.trim).flatMap {
      case "Infinite" => Some(TimeoutRequest.Infinite)
      case value if value.startsWith("Second-") =>
        Try(value.stripPrefix("Second-").toLong).toOption.filter(_ > 0).map(TimeoutRequest.Seconds(_))
      case _ => None
    }.nextOption()

  private def stripAngles(raw: String): String =
    raw.stripPrefix("<").stripSuffix(">").trim
