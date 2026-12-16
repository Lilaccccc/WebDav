package com.example.webdav.storage

import com.example.webdav.config.MountConfig
import com.example.webdav.error.WebDavError

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.charset.{CharacterCodingException, CodingErrorAction, StandardCharsets}

final case class ResolvedPath(
    mount: MountConfig,
    /** 挂载内相对路径，根为 "" */
    storagePath: String,
    /** 解码并规范化后的 WebDAV 路径，形如 /public/a.txt，锁与 href 都以它为准 */
    webdavPath: String
)

/** 请求 URI 路径 -> 挂载点 + 存储相对路径。负责百分号解码、路径规范化与最长前缀挂载匹配。 */
final class PathResolver(mounts: List[MountConfig]):

  private val ordered = mounts.sortBy(mount => -mount.path.length)
  private val DrivePrefix = "^[A-Za-z]:.*".r

  def resolve(encodedPath: String): Either[WebDavError, ResolvedPath] =
    for
      segments <- decodeSegments(encodedPath)
      resolved <- matchMount(segments)
    yield resolved

  private def decodeSegments(encodedPath: String): Either[WebDavError, List[String]] =
    val raw = if encodedPath.startsWith("/") then encodedPath else "/" + encodedPath
    val parts = raw.split("/", -1).toList.drop(1).filter(_.nonEmpty)
    val decoded = parts.foldLeft[Either[WebDavError, List[String]]](Right(Nil)) { (acc, part) =>
      for
        decodedSoFar <- acc
        segment <- decodeSegment(part)
      yield decodedSoFar :+ segment
    }
    decoded.flatMap { segments =>
      val illegal = segments.find(segment =>
        segment == "." || segment == ".." ||
          segment.exists(c => c == '\u0000' || c == '\\') ||
          DrivePrefix.matches(segment)
      )
      illegal match
        case Some(bad) => Left(WebDavError.Forbidden(s"路径包含非法片段: $bad"))
        case None      => Right(segments)
    }

  private def decodeSegment(segment: String): Either[WebDavError, String] =
    if !segment.contains('%') then Right(segment)
    else
      val out = new ByteArrayOutputStream(segment.length)
      var i = 0
      var failure: Option[String] = None
      while i < segment.length && failure.isEmpty do
        val c = segment.charAt(i)
        if c == '%' then
          if i + 2 < segment.length && isHex(segment.charAt(i + 1)) && isHex(segment.charAt(i + 2)) then
            out.write(Integer.parseInt(segment.substring(i + 1, i + 3), 16))
            i += 3
          else
            failure = Some(s"非法的百分号编码: $segment")
        else
          val cp = segment.codePointAt(i)
          out.write(Character.toString(cp).getBytes(StandardCharsets.UTF_8))
          i += Character.charCount(cp)
      failure match
        case Some(msg) => Left(WebDavError.BadRequest(msg))
        case None =>
          decodeUtf8(out.toByteArray).flatMap { decoded =>
            // %2F 解码出的斜杠会把一个路径段变成两层，必须拒绝
            if decoded.contains('/') then Left(WebDavError.Forbidden(s"路径段不能包含编码的斜杠: $segment"))
            else Right(decoded)
          }

  private def decodeUtf8(bytes: Array[Byte]): Either[WebDavError, String] =
    try
      Right(
        StandardCharsets.UTF_8
          .newDecoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT)
          .decode(ByteBuffer.wrap(bytes))
          .toString
      )
    catch case _: CharacterCodingException => Left(WebDavError.BadRequest("路径包含非法的 UTF-8 编码"))

  private def isHex(c: Char): Boolean =
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

  private def matchMount(segments: List[String]): Either[WebDavError, ResolvedPath] =
    val path = "/" + segments.mkString("/")
    ordered.find { mount =>
      mount.path == "/" || path == mount.path || path.startsWith(mount.path + "/")
    } match
      case None => Left(WebDavError.NotFound(s"没有匹配的挂载点: $path"))
      case Some(mount) =>
        val rest = if mount.path == "/" then segments else segments.drop(mount.path.count(_ == '/'))
        if rest.headOption.contains(PropertyStore.ReservedDir) then
          Left(WebDavError.NotFound(s"资源不存在: $path"))
        else Right(ResolvedPath(mount, rest.mkString("/"), path))

object PathResolver:

  /** 解码并规范化后的 WebDAV 路径，供 If 头资源标签比较等场景使用。 */
  def decodeWebdavPath(encodedPath: String): Either[WebDavError, String] =
    new PathResolver(Nil).decodeSegments(encodedPath).map(segments => "/" + segments.mkString("/"))

  private val Unreserved = (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ "-._~").toSet

  /** 生成响应里的 href：逐段百分号编码，保留 '/'。 */
  def encodePath(path: String): String =
    path
      .split("/", -1)
      .map(encodeSegment)
      .mkString("/")

  private def encodeSegment(segment: String): String =
    val bytes = segment.getBytes(StandardCharsets.UTF_8)
    val sb = new StringBuilder(segment.length)
    bytes.foreach { b =>
      val c = (b & 0xff).toChar
      if Unreserved.contains(c) then sb.append(c)
      else sb.append("%" + f"${b & 0xff}%02X")
    }
    sb.toString
