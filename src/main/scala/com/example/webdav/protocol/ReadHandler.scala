package com.example.webdav.protocol

import cats.effect.IO
import com.example.webdav.config.Permission
import com.example.webdav.error.WebDavError
import com.example.webdav.storage.FileResource
import org.http4s.{Header, Response, Status}
import org.typelevel.ci.CIStringSyntax

import java.nio.charset.StandardCharsets

object ReadHandler extends WebDavMethodHandler:

  private val OctetStream = "application/octet-stream"

  def handle(ctx: WebDavContext): IO[Response[IO]] =
    for
      _ <- ctx.require(Permission.Read)
      resource <- ctx.storage.stat(ctx.storagePath).flatMap {
        case Some(found) => IO.pure(found)
        case None        => IO.raiseError(WebDavError.NotFound(s"资源不存在: ${ctx.path}"))
      }
      _ <- ctx.evaluateIfHeader(ctx.path, Some(resource.etag))
      response <- if resource.isDirectory then listing(ctx) else file(ctx, resource)
    yield if ctx.method == WebDavMethod.Head then Responses.withoutBody(response) else response

  private def file(ctx: WebDavContext, resource: FileResource): IO[Response[IO]] =
    val commonHeaders = List(
      Responses.etag(resource.etag),
      Responses.lastModified(resource.lastModified),
      Header.Raw(ci"Accept-Ranges", "bytes")
    )
    val contentType = resource.contentType.getOrElse(OctetStream)
    val etag = resource.etag
    val lastModified = resource.lastModified

    // RFC 9110 §13.2：If-Match -> If-Unmodified-Since -> If-None-Match -> If-Modified-Since -> If-Range
    val ifMatchFails = ConditionalHeaders.ifMatchFails(ctx.headers.ifMatch, Some(etag), exists = true)
    val unmodifiedSinceFails =
      ctx.headers.ifMatch.isEmpty &&
        ConditionalHeaders.ifUnmodifiedSinceFails(ctx.headers.ifUnmodifiedSince, Some(lastModified), exists = true)
    val noneMatch = ConditionalHeaders.ifNoneMatchMatches(ctx.headers.ifNoneMatch, Some(etag), exists = true)
    val modifiedSinceHit =
      ctx.headers.ifNoneMatch.isEmpty &&
        ConditionalHeaders.ifModifiedSinceNotModified(ctx.headers.ifModifiedSince, Some(lastModified), exists = true)

    if ifMatchFails || unmodifiedSinceFails then
      IO.raiseError(WebDavError.PreconditionFailed("If-Match 或 If-Unmodified-Since 条件不成立"))
    else if noneMatch || modifiedSinceHit then
      IO.pure(Responses.empty(Status.NotModified, commonHeaders*))
    else
      val effectiveRange = ctx.headers.range.filter { _ =>
        ctx.headers.ifRange.forall(ir => ConditionalHeaders.ifRangeMatches(ir, etag, lastModified))
      }
      effectiveRange match
        case None =>
          IO.pure(
            Responses.stream(
              Status.Ok,
              ctx.storage.read(ctx.storagePath),
              Some(resource.size),
              contentType,
              commonHeaders*
            )
          )
        case Some(spec) =>
          RangeSpec.resolve(spec, resource.size) match
            case Left(_) =>
              IO.pure(
                Responses.empty(
                  Status.RangeNotSatisfiable,
                  Header.Raw(ci"Content-Range", s"bytes */${resource.size}")
                )
              )
            case Right(range) =>
              val body = ctx.storage.read(ctx.storagePath).drop(range.start).take(range.length)
              IO.pure(
                Responses.stream(
                  Status.PartialContent,
                  body,
                  Some(range.length),
                  contentType,
                  (Header.Raw(ci"Content-Range", s"bytes ${range.start}-${range.end}/${resource.size}") :: commonHeaders)*
                )
              )

  /** 集合的 GET 没有标准定义，返回一个可点击的 HTML 列表，方便浏览器直接浏览。 */
  private def listing(ctx: WebDavContext): IO[Response[IO]] =
    ctx.storage.list(ctx.storagePath).map { children =>
      val rows = children.map { child =>
        val name = if child.isDirectory then child.name + "/" else child.name
        val href = ctx.hrefOf(child.path, child.isDirectory)
        s"""      <li><a href="${escapeAttr(href)}">${escapeText(name)}</a></li>"""
      }
      val parent =
        if ctx.storagePath.isEmpty then Nil
        else
          val up = ctx.hrefOf(parentPath(ctx.storagePath), isDirectory = true)
          List(s"""      <li><a href="${escapeAttr(up)}">..</a></li>""")
      val html =
        s"""<!DOCTYPE html>
           |<html lang="zh-CN">
           |<head><meta charset="utf-8"><title>${escapeText(ctx.path)}</title></head>
           |<body>
           |  <h1>${escapeText(ctx.path)}</h1>
           |  <ul>
           |${(parent ++ rows).mkString("\n")}
           |  </ul>
           |</body>
           |</html>
           |""".stripMargin
      Responses.bytes(Status.Ok, html.getBytes(StandardCharsets.UTF_8), "text/html; charset=utf-8")
    }

  private def parentPath(storagePath: String): String =
    val idx = storagePath.lastIndexOf('/')
    if idx <= 0 then "" else storagePath.substring(0, idx)

  private def escapeText(value: String): String =
    value.flatMap {
      case '&' => "&amp;"
      case '<' => "&lt;"
      case '>' => "&gt;"
      case c   => c.toString
    }

  private def escapeAttr(value: String): String =
    value.flatMap {
      case '&' => "&amp;"
      case '<' => "&lt;"
      case '"' => "&quot;"
      case c   => c.toString
    }
