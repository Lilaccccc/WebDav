package com.example.webdav.protocol

import cats.effect.IO
import cats.syntax.all.*
import com.example.webdav.config.Permission
import com.example.webdav.error.WebDavError
import com.example.webdav.lock.Depth
import org.http4s.{Response, Status}

object PutHandler extends WebDavMethodHandler:

  def handle(ctx: WebDavContext): IO[Response[IO]] =
    for
      _ <- ctx.requireWritable
      response <- ctx.storage.withPathLocks(List(ctx.storagePath)) {
        for
          current <- ctx.storage.stat(ctx.storagePath)
          _ <- IO.raiseWhen(current.exists(_.isDirectory))(
            WebDavError.MethodNotAllowed(
              s"不能覆盖集合: ${ctx.path}",
              Set("PROPFIND", "GET", "HEAD", "DELETE")
            )
          )
          _ <- ctx.evaluateIfHeader(ctx.path, current.map(_.etag))
          _ <- ctx.checkConditionalWrite(current)
          _ <- ctx.requireLockToken(ctx.path)
          _ <- IO.raiseUnless(ctx.config.storage.allowCreate || current.isDefined)(
            WebDavError.Forbidden("服务端禁止创建新资源")
          )
          _ <- IO.raiseWhen(current.isDefined && !ctx.config.storage.allowOverwrite)(
            WebDavError.Forbidden("服务端禁止覆盖已有资源")
          )
          _ <- ctx.request.contentLength.traverse_ { declared =>
            IO.raiseWhen(declared > ctx.maxFileSize)(
              WebDavError.PayloadTooLarge(s"内容大小超过限制 ${ctx.maxFileSize} 字节")
            )
          }
          _ <- ctx.storage.write(ctx.storagePath, ctx.body, ctx.maxFileSize)
          updated <- ctx.storage.stat(ctx.storagePath)
        yield Responses.empty(
          if current.isEmpty then Status.Created else Status.NoContent,
          updated.map(resource => Responses.etag(resource.etag)).toList*
        )
      }
    yield response

object DeleteHandler extends WebDavMethodHandler:

  def handle(ctx: WebDavContext): IO[Response[IO]] =
    for
      _ <- ctx.require(Permission.Delete)
      _ <- ctx.requireNotReadOnly
      _ <- IO.raiseUnless(ctx.config.storage.allowDelete)(WebDavError.Forbidden("服务端禁止删除"))
      response <- ctx.storage.withPathLocks(List(ctx.storagePath)) {
        for
          current <- ctx.storage.stat(ctx.storagePath).flatMap {
            case Some(found) => IO.pure(found)
            case None        => IO.raiseError(WebDavError.NotFound(s"资源不存在: ${ctx.path}"))
          }
          _ <- ctx.evaluateIfHeader(ctx.path, Some(current.etag))
          _ <- ctx.checkConditionalWrite(Some(current))
          _ <- ctx.requireLockToken(ctx.path)
          _ <- IO.raiseWhen(current.isDirectory && ctx.headers.depth.exists(_ != Depth.Infinity))(
            WebDavError.BadRequest("删除集合时 Depth 必须是 infinity")
          )
          _ <- ctx.ops.delete(ctx.storagePath)
        yield Responses.empty(Status.NoContent)
      }
    yield response

object MkColHandler extends WebDavMethodHandler:

  def handle(ctx: WebDavContext): IO[Response[IO]] =
    for
      _ <- ctx.requireWritable
      _ <- IO.raiseUnless(ctx.config.storage.allowCreate)(WebDavError.Forbidden("服务端禁止创建新资源"))
      response <- ctx.storage.withPathLocks(List(ctx.storagePath)) {
        for
          _ <- ctx.requireLockToken(ctx.path)
          _ <- ctx.evaluateIfHeader(ctx.path, None)
          body <- Bodies.collect(ctx.body, ctx.config.storage.maxXmlBytes)
          _ <- IO.raiseUnless(Bodies.isBlank(body))(
            WebDavError.UnsupportedMediaType("MKCOL 不接受请求体")
          )
          _ <- ctx.storage.createDirectory(ctx.storagePath)
        yield Responses.empty(Status.Created)
      }
    yield response
