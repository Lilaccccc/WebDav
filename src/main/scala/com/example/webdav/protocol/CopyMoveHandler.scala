package com.example.webdav.protocol

import cats.effect.IO
import cats.syntax.all.*
import com.example.webdav.config.Permission
import com.example.webdav.error.WebDavError
import com.example.webdav.lock.Depth
import org.http4s.{Response, Status}

object CopyMoveHandler extends WebDavMethodHandler:

  def handle(ctx: WebDavContext): IO[Response[IO]] =
    val isMove = ctx.method == WebDavMethod.Move
    for
      raw <- IO.fromOption(ctx.headers.destination)(WebDavError.BadRequest("缺少 Destination 头"))
      target <- ctx.resolveDestination(raw)
      _ <- IO.raiseWhen(target.mount.path != ctx.mount.path)(
        WebDavError.BadGateway("暂不支持跨挂载点 COPY/MOVE")
      )
      _ <- IO.raiseWhen(target.webdavPath == ctx.path)(
        WebDavError.Forbidden("源和目标相同")
      )
      _ <- ctx.require(Permission.Read)
      _ <- ctx.requireWritable
      // MOVE 会让源资源消失，等价于删除：必须具备 delete 权限并遵守全局 allow-delete
      _ <- if isMove then ctx.require(Permission.Delete) else IO.unit
      _ <- IO.raiseWhen(isMove && !ctx.config.storage.allowDelete)(
        WebDavError.Forbidden("服务端禁止删除资源")
      )
      source <- ctx.storage.stat(ctx.storagePath).flatMap {
        case Some(found) => IO.pure(found)
        case None        => IO.raiseError(WebDavError.NotFound(s"资源不存在: ${ctx.path}"))
      }
      existing <- ctx.storage.stat(target.storagePath)
      overwrite = ctx.headers.overwrite.getOrElse(true)
      _ <- IO.raiseWhen(existing.isDefined && !overwrite)(
        WebDavError.PreconditionFailed("目标已存在且 Overwrite: F")
      )
      _ <- IO.raiseUnless(ctx.config.storage.allowCreate || existing.isDefined)(
        WebDavError.Forbidden("服务端禁止创建新资源")
      )
      _ <- IO.raiseWhen(existing.isDefined && !ctx.config.storage.allowOverwrite)(
        WebDavError.Forbidden("服务端禁止覆盖已有资源")
      )
      _ <- IO.raiseWhen(ctx.headers.depth.contains(Depth.Zero) && (isMove || source.isDirectory))(
        WebDavError.BadRequest("不支持 Depth: 0 的 COPY/MOVE")
      )
      // RFC 4918 §7.6：MOVE 会解除源上的锁，因此源与目标都要提交令牌；COPY 只要求目标。
      _ <- if isMove then ctx.requireLockToken(ctx.path) else IO.unit
      _ <- ctx.requireLockToken(target.webdavPath)
      _ <- ctx.evaluateIfHeader(ctx.path, Some(source.etag))
      _ <- ctx.evaluateIfHeader(target.webdavPath, existing.map(_.etag), forDestination = true)
      _ <- if isMove then ctx.storage.move(ctx.storagePath, target.storagePath, overwrite)
           else ctx.storage.copy(ctx.storagePath, target.storagePath, overwrite)
      _ <- existing.fold(IO.unit)(_ => ctx.props.delete(target.storagePath))
      _ <- if isMove then ctx.props.move(ctx.storagePath, target.storagePath)
           else ctx.props.copy(ctx.storagePath, target.storagePath)
    yield Responses.empty(if existing.isEmpty then Status.Created else Status.NoContent)
