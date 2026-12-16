package com.example.webdav.protocol

import cats.effect.IO
import com.example.webdav.config.Permission
import com.example.webdav.error.WebDavError
import com.example.webdav.lock.{Depth, LockInfo}
import com.example.webdav.xml.XmlNode
import fs2.Stream
import org.http4s.{Response, Status}

import java.time.Instant
import scala.concurrent.duration.{FiniteDuration, *}

object LockHandler extends WebDavMethodHandler:

  def handle(ctx: WebDavContext): IO[Response[IO]] =
    ctx.method match
      case WebDavMethod.Lock   => lock(ctx)
      case WebDavMethod.Unlock => unlock(ctx)
      case other =>
        IO.raiseError(WebDavError.MethodNotAllowed(s"不支持的方法: ${other.name}", Set("LOCK", "UNLOCK")))

  private def lock(ctx: WebDavContext): IO[Response[IO]] =
    for
      _ <- ctx.requireWritable
      body <- Bodies.collect(ctx.body, ctx.config.storage.maxXmlBytes)
      current <- ctx.storage.stat(ctx.storagePath)
      _ <- ctx.evaluateIfHeader(ctx.path, current.map(_.etag))
      timeout = timeoutOf(ctx)
      response <- if Bodies.isBlank(body) then refresh(ctx, timeout) else create(ctx, body, current, timeout)
    yield response

  /** 空请求体的 LOCK 是刷新：令牌必须已经提交，否则无法判断客户端想刷新哪把锁。 */
  private def refresh(ctx: WebDavContext, timeout: Option[FiniteDuration]): IO[Response[IO]] =
    for
      token <- IO.fromOption(submittedToken(ctx))(WebDavError.BadRequest("刷新锁必须提交锁令牌"))
      info <- ctx.locks.refresh(token, timeout)
      now <- IO.realTimeInstant
      href <- ctx.lockHref(info)
    yield lockResponse(info, href, now, Status.Ok)

  private def create(
      ctx: WebDavContext,
      body: Array[Byte],
      current: Option[com.example.webdav.storage.FileResource],
      timeout: Option[FiniteDuration]
  ): IO[Response[IO]] =
    for
      request <- IO.blocking(XmlCodec.parseLockInfo(body)).flatMap { parsed =>
        IO.fromEither(parsed.left.map(WebDavError.BadRequest(_)))
      }
      _ <- validate(request)
      depth = ctx.headers.depth.getOrElse(Depth.Infinity)
      created <- if current.isEmpty then createLockNull(ctx) else IO.pure(false)
      info <- ctx.locks.lock(ctx.path, request.owner, depth, timeout)
      now <- IO.realTimeInstant
      href <- ctx.lockHref(info)
    yield lockResponse(info, href, now, if created then Status.Created else Status.Ok)

  /** 只实现 RFC 4918 要求的 exclusive write 锁；shared 锁需要冲突矩阵，收益远低于复杂度。 */
  private def validate(request: XmlCodec.LockRequest): IO[Unit] =
    if request.scope.equalsIgnoreCase("exclusive") && request.lockType.equalsIgnoreCase("write") then IO.unit
    else
      IO.raiseError(
        WebDavError.NotImplemented(
          s"只支持 exclusive write 锁，收到 scope=${request.scope} type=${request.lockType}"
        )
      )

  /** lock-null 资源：客户端先加锁再写入时，服务端必须先把空资源建出来，否则锁无从附着。 */
  private def createLockNull(ctx: WebDavContext): IO[Boolean] =
    for
      _ <- IO.raiseUnless(ctx.config.storage.allowCreate)(WebDavError.Forbidden("服务端禁止创建新资源"))
      parent <- ctx.storage.stat(parentOf(ctx.storagePath))
      _ <- IO.raiseUnless(parent.exists(_.isDirectory))(
        WebDavError.Conflict(s"父目录不存在: ${ctx.path}")
      )
      _ <- ctx.storage.write(ctx.storagePath, Stream.empty.covary[IO], ctx.maxFileSize)
    yield true

  private def unlock(ctx: WebDavContext): IO[Response[IO]] =
    for
      _ <- ctx.require(Permission.Write)
      _ <- ctx.requireNotReadOnly
      token <- IO.fromOption(submittedToken(ctx))(WebDavError.BadRequest("UNLOCK 必须提交锁令牌"))
      _ <- ctx.locks.unlock(ctx.path, token)
    yield Responses.empty(Status.NoContent)

  private def lockResponse(info: LockInfo, href: String, now: Instant, status: Status): Response[IO] =
    val node = XmlNode.dav("prop")(XmlCodec.lockDiscovery(List(XmlCodec.activeLock(info, href, now))))
    Responses.xml(status, node, Responses.lockToken(info.token))

  private def submittedToken(ctx: WebDavContext): Option[String] =
    ctx.headers.lockToken.orElse(ctx.headers.ifHeader.flatMap(_.submittedTokens.headOption))

  private def timeoutOf(ctx: WebDavContext): Option[FiniteDuration] =
    ctx.headers.timeout match
      case Some(TimeoutRequest.Seconds(value)) => Some(value.seconds)
      case Some(TimeoutRequest.Infinite)       => Some(ctx.config.protocol.lock.maxTimeout)
      case None                                => None

  private def parentOf(storagePath: String): String =
    val idx = storagePath.lastIndexOf('/')
    if idx <= 0 then "" else storagePath.substring(0, idx)
