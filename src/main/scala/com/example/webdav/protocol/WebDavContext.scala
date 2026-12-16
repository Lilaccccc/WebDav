package com.example.webdav.protocol

import cats.effect.IO
import cats.syntax.all.*
import com.example.webdav.auth.Principal
import com.example.webdav.config.{AppConfig, MountConfig, Permission}
import com.example.webdav.error.WebDavError
import com.example.webdav.lock.{LockInfo, LockManager}
import com.example.webdav.storage.{FileResource, PathResolver, PropertyStore, Storage}
import fs2.Stream
import org.http4s.{Request, Response}
import org.typelevel.log4cats.Logger

/** 请求级别的上下文：路径解析、认证、权限、锁、存储都准备好之后交给具体方法处理器。 */
final case class WebDavContext(
    request: Request[IO],
    method: WebDavMethod,
    path: String,
    mount: MountConfig,
    storagePath: String,
    storage: Storage,
    props: PropertyStore,
    locks: LockManager,
    config: AppConfig,
    principal: Principal,
    headers: ParsedHeaders,
    body: Stream[IO, Byte],
    log: Logger[IO],
    resolver: PathResolver
):

  def maxFileSize: Long = mount.effectiveMaxFileSize(config.storage)

  def webdavPathOf(storagePath: String): String =
    if storagePath.isEmpty then mount.path
    else if mount.path == "/" then "/" + storagePath
    else mount.path + "/" + storagePath

  def hrefOf(storagePath: String, isDirectory: Boolean): String =
    val encoded = PathResolver.encodePath(webdavPathOf(storagePath))
    if isDirectory && !encoded.endsWith("/") then encoded + "/" else encoded

  /** WebDAV 路径 -> 挂载内相对路径，用于把锁根路径换算回存储层。 */
  def storagePathOf(webdavPath: String): String =
    if webdavPath == mount.path then ""
    else if mount.path == "/" then webdavPath.stripPrefix("/")
    else webdavPath.stripPrefix(mount.path + "/")

  /** lockdiscovery 里的 lockroot 需要带尾斜杠的 href，而锁根可能是集合也可能不是。 */
  def lockHref(lock: LockInfo): IO[String] =
    val storagePath = storagePathOf(lock.path)
    storage.stat(storagePath).map(resource => hrefOf(storagePath, resource.exists(_.isDirectory)))

  def require(permission: Permission): IO[Unit] =
    for
      _ <- IO.raiseUnless(principal.canAccess(mount.path))(
        WebDavError.Forbidden(s"当前用户无权访问挂载点 ${mount.path}")
      )
      _ <- IO.raiseUnless(principal.has(permission))(
        WebDavError.Forbidden(s"当前用户缺少 $permission 权限")
      )
    yield ()

  def requireNotReadOnly: IO[Unit] =
    IO.raiseWhen(mount.readOnly)(WebDavError.Forbidden(s"挂载点 ${mount.path} 为只读"))

  def requireWritable: IO[Unit] = require(Permission.Write) *> requireNotReadOnly

  /** 被锁资源必须提交对应锁令牌；锁的覆盖范围包含祖先集合的深度锁。 */
  def requireLockToken(path: String): IO[Unit] =
    locks.findEffectiveLock(path).flatMap {
      case Some(lock) =>
        IO.raiseUnless(headers.submittedTokens.contains(lock.token))(
          WebDavError.Locked(s"资源已被锁定: $path", Some("lock-token-submitted"))
        )
      case None => IO.unit
    }

  def evaluateIfHeader(path: String, etag: Option[String], forDestination: Boolean = false): IO[Unit] =
    headers.ifHeader match
      case None => IO.unit
      case Some(ifHeader) =>
        for
          tokens <- locks.locksOn(path).map(_.map(_.token).toSet)
          satisfied =
            if forDestination then ifHeader.evaluateForDestination(path, etag, tokens)
            else ifHeader.evaluate(path, etag, tokens)
          _ <- IO.raiseUnless(satisfied)(
            WebDavError.PreconditionFailed("If 头条件不成立")
          )
        yield ()

  def checkConditionalWrite(current: Option[FileResource]): IO[Unit] =
    val exists = current.isDefined
    val etag = current.map(_.etag)
    IO.raiseWhen(ConditionalHeaders.ifMatchFails(headers.ifMatch, etag, exists))(
      WebDavError.PreconditionFailed("If-Match 条件不成立")
    ) *> IO.raiseWhen(ConditionalHeaders.ifNoneMatchFails(headers.ifNoneMatch, etag, exists))(
      WebDavError.PreconditionFailed("If-None-Match 条件不成立")
    )

  /** Destination 可能是绝对 URL 或路径；统一取出路径部分后交给 PathResolver，跨挂载点由调用方判定。 */
  def resolveDestination(raw: String): IO[DestinationTarget] =
    IO.fromEither(
      DestinationHeader
        .pathOf(raw)
        .flatMap(resolver.resolve)
        .map(resolved => DestinationTarget(resolved.mount, resolved.storagePath, resolved.webdavPath))
    )

trait WebDavMethodHandler:
  def handle(ctx: WebDavContext): IO[Response[IO]]

final case class DestinationTarget(mount: MountConfig, storagePath: String, webdavPath: String)

object DestinationHeader:

  def pathOf(raw: String): Either[WebDavError, String] =
    val trimmed = raw.trim
    val schemeIdx = trimmed.indexOf("://")
    val withPath =
      if schemeIdx > 0 then
        val afterScheme = trimmed.substring(schemeIdx + 3)
        val slash = afterScheme.indexOf('/')
        if slash < 0 then "/" else afterScheme.substring(slash)
      else trimmed
    val withoutFragment = withPath.split("#", 2)(0)
    val withoutQuery = withoutFragment.split("\\?", 2)(0)
    if !withoutQuery.startsWith("/") then Left(WebDavError.BadRequest(s"非法的 Destination 头: $raw"))
    else Right(withoutQuery)

object Bodies:

  /** 读入请求体，超过上限立刻中断，避免把超大 XML 或超大空请求体读进内存。 */
  def collect(stream: Stream[IO, Byte], max: Long): IO[Array[Byte]] =
    for
      buffer <- IO.ref(new java.io.ByteArrayOutputStream())
      _ <- stream.chunks.evalMap { chunk =>
        buffer.get.flatMap { out =>
          if out.size().toLong + chunk.size.toLong > max then
            IO.raiseError(WebDavError.PayloadTooLarge(s"请求体超过 $max 字节"))
          else buffer.update(current => { current.write(chunk.toArray); current })
        }
      }.compile.drain
      bytes <- buffer.get.map(_.toByteArray)
    yield bytes

  def isBlank(bytes: Array[Byte]): Boolean =
    bytes.isEmpty || new String(bytes, java.nio.charset.StandardCharsets.UTF_8).trim.isEmpty
