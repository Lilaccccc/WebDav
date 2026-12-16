package com.example.webdav.protocol

import cats.effect.IO
import cats.syntax.all.*
import com.example.webdav.auth.Principal
import com.example.webdav.config.{AppConfig, MountConfig, Permission}
import com.example.webdav.error.WebDavError
import com.example.webdav.lock.{LockInfo, LockManager}
import com.example.webdav.storage.{CoordinatedResourceOperations, FileResource, PathResolver, PropertyStore, ResourceOperations, Storage}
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

  val ops: ResourceOperations = new CoordinatedResourceOperations(storage, props)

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
    val lastModified = current.map(_.lastModified)
    IO.raiseWhen(ConditionalHeaders.ifMatchFails(headers.ifMatch, etag, exists))(
      WebDavError.PreconditionFailed("If-Match 条件不成立")
    ) *> IO.raiseWhen(
      headers.ifMatch.isEmpty &&
        ConditionalHeaders.ifUnmodifiedSinceFails(headers.ifUnmodifiedSince, lastModified, exists)
    )(
      WebDavError.PreconditionFailed("If-Unmodified-Since 条件不成立")
    ) *> IO.raiseWhen(ConditionalHeaders.ifNoneMatchFails(headers.ifNoneMatch, etag, exists))(
      WebDavError.PreconditionFailed("If-None-Match 条件不成立")
    )

  /** Destination 可能是绝对 URL 或路径；校验绝对 URL 的 scheme/host/port 后再交给 PathResolver。 */
  def resolveDestination(raw: String): IO[DestinationTarget] =
    IO.fromEither(
      DestinationHeader
        .parse(raw)
        .flatMap(parsed => DestinationHeader.validateAuthority(parsed, request).map(_ => parsed.path))
        .flatMap(resolver.resolve)
        .map(resolved => DestinationTarget(resolved.mount, resolved.storagePath, resolved.webdavPath))
    )

trait WebDavMethodHandler:
  def handle(ctx: WebDavContext): IO[Response[IO]]

final case class DestinationTarget(mount: MountConfig, storagePath: String, webdavPath: String)

object DestinationHeader:

  final case class Parsed(
      path: String,
      scheme: Option[String],
      host: Option[String],
      port: Option[Int]
  )

  def parse(raw: String): Either[WebDavError, Parsed] =
    val trimmed = raw.trim
    if trimmed.isEmpty then Left(WebDavError.BadRequest(s"非法的 Destination 头: $raw"))
    else
      org.http4s.Uri.fromString(trimmed) match
        case Left(_) => Left(WebDavError.BadRequest(s"非法的 Destination 头: $raw"))
        case Right(uri) =>
          val rawPath = uri.path.renderString
          val path = if rawPath.isEmpty then "/" else rawPath
          val absolute = uri.scheme.isDefined || uri.authority.isDefined
          if !path.startsWith("/") then Left(WebDavError.BadRequest(s"非法的 Destination 头: $raw"))
          else if !absolute then Right(Parsed(path, None, None, None))
          else
            for
              authority <- Either.fromOption(
                uri.authority,
                WebDavError.BadRequest(s"Destination 绝对 URL 缺少主机: $raw")
              )
              scheme <- Either.fromOption(
                uri.scheme.map(_.value.toLowerCase),
                WebDavError.BadRequest(s"Destination 绝对 URL 缺少协议: $raw")
              )
              _ <- Either.cond(
                scheme == "http" || scheme == "https",
                (),
                WebDavError.BadGateway(s"不支持的 Destination 协议: $scheme")
              )
              _ <- Either.cond(
                authority.userInfo.isEmpty,
                (),
                WebDavError.BadGateway("Destination 不允许包含用户信息")
              )
            yield Parsed(path, Some(scheme), Some(normalizeHost(authority.host.value)), authority.port)

  /** 校验绝对 URL 的目标 authority 是否与当前服务一致；不一致按 RFC 4918 §10.3 返回 502。 */
  def validateAuthority(parsed: Parsed, request: Request[IO]): Either[WebDavError, Unit] =
    parsed.host match
      case None => Right(())
      case Some(destHost) =>
        val destScheme = parsed.scheme.getOrElse("http")
        val destPort = parsed.port.getOrElse(defaultPort(destScheme))
        expectedAuthority(request) match
          case Some((requestScheme, requestHost, requestPort)) =>
            val effectiveScheme = requestScheme.getOrElse(destScheme)
            val effectivePort = requestPort.getOrElse(defaultPort(effectiveScheme))
            val hostMatches = normalizeHost(requestHost) == destHost
            val schemeMatches = requestScheme.forall(_ == destScheme)
            val portMatches = effectivePort == destPort
            if hostMatches && schemeMatches && portMatches then Right(())
            else Left(WebDavError.BadGateway(s"Destination 指向其他服务器: $destHost"))
          case None =>
            // 直接调用路由（无 Host 头且请求 URI 为相对路径）时，只接受回环地址且使用默认端口的目标
            val portMatches = parsed.port.forall(port => port == defaultPort(destScheme))
            if isLoopback(destHost) && portMatches then Right(())
            else Left(WebDavError.BadGateway(s"Destination 指向其他服务器: $destHost"))

  /** 兼容旧调用：只取路径部分，不做 authority 校验。 */
  def pathOf(raw: String): Either[WebDavError, String] = parse(raw).map(_.path)

  private def expectedAuthority(request: Request[IO]): Option[(Option[String], String, Option[Int])] =
    val fromUri =
      for
        host <- request.uri.host
      yield (request.uri.scheme.map(_.value.toLowerCase), host.value, request.uri.port)
    fromUri.orElse {
      request.headers.get[org.http4s.headers.Host].map { host =>
        (None, host.host, host.port)
      }
    }

  private def normalizeHost(raw: String): String =
    raw.trim.toLowerCase.stripPrefix("[").stripSuffix("]")

  private def defaultPort(scheme: String): Int =
    if scheme == "https" then 443 else 80

  private def isLoopback(host: String): Boolean =
    val normalized = normalizeHost(host)
    normalized == "localhost" ||
      normalized == "::1" ||
      normalized == "0:0:0:0:0:0:0:1" ||
      normalized.startsWith("127.")

object Bodies:

  /** 读入请求体，超过上限立刻中断，避免把超大 XML 或超大空请求体读进内存。 */
  def collect(stream: Stream[IO, Byte], max: Long): IO[Array[Byte]] =
    for
      out <- IO(new java.io.ByteArrayOutputStream())
      _ <- stream.chunks.evalMap { chunk =>
        if out.size().toLong + chunk.size.toLong > max then
          IO.raiseError(WebDavError.PayloadTooLarge(s"请求体超过 $max 字节"))
        else IO.blocking(out.write(chunk.toArray))
      }.compile.drain
    yield out.toByteArray

  def isBlank(bytes: Array[Byte]): Boolean =
    bytes.isEmpty || new String(bytes, java.nio.charset.StandardCharsets.UTF_8).trim.isEmpty
