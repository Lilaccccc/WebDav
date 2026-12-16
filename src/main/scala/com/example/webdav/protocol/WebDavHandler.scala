package com.example.webdav.protocol

import cats.effect.IO
import cats.syntax.all.*
import com.example.webdav.auth.Authenticator
import com.example.webdav.config.AppConfig
import com.example.webdav.error.WebDavError
import com.example.webdav.lock.LockManager
import com.example.webdav.storage.{CoordinatedResourceOperations, PathResolver, PropertyStore, ResourceOperations, Storage}
import org.http4s.{HttpRoutes, Request, Response, Status}
import org.typelevel.log4cats.Logger

final case class MountRuntime(storage: Storage, props: PropertyStore):
  val ops: ResourceOperations = new CoordinatedResourceOperations(storage, props)

/** 请求管线：方法判定 -> 认证 -> 路径解析 -> 头部解析 -> 具体方法处理器 -> 错误映射。 */
final class WebDavHandler(
    config: AppConfig,
    mounts: Map[String, MountRuntime],
    auth: Authenticator,
    locks: LockManager,
    resolver: PathResolver,
    log: Logger[IO]
):

  def routes: HttpRoutes[IO] = HttpRoutes.of[IO] { case request => handle(request) }

  private def handle(request: Request[IO]): IO[Response[IO]] =
    (for
      method <- methodOf(request)
      _ <- IO.raiseUnless(config.protocol.enabledMethods.contains(method.name))(
        WebDavError.MethodNotAllowed(s"方法未启用: ${method.name}", config.protocol.enabledMethods)
      )
      response <-
        if method == WebDavMethod.Options then IO.pure(OptionsHandler.response(config))
        else authenticated(request, method)
    yield response).handleErrorWith(recover)

  private def methodOf(request: Request[IO]): IO[WebDavMethod] =
    IO.fromOption(WebDavMethod.fromName(request.method.name))(
      WebDavError.NotImplemented(s"不支持的方法: ${request.method.name}")
    )

  private def authenticated(request: Request[IO], method: WebDavMethod): IO[Response[IO]] =
    for
      principal <- auth.authenticate(request).flatMap {
        case Some(found) => IO.pure(found)
        case None        => IO.raiseError(WebDavError.Unauthorized("需要认证", auth.realm))
      }
      resolved <- IO.fromEither(resolver.resolve(request.pathInfo.renderString))
      runtime <- IO.fromOption(mounts.get(resolved.mount.path))(
        WebDavError.Internal(s"挂载点未初始化: ${resolved.mount.path}")
      )
      headers <- IO.fromEither(WebDavHeaders.parse(request))
      ctx = WebDavContext(
        request = request,
        method = method,
        path = resolved.webdavPath,
        mount = resolved.mount,
        storagePath = resolved.storagePath,
        storage = runtime.storage,
        props = runtime.props,
        locks = locks,
        config = config,
        principal = principal,
        headers = headers,
        body = request.body,
        log = log,
        resolver = resolver
      )
      response <- handlerOf(method).handle(ctx)
    yield response

  private def handlerOf(method: WebDavMethod): WebDavMethodHandler = method match
    case WebDavMethod.Options                           => OptionsHandler
    case WebDavMethod.Get | WebDavMethod.Head           => ReadHandler
    case WebDavMethod.Put                               => PutHandler
    case WebDavMethod.Delete                            => DeleteHandler
    case WebDavMethod.MkCol                             => MkColHandler
    case WebDavMethod.PropFind | WebDavMethod.PropPatch => PropertyHandler
    case WebDavMethod.Copy | WebDavMethod.Move          => CopyMoveHandler
    case WebDavMethod.Lock | WebDavMethod.Unlock        => LockHandler

  private def recover(error: Throwable): IO[Response[IO]] = error match
    case dav: WebDavError => IO.pure(Responses.fromError(dav))
    case other =>
      log.error(other)(s"请求处理失败: ${other.getMessage}").as(Responses.empty(Status.InternalServerError))
