package com.example.webdav.protocol

import cats.effect.IO
import com.example.webdav.config.AppConfig
import org.http4s.{Header, Response, Status}
import org.typelevel.ci.CIStringSyntax

/** OPTIONS 不需要认证也不需要解析路径：Windows 资源管理器与 macOS Finder 在登录前就会探测 DAV 能力。 */
object OptionsHandler extends WebDavMethodHandler:

  def handle(ctx: WebDavContext): IO[Response[IO]] = IO.pure(response(ctx.config))

  def response(config: AppConfig): Response[IO] =
    Responses.empty(
      Status.Ok,
      Header.Raw(ci"DAV", "1,2"),
      Header.Raw(ci"Allow", config.protocol.enabledMethods.toList.sorted.mkString(", ")),
      Header.Raw(ci"MS-Author-Via", "DAV")
    )
