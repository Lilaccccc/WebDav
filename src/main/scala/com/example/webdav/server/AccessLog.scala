package com.example.webdav.server

import cats.data.{Kleisli, OptionT}
import cats.effect.IO
import cats.syntax.all.*
import org.http4s.{HttpRoutes, Request, Response}
import org.typelevel.log4cats.Logger

object AccessLog:

  def apply(routes: HttpRoutes[IO], log: Logger[IO]): HttpRoutes[IO] =
    Kleisli { (request: Request[IO]) =>
      OptionT.liftF(IO.monotonic).flatMap { started =>
        routes.run(request).semiflatTap { (response: Response[IO]) =>
          IO.monotonic.flatMap { finished =>
            val millis = (finished - started).toMillis
            // 只记路径不记 query，避免以后引入签名 URL / 临时令牌时把敏感参数写进日志
            log.info(s"${request.method.name} ${request.uri.path.renderString} -> ${response.status.code} (${millis}ms)")
          }
        }
      }
    }
