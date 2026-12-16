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
            log.info(s"${request.method.name} ${request.uri.renderString} -> ${response.status.code} (${millis}ms)")
          }
        }
      }
    }
