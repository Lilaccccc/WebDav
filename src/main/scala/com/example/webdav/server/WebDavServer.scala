package com.example.webdav.server

import cats.effect.{IO, Resource}
import com.comcast.ip4s.{Host, Port}
import com.example.webdav.config.AppConfig
import org.http4s.HttpApp
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.Server
import org.typelevel.log4cats.Logger

object WebDavServer:

  def resource(config: AppConfig, app: HttpApp[IO], log: Logger[IO]): Resource[IO, Server] =
    for
      host <- Resource.eval(
        IO.fromOption(Host.fromString(config.server.host))(
          new IllegalArgumentException(s"无法解析监听地址: ${config.server.host}")
        )
      )
      port <- Resource.eval(
        IO.fromOption(Port.fromInt(config.server.port))(
          new IllegalArgumentException(s"端口号非法: ${config.server.port}")
        )
      )
      server <- EmberServerBuilder
        .default[IO]
        .withHost(host)
        .withPort(port)
        .withHttpApp(app)
        .withMaxConnections(config.server.maxConnections)
        .withShutdownTimeout(config.server.shutdownTimeout)
        .withLogger(org.typelevel.log4cats.slf4j.Slf4jLogger.getLogger[IO])
        .build
      _ <- Resource.eval(log.info(s"WebDAV 服务已启动: ${server.baseUri}"))
    yield server
