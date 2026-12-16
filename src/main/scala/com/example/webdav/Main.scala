package com.example.webdav

import cats.effect.{ExitCode, IO, IOApp, Resource}
import cats.effect.metrics.CpuStarvationWarningMetrics
import cats.syntax.all.*
import ch.qos.logback.classic.{Level, Logger as LogbackLogger}
import com.example.webdav.auth.Authenticator
import com.example.webdav.config.{ConfigLoader, StorageConfig}
import com.example.webdav.lock.LockManager
import com.example.webdav.protocol.{MountRuntime, WebDavHandler}
import com.example.webdav.server.{AccessLog, WebDavServer}
import com.example.webdav.storage.{FilePropertyStore, LocalStorage, PathResolver, PropertyLimits}
import org.slf4j.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.file.{Path, Paths}

object Main extends IOApp:

  /** 关闭 Cats Effect 的 CPU 饥饿 stderr 提示；如需排查阻塞调用可改为记录到日志。 */
  override protected def onCpuStarvationWarn(metrics: CpuStarvationWarningMetrics): IO[Unit] = IO.unit

  def run(args: List[String]): IO[ExitCode] =
    program(args).use(_ => IO.never).as(ExitCode.Success)

  private def program(args: List[String]): Resource[IO, Unit] =
    for
      configPath <- Resource.eval(parseArgs(args))
      config <- Resource.eval(ConfigLoader.load(configPath))
      _ <- Resource.eval(IO.blocking(applyLogLevel(config.logging.level)))
      log = Slf4jLogger.getLogger[IO]
      mounts <- config.mounts.traverse { mount =>
        LocalStorage.resource(mount, config.storage, log).flatMap { storage =>
          Resource.eval(FilePropertyStore.create(storage.realRoot, propertyLimits(config.storage))).map { props =>
            mount.path -> MountRuntime(storage, props)
          }
        }
      }
      _ <- Resource.eval(log.info(s"已加载挂载点: ${mounts.map(_._1).mkString(", ")}"))
      locks <- LockManager.resource(config.protocol.lock)
      auth <- Authenticator.resource(config.auth, log)
      handler = new WebDavHandler(config, mounts.toMap, auth, locks, new PathResolver(config.mounts), log)
      routes = if config.logging.accessLog then AccessLog(handler.routes, log) else handler.routes
      _ <- WebDavServer.resource(config, routes.orNotFound, log)
    yield ()

  private def parseArgs(args: List[String]): IO[Option[Path]] =
    args match
      case "--config" :: value :: _           => IO.pure(Some(Paths.get(value)))
      case flag :: _ if flag.startsWith("--config=") => IO.pure(Some(Paths.get(flag.stripPrefix("--config="))))
      case _                                  => IO.pure(None)

  /** logback 的根级别在启动时按配置覆盖，避免改日志级别必须改配置文件。 */
  private def applyLogLevel(level: String): Unit =
    LoggerFactory.getLogger(org.slf4j.Logger.ROOT_LOGGER_NAME) match
      case logback: LogbackLogger => logback.setLevel(Level.toLevel(level, Level.INFO))
      case _                      => ()

  private def propertyLimits(storage: StorageConfig): PropertyLimits =
    PropertyLimits(
      maxPerResource = storage.maxPropertiesPerResource,
      maxPropertyBytes = storage.maxPropertyBytes,
      maxTotalBytes = storage.maxPropertiesBytes,
      maxMetadataBytes = math.max(1024L * 1024, storage.maxPropertiesBytes * 2)
    )
