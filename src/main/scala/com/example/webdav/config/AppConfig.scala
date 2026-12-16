package com.example.webdav.config

import java.nio.file.Path
import scala.concurrent.duration.{DurationInt, FiniteDuration}

final case class AppConfig(
    server: ServerConfig,
    storage: StorageConfig,
    auth: AuthConfig,
    mounts: List[MountConfig],
    protocol: ProtocolConfig,
    logging: LoggingConfig
)

final case class ServerConfig(
    host: String,
    port: Int,
    shutdownTimeout: FiniteDuration,
    maxConnections: Int
)

final case class StorageConfig(
    maxFileSize: Long,
    allowCreate: Boolean,
    allowDelete: Boolean,
    allowOverwrite: Boolean,
    followSymlinks: Boolean,
    maxPropfindEntries: Int,
    maxXmlBytes: Long,
    maxPropertiesPerResource: Int = 1000,
    maxPropertyBytes: Long = 64L * 1024,
    maxPropertiesBytes: Long = 256L * 1024
)

final case class MountConfig(
    path: String,
    root: Path,
    readOnly: Boolean,
    maxFileSize: Option[Long]
):
  def effectiveMaxFileSize(global: StorageConfig): Long =
    maxFileSize.getOrElse(global.maxFileSize)

enum Permission:
  case Read, Write, Delete

final case class UserConfig(
    username: String,
    password: Option[String],
    passwordHash: Option[String],
    passwordEnv: Option[String],
    permissions: Set[Permission],
    mounts: Option[Set[String]]
):
  def allowsMount(mountPath: String): Boolean =
    mounts.forall(_.contains(mountPath))

final case class AuthConfig(
    enabled: Boolean,
    realm: String,
    users: List[UserConfig]
)

final case class LockConfig(
    enabled: Boolean,
    defaultTimeout: FiniteDuration,
    maxTimeout: FiniteDuration
)

final case class ProtocolConfig(
    enabledMethods: Set[String],
    allowInfiniteDepth: Boolean,
    lock: LockConfig
)

object ProtocolConfig:
  val AllMethods: Set[String] = Set(
    "OPTIONS", "GET", "HEAD", "PUT", "DELETE", "PROPFIND", "PROPPATCH",
    "MKCOL", "COPY", "MOVE", "LOCK", "UNLOCK"
  )
  val DefaultLockTimeout: FiniteDuration = 300.seconds
  val MaxLockTimeout: FiniteDuration = 3600.seconds

final case class LoggingConfig(
    level: String,
    accessLog: Boolean
)
