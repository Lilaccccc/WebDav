package com.example.webdav.config

import pureconfig.{ConfigCursor, ConfigReader}
import pureconfig.error.{CannotConvert, ConfigReaderFailures, ConvertFailure}

import java.nio.file.Paths
import scala.concurrent.duration.{DurationInt, FiniteDuration}

object ConfigReaders:

  private type Result[A] = Either[ConfigReaderFailures, A]

  private def at[A: ConfigReader](cur: ConfigCursor, key: String): Result[A] =
    cur.asObjectCursor.flatMap(_.atKey(key)).flatMap(summon[ConfigReader[A]].from)

  private def atOpt[A: ConfigReader](cur: ConfigCursor, key: String): Result[Option[A]] =
    cur.asObjectCursor.flatMap { obj =>
      if obj.keys.exists(_ == key) then obj.atKey(key).flatMap(summon[ConfigReader[A]].from).map(Some(_))
      else Right(None)
    }

  private def atOr[A: ConfigReader](cur: ConfigCursor, key: String, default: A): Result[A] =
    atOpt[A](cur, key).map(_.getOrElse(default))

  private def convertFailure(raw: String, expected: String, msg: String, key: String): ConfigReaderFailures =
    ConfigReaderFailures(ConvertFailure(CannotConvert(raw, expected, msg), None, key))

  private def sizeAt(cur: ConfigCursor, key: String, default: Long): Result[Long] =
    atOpt[String](cur, key).flatMap {
      case None => Right(default)
      case Some(raw) =>
        ConfigValues.parseMemorySize(raw).left.map(msg => convertFailure(raw, "memory-size", msg, key))
    }

  private def durationAt(cur: ConfigCursor, key: String, default: FiniteDuration): Result[FiniteDuration] =
    atOpt[String](cur, key).flatMap {
      case None => Right(default)
      case Some(raw) =>
        ConfigValues.parseDuration(raw).left.map(msg => convertFailure(raw, "duration", msg, key))
    }

  given ConfigReader[ServerConfig] = ConfigReader.fromCursor { cur =>
    for
      host <- atOr[String](cur, "host", "0.0.0.0")
      port <- atOr[Int](cur, "port", 8080)
      shutdownTimeout <- durationAt(cur, "shutdown-timeout", 10.seconds)
      maxConnections <- atOr[Int](cur, "max-connections", 256)
    yield ServerConfig(host, port, shutdownTimeout, maxConnections)
  }

  given ConfigReader[StorageConfig] = ConfigReader.fromCursor { cur =>
    for
      maxFileSize <- sizeAt(cur, "max-file-size", 1024L * 1024 * 1024)
      allowCreate <- atOr[Boolean](cur, "allow-create", true)
      allowDelete <- atOr[Boolean](cur, "allow-delete", true)
      allowOverwrite <- atOr[Boolean](cur, "allow-overwrite", true)
      followSymlinks <- atOr[Boolean](cur, "follow-symlinks", false)
      maxPropfindEntries <- atOr[Int](cur, "max-propfind-entries", 10000)
      maxXmlBytes <- sizeAt(cur, "max-xml-size", 1024L * 1024)
      maxPropertiesPerResource <- atOr[Int](cur, "max-properties-per-resource", 1000)
      maxPropertyBytes <- sizeAt(cur, "max-property-size", 64L * 1024)
      maxPropertiesBytes <- sizeAt(cur, "max-properties-size", 256L * 1024)
    yield StorageConfig(
      maxFileSize,
      allowCreate,
      allowDelete,
      allowOverwrite,
      followSymlinks,
      maxPropfindEntries,
      maxXmlBytes,
      maxPropertiesPerResource,
      maxPropertyBytes,
      maxPropertiesBytes
    )
  }

  given ConfigReader[MountConfig] = ConfigReader.fromCursor { cur =>
    for
      path <- at[String](cur, "path")
      root <- at[String](cur, "root")
      readOnly <- atOr[Boolean](cur, "read-only", false)
      maxFileSize <- atOpt[String](cur, "max-file-size").flatMap {
        case None => Right(None)
        case Some(raw) =>
          ConfigValues.parseMemorySize(raw).left
            .map(msg => convertFailure(raw, "memory-size", msg, "max-file-size"))
            .map(Some(_))
      }
      _ <- Either.cond(
        !root.isBlank,
        (),
        ConfigReaderFailures(ConvertFailure(CannotConvert(root, "root", "挂载根目录不能为空"), None, "root"))
      )
    yield MountConfig(path, Paths.get(root), readOnly, maxFileSize)
  }

  given ConfigReader[Permission] = ConfigReader.fromString[Permission] { raw =>
    raw.trim.toLowerCase match
      case "read"   => Right(Permission.Read)
      case "write"  => Right(Permission.Write)
      case "delete" => Right(Permission.Delete)
      case other    => Left(CannotConvert(other, "permission", "只能是 read / write / delete"))
  }

  given ConfigReader[UserConfig] = ConfigReader.fromCursor { cur =>
    for
      username <- at[String](cur, "username")
      password <- atOpt[String](cur, "password")
      passwordHash <- atOpt[String](cur, "password-hash")
      passwordEnv <- atOpt[String](cur, "password-env")
      permissions <- atOr[Set[Permission]](cur, "permissions", Set(Permission.Read))
      mounts <- atOpt[Set[String]](cur, "mounts")
    yield UserConfig(username, password, passwordHash, passwordEnv, permissions, mounts)
  }

  given ConfigReader[AuthConfig] = ConfigReader.fromCursor { cur =>
    for
      enabled <- atOr[Boolean](cur, "enabled", true)
      realm <- atOr[String](cur, "realm", "WebDAV")
      users <- atOr[List[UserConfig]](cur, "users", Nil)
    yield AuthConfig(enabled, realm, users)
  }

  given ConfigReader[LockConfig] = ConfigReader.fromCursor { cur =>
    for
      enabled <- atOr[Boolean](cur, "enabled", true)
      defaultTimeout <- durationAt(cur, "default-timeout", 300.seconds)
      maxTimeout <- durationAt(cur, "max-timeout", 3600.seconds)
    yield LockConfig(enabled, defaultTimeout, maxTimeout)
  }

  given ConfigReader[ProtocolConfig] = ConfigReader.fromCursor { cur =>
    for
      methods <- atOr[Set[String]](cur, "enabled-methods", ProtocolConfig.AllMethods)
      allowInfiniteDepth <- atOr[Boolean](cur, "allow-infinite-depth", false)
      lock <- atOpt[LockConfig](cur, "lock").map(_.getOrElse(LockConfig(true, ProtocolConfig.DefaultLockTimeout, ProtocolConfig.MaxLockTimeout)))
    yield ProtocolConfig(methods.map(_.toUpperCase), allowInfiniteDepth, lock)
  }

  given ConfigReader[LoggingConfig] = ConfigReader.fromCursor { cur =>
    for
      level <- atOr[String](cur, "level", "INFO")
      accessLog <- atOr[Boolean](cur, "access-log", true)
    yield LoggingConfig(level.toUpperCase, accessLog)
  }

  given ConfigReader[AppConfig] = ConfigReader.fromCursor { cur =>
    for
      server <- at[ServerConfig](cur, "server")
      storage <- at[StorageConfig](cur, "storage")
      auth <- at[AuthConfig](cur, "auth")
      mounts <- at[List[MountConfig]](cur, "mounts")
      protocol <- at[ProtocolConfig](cur, "protocol")
      logging <- at[LoggingConfig](cur, "logging")
    yield AppConfig(server, storage, auth, mounts, protocol, logging)
  }
