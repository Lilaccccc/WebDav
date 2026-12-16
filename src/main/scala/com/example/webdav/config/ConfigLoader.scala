package com.example.webdav.config

import cats.effect.IO
import com.typesafe.config.{Config, ConfigFactory}
import pureconfig.ConfigSource

import ConfigReaders.given
import java.nio.file.{Files, Path}

object ConfigLoader:

  /** 优先级：命令行 --config 文件 > 环境变量（application.conf 里的 ${?ENV}）> classpath 默认配置。 */
  def load(configPath: Option[Path]): IO[AppConfig] =
    for
      raw <- IO.blocking(buildConfig(configPath))
      app <- IO.fromEither(
        ConfigSource
          .fromConfig(raw)
          .load[AppConfig]
          .left
          .map(failures => new IllegalArgumentException(s"配置解析失败:\n${failures.prettyPrint()}"))
      )
      _ <- IO.fromEither(validate(app).left.map(msg => new IllegalArgumentException(s"配置校验失败:\n$msg")))
    yield app

  private def buildConfig(configPath: Option[Path]): Config =
    val base = ConfigFactory.load()
    val merged = configPath match
      case Some(path) =>
        if !Files.isRegularFile(path) then
          throw new IllegalArgumentException(s"配置文件不存在或不是普通文件: $path")
        ConfigFactory.parseFile(path.toFile).withFallback(base)
      case None => base
    val resolved = merged.resolve()
    if !resolved.hasPath("webdav") then
      throw new IllegalArgumentException("配置缺少顶层 webdav 段")
    resolved.getConfig("webdav")

  def validate(config: AppConfig): Either[String, Unit] =
    val errors = List(
      Option.when(config.server.host.isBlank)("server.host 不能为空"),
      Option.when(config.server.port < 1 || config.server.port > 65535)(
        s"server.port 必须在 1-65535 之间，当前 ${config.server.port}"
      ),
      Option.when(config.server.maxConnections < 1)("server.max-connections 必须大于 0"),
      Option.when(config.server.shutdownTimeout.toMillis < 0)("server.shutdown-timeout 不能为负"),
      Option.when(config.storage.maxFileSize < 1)("storage.max-file-size 必须大于 0"),
      Option.when(config.storage.maxPropfindEntries < 1)("storage.max-propfind-entries 必须大于 0"),
      Option.when(config.storage.maxXmlBytes < 1)("storage.max-xml-size 必须大于 0"),
      Option.when(config.storage.maxPropertiesPerResource < 1)("storage.max-properties-per-resource 必须大于 0"),
      Option.when(config.storage.maxPropertyBytes < 1)("storage.max-property-size 必须大于 0"),
      Option.when(config.storage.maxPropertiesBytes < 1)("storage.max-properties-size 必须大于 0"),
      Option.when(config.storage.maxPropertyBytes > config.storage.maxPropertiesBytes)(
        "storage.max-property-size 不能大于 storage.max-properties-size"
      ),
      Option.when(config.mounts.isEmpty)("至少需要配置一个 mount"),
      Option.when(config.protocol.enabledMethods.isEmpty)("protocol.enabled-methods 不能为空"),
      Option.when(!config.protocol.enabledMethods.subsetOf(ProtocolConfig.AllMethods))(
        s"protocol.enabled-methods 含未知方法: ${config.protocol.enabledMethods -- ProtocolConfig.AllMethods}"
      ),
      Option.when(config.protocol.lock.defaultTimeout.toMillis <= 0)("protocol.lock.default-timeout 必须大于 0"),
      Option.when(config.protocol.lock.maxTimeout < config.protocol.lock.defaultTimeout)(
        "protocol.lock.max-timeout 不能小于 default-timeout"
      ),
      Option.when(!Set("TRACE", "DEBUG", "INFO", "WARN", "ERROR").contains(config.logging.level))(
        s"logging.level 只能是 TRACE/DEBUG/INFO/WARN/ERROR，当前 ${config.logging.level}"
      )
    ).flatten ++ mountErrors(config) ++ authErrors(config)

    if errors.isEmpty then Right(())
    else Left(errors.mkString("\n  - ", "\n  - ", ""))

  private def mountErrors(config: AppConfig): List[String] =
    val paths = config.mounts.map(_.path)
    val duplicates = paths.groupBy(identity).filter(_._2.size > 1).keys.toList.sorted
    val invalid = config.mounts.map(_.path).filterNot { p =>
      p.startsWith("/") && (p == "/" || !p.endsWith("/")) && !p.contains("//") && p.split('/').drop(1).forall { seg =>
        seg.nonEmpty && seg != "." && seg != ".."
      }
    }
    val negativeSize = config.mounts.filter(_.maxFileSize.exists(_ < 1)).map(_.path)

    duplicates.map(p => s"mount.path 重复: $p") ++
      invalid.map(p => s"mount.path 非法（必须以 / 开头、不能有 . 或 ..、不能有连续斜杠、不能以 / 结尾）: $p") ++
      negativeSize.map(p => s"mount 的 max-file-size 必须大于 0: $p")

  private def authErrors(config: AppConfig): List[String] =
    if !config.auth.enabled then Nil
    else
      val mountPaths = config.mounts.map(_.path).toSet
      val noUsers = Option.when(config.auth.users.isEmpty)("auth.enabled=true 时至少需要一个用户")
      val perUser = config.auth.users.flatMap { user =>
        val credentials = List(user.password, user.passwordHash, user.passwordEnv).flatten
        val credError =
          if credentials.isEmpty then Some(s"用户 ${user.username} 缺少 password / password-hash / password-env 之一")
          else if credentials.size > 1 then Some(s"用户 ${user.username} 同时配置了多种密码来源")
          else None
        val permError = Option.when(user.permissions.isEmpty)(s"用户 ${user.username} 没有配置任何权限")
        val mountError = user.mounts
          .map(_.diff(mountPaths))
          .filter(_.nonEmpty)
          .map(unknown => s"用户 ${user.username} 的 mounts 引用了不存在的挂载点: ${unknown.mkString(", ")}")
        List(credError, permError).flatten ++ mountError
      }
      val duplicateUsers = config.auth.users
        .groupBy(_.username)
        .filter(_._2.size > 1)
        .keys
        .toList
        .sorted
        .map(u => s"用户名重复: $u")

      List(noUsers).flatten ++ perUser ++ duplicateUsers
