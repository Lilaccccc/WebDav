package com.example.webdav

import cats.effect.IO
import com.example.webdav.config.*
import munit.CatsEffectSuite

import java.nio.file.Paths
import scala.concurrent.duration.{DurationInt, FiniteDuration}

class ConfigSpec extends CatsEffectSuite:

  private def baseConfig: AppConfig =
    AppConfig(
      server = ServerConfig("127.0.0.1", 8080, gracefulShutdown = true, 10.seconds, 128),
      storage = StorageConfig(1024, true, true, true, false, 100, 4096),
      auth = AuthConfig(enabled = false, realm = "test", users = Nil),
      mounts = List(MountConfig("/dav", Paths.get("."), readOnly = false, maxFileSize = None)),
      protocol = ProtocolConfig(ProtocolConfig.AllMethods, allowInfiniteDepth = true, LockConfig(true, 300.seconds, 3600.seconds)),
      logging = LoggingConfig("INFO", accessLog = false)
    )

  test("classpath 上的 application.conf 能解析并通过校验") {
    ConfigLoader.load(None).map { config =>
      assertEquals(config.server.port, 8080)
      assert(config.mounts.nonEmpty)
      assertEquals(config.protocol.enabledMethods, ProtocolConfig.AllMethods)
      assertEquals(config.storage.followSymlinks, false)
    }
  }

  test("端口越界被拒绝") {
    val config = baseConfig.copy(server = baseConfig.server.copy(port = 70000))
    assert(ConfigLoader.validate(config).isLeft)
  }

  test("未知方法名被拒绝") {
    val config = baseConfig.copy(protocol = baseConfig.protocol.copy(enabledMethods = Set("GET", "FROBNICATE")))
    assert(ConfigLoader.validate(config).isLeft)
  }

  test("重复挂载路径被拒绝") {
    val mount = baseConfig.mounts.head
    val config = baseConfig.copy(mounts = List(mount, mount.copy(root = Paths.get("./other"))))
    assert(ConfigLoader.validate(config).isLeft)
  }

  test("启用认证但没有用户被拒绝") {
    val config = baseConfig.copy(auth = AuthConfig(enabled = true, realm = "test", users = Nil))
    assert(ConfigLoader.validate(config).isLeft)
  }

  test("用户同时配置多种密码来源被拒绝") {
    val user = UserConfig(
      username = "u",
      password = Some("p"),
      passwordHash = None,
      passwordEnv = Some("ENV"),
      permissions = Set(Permission.Read),
      mounts = None
    )
    val config = baseConfig.copy(auth = AuthConfig(enabled = true, realm = "test", users = List(user)))
    assert(ConfigLoader.validate(config).isLeft)
  }

  test("用户引用不存在的挂载点被拒绝") {
    val user = UserConfig(
      username = "u",
      password = Some("p"),
      passwordHash = None,
      passwordEnv = None,
      permissions = Set(Permission.Read),
      mounts = Some(Set("/missing"))
    )
    val config = baseConfig.copy(auth = AuthConfig(enabled = true, realm = "test", users = List(user)))
    assert(ConfigLoader.validate(config).isLeft)
  }

  test("锁超时上限小于默认值被拒绝") {
    val config = baseConfig.copy(
      protocol = baseConfig.protocol.copy(lock = LockConfig(true, 300.seconds, FiniteDuration(60, java.util.concurrent.TimeUnit.SECONDS)))
    )
    assert(ConfigLoader.validate(config).isLeft)
  }

  test("合法配置通过校验") {
    assertEquals(ConfigLoader.validate(baseConfig), Right(()))
  }
