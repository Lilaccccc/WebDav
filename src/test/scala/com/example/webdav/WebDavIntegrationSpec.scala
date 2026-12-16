package com.example.webdav

import cats.effect.IO
import com.example.webdav.auth.Authenticator
import com.example.webdav.config.*
import com.example.webdav.lock.LockManager
import com.example.webdav.protocol.{MountRuntime, WebDavHandler}
import com.example.webdav.storage.{FilePropertyStore, LocalStorage, PathResolver}
import fs2.Stream
import munit.CatsEffectSuite
import org.http4s.*
import org.typelevel.ci.{CIString, CIStringSyntax}
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.Base64
import scala.concurrent.duration.DurationInt

class WebDavIntegrationSpec extends CatsEffectSuite:

  private val log = Slf4jLogger.getLogger[IO]

  private def baseConfig(root: Path): AppConfig =
    AppConfig(
      server = ServerConfig("127.0.0.1", 0, 10.seconds, 64),
      storage = StorageConfig(
        maxFileSize = 1024 * 1024,
        allowCreate = true,
        allowDelete = true,
        allowOverwrite = true,
        followSymlinks = false,
        maxPropfindEntries = 100,
        maxXmlBytes = 64 * 1024
      ),
      auth = AuthConfig(enabled = false, realm = "test", users = Nil),
      mounts = List(MountConfig("/dav", root, readOnly = false, maxFileSize = None)),
      protocol = ProtocolConfig(
        ProtocolConfig.AllMethods,
        allowInfiniteDepth = true,
        LockConfig(enabled = true, 300.seconds, 3600.seconds)
      ),
      logging = LoggingConfig("INFO", accessLog = false)
    )

  private def withApp[A](modify: AppConfig => AppConfig = identity)(f: HttpApp[IO] => IO[A]): IO[A] =
    for
      dir <- IO.blocking(Files.createTempDirectory("webdav-http-"))
      config = modify(baseConfig(dir))
      storage <- LocalStorage.resource(config.mounts.head, config.storage, log).use(IO.pure)
      props <- FilePropertyStore.create(storage.realRoot)
      locks <- LockManager.resource(config.protocol.lock).use(IO.pure)
      auth <- Authenticator.resource(config.auth, log).use(IO.pure)
      handler = new WebDavHandler(
        config,
        Map(config.mounts.head.path -> MountRuntime(storage, props)),
        auth,
        locks,
        new PathResolver(config.mounts),
        log
      )
      result <- f(handler.routes.orNotFound)
      _ <- IO.blocking(deleteRecursively(dir))
    yield result

  private def deleteRecursively(target: Path): Unit =
    if Files.exists(target) then
      val stream = Files.walk(target)
      try
        val sorted = stream.sorted(java.util.Comparator.reverseOrder())
        sorted.forEach(path => Files.delete(path))
      finally stream.close()

  private def request(method: Method, path: String, headers: Header.Raw*): Request[IO] =
    Request[IO](method = method, uri = Uri.unsafeFromString(path)).withHeaders(headers.toList)

  private def withBody(request: Request[IO], body: String): Request[IO] =
    request.withBodyStream(Stream.emits(body.getBytes(StandardCharsets.UTF_8).toVector))

  private def raw(name: String, value: String): Header.Raw = Header.Raw(CIString(name), value)

  private def headerValue(response: Response[IO], name: String): Option[String] =
    response.headers.get(CIString(name)).map(_.head.value)

  private def bodyText(response: Response[IO]): IO[String] =
    response.body.compile.toVector.map(bytes => new String(bytes.toArray, StandardCharsets.UTF_8))

  test("PUT 新建返回 201，GET 能取回内容与 Content-Length") {
    withApp() { app =>
      for
        put <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "hello"))
        get <- app.run(request(Method.GET, "/dav/a.txt"))
        body <- bodyText(get)
      yield
        assertEquals(put.status, Status.Created)
        assertEquals(get.status, Status.Ok)
        assertEquals(body, "hello")
        assertEquals(headerValue(get, "Content-Length"), Some("5"))
        assert(headerValue(get, "ETag").exists(_.startsWith("W/")))
    }
  }

  test("PUT 覆盖返回 204，If-None-Match: * 命中已有资源返回 412") {
    withApp() { app =>
      for
        _ <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "first"))
        overwrite <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "second"))
        conditional <- app.run(
          withBody(request(Method.PUT, "/dav/a.txt", raw("If-None-Match", "*")), "third")
        )
        get <- app.run(request(Method.GET, "/dav/a.txt"))
        body <- bodyText(get)
      yield
        assertEquals(overwrite.status, Status.NoContent)
        assertEquals(conditional.status, Status.PreconditionFailed)
        assertEquals(body, "second")
    }
  }

  test("Range 请求返回 206 与 Content-Range，越界返回 416") {
    withApp() { app =>
      for
        _ <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "0123456789"))
        partial <- app.run(request(Method.GET, "/dav/a.txt", raw("Range", "bytes=2-4")))
        partialBody <- bodyText(partial)
        unsatisfiable <- app.run(request(Method.GET, "/dav/a.txt", raw("Range", "bytes=99-100")))
      yield
        assertEquals(partial.status, Status.PartialContent)
        assertEquals(partialBody, "234")
        assertEquals(headerValue(partial, "Content-Range"), Some("bytes 2-4/10"))
        assertEquals(headerValue(partial, "Content-Length"), Some("3"))
        assertEquals(unsatisfiable.status, Status.RangeNotSatisfiable)
    }
  }

  test("If-None-Match 命中时 GET 返回 304") {
    withApp() { app =>
      for
        _ <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "hello"))
        first <- app.run(request(Method.GET, "/dav/a.txt"))
        etag = headerValue(first, "ETag").getOrElse("")
        notModified <- app.run(request(Method.GET, "/dav/a.txt", raw("If-None-Match", etag)))
      yield assertEquals(notModified.status, Status.NotModified)
    }
  }

  test("MKCOL 创建集合，重复创建返回 405，带请求体返回 415") {
    withApp() { app =>
      for
        created <- app.run(request(Method.MKCOL, "/dav/dir"))
        again <- app.run(request(Method.MKCOL, "/dav/dir"))
        withBodyResponse <- app.run(withBody(request(Method.MKCOL, "/dav/dir2"), "<x/>"))
      yield
        assertEquals(created.status, Status.Created)
        assertEquals(again.status, Status.MethodNotAllowed)
        assertEquals(withBodyResponse.status, Status.UnsupportedMediaType)
    }
  }

  test("PROPFIND Depth: 1 返回 207 并包含自身与子资源") {
    withApp() { app =>
      for
        _ <- app.run(request(Method.MKCOL, "/dav/dir"))
        _ <- app.run(withBody(request(Method.PUT, "/dav/dir/a.txt"), "a"))
        response <- app.run(request(Method.PROPFIND, "/dav/dir", raw("Depth", "1")))
        body <- bodyText(response)
        missing <- app.run(request(Method.PROPFIND, "/dav/nope"))
      yield
        assertEquals(response.status, Status.MultiStatus)
        assert(body.contains("<D:multistatus"))
        assert(body.contains("/dav/dir/"))
        assert(body.contains("/dav/dir/a.txt"))
        assert(body.contains("<D:collection/>"))
        assertEquals(missing.status, Status.NotFound)
    }
  }

  test("关闭无限深度后 PROPFIND infinity 返回 403 propfind-finite-depth") {
    withApp(config => config.copy(protocol = config.protocol.copy(allowInfiniteDepth = false))) { app =>
      for
        _ <- app.run(request(Method.MKCOL, "/dav/dir"))
        response <- app.run(request(Method.PROPFIND, "/dav/dir"))
        body <- bodyText(response)
      yield
        assertEquals(response.status, Status.Forbidden)
        assert(body.contains("propfind-finite-depth"))
    }
  }

  test("PROPPATCH 写入死属性后 PROPFIND 能读到，改 DAV: 活属性返回 403") {
    val setDead =
      """<?xml version="1.0" encoding="utf-8"?>
        |<D:propertyupdate xmlns:D="DAV:" xmlns:Z="http://ns.example.com/">
        |  <D:set><D:prop><Z:author>me</Z:author></D:prop></D:set>
        |</D:propertyupdate>""".stripMargin
    val setProtected =
      """<?xml version="1.0" encoding="utf-8"?>
        |<D:propertyupdate xmlns:D="DAV:">
        |  <D:set><D:prop><D:getetag>hack</D:getetag></D:prop></D:set>
        |</D:propertyupdate>""".stripMargin
    val findAuthor =
      """<?xml version="1.0" encoding="utf-8"?>
        |<D:propfind xmlns:D="DAV:" xmlns:Z="http://ns.example.com/">
        |  <D:prop><Z:author/></D:prop>
        |</D:propfind>""".stripMargin

    withApp() { app =>
      for
        _ <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "hello"))
        patch <- app.run(withBody(request(Method.PROPPATCH, "/dav/a.txt"), setDead))
        protectedPatch <- app.run(withBody(request(Method.PROPPATCH, "/dav/a.txt"), setProtected))
        protectedBody <- bodyText(protectedPatch)
        find <- app.run(withBody(request(Method.PROPFIND, "/dav/a.txt", raw("Depth", "0")), findAuthor))
        findBody <- bodyText(find)
      yield
        assertEquals(patch.status, Status.MultiStatus)
        assertEquals(protectedPatch.status, Status.MultiStatus)
        assert(protectedBody.contains("403"))
        assert(protectedBody.contains("cannot-modify-protected-property"))
        assertEquals(find.status, Status.MultiStatus)
        assert(findBody.contains("author"))
        assert(findBody.contains("me"))
    }
  }

  test("COPY 新建返回 201，Overwrite: F 时返回 412；MOVE 后源消失") {
    withApp() { app =>
      for
        _ <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "a"))
        _ <- app.run(withBody(request(Method.PUT, "/dav/b.txt"), "b"))
        copied <- app.run(
          request(Method.COPY, "/dav/a.txt", raw("Destination", "/dav/c.txt"))
        )
        denied <- app.run(
          request(Method.COPY, "/dav/a.txt", raw("Destination", "/dav/b.txt"), raw("Overwrite", "F"))
        )
        moved <- app.run(
          request(Method.MOVE, "/dav/c.txt", raw("Destination", "http://localhost/dav/d.txt"))
        )
        source <- app.run(request(Method.GET, "/dav/c.txt"))
        target <- app.run(request(Method.GET, "/dav/d.txt"))
        targetBody <- bodyText(target)
      yield
        assertEquals(copied.status, Status.Created)
        assertEquals(denied.status, Status.PreconditionFailed)
        assertEquals(moved.status, Status.Created)
        assertEquals(source.status, Status.NotFound)
        assertEquals(targetBody, "a")
    }
  }

  test("DELETE 返回 204，之后 GET 返回 404") {
    withApp() { app =>
      for
        _ <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "a"))
        deleted <- app.run(request(Method.DELETE, "/dav/a.txt"))
        after <- app.run(request(Method.GET, "/dav/a.txt"))
      yield
        assertEquals(deleted.status, Status.NoContent)
        assertEquals(after.status, Status.NotFound)
    }
  }

  test("LOCK 之后未提交令牌的 PUT 返回 423，提交令牌后成功，重复 UNLOCK 返回 409") {
    val lockBody =
      """<?xml version="1.0" encoding="utf-8"?>
        |<D:lockinfo xmlns:D="DAV:">
        |  <D:lockscope><D:exclusive/></D:lockscope>
        |  <D:locktype><D:write/></D:locktype>
        |  <D:owner><D:href>http://example.com/me</D:href></D:owner>
        |</D:lockinfo>""".stripMargin

    withApp() { app =>
      for
        _ <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "a"))
        locked <- app.run(withBody(request(Method.LOCK, "/dav/a.txt"), lockBody))
        token = headerValue(locked, "Lock-Token").map(_.stripPrefix("<").stripSuffix(">")).getOrElse("")
        denied <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "b"))
        allowed <- app.run(
          withBody(request(Method.PUT, "/dav/a.txt", raw("If", s"(<$token>)")), "b")
        )
        unlocked <- app.run(request(Method.UNLOCK, "/dav/a.txt", raw("Lock-Token", s"<$token>")))
        again <- app.run(request(Method.UNLOCK, "/dav/a.txt", raw("Lock-Token", s"<$token>")))
        afterUnlock <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "c"))
      yield
        assertEquals(locked.status, Status.Ok)
        assert(token.startsWith("opaquelocktoken:"))
        assertEquals(denied.status, Status.Locked)
        assertEquals(allowed.status, Status.NoContent)
        assertEquals(unlocked.status, Status.NoContent)
        assertEquals(again.status, Status.Conflict)
        assertEquals(afterUnlock.status, Status.NoContent)
    }
  }

  test("启用认证时缺少凭据返回 401，OPTIONS 不需要认证") {
    val withAuth = (config: AppConfig) =>
      config.copy(auth =
        AuthConfig(
          enabled = true,
          realm = "test",
          users = List(
            UserConfig("u", Some("p"), None, None, Set(Permission.Read, Permission.Write, Permission.Delete), None)
          )
        )
      )

    withApp(withAuth) { app =>
      val credentials = Base64.getEncoder.encodeToString("u:p".getBytes(StandardCharsets.UTF_8))
      for
        anonymous <- app.run(request(Method.GET, "/dav/a.txt"))
        options <- app.run(request(Method.OPTIONS, "/dav"))
        authorized <- app.run(withBody(request(Method.PUT, "/dav/a.txt", raw("Authorization", s"Basic $credentials")), "a"))
      yield
        assertEquals(anonymous.status, Status.Unauthorized)
        assert(headerValue(anonymous, "WWW-Authenticate").exists(_.contains("realm=\"test\"")))
        assertEquals(options.status, Status.Ok)
        assertEquals(headerValue(options, "DAV"), Some("1,2"))
        assertEquals(authorized.status, Status.Created)
    }
  }

  test("未知方法返回 501，未启用的方法返回 405") {
    withApp(config =>
      config.copy(protocol = config.protocol.copy(enabledMethods = Set("OPTIONS", "GET", "HEAD", "PROPFIND")))
    ) { app =>
      for
        unknown <- app.run(request(Method.POST, "/dav/a.txt"))
        disabled <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "a"))
      yield
        assertEquals(unknown.status, Status.NotImplemented)
        assertEquals(disabled.status, Status.MethodNotAllowed)
        assert(headerValue(disabled, "Allow").exists(_.contains("PROPFIND")))
    }
  }

  test("保留元数据目录不可通过 URL 访问") {
    withApp() { app =>
      app.run(request(Method.PROPFIND, "/dav/.webdav-props/x")).map { response =>
        assertEquals(response.status, Status.NotFound)
      }
    }
  }

  test("只有读写权限的用户 MOVE 返回 403，COPY 仍然成功") {
    val withLimitedUser = (config: AppConfig) =>
      config.copy(auth =
        AuthConfig(
          enabled = true,
          realm = "test",
          users = List(
            UserConfig("u", Some("p"), None, None, Set(Permission.Read, Permission.Write), None)
          )
        )
      )

    withApp(withLimitedUser) { app =>
      val credentials = Base64.getEncoder.encodeToString("u:p".getBytes(StandardCharsets.UTF_8))
      val auth = raw("Authorization", s"Basic $credentials")
      for
        _ <- app.run(withBody(request(Method.PUT, "/dav/a.txt", auth), "a"))
        copied <- app.run(request(Method.COPY, "/dav/a.txt", raw("Destination", "/dav/b.txt"), auth))
        moved <- app.run(request(Method.MOVE, "/dav/a.txt", raw("Destination", "/dav/c.txt"), auth))
        source <- app.run(request(Method.GET, "/dav/a.txt", auth))
      yield
        assertEquals(copied.status, Status.Created)
        assertEquals(moved.status, Status.Forbidden)
        assertEquals(source.status, Status.Ok)
    }
  }

  test("PROPPATCH 同一请求里的 remove 与 set 一起生效") {
    val initial =
      """<?xml version="1.0" encoding="utf-8"?>
        |<D:propertyupdate xmlns:D="DAV:" xmlns:Z="http://ns.example.com/">
        |  <D:set><D:prop><Z:a>1</Z:a><Z:b>2</Z:b></D:prop></D:set>
        |</D:propertyupdate>""".stripMargin
    val patch =
      """<?xml version="1.0" encoding="utf-8"?>
        |<D:propertyupdate xmlns:D="DAV:" xmlns:Z="http://ns.example.com/">
        |  <D:remove><D:prop><Z:a/></D:prop></D:remove>
        |  <D:set><D:prop><Z:b>3</Z:b></D:prop></D:set>
        |</D:propertyupdate>""".stripMargin
    val find =
      """<?xml version="1.0" encoding="utf-8"?>
        |<D:propfind xmlns:D="DAV:" xmlns:Z="http://ns.example.com/">
        |  <D:prop><Z:a/><Z:b/></D:prop>
        |</D:propfind>""".stripMargin

    withApp() { app =>
      for
        _ <- app.run(withBody(request(Method.PUT, "/dav/a.txt"), "hello"))
        _ <- app.run(withBody(request(Method.PROPPATCH, "/dav/a.txt"), initial))
        _ <- app.run(withBody(request(Method.PROPPATCH, "/dav/a.txt"), patch))
        response <- app.run(withBody(request(Method.PROPFIND, "/dav/a.txt", raw("Depth", "0")), find))
        body <- bodyText(response)
      yield
        assertEquals(response.status, Status.MultiStatus)
        assert(body.contains(">3<"))
        assert(body.contains("404"))
    }
  }
