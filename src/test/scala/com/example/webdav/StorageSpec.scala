package com.example.webdav

import cats.effect.IO
import cats.syntax.all.*
import com.example.webdav.config.{MountConfig, StorageConfig}
import com.example.webdav.error.WebDavError
import com.example.webdav.storage.{LocalStorage, PathResolver, Storage}
import fs2.Stream
import munit.CatsEffectSuite
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.concurrent.duration.{DurationInt, FiniteDuration}
import scala.jdk.CollectionConverters.*

class StorageSpec extends CatsEffectSuite:

  private val log = Slf4jLogger.getLogger[IO]

  private def withStorage[A](f: (Storage, Path) => IO[A]): IO[A] =
    withStorageConfig(followSymlinks = false)(f)

  private def withStorageConfig[A](followSymlinks: Boolean)(f: (Storage, Path) => IO[A]): IO[A] =
    for
      dir <- IO.blocking(Files.createTempDirectory("webdav-storage-"))
      storage <- LocalStorage
        .resource(MountConfig("/dav", dir, readOnly = false, maxFileSize = None), StorageConfig(
          maxFileSize = 1024 * 1024,
          allowCreate = true,
          allowDelete = true,
          allowOverwrite = true,
          followSymlinks = followSymlinks,
          maxPropfindEntries = 100,
          maxXmlBytes = 64 * 1024
        ), log)
        .use(IO.pure)
      result <- f(storage, dir)
      _ <- IO.blocking(deleteRecursively(dir))
    yield result

  private def createSymlinkOrSkip(link: Path, target: Path): IO[Boolean] =
    IO.blocking {
      try
        Files.createSymbolicLink(link, target)
        true
      catch
        case _: UnsupportedOperationException => false
        case _: java.nio.file.FileSystemException => false
        case _: SecurityException => false
    }

  private def deleteRecursively(target: Path): Unit =
    if Files.exists(target) then
      val stream = Files.walk(target)
      try
        val sorted = stream.sorted(java.util.Comparator.reverseOrder())
        sorted.forEach(path => Files.delete(path))
      finally stream.close()

  private def bytes(value: String): Stream[IO, Byte] =
    Stream.emits(value.getBytes(StandardCharsets.UTF_8).toVector)

  private def readAll(stream: Stream[IO, Byte]): IO[String] =
    stream.compile.toVector.map(v => new String(v.toArray, StandardCharsets.UTF_8))

  test("写入后可读取，stat 能给出大小与 etag") {
    withStorage { (storage, _) =>
      for
        _ <- storage.write("a.txt", bytes("hello"), 1024)
        resource <- storage.stat("a.txt")
        content <- readAll(storage.read("a.txt"))
      yield
        assertEquals(content, "hello")
        assertEquals(resource.map(_.size), Some(5L))
        assert(resource.exists(_.etag.startsWith("W/")))
        assertEquals(resource.map(_.isDirectory), Some(false))
    }
  }

  test("超过上限的写入会被中断并抛出 413") {
    withStorage { (storage, _) =>
      storage.write("big.bin", bytes("x" * 100), maxBytes = 10).attempt.map {
        case Left(error: WebDavError.PayloadTooLarge) => assertEquals(error.status.code, 413)
        case other                                    => fail(s"期望 PayloadTooLarge，实际 $other")
      }
    }
  }

  test("目录列举不包含保留元数据目录，并按名称排序") {
    withStorage { (storage, root) =>
      for
        _ <- storage.createDirectory("dir")
        _ <- storage.write("dir/b.txt", bytes("b"), 1024)
        _ <- storage.write("dir/a.txt", bytes("a"), 1024)
        _ <- IO.blocking(Files.createDirectory(root.resolve(".webdav-props")))
        children <- storage.list("dir")
      yield assertEquals(children.map(_.name), List("a.txt", "b.txt"))
    }
  }

  test("copy 与 move 遵循 overwrite 开关") {
    withStorage { (storage, _) =>
      for
        _ <- storage.write("a.txt", bytes("a"), 1024)
        _ <- storage.write("b.txt", bytes("b"), 1024)
        denied <- storage.copy("a.txt", "b.txt", overwrite = false).attempt
        _ <- storage.copy("a.txt", "b.txt", overwrite = true)
        copied <- readAll(storage.read("b.txt"))
        _ <- storage.move("a.txt", "c.txt", overwrite = false)
        moved <- readAll(storage.read("c.txt"))
        sourceGone <- storage.stat("a.txt")
      yield
        assert(denied.isLeft)
        assertEquals(copied, "a")
        assertEquals(moved, "a")
        assertEquals(sourceGone, None)
    }
  }

  test("删除集合会连同子资源一起删除，根目录不可删") {
    withStorage { (storage, _) =>
      for
        _ <- storage.createDirectory("dir")
        _ <- storage.write("dir/a.txt", bytes("a"), 1024)
        _ <- storage.delete("dir")
        gone <- storage.stat("dir/a.txt")
        rootDenied <- storage.delete("").attempt
      yield
        assertEquals(gone, None)
        assert(rootDenied.isLeft)
    }
  }

  test("路径解析拒绝 ..、反斜杠与盘符前缀") {
    val resolver = new PathResolver(List(MountConfig("/dav", Path.of("."), readOnly = false, maxFileSize = None)))
    assert(resolver.resolve("/dav/../secret").isLeft)
    assert(resolver.resolve("/dav/a\\b").isLeft)
    assert(resolver.resolve("/dav/C:/windows").isLeft)
    assert(resolver.resolve("/other/a").isLeft)
    assertEquals(resolver.resolve("/dav/a%20b.txt").map(_.storagePath), Right("a b.txt"))
  }

  test("百分号编码的 href 可以往返") {
    assertEquals(PathResolver.encodePath("/dav/a b.txt"), "/dav/a%20b.txt")
    assertEquals(PathResolver.encodePath("/dav/中文.txt"), "/dav/%E4%B8%AD%E6%96%87.txt")
  }

  test("时长与大小配置解析") {
    import com.example.webdav.config.ConfigValues
    assertEquals(ConfigValues.parseMemorySize("512MB"), Right(512L * 1024 * 1024))
    assertEquals(ConfigValues.parseDuration("5m"), Right(FiniteDuration(5 * 60 * 1000, java.util.concurrent.TimeUnit.MILLISECONDS)))
    assert(ConfigValues.parseMemorySize("abc").isLeft)
    assert(ConfigValues.parseDuration("10x").isLeft)
  }

  test("保留目录名不会被当成普通资源访问") {
    val resolver = new PathResolver(List(MountConfig("/dav", Path.of("."), readOnly = false, maxFileSize = None)))
    assert(resolver.resolve("/dav/.webdav-props/x").isLeft)
  }

  private def leftoverNames(root: Path): List[String] =
    val stream = Files.list(root)
    try stream.iterator().asScala.map(_.getFileName.toString).filter(_.startsWith(".webdav-")).toList
    finally stream.close()

  test("路径段里的编码斜杠与非法 UTF-8 被拒绝") {
    val resolver = new PathResolver(List(MountConfig("/dav", Path.of("."), readOnly = false, maxFileSize = None)))
    assert(resolver.resolve("/dav/a%2Fb").isLeft)
    assert(resolver.resolve("/dav/%FF%FE").isLeft)
  }

  test("并发写入同一路径只会留下某一次完整内容，且不留临时文件") {
    withStorage { (storage, root) =>
      val bodies = (1 to 8).map(index => "x" * 2000 + index).toList
      for
        _ <- bodies.map(body => storage.write("a.txt", bytes(body), 1024 * 1024)).parSequence
        content <- readAll(storage.read("a.txt"))
        leftovers <- IO.blocking(leftoverNames(root))
      yield
        assert(bodies.contains(content))
        assertEquals(leftovers, Nil)
    }
  }

  test("COPY 覆盖目录时旧目标里的多余文件不会残留") {
    withStorage { (storage, root) =>
      for
        _ <- storage.createDirectory("src")
        _ <- storage.write("src/a.txt", bytes("a"), 1024)
        _ <- storage.createDirectory("dst")
        _ <- storage.write("dst/stale.txt", bytes("stale"), 1024)
        _ <- storage.copy("src", "dst", overwrite = true)
        children <- storage.list("dst")
        leftovers <- IO.blocking(leftoverNames(root))
      yield
        assertEquals(children.map(_.name), List("a.txt"))
        assertEquals(leftovers, Nil)
    }
  }

  test("MOVE 覆盖目录后目标只剩源内容，且不留备份文件") {
    withStorage { (storage, root) =>
      for
        _ <- storage.createDirectory("src")
        _ <- storage.write("src/a.txt", bytes("a"), 1024)
        _ <- storage.createDirectory("dst")
        _ <- storage.write("dst/stale.txt", bytes("stale"), 1024)
        _ <- storage.move("src", "dst", overwrite = true)
        children <- storage.list("dst")
        leftovers <- IO.blocking(leftoverNames(root))
      yield
        assertEquals(children.map(_.name), List("a.txt"))
        assertEquals(leftovers, Nil)
    }
  }

  test("createEmptyIfAbsent 只在不存在时创建，不覆盖已有内容") {
    withStorage { (storage, _) =>
      for
        first <- storage.createEmptyIfAbsent("new.txt")
        _ <- storage.write("new.txt", bytes("data"), 1024)
        second <- storage.createEmptyIfAbsent("new.txt")
        content <- readAll(storage.read("new.txt"))
      yield
        assert(first)
        assert(!second)
        assertEquals(content, "data")
    }
  }

  test("存储层并发 MOVE 与写入同一路径不会丢失数据或留下临时文件") {
    withStorage { (storage, root) =>
      for
        _ <- storage.write("a.txt", bytes("old"), 1024)
        _ <- (storage.move("a.txt", "b.txt", overwrite = true),
              storage.write("a.txt", bytes("new"), 1024)).parTupled
        b <- storage.stat("b.txt").flatMap {
          case Some(_) => readAll(storage.read("b.txt"))
          case None    => IO.pure("<missing>")
        }
        a <- storage.stat("a.txt").flatMap {
          case Some(_) => readAll(storage.read("a.txt"))
          case None    => IO.pure("<missing>")
        }
        leftovers <- IO.blocking(leftoverNames(root))
      yield
        assert(Set("old", "new").contains(b))
        assert(a == "<missing>" || a == "new")
        assertEquals(leftovers, Nil)
    }
  }

  test("follow-symlinks=false 时符号链接的 stat/GET/PUT/COPY/MOVE 一律拒绝") {
    withStorageConfig(followSymlinks = false) { (storage, root) =>
      for
        _ <- storage.write("target.txt", bytes("target"), 1024)
        created <- createSymlinkOrSkip(root.resolve("link.txt"), Path.of("target.txt"))
        _ <- if !created then IO.unit
             else
               for
                 statResult <- storage.stat("link.txt").attempt
                 readResult <- readAll(storage.read("link.txt")).attempt
                 writeResult <- storage.write("link.txt", bytes("x"), 1024).attempt
                 copyResult <- storage.copy("link.txt", "copy.txt", overwrite = true).attempt
                 moveResult <- storage.move("link.txt", "moved.txt", overwrite = true).attempt
               yield
                 assert(statResult.left.exists(_.isInstanceOf[WebDavError.Forbidden]))
                 assert(readResult.isLeft)
                 assert(writeResult.isLeft)
                 assert(copyResult.isLeft)
                 assert(moveResult.isLeft)
      yield ()
    }
  }

  test("follow-symlinks=true 时允许根目录内符号链接且拒绝逃逸根目录") {
    withStorageConfig(followSymlinks = true) { (storage, root) =>
      for
        _ <- storage.write("target.txt", bytes("target"), 1024)
        created <- createSymlinkOrSkip(root.resolve("link.txt"), Path.of("target.txt"))
        result <- if !created then IO.unit
                  else
                    for
                      statResource <- storage.stat("link.txt")
                      readContent <- readAll(storage.read("link.txt"))
                      _ <- storage.write("link.txt", bytes("updated"), 1024)
                      targetContent <- readAll(storage.read("target.txt"))
                      _ <- storage.copy("link.txt", "copy.txt", overwrite = true)
                      copyContent <- readAll(storage.read("copy.txt"))
                      _ <- storage.move("link.txt", "moved.txt", overwrite = true)
                      movedContent <- readAll(storage.read("moved.txt"))
                      linkAfterMove <- storage.stat("link.txt")
                      outsideDir <- IO.blocking(Files.createTempDirectory("webdav-outside-"))
                      outsideFile = outsideDir.resolve("outside.txt")
                      _ <- IO.blocking(Files.writeString(outsideFile, "outside"))
                      escapeLink <- createSymlinkOrSkip(root.resolve("escape.txt"), outsideFile)
                      escapeResult <- if !escapeLink then IO.pure(())
                                      else
                                        for
                                          escapeStat <- storage.stat("escape.txt").attempt
                                          escapeRead <- readAll(storage.read("escape.txt")).attempt
                                        yield
                                          assert(escapeStat.isLeft)
                                          assert(escapeRead.isLeft)
                      _ <- IO.blocking(deleteRecursively(outsideDir))
                    yield
                      assertEquals(statResource.map(_.size), Some(6L))
                      assertEquals(readContent, "target")
                      assertEquals(targetContent, "updated")
                      assertEquals(copyContent, "updated")
                      assertEquals(movedContent, "updated")
                      assertEquals(linkAfterMove, None)
                      escapeResult
      yield result
    }
  }
