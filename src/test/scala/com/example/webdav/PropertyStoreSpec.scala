package com.example.webdav

import cats.effect.IO
import com.example.webdav.error.WebDavError
import com.example.webdav.storage.{DeadProperty, FilePropertyStore, PropertyLimits, PropertyStore}
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class PropertyStoreSpec extends CatsEffectSuite:

  private def withStore[A](f: (PropertyStore, Path) => IO[A]): IO[A] =
    for
      dir <- IO.blocking(Files.createTempDirectory("webdav-props-"))
      store <- FilePropertyStore.create(dir)
      result <- f(store, dir)
      _ <- IO.blocking(deleteRecursively(dir))
    yield result

  private def deleteRecursively(target: Path): Unit =
    if Files.exists(target) then
      val stream = Files.walk(target)
      try
        stream.sorted(java.util.Comparator.reverseOrder()).forEach(path => Files.delete(path))
      finally stream.close()

  private def metadataFiles(root: Path): List[String] =
    val dir = root.resolve(PropertyStore.ReservedDir)
    if !Files.isDirectory(dir) then Nil
    else
      val stream = Files.list(dir)
      try stream.iterator().asScala.map(_.getFileName.toString).toList
      finally stream.close()

  test("update 在一次调用里同时生效 set 与 remove") {
    withStore { (store, _) =>
      for
        _ <- store.set("a.txt", List(DeadProperty("ns", "old", "<old/>"), DeadProperty("ns", "keep", "<keep/>")))
        _ <- store.update("a.txt", List(DeadProperty("ns", "new", "<new/>")), List("ns" -> "old"))
        props <- store.get("a.txt")
      yield assertEquals(props.map(_.name).toSet, Set("keep", "new"))
    }
  }

  test("属性删空后元数据文件被清理，且不留临时文件") {
    withStore { (store, root) =>
      for
        _ <- store.set("a.txt", List(DeadProperty("ns", "old", "<old/>")))
        _ <- store.update("a.txt", Nil, List("ns" -> "old"))
        props <- store.get("a.txt")
        files <- IO.blocking(metadataFiles(root))
      yield
        assertEquals(props, Nil)
        assertEquals(files, Nil)
    }
  }

  test("死属性数量与大小限制生效") {
    for
      dir <- IO.blocking(Files.createTempDirectory("webdav-props-limits-"))
      store <- FilePropertyStore.create(
        dir,
        PropertyLimits(maxPerResource = 2, maxPropertyBytes = 10, maxTotalBytes = 15)
      )
      tooMany <- store
        .set("a.txt", List(1, 2, 3).map(index => DeadProperty("ns", s"p$index", "<p/>")))
        .attempt
      tooBig <- store.set("b.txt", List(DeadProperty("ns", "big", "0123456789abcdef"))).attempt
      ok <- store
        .set("c.txt", List(DeadProperty("ns", "a", "12345"), DeadProperty("ns", "b", "67890")))
        .attempt
      _ <- IO.blocking(deleteRecursively(dir))
    yield
      assert(tooMany.left.exists(_.isInstanceOf[WebDavError.PayloadTooLarge]))
      assert(tooBig.left.exists(_.isInstanceOf[WebDavError.PayloadTooLarge]))
      assert(ok.isRight)
  }

  test("snapshot 与 restore 能完整恢复目录子树的死属性") {
    withStore { (store, _) =>
      for
        _ <- store.set("dir/a.txt", List(DeadProperty("ns", "a", "<a/>")))
        _ <- store.set("dir/b.txt", List(DeadProperty("ns", "b", "<b/>")))
        _ <- store.set("other.txt", List(DeadProperty("ns", "o", "<o/>")))
        snapshot <- store.snapshot("dir")
        _ <- store.delete("dir")
        gone <- store.get("dir/a.txt")
        _ <- store.restore("dir", snapshot)
        restoredA <- store.get("dir/a.txt")
        restoredB <- store.get("dir/b.txt")
        other <- store.get("other.txt")
      yield
        assertEquals(snapshot.map(_._1).toSet, Set("dir/a.txt", "dir/b.txt"))
        assertEquals(gone, Nil)
        assertEquals(restoredA.map(_.name), List("a"))
        assertEquals(restoredB.map(_.name), List("b"))
        assertEquals(other.map(_.name), List("o"))
    }
  }

  test("copy 与 move 会整体替换目标子树的死属性") {
    withStore { (store, _) =>
      for
        _ <- store.set("src/a.txt", List(DeadProperty("ns", "src", "<src/>")))
        _ <- store.set("dst/stale.txt", List(DeadProperty("ns", "stale", "<stale/>")))
        _ <- store.copy("src", "dst")
        copiedA <- store.get("dst/a.txt")
        copiedStale <- store.get("dst/stale.txt")
        _ <- store.set("dst/extra.txt", List(DeadProperty("ns", "extra", "<extra/>")))
        _ <- store.move("src", "dst")
        movedA <- store.get("dst/a.txt")
        movedExtra <- store.get("dst/extra.txt")
        sourceGone <- store.get("src/a.txt")
      yield
        assertEquals(copiedA.map(_.name), List("src"))
        assertEquals(copiedStale, Nil)
        assertEquals(movedA.map(_.name), List("src"))
        assertEquals(movedExtra, Nil)
        assertEquals(sourceGone, Nil)
    }
  }
