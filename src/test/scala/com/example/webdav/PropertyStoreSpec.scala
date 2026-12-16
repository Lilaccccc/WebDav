package com.example.webdav

import cats.effect.IO
import com.example.webdav.storage.{DeadProperty, FilePropertyStore, PropertyStore}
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
