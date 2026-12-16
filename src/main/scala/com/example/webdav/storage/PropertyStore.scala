package com.example.webdav.storage

import cats.effect.IO
import cats.effect.std.Mutex
import cats.syntax.all.*
import com.example.webdav.xml.{SecureXml, XmlNode, XmlWriter}
import scala.jdk.CollectionConverters.*
import scala.xml.Elem

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import java.security.MessageDigest
import java.util.Base64

/** 死属性（dead property）：客户端通过 PROPPATCH 写入的自定义属性。xml 是属性元素的完整序列化文本。 */
final case class DeadProperty(namespace: String, name: String, xml: String)

trait PropertyStore:

  def get(path: String): IO[List[DeadProperty]]

  def set(path: String, props: List[DeadProperty]): IO[Unit]

  def remove(path: String, keys: List[(String, String)]): IO[Unit]

  /** 同一次 PROPPATCH 里的 set 与 remove 必须原子生效（RFC 4918 §9.2），不能留下部分更新。 */
  def update(path: String, sets: List[DeadProperty], removes: List[(String, String)]): IO[Unit]

  /** 删除该资源及其整棵子树的死属性。 */
  def delete(path: String): IO[Unit]

  def move(source: String, target: String): IO[Unit]

  def copy(source: String, target: String): IO[Unit]

object PropertyStore:

  /** 挂载根目录下的保留目录名，存放死属性元数据；不出现在 PROPFIND 列表里，也禁止客户端直接访问。 */
  val ReservedDir = ".webdav-props"

/** 每个资源一个元数据文件，文件名是相对路径的 SHA-256，文件内容里同时记录路径本身：
  * 集合被 MOVE/COPY/DELETE 时需要按前缀找出整棵子树的条目，而哈希文件名无法按前缀枚举。
  */
final class FilePropertyStore private (root: Path, mutex: Mutex[IO]) extends PropertyStore:

  private val dir = root.resolve(PropertyStore.ReservedDir)

  def get(path: String): IO[List[DeadProperty]] =
    readFile(path).map(_.map(_._2).getOrElse(Nil))

  def set(path: String, props: List[DeadProperty]): IO[Unit] = update(path, props, Nil)

  def remove(path: String, keys: List[(String, String)]): IO[Unit] = update(path, Nil, keys)

  def update(path: String, sets: List[DeadProperty], removes: List[(String, String)]): IO[Unit] =
    mutex.lock.surround {
      for
        existing <- readFile(path).map(_.map(_._2).getOrElse(Nil))
        pruned = existing.filterNot(p => removes.exists(k => k._1 == p.namespace && k._2 == p.name))
        updated = sets.foldLeft(pruned) { (acc, prop) =>
          acc.filterNot(p => p.namespace == prop.namespace && p.name == prop.name) :+ prop
        }
        _ <- if updated.isEmpty then deleteFile(path) else writeFile(path, updated)
      yield ()
    }

  def delete(path: String): IO[Unit] =
    mutex.lock.surround {
      for
        entries <- readAllFiles()
        _ <- entries.filter((p, _) => covers(path, p)).traverse((p, _) => deleteFile(p))
      yield ()
    }

  def move(source: String, target: String): IO[Unit] =
    mutex.lock.surround(rewriteSubtree(source, target, deleteSource = true))

  def copy(source: String, target: String): IO[Unit] =
    mutex.lock.surround(rewriteSubtree(source, target, deleteSource = false))

  private def rewriteSubtree(source: String, target: String, deleteSource: Boolean): IO[Unit] =
    for
      entries <- readAllFiles()
      affected = entries.filter((path, _) => covers(source, path))
      _ <- affected.traverse { (path, props) =>
        val rewritten = if path == source then target else target + path.substring(source.length)
        writeFile(rewritten, props) *> (if deleteSource then deleteFile(path) else IO.unit)
      }
    yield ()

  private def covers(parent: String, candidate: String): Boolean =
    parent.isEmpty || candidate == parent || candidate.startsWith(parent + "/")

  private def readFile(path: String): IO[Option[(String, List[DeadProperty])]] =
    val file = fileFor(path)
    IO.blocking(Files.isRegularFile(file)).flatMap { exists =>
      if exists then parseFile(file).map(Some(_)) else IO.pure(None)
    }

  private def parseFile(file: Path): IO[(String, List[DeadProperty])] =
    for
      bytes <- IO.blocking(Files.readAllBytes(file))
      parsed <- IO.blocking(SecureXml.parse(bytes)).flatMap { result =>
        IO.fromEither(result.left.map(msg => new IllegalStateException(s"死属性文件损坏 $file: $msg")))
      }
    yield decode(parsed)

  private def decode(root: Elem): (String, List[DeadProperty]) =
    val path = attributeText(root, "path").getOrElse("")
    val props = (root \ "p").toList.flatMap { node =>
      for
        ns <- attributeText(node, "ns")
        name <- attributeText(node, "name")
        encoded <- attributeText(node, "xml")
      yield DeadProperty(ns, name, new String(Base64.getDecoder.decode(encoded), StandardCharsets.UTF_8))
    }
    (path, props)

  private def attributeText(node: scala.xml.Node, key: String): Option[String] =
    node.attribute(key).map(values => values.map(_.text).mkString)

  private def writeFile(path: String, props: List[DeadProperty]): IO[Unit] =
    val file = fileFor(path)
    for
      _ <- IO.blocking(Files.createDirectories(dir))
      tmp <- IO.blocking(Files.createTempFile(dir, ".props-", ".tmp"))
      _ <- (IO.blocking(Files.write(tmp, render(path, props).getBytes(StandardCharsets.UTF_8))) *>
        IO.blocking(replaceAtomically(tmp, file)))
        .guarantee(IO.blocking(Files.deleteIfExists(tmp)).void.attempt.void)
    yield ()

  private def replaceAtomically(from: Path, to: Path): Unit =
    try Files.move(from, to, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    catch
      case _: java.nio.file.AtomicMoveNotSupportedException =>
        Files.move(from, to, StandardCopyOption.REPLACE_EXISTING)

  private def deleteFile(path: String): IO[Unit] =
    IO.blocking(Files.deleteIfExists(fileFor(path))).void

  private def readAllFiles(): IO[List[(String, List[DeadProperty])]] =
    for
      exists <- IO.blocking(Files.isDirectory(dir))
      entries <- if !exists then IO.pure(Nil)
                 else
                   IO.blocking {
                     val stream = Files.list(dir)
                     try
                       stream
                         .iterator()
                         .asScala
                         .toList
                         .filter(file => Files.isRegularFile(file) && file.getFileName.toString.endsWith(".xml"))
                     finally stream.close()
                   }
      parsed <- entries.traverse(parseFile)
    yield parsed

  private def render(path: String, props: List[DeadProperty]): String =
    val children = props.map { prop =>
      val encoded = Base64.getEncoder.encodeToString(prop.xml.getBytes(StandardCharsets.UTF_8))
      XmlNode.Elem("", "p", List("ns" -> prop.namespace, "name" -> prop.name, "xml" -> encoded), Nil)
    }
    XmlWriter.render(XmlNode.Elem("", "props", List("path" -> path), children))

  private def fileFor(path: String): Path =
    val digest = MessageDigest.getInstance("SHA-256").digest(path.getBytes(StandardCharsets.UTF_8))
    val hex = digest.map(b => f"${b & 0xff}%02x").mkString
    dir.resolve(s"$hex.xml")

object FilePropertyStore:

  def create(root: Path): IO[FilePropertyStore] =
    Mutex[IO].map(new FilePropertyStore(root, _))
