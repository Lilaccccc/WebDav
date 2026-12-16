package com.example.webdav.storage

import cats.effect.{IO, Ref}
import cats.effect.std.Mutex
import cats.syntax.all.*
import com.example.webdav.error.WebDavError
import com.example.webdav.xml.{SecureXml, XmlNode, XmlWriter}
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal
import scala.xml.Elem

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import java.security.MessageDigest
import java.util.Base64

/** 死属性（dead property）：客户端通过 PROPPATCH 写入的自定义属性。xml 是属性元素的完整序列化文本。 */
final case class DeadProperty(namespace: String, name: String, xml: String)

/** 死属性存储限制：防止单个资源的元数据无限增长或读取超大文件。 */
final case class PropertyLimits(
    maxPerResource: Int = 1000,
    maxPropertyBytes: Long = 64L * 1024,
    maxTotalBytes: Long = 256L * 1024,
    maxMetadataBytes: Long = 1024L * 1024
)

object PropertyLimits:
  val Default: PropertyLimits = PropertyLimits()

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

  /** 读取 path 及其子树的全部死属性快照，用于跨文件系统与元数据的事务回滚。
    * 默认实现只支持单个路径，具体存储实现应覆盖为完整子树。
    */
  def snapshot(path: String): IO[List[(String, List[DeadProperty])]] =
    get(path).map(props => if props.isEmpty then Nil else List(path -> props))

  /** 用快照完全替换 path 子树；默认实现先 delete 再逐路径写回。 */
  def restore(path: String, entries: List[(String, List[DeadProperty])]): IO[Unit] =
    delete(path) *> entries.traverse_ { (entryPath, props) =>
      if props.isEmpty then IO.unit else set(entryPath, props)
    }

object PropertyStore:

  /** 挂载根目录下的保留目录名，存放死属性元数据；不出现在 PROPFIND 列表里，也禁止客户端直接访问。 */
  val ReservedDir = ".webdav-props"

/** 每个资源一个元数据文件，文件名是相对路径的 SHA-256，文件内容里同时记录路径本身。
  * 进程内维护 path -> 元数据文件的索引，子树操作不再反复扫描并解析整个目录。
  */
final class FilePropertyStore private (
    root: Path,
    mutex: Mutex[IO],
    limits: PropertyLimits,
    index: Ref[IO, Map[String, Path]]
) extends PropertyStore:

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
        _ <- validate(updated)
        _ <- if updated.isEmpty then deleteFile(path) else writeFile(path, updated)
      yield ()
    }

  def delete(path: String): IO[Unit] =
    mutex.lock.surround {
      entriesUnder(path).flatMap(deleteEntriesWithRollback)
    }

  def move(source: String, target: String): IO[Unit] =
    mutex.lock.surround(rewriteSubtree(source, target, deleteSource = true))

  def copy(source: String, target: String): IO[Unit] =
    mutex.lock.surround(rewriteSubtree(source, target, deleteSource = false))

  override def snapshot(path: String): IO[List[(String, List[DeadProperty])]] =
    mutex.lock.surround(entriesUnder(path))

  override def restore(path: String, entries: List[(String, List[DeadProperty])]): IO[Unit] =
    mutex.lock.surround {
      entriesUnder(path).flatMap { current =>
        replaceEntries(path, current, entries.map((p, props) => p -> props))
      }
    }

  private def rewriteSubtree(source: String, target: String, deleteSource: Boolean): IO[Unit] =
    for
      sourceEntries <- entriesUnder(source)
      targetEntries <- entriesUnder(target)
      rewritten = sourceEntries.map { (path, props) =>
        val newPath = if path == source then target else target + path.substring(source.length)
        (newPath, props)
      }
      snapshot = (sourceEntries ++ targetEntries).groupBy(_._1).values.map(_.head).toList
      _ <- applyRewrite(sourceEntries, targetEntries, rewritten, deleteSource)
        .handleErrorWith { error =>
          restoreSnapshot(source, target, snapshot).attempt *> IO.raiseError(error)
        }
    yield ()

  private def applyRewrite(
      sourceEntries: List[(String, List[DeadProperty])],
      oldTargetEntries: List[(String, List[DeadProperty])],
      rewritten: List[(String, List[DeadProperty])],
      deleteSource: Boolean
  ): IO[Unit] =
    val rewrittenPaths = rewritten.map(_._1).toSet
    for
      _ <- oldTargetEntries
        .filterNot((path, _) => rewrittenPaths.contains(path))
        .traverse_((path, _) => deleteFile(path))
      _ <- rewritten.traverse_ { (path, props) =>
        if props.isEmpty then deleteFile(path) else writeFile(path, props)
      }
      _ <-
        if deleteSource then
          sourceEntries
            .filterNot((path, _) => rewrittenPaths.contains(path))
            .traverse_((path, _) => deleteFile(path))
        else IO.unit
    yield ()

  private def restoreSnapshot(
      source: String,
      target: String,
      snapshot: List[(String, List[DeadProperty])]
  ): IO[Unit] =
    for
      currentSource <- entriesUnder(source)
      currentTarget <- entriesUnder(target)
      current = (currentSource ++ currentTarget).map(_._1).distinct
      _ <- current.traverse_(deleteFile)
      _ <- snapshot.traverse_ { (path, props) =>
        if props.isEmpty then IO.unit else writeFile(path, props)
      }
    yield ()

  private def replaceEntries(
      parent: String,
      current: List[(String, List[DeadProperty])],
      next: List[(String, List[DeadProperty])]
  ): IO[Unit] =
    val apply = for
      _ <- current.traverse_((p, _) => deleteFile(p))
      _ <- next.traverse_ { (path, props) =>
        if props.isEmpty then deleteFile(path) else writeFile(path, props)
      }
    yield ()
    apply.handleErrorWith { error =>
      (entriesUnder(parent).flatMap(entries => entries.traverse_((p, _) => deleteFile(p))) *>
        current.traverse_((path, props) => if props.isEmpty then IO.unit else writeFile(path, props))).attempt *>
        IO.raiseError(error)
    }

  private def deleteEntriesWithRollback(entries: List[(String, List[DeadProperty])]): IO[Unit] =
    entries
      .traverse_((path, _) => deleteFile(path))
      .handleErrorWith { error =>
        entries.traverse_((path, props) => if props.isEmpty then IO.unit else writeFile(path, props)).attempt *>
          IO.raiseError(error)
      }

  private def validate(props: List[DeadProperty]): IO[Unit] =
    val sizes = props.map(prop => prop.xml.getBytes(StandardCharsets.UTF_8).length.toLong)
    for
      _ <- IO.raiseWhen(props.size > limits.maxPerResource)(
        WebDavError.PayloadTooLarge(s"单个资源的死属性数量超过上限 ${limits.maxPerResource}")
      )
      _ <- IO.raiseWhen(sizes.exists(_ > limits.maxPropertyBytes))(
        WebDavError.PayloadTooLarge(s"单个死属性大小超过上限 ${limits.maxPropertyBytes} 字节")
      )
      _ <- IO.raiseWhen(sizes.sum > limits.maxTotalBytes)(
        WebDavError.PayloadTooLarge(s"单个资源的死属性总大小超过上限 ${limits.maxTotalBytes} 字节")
      )
    yield ()

  private def deleteFile(path: String): IO[Unit] =
    IO.blocking(Files.deleteIfExists(fileFor(path))).void *> index.update(_ - path)

  private def writeFile(path: String, props: List[DeadProperty]): IO[Unit] =
    val file = fileFor(path)
    for
      _ <- IO.blocking(Files.createDirectories(dir))
      tmp <- IO.blocking(Files.createTempFile(dir, ".props-", ".tmp"))
      _ <- (IO.blocking(Files.write(tmp, render(path, props).getBytes(StandardCharsets.UTF_8))) *>
        IO.blocking(replaceAtomically(tmp, file)))
        .guarantee(IO.blocking(Files.deleteIfExists(tmp)).void.attempt.void)
      _ <- index.update(_ + (path -> file))
    yield ()

  private def replaceAtomically(from: Path, to: Path): Unit =
    try Files.move(from, to, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    catch
      case _: java.nio.file.AtomicMoveNotSupportedException =>
        Files.move(from, to, StandardCopyOption.REPLACE_EXISTING)

  private def entriesUnder(parent: String): IO[List[(String, List[DeadProperty])]] =
    for
      keys <- index.get.map(_.keys.filter(path => covers(parent, path)).toList.sorted)
      entries <- keys.flatTraverse { key =>
        readFile(key).map(_.toList.map { case (_, props) => (key, props) })
      }
    yield entries

  private def readFile(path: String): IO[Option[(String, List[DeadProperty])]] =
    val file = fileFor(path)
    IO.blocking(Files.isRegularFile(file)).flatMap { exists =>
      if exists then parseFile(file).map(Some(_)) else IO.pure(None)
    }

  private def parseFile(file: Path): IO[(String, List[DeadProperty])] =
    for
      size <- IO.blocking(Files.size(file))
      _ <- IO.raiseWhen(size > limits.maxMetadataBytes)(
        new IllegalStateException(s"死属性元数据文件超过读取上限 ${limits.maxMetadataBytes} 字节: $file")
      )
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

  private def covers(parent: String, candidate: String): Boolean =
    parent.isEmpty || candidate == parent || candidate.startsWith(parent + "/")

  private def loadIndex: IO[Unit] =
    for
      exists <- IO.blocking(Files.isDirectory(dir))
      files <- if !exists then IO.pure(Nil)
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
      entries <- files.traverse { file =>
        parseFile(file).attempt.map {
          case Right((path, _)) => Some(path -> file)
          case Left(_)          => None
        }
      }
      _ <- index.set(entries.flatten.toMap)
    yield ()

object FilePropertyStore:

  def create(root: Path, limits: PropertyLimits = PropertyLimits.Default): IO[FilePropertyStore] =
    for
      mutex <- Mutex[IO]
      index <- Ref.of[IO, Map[String, Path]](Map.empty)
      store = new FilePropertyStore(root, mutex, limits, index)
      _ <- store.loadIndex
    yield store
