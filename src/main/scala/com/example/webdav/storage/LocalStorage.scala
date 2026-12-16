package com.example.webdav.storage

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import com.example.webdav.config.{MountConfig, StorageConfig}
import com.example.webdav.error.WebDavError
import fs2.{Chunk, Pipe, Stream}
import fs2.io.file.{Files as Fs2Files, Flags, Path as Fs2Path}
import org.typelevel.log4cats.Logger

import java.io.IOException
import java.nio.ByteBuffer
import java.nio.channels.SeekableByteChannel
import java.nio.file.*
import java.nio.file.attribute.BasicFileAttributes
import java.time.Instant
import scala.jdk.CollectionConverters.*

final class LocalStorage private (
    val realRoot: java.nio.file.Path,
    followSymlinks: Boolean,
    writeLocks: Vector[Semaphore[IO]]
) extends Storage:

  import LocalStorage.*

  def stat(path: String): IO[Option[FileResource]] =
    for
      target <- resolve(path)
      attrs <- readAttributes(target).attempt
      result <- attrs match
        case Right(a) => IO.pure(Some(toResource(path, target, a)))
        case Left(_: NoSuchFileException) => IO.pure(None)
        case Left(e: IOException)         => IO.raiseError(WebDavError.Internal(s"读取属性失败: ${e.getMessage}"))
        case Left(e)                      => IO.raiseError(e)
    yield result

  def list(path: String): IO[List[FileResource]] =
    for
      target <- resolve(path)
      attrs <- readAttributes(target).recoverWith {
        case _: NoSuchFileException => IO.raiseError(WebDavError.NotFound(s"资源不存在: $path"))
      }
      _ <- IO.raiseUnless(attrs.isDirectory)(WebDavError.Conflict(s"不是目录: $path"))
      children <- IO.blocking {
        val stream = Files.list(target)
        try stream.iterator().asScala.toList
        finally stream.close()
      }
      visible = children.filterNot(_.getFileName.toString == PropertyStore.ReservedDir)
      resources <- visible.traverse { child =>
        val name = child.getFileName.toString
        val childPath = if path.isEmpty then name else s"$path/$name"
        readAttributes(child).map(toResource(childPath, child, _))
      }
    yield resources.sortBy(_.name.toLowerCase)

  def read(path: String): Stream[IO, Byte] =
    Stream.eval(resolve(path)).flatMap { target =>
      Stream.eval(readAttributes(target).attempt).flatMap {
        case Left(_: NoSuchFileException) =>
          Stream.raiseError[IO](WebDavError.NotFound(s"资源不存在: $path"))
        case Left(e: IOException) =>
          Stream.raiseError[IO](WebDavError.Internal(s"读取失败: ${e.getMessage}"))
        case Left(e) => Stream.raiseError[IO](e)
        case Right(attrs) =>
          if attrs.isDirectory then Stream.raiseError[IO](WebDavError.Forbidden(s"不能读取目录: $path"))
          else readNoFollow(target)
      }
    }

  /** 以 NOFOLLOW 打开句柄：属性检查与真正打开之间被换成符号链接时直接失败，
    * 不会顺着链接把挂载根之外的内容读出去。
    */
  private def readNoFollow(target: java.nio.file.Path): Stream[IO, Byte] =
    Stream
      .resource(
        Resource.make(
          IO
            .blocking(
              Files.newByteChannel(
                target,
                Set[OpenOption](StandardOpenOption.READ, LinkOption.NOFOLLOW_LINKS).asJava
              )
            )
            .adaptError {
              case _: NoSuchFileException =>
                WebDavError.NotFound(s"资源不存在: ${target.getFileName}")
              case e: IOException =>
                WebDavError.Forbidden(s"无法打开文件（可能已被替换为符号链接）: ${e.getMessage}")
            }
        )(channel => IO.blocking(channel.close()))
      )
      .flatMap { channel =>
        Stream
          .repeatEval(IO.blocking(readChunk(channel)))
          .takeWhile(_.isDefined)
          .flatMap(chunk => Stream.chunk(Chunk.array(chunk.get)))
      }

  private def readChunk(channel: SeekableByteChannel): Option[Array[Byte]] =
    val buffer = ByteBuffer.allocate(ChunkSize)
    if channel.read(buffer) <= 0 then None
    else Some(buffer.array().take(buffer.position()))

  def write(path: String, data: Stream[IO, Byte], maxBytes: Long): IO[Unit] =
    withPathLock(path) {
      for
        target <- resolve(path)
        parent = Option(target.getParent).getOrElse(realRoot)
        _ <- IO
          .blocking(Files.isDirectory(parent))
          .flatMap(IO.raiseUnless(_)(WebDavError.Conflict(s"父目录不存在: $path")))
        tmp <- IO.blocking(Files.createTempFile(parent, ".webdav-", ".tmp"))
        _ <- IO.blocking(assertInsideBlocking(tmp))
        _ <- data
          .through(limitBytes(maxBytes))
          .through(Fs2Files[IO].writeAll(Fs2Path.fromNioPath(tmp), Flags.Write))
          .compile
          .drain
          .flatMap(_ => IO.blocking(replaceAtomically(tmp, target)))
          .guarantee(IO.blocking(Files.deleteIfExists(tmp)).void.attempt.void)
      yield ()
    }

  def createDirectory(path: String): IO[Unit] =
    withPathLock(path) {
      for
        target <- resolve(path)
        _ <- IO
          .blocking(Files.createDirectory(target))
          .recoverWith {
            case _: FileAlreadyExistsException =>
              IO.raiseError(WebDavError.MethodNotAllowed(s"目录已存在: $path", Set("PROPFIND", "GET", "HEAD")))
            case _: NoSuchFileException =>
              IO.raiseError(WebDavError.Conflict(s"父目录不存在: $path"))
          }
      yield ()
    }

  def delete(path: String): IO[Unit] =
    withPathLock(path) {
      for
        target <- resolve(path)
        _ <- IO.raiseWhen(target == realRoot)(WebDavError.Forbidden("不能删除挂载根目录"))
        _ <- IO
          .blocking(deleteRecursively(target))
          .recoverWith { case _: NoSuchFileException =>
            IO.raiseError(WebDavError.NotFound(s"资源不存在: $path"))
          }
      yield ()
    }

  def copy(source: String, target: String, overwrite: Boolean): IO[Unit] =
    withPathLock(target) {
      for
        src <- resolve(source)
        dst <- resolve(target)
        _ <- IO.raiseWhen(src == dst)(WebDavError.Forbidden("源和目标相同"))
        _ <- IO.raiseWhen(dst == realRoot)(WebDavError.Forbidden("不能覆盖挂载根目录"))
        _ <- IO.raiseWhen(dst.startsWith(src))(WebDavError.Conflict("目标不能位于源目录内部"))
        exists <- IO.blocking(Files.exists(dst))
        _ <- IO.raiseWhen(exists && !overwrite)(WebDavError.PreconditionFailed("目标已存在且不允许覆盖"))
        _ <- IO
          .blocking(copyReplacing(src, dst))
          .recoverWith { case _: NoSuchFileException =>
            IO.raiseError(WebDavError.NotFound(s"源资源不存在: $source"))
          }
      yield ()
    }

  def move(source: String, target: String, overwrite: Boolean): IO[Unit] =
    withPathLock(target) {
      for
        src <- resolve(source)
        dst <- resolve(target)
        _ <- IO.raiseWhen(src == realRoot)(WebDavError.Forbidden("不能移动挂载根目录"))
        _ <- IO.raiseWhen(src == dst)(WebDavError.Forbidden("源和目标相同"))
        _ <- IO.raiseWhen(dst == realRoot)(WebDavError.Forbidden("不能覆盖挂载根目录"))
        _ <- IO.raiseWhen(dst.startsWith(src))(WebDavError.Conflict("目标不能位于源目录内部"))
        exists <- IO.blocking(Files.exists(dst))
        _ <- IO.raiseWhen(exists && !overwrite)(WebDavError.PreconditionFailed("目标已存在且不允许覆盖"))
        _ <- IO
          .blocking(replaceExistingTarget(dst)(replaceAtomically(src, dst)))
          .recoverWith { case _: NoSuchFileException =>
            IO.raiseError(WebDavError.NotFound(s"源资源不存在: $source"))
          }
      yield ()
    }

  private def resolve(path: String): IO[java.nio.file.Path] =
    val target = if path.isEmpty then realRoot else realRoot.resolve(path).normalize()
    for
      _ <- IO.raiseUnless(target.startsWith(realRoot))(WebDavError.Forbidden("路径超出挂载根目录"))
      _ <- if followSymlinks then IO.unit else rejectSymlinkComponents(target)
      _ <- assertRealPathInside(target)
    yield target

  private def rejectSymlinkComponents(target: java.nio.file.Path): IO[Unit] =
    val relative = realRoot.relativize(target)
    val steps = (1 to relative.getNameCount).map(i => realRoot.resolve(relative.subpath(0, i))).toList
    steps.foldLeft(IO.unit) { (acc, step) =>
      acc.flatMap { _ =>
        IO
          .blocking(Files.isSymbolicLink(step))
          .flatMap(IO.raiseWhen(_)(WebDavError.Forbidden(s"禁止访问符号链接: ${step.getFileName}")))
      }
    }

  /** 真实路径校验是最后一道防线：Windows junction 不会被 isSymbolicLink 识别，
    * 只有 toRealPath 才能发现它是否逃出了根目录。
    */
  private def assertRealPathInside(target: java.nio.file.Path): IO[Unit] =
    def loop(current: java.nio.file.Path): IO[Unit] =
      IO.blocking(Files.exists(current, LinkOption.NOFOLLOW_LINKS)).flatMap { exists =>
        if exists then
          IO
            .blocking(current.toRealPath())
            .flatMap(real => IO.raiseUnless(real.startsWith(realRoot))(WebDavError.Forbidden("解析后的真实路径超出挂载根目录")))
            .recoverWith { case _: NoSuchFileException =>
              IO.raiseError(WebDavError.Forbidden("无法解析真实路径（可能是悬空链接）"))
            }
        else
          val parent = current.getParent
          if parent == null || !parent.startsWith(realRoot) then
            IO.raiseError(WebDavError.Forbidden("路径超出挂载根目录"))
          else loop(parent)
      }
    loop(target)

  private def readAttributes(target: java.nio.file.Path): IO[BasicFileAttributes] =
    val options: Array[LinkOption] =
      if followSymlinks then Array.empty else Array(LinkOption.NOFOLLOW_LINKS)
    IO.blocking(Files.readAttributes(target, classOf[BasicFileAttributes], options*))

  private def toResource(
      path: String,
      target: java.nio.file.Path,
      attrs: BasicFileAttributes
  ): FileResource =
    val lastModified = attrs.lastModifiedTime().toInstant
    val created = attrs.creationTime().toInstant
    val effectiveCreated = if created.toEpochMilli <= 0 then lastModified else created
    FileResource(
      path = path,
      name = Option(target.getFileName).map(_.toString).getOrElse(""),
      isDirectory = attrs.isDirectory,
      size = if attrs.isDirectory then 0L else attrs.size(),
      lastModified = lastModified,
      created = effectiveCreated,
      contentType = contentTypeOf(target, attrs.isDirectory),
      etag = etagOf(attrs)
    )

  /** 只按扩展名判断：系统 MIME 探测在猜不出类型时会打开文件读字节，跑在计算线程上会拖垮调度。 */
  private def contentTypeOf(target: java.nio.file.Path, isDirectory: Boolean): Option[String] =
    if isDirectory then None else ExtensionTypes.get(extensionOf(target))

  private def extensionOf(target: java.nio.file.Path): String =
    val name = target.getFileName.toString
    val dot = name.lastIndexOf('.')
    if dot < 0 || dot == name.length - 1 then "" else name.substring(dot + 1).toLowerCase

  private def limitBytes(max: Long): Pipe[IO, Byte, Byte] = in =>
    Stream.eval(Ref.of[IO, Long](0L)).flatMap { counter =>
      in.chunks.flatMap { chunk =>
        Stream.eval(counter.updateAndGet(_ + chunk.size)).flatMap { total =>
          if total > max then
            Stream.raiseError[IO](WebDavError.PayloadTooLarge(s"内容大小超过限制 $max 字节"))
          else Stream.chunk(chunk)
        }
      }
    }

  /** 按路径分片加锁：同一路径的写操作串行，配合"临时文件 + 原子替换"保证并发 PUT 只可能留下某一次完整写入；
    * 锁只覆盖单个目标路径且不嵌套，因此不会死锁。
    */
  private def withPathLock[A](path: String)(fa: IO[A]): IO[A] =
    val permit = writeLocks(math.floorMod(path.hashCode, writeLocks.size))
    Resource.make(permit.acquire)(_ => permit.release).use(_ => fa)

  /** 新建的临时/备份路径同样要复核真实路径，防止父目录在检查之后被换成链接。 */
  private def assertInsideBlocking(path: java.nio.file.Path): Unit =
    val real = path.toRealPath()
    if !real.startsWith(realRoot) then throw WebDavError.Forbidden("操作目标超出挂载根目录")

  private def replaceAtomically(from: java.nio.file.Path, to: java.nio.file.Path): Unit =
    try Files.move(from, to, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    catch
      case _: AtomicMoveNotSupportedException =>
        Files.move(from, to, StandardCopyOption.REPLACE_EXISTING)

  /** 目标已存在时先同目录改名为备份，动作失败则回滚，避免"先删后移"在移动失败时丢数据。 */
  private def replaceExistingTarget(target: java.nio.file.Path)(action: => Unit): Unit =
    if !Files.exists(target, LinkOption.NOFOLLOW_LINKS) then action
    else
      val backup = target.resolveSibling(s".webdav-replace-${java.util.UUID.randomUUID()}.bak")
      Files.move(target, backup)
      try
        assertInsideBlocking(backup)
        action
      catch
        case error: Throwable =>
          try Files.move(backup, target)
          catch case _: Throwable => ()
          throw error
      // 动作已成功，清理备份失败不再回滚，否则会用旧内容盖掉新内容
      try deleteRecursively(backup)
      catch case _: Throwable => ()

  /** COPY 的覆盖语义要求目标视为不存在：先拷到同目录临时路径，再整体替换目标。 */
  private def copyReplacing(src: java.nio.file.Path, dst: java.nio.file.Path): Unit =
    val staging = dst.resolveSibling(s".webdav-copy-${java.util.UUID.randomUUID()}.tmp")
    try
      copyRecursively(src, staging)
      assertInsideBlocking(staging)
      replaceExistingTarget(dst)(replaceAtomically(staging, dst))
    finally
      if Files.exists(staging, LinkOption.NOFOLLOW_LINKS) then
        try deleteRecursively(staging)
        catch case _: Throwable => ()

  private def deleteRecursively(target: java.nio.file.Path): Unit =
    if Files.isDirectory(target) then
      Files.walkFileTree(
        target,
        new SimpleFileVisitor[java.nio.file.Path]:
          override def visitFile(file: java.nio.file.Path, attrs: BasicFileAttributes): FileVisitResult =
            Files.delete(file)
            FileVisitResult.CONTINUE

          override def postVisitDirectory(dir: java.nio.file.Path, exc: IOException): FileVisitResult =
            if exc != null then throw exc
            Files.delete(dir)
            FileVisitResult.CONTINUE
      )
    else Files.delete(target)

  private def copyRecursively(src: java.nio.file.Path, dst: java.nio.file.Path): Unit =
    if Files.isDirectory(src) then
      Files.createDirectories(dst)
      val stream = Files.walk(src)
      try
        stream.iterator().asScala.filter(_ != src).foreach { current =>
          val out = dst.resolve(src.relativize(current))
          if Files.isDirectory(current) then Files.createDirectories(out)
          else
            Files.copy(
              current,
              out,
              StandardCopyOption.REPLACE_EXISTING,
              StandardCopyOption.COPY_ATTRIBUTES,
              LinkOption.NOFOLLOW_LINKS
            )
        }
      finally stream.close()
    else
      Files.copy(
        src,
        dst,
        StandardCopyOption.REPLACE_EXISTING,
        StandardCopyOption.COPY_ATTRIBUTES,
        LinkOption.NOFOLLOW_LINKS
      )

object LocalStorage:

  private val ChunkSize = 64 * 1024
  private val LockStripes = 64

  private val ExtensionTypes = Map(
    "txt" -> "text/plain; charset=utf-8",
    "md" -> "text/markdown; charset=utf-8",
    "html" -> "text/html; charset=utf-8",
    "htm" -> "text/html; charset=utf-8",
    "css" -> "text/css; charset=utf-8",
    "js" -> "text/javascript; charset=utf-8",
    "json" -> "application/json; charset=utf-8",
    "xml" -> "application/xml; charset=utf-8",
    "csv" -> "text/csv; charset=utf-8",
    "pdf" -> "application/pdf",
    "zip" -> "application/zip",
    "gz" -> "application/gzip",
    "png" -> "image/png",
    "jpg" -> "image/jpeg",
    "jpeg" -> "image/jpeg",
    "gif" -> "image/gif",
    "svg" -> "image/svg+xml",
    "webp" -> "image/webp",
    "mp4" -> "video/mp4",
    "mp3" -> "audio/mpeg",
    "wav" -> "audio/wav"
  )

  def resource(mount: MountConfig, config: StorageConfig, log: Logger[IO]): Resource[IO, LocalStorage] =
    Resource.eval {
      for
        _ <- IO
          .blocking(Files.createDirectories(mount.root))
          .adaptError { case e =>
            new IllegalStateException(s"无法创建挂载目录 ${mount.root}: ${e.getMessage}", e)
          }
        real <- IO.blocking(mount.root.toRealPath())
        _ <- IO
          .blocking(Files.isDirectory(real))
          .flatMap(IO.raiseUnless(_)(new IllegalStateException(s"挂载路径不是目录: $real")))
        _ <- IO
          .blocking(real.toFile.canRead && real.toFile.canWrite)
          .flatMap(IO.raiseUnless(_)(new IllegalStateException(s"挂载目录缺少读写权限: $real")))
        _ <- log.info(s"挂载 ${mount.path} -> $real (只读=${mount.readOnly})")
        locks <- (1 to LockStripes).toVector.traverse(_ => Semaphore[IO](1))
      yield new LocalStorage(real, config.followSymlinks, locks)
    }

  private def etagOf(attrs: BasicFileAttributes): String =
    s"""W/"${attrs.size()}-${attrs.lastModifiedTime().toMillis}""""
