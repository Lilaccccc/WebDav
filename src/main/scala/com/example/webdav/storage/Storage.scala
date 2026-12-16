package com.example.webdav.storage

import cats.effect.IO
import fs2.Stream

/** path 一律是挂载内的相对路径，用 '/' 分隔，根为 ""。协议层不允许直接碰 java.nio.file.Path。 */
trait Storage:

  def stat(path: String): IO[Option[FileResource]]

  def exists(path: String): IO[Boolean] = stat(path).map(_.isDefined)

  def isDirectory(path: String): IO[Boolean] = stat(path).map(_.exists(_.isDirectory))

  def list(path: String): IO[List[FileResource]]

  def read(path: String): Stream[IO, Byte]

  /** 写入采用同目录临时文件 + 原子移动，maxBytes 是硬上限，超出直接失败并清理临时文件。 */
  def write(path: String, data: Stream[IO, Byte], maxBytes: Long): IO[Unit]

  def createDirectory(path: String): IO[Unit]

  def delete(path: String): IO[Unit]

  def copy(source: String, target: String, overwrite: Boolean): IO[Unit]

  def move(source: String, target: String, overwrite: Boolean): IO[Unit]

  /** 以路径集合获取树形锁（包含祖先/子孙冲突检测），同一 Fiber 可重入。默认实现不加锁。 */
  def withPathLocks[A](paths: List[String])(fa: IO[A]): IO[A] = fa

  /** 仅在目标不存在时原子创建空资源，返回是否由本次调用创建。默认实现不保证并发原子性。 */
  def createEmptyIfAbsent(path: String): IO[Boolean] =
    stat(path).flatMap {
      case Some(_) => IO.pure(false)
      case None    => write(path, Stream.empty.covary[IO], 0L).as(true)
    }
