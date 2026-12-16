package com.example.webdav.storage

import cats.effect.IO
import cats.syntax.all.*

/** 统一协调文件存储与死属性存储的操作层：路径锁、先元数据后文件的变更顺序以及失败回滚。 */
trait ResourceOperations:

  def copy(source: String, target: String, overwrite: Boolean): IO[Unit]

  def move(source: String, target: String, overwrite: Boolean): IO[Unit]

  def delete(path: String): IO[Unit]

final class CoordinatedResourceOperations(storage: Storage, props: PropertyStore) extends ResourceOperations:

  def copy(source: String, target: String, overwrite: Boolean): IO[Unit] =
    storage.withPathLocks(List(source, target)) {
      for
        targetBefore <- props.snapshot(target)
        _ <- props.copy(source, target).handleErrorWith { error =>
          props.restore(target, targetBefore).attempt.void *> IO.raiseError(error)
        }
        _ <- storage.copy(source, target, overwrite).handleErrorWith { error =>
          props.restore(target, targetBefore).attempt.void *> IO.raiseError(error)
        }
      yield ()
    }

  def move(source: String, target: String, overwrite: Boolean): IO[Unit] =
    storage.withPathLocks(List(source, target)) {
      for
        sourceBefore <- props.snapshot(source)
        targetBefore <- props.snapshot(target)
        rollback = restoreProps(source, sourceBefore, target, targetBefore)
        _ <- props.move(source, target).handleErrorWith { error =>
          rollback *> IO.raiseError(error)
        }
        _ <- storage.move(source, target, overwrite).handleErrorWith { error =>
          rollback *> IO.raiseError(error)
        }
      yield ()
    }

  def delete(path: String): IO[Unit] =
    storage.withPathLocks(List(path)) {
      for
        before <- props.snapshot(path)
        rollback = props.restore(path, before).attempt.void
        _ <- props.delete(path).handleErrorWith { error =>
          rollback *> IO.raiseError(error)
        }
        _ <- storage.delete(path).handleErrorWith { error =>
          rollback *> IO.raiseError(error)
        }
      yield ()
    }

  private def restoreProps(
      source: String,
      sourceBefore: List[(String, List[DeadProperty])],
      target: String,
      targetBefore: List[(String, List[DeadProperty])]
  ): IO[Unit] =
    props.restore(target, targetBefore).attempt.void *>
      props.restore(source, sourceBefore).attempt.void
