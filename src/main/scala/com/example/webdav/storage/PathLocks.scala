package com.example.webdav.storage

import cats.effect.{Deferred, IO, IOLocal, Ref}
import cats.effect.std.Mutex
import cats.syntax.all.*

/** 以挂载内相对路径为节点的树形路径锁：
  * - 冲突包含相同路径、祖先与子孙，保证对目录和其子资源的写操作串行；
  * - 同一 Fiber 内可重入，外层已覆盖的路径不会重复获取，避免协调层与存储层互相等待；
  * - 互不冲突的子树可以并行执行。
  */
final class PathLocks private (
    state: Ref[IO, PathLocks.State],
    gate: Mutex[IO],
    held: IOLocal[Set[String]]
):

  import PathLocks.*

  def withLocks[A](paths: List[String])(fa: IO[A]): IO[A] =
    val normalized = paths.map(normalize).distinct
    IO.uncancelable { poll =>
      held.get.flatMap { owned =>
        val missing = normalized.filterNot(path => owned.exists(parent => covers(parent, path)))
        if missing.isEmpty then poll(fa)
        else
          listAcquire(missing).bracketCase { _ =>
            held.update(_ ++ missing) *> poll(fa)
          } { (_, _) =>
            held.update(_ -- missing) *> listRelease(missing)
          }
      }
    }

  private def listAcquire(paths: List[String]): IO[Unit] =
    val set = paths.toSet
    for
      signal <- Deferred[IO, Unit]
      waiter = Waiter(set, signal)
      acquired <- gate.lock.surround {
        state.modify { current =>
          if canGrant(current.active, set) then (current.copy(active = current.active ++ set), true)
          else (current.copy(waiters = current.waiters :+ waiter), false)
        }
      }
      _ <-
        if acquired then IO.unit
        else IO.uncancelable(poll => poll(signal.get).onCancel(cancelWaiter(waiter)))
    yield ()

  private def cancelWaiter(waiter: Waiter): IO[Unit] =
    gate.lock.surround {
      state
        .modify { current =>
          if current.waiters.contains(waiter) then
            (current.copy(waiters = current.waiters.filterNot(_ == waiter)), false)
          else
            (current.copy(active = current.active -- waiter.paths), true)
        }
        .flatMap { wasGranted =>
          if wasGranted then dispatch else IO.unit
        }
    }

  private def listRelease(paths: List[String]): IO[Unit] =
    gate.lock.surround {
      state.modify(current => (current.copy(active = current.active -- paths), ())) *> dispatch
    }

  /** 在持有 gate 的前提下按到达顺序唤醒所有不再冲突的等待者。 */
  private def dispatch: IO[Unit] =
    state
      .modify { current =>
        var active = current.active
        val remaining = List.newBuilder[Waiter]
        val granted = List.newBuilder[Deferred[IO, Unit]]
        current.waiters.foreach { waiter =>
          if canGrant(active, waiter.paths) then
            active = active ++ waiter.paths
            granted += waiter.gate
          else remaining += waiter
        }
        (State(active, remaining.result()), granted.result())
      }
      .flatMap(_.traverse_(_.complete(()).void))
      .void

object PathLocks:

  private final case class Waiter(paths: Set[String], gate: Deferred[IO, Unit])

  private final case class State(active: Set[String], waiters: List[Waiter])

  def create: IO[PathLocks] =
    for
      state <- Ref.of[IO, State](State(Set.empty, Nil))
      gate <- Mutex[IO]
      held <- IOLocal(Set.empty[String])
    yield new PathLocks(state, gate, held)

  /** 挂载内相对路径规范化：去掉首尾斜杠，根为 ""。 */
  private def normalize(path: String): String =
    val withoutLeading = path.stripPrefix("/")
    val withoutTrailing = withoutLeading.reverse.dropWhile(_ == '/').reverse
    if withoutTrailing == "/" then "" else withoutTrailing

  private def covers(parent: String, child: String): Boolean =
    parent.isEmpty || child == parent || child.startsWith(parent + "/")

  /** 根路径与任何路径都冲突；普通路径在相同、祖先、子孙关系下冲突。 */
  private def conflicts(a: String, b: String): Boolean =
    if a.isEmpty || b.isEmpty then true
    else a == b || a.startsWith(b + "/") || b.startsWith(a + "/")

  private def canGrant(active: Set[String], paths: Set[String]): Boolean =
    paths.forall(path => active.forall(activePath => !conflicts(activePath, path)))
