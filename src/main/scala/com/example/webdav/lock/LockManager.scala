package com.example.webdav.lock

import cats.effect.{IO, Ref, Resource}
import com.example.webdav.config.LockConfig
import com.example.webdav.error.WebDavError

import java.time.Instant
import java.util.UUID
import scala.concurrent.duration.FiniteDuration

trait LockManager:

  /** timeout 为 None 时使用配置的默认值；实际时长会被裁剪到 max-timeout 以内。 */
  def lock(path: String, owner: Option[String], depth: Depth, timeout: Option[FiniteDuration]): IO[LockInfo]

  /** 刷新直接加在 path 上的锁；令牌必须属于该路径上的锁。 */
  def refresh(path: String, token: String, timeout: Option[FiniteDuration]): IO[LockInfo]

  def unlock(path: String, token: String): IO[Unit]

  /** 直接加在该资源上的锁。 */
  def findLock(path: String): IO[Option[LockInfo]]

  /** 直接锁或祖先集合的深度锁（后者对当前资源同样生效）。 */
  def findEffectiveLock(path: String): IO[Option[LockInfo]]

  /** PROPFIND lockdiscovery 用：直接锁 + 继承下来的深度锁。 */
  def locksOn(path: String): IO[List[LockInfo]]

  def validateLock(path: String, tokens: Set[String]): IO[Boolean]

object LockManager:

  def resource(config: LockConfig): Resource[IO, LockManager] =
    Resource.eval(
      if config.enabled then InMemoryLockManager.create(config)
      else IO.pure(DisabledLockManager)
    )

object DisabledLockManager extends LockManager:

  private def unsupported: IO[Nothing] =
    IO.raiseError(WebDavError.NotImplemented("服务端未启用锁（protocol.lock.enabled=false）"))

  def lock(path: String, owner: Option[String], depth: Depth, timeout: Option[FiniteDuration]): IO[LockInfo] =
    unsupported

  def refresh(path: String, token: String, timeout: Option[FiniteDuration]): IO[LockInfo] = unsupported

  def unlock(path: String, token: String): IO[Unit] = unsupported

  def findLock(path: String): IO[Option[LockInfo]] = IO.pure(None)

  def findEffectiveLock(path: String): IO[Option[LockInfo]] = IO.pure(None)

  def locksOn(path: String): IO[List[LockInfo]] = IO.pure(Nil)

  def validateLock(path: String, tokens: Set[String]): IO[Boolean] = IO.pure(true)

/** 锁只保存在内存里：进程重启后所有锁失效，客户端会收到 423 并重新加锁。
  * 过期锁在每次操作时惰性清理，不额外起后台协程。
  */
final class InMemoryLockManager private (
    config: LockConfig,
    ref: Ref[IO, Map[String, LockInfo]]
) extends LockManager:

  def lock(path: String, owner: Option[String], depth: Depth, timeout: Option[FiniteDuration]): IO[LockInfo] =
    for
      now <- IO.realTimeInstant
      token = s"opaquelocktoken:${UUID.randomUUID().toString}"
      info = LockInfo(token, path, owner, depth, now, now.plusMillis(effectiveTimeout(timeout).toMillis))
      outcome <- ref.modify { locks =>
        val alive = purgeExpired(locks, now)
        alive.values.find(existing => conflicts(existing, path, depth)) match
          case Some(existing) => (alive, Left(existing))
          case None           => (alive.updated(path, info), Right(info))
      }
      result <- outcome.fold(
        existing => IO.raiseError[LockInfo](WebDavError.Locked(s"资源已被锁定: ${existing.path}", Some("no-conflicting-lock"))),
        info => IO.pure(info)
      )
    yield result

  def refresh(path: String, token: String, timeout: Option[FiniteDuration]): IO[LockInfo] =
    for
      now <- IO.realTimeInstant
      outcome <- ref.modify { locks =>
        val alive = purgeExpired(locks, now)
        alive.get(path) match
          case Some(existing) if existing.token == token =>
            val updated = existing.copy(expiresAt = now.plusMillis(effectiveTimeout(timeout).toMillis))
            (alive.updated(path, updated), Right(updated))
          case Some(_) =>
            (
              alive,
              Left(WebDavError.PreconditionFailed("锁令牌与当前资源上的锁不匹配", Some("lock-token-matches-request-uri")))
            )
          case None =>
            (
              alive,
              Left(WebDavError.PreconditionFailed("锁令牌无效、已过期或不属于当前资源", Some("lock-token-submitted")))
            )
      }
      result <- IO.fromEither(outcome)
    yield result

  /** 只能解除直接加在 Request-URI 上的锁；只被祖先深度锁覆盖时按 RFC 4918 §9.11 返回 409。 */
  def unlock(path: String, token: String): IO[Unit] =
    for
      now <- IO.realTimeInstant
      outcome <- ref.modify { locks =>
        val alive = purgeExpired(locks, now)
        alive.get(path) match
          case None =>
            (alive, Left(WebDavError.Conflict(s"该资源上没有可直接解除的锁: $path", Some("lock-token-matches-request-uri"))))
          case Some(existing) if existing.token != token =>
            (alive, Left(WebDavError.Conflict("锁令牌与该资源上的锁不匹配", Some("lock-token-matches-request-uri"))))
          case Some(_) => (alive - path, Right(()))
      }
      _ <- IO.fromEither(outcome)
    yield ()

  def findLock(path: String): IO[Option[LockInfo]] =
    alive.map(_.get(path))

  def findEffectiveLock(path: String): IO[Option[LockInfo]] =
    alive.map { locks =>
      locks.get(path).orElse {
        ancestors(path).flatMap(ancestor => locks.get(ancestor).filter(_.depth == Depth.Infinity)).headOption
      }
    }

  def locksOn(path: String): IO[List[LockInfo]] =
    alive.map { locks =>
      val direct = locks.get(path).toList
      val inherited = ancestors(path).flatMap(ancestor => locks.get(ancestor).filter(_.depth == Depth.Infinity))
      direct ++ inherited
    }

  def validateLock(path: String, tokens: Set[String]): IO[Boolean] =
    findEffectiveLock(path).map {
      case Some(lock) => tokens.contains(lock.token)
      case None       => true
    }

  private def alive: IO[Map[String, LockInfo]] =
    IO.realTimeInstant.flatMap { now =>
      ref.modify { locks =>
        val cleaned = purgeExpired(locks, now)
        (cleaned, cleaned)
      }
    }

  private def purgeExpired(locks: Map[String, LockInfo], now: Instant): Map[String, LockInfo] =
    locks.filterNot(_._2.isExpired(now))

  private def effectiveTimeout(timeout: Option[FiniteDuration]): FiniteDuration =
    timeout.getOrElse(config.defaultTimeout).min(config.maxTimeout)

  private def conflicts(existing: LockInfo, path: String, depth: Depth): Boolean =
    val existingCoversNew =
      existing.path == path || (existing.depth == Depth.Infinity && isAncestor(existing.path, path))
    val newCoversExisting = depth == Depth.Infinity && isAncestor(path, existing.path)
    existingCoversNew || newCoversExisting

  private def isAncestor(ancestor: String, path: String): Boolean =
    if ancestor == "/" then path != "/"
    else path.startsWith(ancestor + "/")

  private def ancestors(path: String): List[String] =
    val segments = path.split("/").filter(_.nonEmpty).toList
    segments.indices.map(i => "/" + segments.take(i).mkString("/")).toList.reverse

object InMemoryLockManager:

  def create(config: LockConfig): IO[LockManager] =
    Ref.of[IO, Map[String, LockInfo]](Map.empty).map(new InMemoryLockManager(config, _))
