package com.example.webdav.auth

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.example.webdav.config.{AuthConfig, Permission, UserConfig}
import org.http4s.Request
import org.typelevel.ci.CIStringSyntax
import org.typelevel.log4cats.Logger

import java.nio.charset.StandardCharsets
import java.util.Base64
import scala.util.Try

trait Authenticator:

  def realm: String

  /** 返回 None 表示凭据缺失或错误，由调用方回复 401 + WWW-Authenticate。 */
  def authenticate(request: Request[IO]): IO[Option[Principal]]

object Authenticator:

  def resource(config: AuthConfig, log: Logger[IO]): Resource[IO, Authenticator] =
    Resource.eval(
      if !config.enabled then
        log.info("认证已关闭，所有请求视为匿名且拥有全部权限").as(
          new AnonymousAuthenticator
        )
      else
        for
          users <- config.users.traverse(resolveUser(_, log))
          _ <- log.info(s"Basic 认证已启用，realm=${config.realm}，用户数=${users.size}")
        yield new BasicAuthenticator(config.realm, users.map(u => u._1 -> u._2).toMap)
    )

  private def resolveUser(
      user: UserConfig,
      log: Logger[IO]
  ): IO[(String, BasicAuthenticator.Credentials)] =
    for
      verify <- user.passwordHash match
        case Some(hashed) =>
          IO.fromEither(
            PasswordHash
              .validate(hashed)
              .left
              .map(msg => new IllegalStateException(s"用户 ${user.username} 的 password-hash 非法: $msg"))
          ).as((candidate: String) => PasswordHash.verify(candidate, hashed))
        case None =>
          user.passwordEnv match
            case Some(envName) =>
              IO
                .blocking(sys.env.get(envName))
                .flatMap {
                  case Some(value) => IO.pure((candidate: String) => constantTimeEquals(candidate, value))
                  case None =>
                    IO.raiseError(
                      new IllegalStateException(s"用户 ${user.username} 的环境变量 $envName 未设置")
                    )
                }
            case None =>
              log
                .warn(s"用户 ${user.username} 使用明文密码，建议改用 password-hash 或 password-env")
                .as((candidate: String) => constantTimeEquals(candidate, user.password.getOrElse("")))
      _ <- IO.raiseWhen(user.permissions.isEmpty)(
        new IllegalStateException(s"用户 ${user.username} 没有配置任何权限")
      )
    yield user.username -> BasicAuthenticator.Credentials(verify, user.permissions, user.mounts)

  private def constantTimeEquals(a: String, b: String): Boolean =
    java.security.MessageDigest.isEqual(
      a.getBytes(StandardCharsets.UTF_8),
      b.getBytes(StandardCharsets.UTF_8)
    )

final class AnonymousAuthenticator extends Authenticator:

  val realm = "anonymous"

  def authenticate(request: Request[IO]): IO[Option[Principal]] =
    IO.pure(Some(Principal("anonymous", Permission.values.toSet, None)))

final class BasicAuthenticator(
    val realm: String,
    users: Map[String, BasicAuthenticator.Credentials]
) extends Authenticator:

  import BasicAuthenticator.*

  def authenticate(request: Request[IO]): IO[Option[Principal]] =
    request.headers.get(ci"Authorization").map(_.head.value) match
      case None => IO.pure(None)
      case Some(header) =>
        parseBasic(header) match
          case None => IO.pure(None)
          case Some((username, password)) =>
            users.get(username) match
              case None =>
                // 用户不存在时也走一次校验，避免通过响应时间区分用户是否存在
                IO.blocking(PasswordHash.verify(password, DummyHash)).as(None)
              case Some(credentials) =>
                IO.blocking(credentials.verify(password)).map { ok =>
                  if ok then Some(Principal(username, credentials.permissions, credentials.mounts))
                  else None
                }

object BasicAuthenticator:

  final case class Credentials(
      verify: String => Boolean,
      permissions: Set[Permission],
      mounts: Option[Set[String]]
  )

  private val DummyHash = PasswordHash.hash("invalid-placeholder-password")

  private def parseBasic(header: String): Option[(String, String)] =
    val trimmed = header.trim
    if !trimmed.regionMatches(true, 0, "Basic ", 0, 6) then None
    else
      Try(new String(Base64.getDecoder.decode(trimmed.substring(6).trim), StandardCharsets.UTF_8)).toOption
        .flatMap { decoded =>
          val idx = decoded.indexOf(':')
          if idx < 0 then None else Some((decoded.substring(0, idx), decoded.substring(idx + 1)))
        }
