package com.example.webdav.auth

import java.security.MessageDigest
import java.security.SecureRandom
import java.util.Base64
import javax.crypto.SecretKeyFactory
import javax.crypto.spec.PBEKeySpec
import scala.util.Try

/** 密码哈希格式：pbkdf2-sha256$迭代次数$盐(base64)$哈希(base64)。不引入额外依赖，直接用 JDK。 */
object PasswordHash:

  private val Algorithm = "PBKDF2WithHmacSHA256"
  private val Prefix = "pbkdf2-sha256"
  private val DefaultIterations = 210000
  private val SaltBytes = 16
  private val KeyBits = 256
  private val KeyBytes = KeyBits / 8
  private val MinIterations = 10_000
  private val MaxIterations = 5_000_000
  private val MinSaltBytes = 8
  private val MaxSaltBytes = 64
  private val Random = new SecureRandom()

  private final case class Params(iterations: Int, salt: Array[Byte], expected: Array[Byte])

  def isHashed(value: String): Boolean = value.startsWith(Prefix + "$")

  def hash(password: String, iterations: Int = DefaultIterations): String =
    val salt = new Array[Byte](SaltBytes)
    Random.nextBytes(salt)
    val derived = derive(password, salt, iterations)
    s"$Prefix$$$iterations$$${Base64.getEncoder.encodeToString(salt)}$${Base64.getEncoder.encodeToString(derived)}"

  /** 启动时校验配置里的哈希串：迭代次数与长度都要在合理范围内，否则不可信配置能把 CPU 打满。 */
  def validate(encoded: String): Either[String, Unit] = parse(encoded).map(_ => ())

  def verify(password: String, encoded: String): Boolean =
    parse(encoded) match
      case Right(params) =>
        Try(MessageDigest.isEqual(params.expected, derive(password, params.salt, params.iterations))).getOrElse(false)
      case Left(_) => false

  private def parse(encoded: String): Either[String, Params] =
    encoded.split("\\$").toList match
      case Prefix :: iterationText :: saltB64 :: hashB64 :: Nil =>
        for
          count <- Try(iterationText.toInt).toEither.left.map(_ => "迭代次数不是整数")
          _ <- Either.cond(
            count >= MinIterations && count <= MaxIterations,
            (),
            s"迭代次数必须在 $MinIterations-$MaxIterations 之间"
          )
          salt <- Try(Base64.getDecoder.decode(saltB64)).toEither.left.map(_ => "盐不是合法的 base64")
          _ <- Either.cond(
            salt.length >= MinSaltBytes && salt.length <= MaxSaltBytes,
            (),
            s"盐长度必须在 $MinSaltBytes-$MaxSaltBytes 字节之间"
          )
          expected <- Try(Base64.getDecoder.decode(hashB64)).toEither.left.map(_ => "哈希不是合法的 base64")
          _ <- Either.cond(expected.length == KeyBytes, (), s"哈希长度必须是 $KeyBytes 字节")
        yield Params(count, salt, expected)
      case _ => Left(s"格式必须是 $Prefix$$迭代次数$$盐$$哈希")

  private def derive(password: String, salt: Array[Byte], iterations: Int): Array[Byte] =
    val spec = new PBEKeySpec(password.toCharArray, salt, iterations, KeyBits)
    try SecretKeyFactory.getInstance(Algorithm).generateSecret(spec).getEncoded
    finally spec.clearPassword()
