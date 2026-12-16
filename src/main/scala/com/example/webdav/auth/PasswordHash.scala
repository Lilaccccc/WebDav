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
  private val Random = new SecureRandom()

  def isHashed(value: String): Boolean = value.startsWith(Prefix + "$")

  def hash(password: String, iterations: Int = DefaultIterations): String =
    val salt = new Array[Byte](SaltBytes)
    Random.nextBytes(salt)
    val derived = derive(password, salt, iterations)
    s"$Prefix$$$iterations$$${Base64.getEncoder.encodeToString(salt)}$${Base64.getEncoder.encodeToString(derived)}"

  def verify(password: String, encoded: String): Boolean =
    encoded.split("\\$").toList match
      case Prefix :: iterationText :: saltB64 :: hashB64 :: Nil =>
        Try {
          val count = iterationText.toInt
          val salt = Base64.getDecoder.decode(saltB64)
          val expected = Base64.getDecoder.decode(hashB64)
          MessageDigest.isEqual(expected, derive(password, salt, count))
        }.getOrElse(false)
      case _ => false

  private def derive(password: String, salt: Array[Byte], iterations: Int): Array[Byte] =
    val spec = new PBEKeySpec(password.toCharArray, salt, iterations, KeyBits)
    try SecretKeyFactory.getInstance(Algorithm).generateSecret(spec).getEncoded
    finally spec.clearPassword()
