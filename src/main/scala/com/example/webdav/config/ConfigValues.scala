package com.example.webdav.config

import scala.concurrent.duration.FiniteDuration
import java.util.concurrent.TimeUnit
import scala.util.Try

/** HOCON 里 "1GB" / "10s" 这类带单位写法统一在这里解析，不依赖 PureConfig 自带实例，
  * 这样非法单位会直接报错，而不是被悄悄当成默认值。
  */
object ConfigValues:

  private val MemoryPattern = """^\s*(\d+)\s*([kKmMgGtT]?)[bB]?\s*$""".r
  private val DurationPattern = """^\s*(\d+)\s*(ms|s|m|h|d)\s*$""".r

  def parseMemorySize(raw: String): Either[String, Long] =
    raw match
      case MemoryPattern(amount, unit) =>
        val multiplier = unit.toLowerCase match
          case "k" => 1024L
          case "m" => 1024L * 1024
          case "g" => 1024L * 1024 * 1024
          case "t" => 1024L * 1024 * 1024 * 1024
          case _   => 1L
        Try(amount.toLong * multiplier).toEither.left.map(_ => s"数值过大: $raw")
      case _ => Left(s"无法解析大小: $raw（示例: 512MB、2GB、1048576）")

  def parseDuration(raw: String): Either[String, FiniteDuration] =
    raw match
      case DurationPattern(amount, unit) =>
        val multiplier = unit match
          case "ms" => 1L
          case "s"  => 1000L
          case "m"  => 60L * 1000
          case "h"  => 60L * 60 * 1000
          case "d"  => 24L * 60 * 60 * 1000
        Try(FiniteDuration(amount.toLong * multiplier, TimeUnit.MILLISECONDS)).toEither.left
          .map(_ => s"数值过大: $raw")
      case _ => Left(s"无法解析时长: $raw（示例: 500ms、10s、5m、1h）")
