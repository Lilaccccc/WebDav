package com.example.webdav.lock

import java.time.Instant

/** path 是 WebDAV 路径（以 / 开头），锁的作用范围与 URL 资源一一对应，与具体存储后端无关。 */
final case class LockInfo(
    token: String,
    path: String,
    owner: Option[String],
    depth: Depth,
    createdAt: Instant,
    expiresAt: Instant
):
  def isExpired(now: Instant): Boolean = !expiresAt.isAfter(now)
