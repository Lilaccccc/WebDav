package com.example.webdav.auth

import com.example.webdav.config.Permission

final case class Principal(
    username: String,
    permissions: Set[Permission],
    allowedMounts: Option[Set[String]]
):
  def canAccess(mountPath: String): Boolean = allowedMounts.forall(_.contains(mountPath))

  def has(permission: Permission): Boolean = permissions.contains(permission)
