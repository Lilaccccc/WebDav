package com.example.webdav.protocol

import org.http4s.Method

enum WebDavMethod(val name: String):
  case Options extends WebDavMethod("OPTIONS")
  case Get extends WebDavMethod("GET")
  case Head extends WebDavMethod("HEAD")
  case Put extends WebDavMethod("PUT")
  case Delete extends WebDavMethod("DELETE")
  case PropFind extends WebDavMethod("PROPFIND")
  case PropPatch extends WebDavMethod("PROPPATCH")
  case MkCol extends WebDavMethod("MKCOL")
  case Copy extends WebDavMethod("COPY")
  case Move extends WebDavMethod("MOVE")
  case Lock extends WebDavMethod("LOCK")
  case Unlock extends WebDavMethod("UNLOCK")

object WebDavMethod:

  val all: Set[String] = values.map(_.name).toSet

  def fromName(name: String): Option[WebDavMethod] =
    values.find(_.name.equalsIgnoreCase(name))

  def httpMethod(method: WebDavMethod): Method = method match
    case Options   => Method.OPTIONS
    case Get       => Method.GET
    case Head      => Method.HEAD
    case Put       => Method.PUT
    case Delete    => Method.DELETE
    case PropFind  => Method.PROPFIND
    case PropPatch => Method.PROPPATCH
    case MkCol     => Method.MKCOL
    case Copy      => Method.COPY
    case Move      => Method.MOVE
    case Lock      => Method.LOCK
    case Unlock    => Method.UNLOCK
