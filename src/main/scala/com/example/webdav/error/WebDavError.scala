package com.example.webdav.error

import org.http4s.Status

/** condition 是 RFC 4918 里 DAV: 命名空间下的错误元素名，响应体形如
  * `<D:error xmlns:D="DAV:"><D:lock-token-submitted/></D:error>`。
  */
sealed abstract class WebDavError(
    val status: Status,
    val message: String,
    val condition: Option[String]
) extends Exception(message)

object WebDavError:

  final case class BadRequest(msg: String) extends WebDavError(Status.BadRequest, msg, None)

  final case class Unauthorized(msg: String, realm: String)
      extends WebDavError(Status.Unauthorized, msg, None)

  final case class Forbidden(msg: String, cond: Option[String] = None)
      extends WebDavError(Status.Forbidden, msg, cond)

  final case class NotFound(msg: String) extends WebDavError(Status.NotFound, msg, None)

  final case class MethodNotAllowed(msg: String, allowed: Set[String])
      extends WebDavError(Status.MethodNotAllowed, msg, None)

  final case class Conflict(msg: String, cond: Option[String] = None)
      extends WebDavError(Status.Conflict, msg, cond)

  final case class PreconditionFailed(msg: String, cond: Option[String] = None)
      extends WebDavError(Status.PreconditionFailed, msg, cond)

  final case class Locked(msg: String, cond: Option[String] = None)
      extends WebDavError(Status.Locked, msg, cond)

  final case class UnsupportedMediaType(msg: String)
      extends WebDavError(Status.UnsupportedMediaType, msg, None)

  final case class PayloadTooLarge(msg: String)
      extends WebDavError(Status.PayloadTooLarge, msg, None)

  final case class RangeNotSatisfiable(msg: String)
      extends WebDavError(Status.RangeNotSatisfiable, msg, None)

  final case class BadGateway(msg: String) extends WebDavError(Status.BadGateway, msg, None)

  final case class InsufficientStorage(msg: String)
      extends WebDavError(Status.InsufficientStorage, msg, None)

  final case class NotImplemented(msg: String) extends WebDavError(Status.NotImplemented, msg, None)

  final case class Internal(msg: String) extends WebDavError(Status.InternalServerError, msg, None)
