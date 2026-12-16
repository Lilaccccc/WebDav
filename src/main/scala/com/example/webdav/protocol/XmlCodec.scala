package com.example.webdav.protocol

import com.example.webdav.lock.{Depth, LockInfo}
import com.example.webdav.xml.{SecureXml, XmlNode}
import org.http4s.Status
import scala.xml.{Elem, Node}

import java.time.Instant

object XmlCodec:

  val Dav = "DAV:"

  final case class QName(namespace: String, name: String)

  sealed trait PropFindRequest

  object PropFindRequest:
    case object AllProp extends PropFindRequest
    case object PropName extends PropFindRequest
    final case class Prop(names: List[QName]) extends PropFindRequest

  final case class PropertyUpdate(sets: List[(QName, Node)], removes: List[QName])

  final case class LockRequest(scope: String, lockType: String, owner: Option[String])

  // ---------- 请求解析 ----------

  def parsePropFind(body: Array[Byte]): Either[String, PropFindRequest] =
    SecureXml.parse(body).flatMap { root =>
      if !isDav(root, "propfind") then Left("PROPFIND 请求体必须是 <D:propfind>")
      else if hasChild(root, "propname") then Right(PropFindRequest.PropName)
      else
        children(root, "prop").headOption match
          case Some(prop) =>
            val names = prop.child.collect { case e: Elem => qnameOf(e) }.toList
            if names.isEmpty then Left("<D:prop> 不能为空")
            else Right(PropFindRequest.Prop(names))
          case None => Right(PropFindRequest.AllProp)
    }

  def parsePropertyUpdate(body: Array[Byte]): Either[String, PropertyUpdate] =
    SecureXml.parse(body).flatMap { root =>
      if !isDav(root, "propertyupdate") then Left("PROPPATCH 请求体必须是 <D:propertyupdate>")
      else
        val sets = children(root, "set").flatMap { set =>
          children(set, "prop").flatMap(prop => prop.child.collect { case e: Elem => qnameOf(e) -> e })
        }
        val removes = children(root, "remove").flatMap { remove =>
          children(remove, "prop").flatMap(prop => prop.child.collect { case e: Elem => qnameOf(e) })
        }
        if sets.isEmpty && removes.isEmpty then Left("PROPPATCH 请求体必须包含 set 或 remove")
        else Right(PropertyUpdate(sets, removes))
    }

  def parseLockInfo(body: Array[Byte]): Either[String, LockRequest] =
    SecureXml.parse(body).flatMap { root =>
      if !isDav(root, "lockinfo") then Left("LOCK 请求体必须是 <D:lockinfo>")
      else
        val scope = children(root, "lockscope").flatMap(_.child.collect { case e: Elem => e.label }).headOption
        val lockType = children(root, "locktype").flatMap(_.child.collect { case e: Elem => e.label }).headOption
        val owner = children(root, "owner").headOption.map(_.toString)
        (scope, lockType) match
          case (Some(s), Some(t)) => Right(LockRequest(s, t, owner))
          case _                  => Left("lockinfo 必须同时包含 lockscope 与 locktype")
    }

  private def isDav(elem: Elem, name: String): Boolean =
    SecureXml.namespaceOf(elem) == Dav && elem.label == name

  private def children(elem: Elem, name: String): List[Elem] =
    elem.child.collect { case e: Elem if isDav(e, name) => e }.toList

  private def hasChild(elem: Elem, name: String): Boolean = children(elem, name).nonEmpty

  private def qnameOf(elem: Elem): QName = QName(SecureXml.namespaceOf(elem), elem.label)

  // ---------- 响应构造 ----------

  def multistatus(responses: List[XmlNode]): XmlNode =
    XmlNode.Elem("D", "multistatus", List("xmlns:D" -> Dav), responses)

  def response(
      href: String,
      propstats: List[XmlNode],
      status: Option[Int] = None,
      description: Option[String] = None
  ): XmlNode =
    val base = List(XmlNode.dav("href")(XmlNode.Text(href)))
    val withStatus = status.map(code => XmlNode.dav("status")(XmlNode.Text(statusLine(code)))).toList
    val withDescription =
      description.map(text => XmlNode.dav("responsedescription")(XmlNode.Text(text))).toList
    XmlNode.dav("response")((base ++ propstats ++ withStatus ++ withDescription)*)

  def propstat(props: List[XmlNode], statusCode: Int, condition: Option[String] = None): XmlNode =
    val children =
      List(
        XmlNode.dav("prop")(props*),
        XmlNode.dav("status")(XmlNode.Text(statusLine(statusCode)))
      ) ++ condition.map(error).toList
    XmlNode.dav("propstat")(children*)

  def statusLine(code: Int): String =
    val reason = Status.fromInt(code).fold(_ => "", status => status.reason)
    s"HTTP/1.1 $code $reason"

  def error(condition: String): XmlNode =
    XmlNode.Elem(
      "D",
      "error",
      List("xmlns:D" -> Dav),
      List(XmlNode.dav(condition)())
    )

  def lockDiscovery(activeLocks: List[XmlNode]): XmlNode =
    XmlNode.dav("lockdiscovery")(activeLocks*)

  def activeLock(lock: LockInfo, lockRootHref: String, now: Instant): XmlNode =
    val remainingSeconds = math.max(1L, (lock.expiresAt.toEpochMilli - now.toEpochMilli + 999) / 1000)
    val ownerNode = lock.owner.map(raw => XmlNode.Raw(raw)).toList
    val children =
      List(
        XmlNode.dav("locktype")(XmlNode.dav("write")()),
        XmlNode.dav("lockscope")(XmlNode.dav("exclusive")()),
        XmlNode.dav("depth")(XmlNode.Text(lock.depth.render))
      ) ++ ownerNode ++ List(
        XmlNode.dav("timeout")(XmlNode.Text(s"Second-$remainingSeconds")),
        XmlNode.dav("locktoken")(XmlNode.dav("href")(XmlNode.Text(lock.token))),
        XmlNode.dav("lockroot")(XmlNode.dav("href")(XmlNode.Text(lockRootHref)))
      )
    XmlNode.dav("activelock")(children*)

  def supportedLock: XmlNode =
    XmlNode.dav("supportedlock")(
      XmlNode.dav("lockentry")(
        XmlNode.dav("lockscope")(XmlNode.dav("exclusive")()),
        XmlNode.dav("locktype")(XmlNode.dav("write")())
      )
    )

  def depthNode(depth: Depth): XmlNode = XmlNode.dav("depth")(XmlNode.Text(depth.render))
