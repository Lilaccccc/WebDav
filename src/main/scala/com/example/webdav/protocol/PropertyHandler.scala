package com.example.webdav.protocol

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import com.example.webdav.config.Permission
import com.example.webdav.error.WebDavError
import com.example.webdav.lock.Depth
import com.example.webdav.storage.{DeadProperty, FileResource}
import com.example.webdav.xml.XmlNode
import fs2.Stream
import org.http4s.Response

import java.time.temporal.ChronoUnit

object PropertyHandler extends WebDavMethodHandler:

  private val OctetStream = "application/octet-stream"
  private val ResponseConcurrency = 8
  private val MaxTraversalDepth = 64

  private final case class PropEntry(qname: XmlCodec.QName, node: XmlNode)

  def handle(ctx: WebDavContext): IO[Response[IO]] =
    ctx.method match
      case WebDavMethod.PropFind  => propfind(ctx)
      case WebDavMethod.PropPatch => proppatch(ctx)
      case other =>
        IO.raiseError(
          WebDavError.MethodNotAllowed(s"不支持的方法: ${other.name}", Set("PROPFIND", "PROPPATCH"))
        )

  // ---------- PROPFIND ----------

  private def propfind(ctx: WebDavContext): IO[Response[IO]] =
    for
      _ <- ctx.require(Permission.Read)
      request <- readPropFindRequest(ctx)
      root <- ctx.storage.stat(ctx.storagePath).flatMap {
        case Some(found) => IO.pure(found)
        case None        => IO.raiseError(WebDavError.NotFound(s"资源不存在: ${ctx.path}"))
      }
      _ <- ctx.evaluateIfHeader(ctx.path, Some(root.etag))
      depth <- resolveDepth(ctx)
      entries <- collect(ctx, root, depth)
      now <- IO.realTimeInstant
      responses <- Stream
        .emits(entries)
        .covary[IO]
        .parEvalMap(ResponseConcurrency) { case (storagePath, resource) =>
          buildResponse(ctx, storagePath, resource, request, now)
        }
        .compile
        .toList
    yield Responses.multistatus(XmlCodec.multistatus(responses))

  private def readPropFindRequest(ctx: WebDavContext): IO[XmlCodec.PropFindRequest] =
    Bodies.collect(ctx.body, ctx.config.storage.maxXmlBytes).flatMap { bytes =>
      if Bodies.isBlank(bytes) then IO.pure(XmlCodec.PropFindRequest.AllProp)
      else
        IO.blocking(XmlCodec.parsePropFind(bytes)).flatMap { parsed =>
          IO.fromEither(parsed.left.map(WebDavError.BadRequest(_)))
        }
    }

  /** 缺省 Depth 是 infinity（RFC 4918 §9.1）；服务端拒绝时必须带 propfind-finite-depth 条件。 */
  private def resolveDepth(ctx: WebDavContext): IO[Depth] =
    val depth = ctx.headers.depth.getOrElse(Depth.Infinity)
    IO.raiseWhen(depth == Depth.Infinity && !ctx.config.protocol.allowInfiniteDepth)(
      WebDavError.Forbidden("服务端拒绝 Depth: infinity", Some("propfind-finite-depth"))
    ).as(depth)

  private def collect(
      ctx: WebDavContext,
      root: FileResource,
      depth: Depth
  ): IO[List[(String, FileResource)]] =
    if !root.isDirectory || depth == Depth.Zero then IO.pure(List(ctx.storagePath -> root))
    else
      val limit = ctx.config.storage.maxPropfindEntries
      Ref.of[IO, Vector[(String, FileResource)]](Vector(ctx.storagePath -> root)).flatMap { ref =>
        def walk(storagePath: String, current: Depth, level: Int): IO[Unit] =
          if current == Depth.Zero then IO.unit
          else if level > MaxTraversalDepth then
            IO.raiseError(WebDavError.InsufficientStorage(s"PROPFIND 目录层级超过上限 $MaxTraversalDepth"))
          else
            ctx.storage.list(storagePath).flatMap(_.traverse_ { child =>
              for
                size <- ref.modify { entries =>
                  val next = entries :+ (child.path -> child)
                  (next, next.size)
                }
                _ <- IO.raiseWhen(size > limit)(
                  WebDavError.InsufficientStorage(s"PROPFIND 条目数超过上限 $limit")
                )
                _ <-
                  if child.isDirectory && current == Depth.Infinity then
                    walk(child.path, Depth.Infinity, level + 1)
                  else IO.unit
              yield ()
            })

        walk(ctx.storagePath, depth, 0) *> ref.get.map(_.toList)
      }

  private def buildResponse(
      ctx: WebDavContext,
      storagePath: String,
      resource: FileResource,
      request: XmlCodec.PropFindRequest,
      now: java.time.Instant
  ): IO[XmlNode] =
    for
      dead <- ctx.props.get(storagePath)
      locks <- ctx.locks.locksOn(ctx.webdavPathOf(storagePath))
      lockNodes <- locks.traverse(lock => ctx.lockHref(lock).map(href => XmlCodec.activeLock(lock, href, now)))
    yield
      val entries = liveProps(resource, lockNodes) ++ dead.map { prop =>
        PropEntry(XmlCodec.QName(prop.namespace, prop.name), XmlNode.Raw(prop.xml))
      }
      val href = ctx.hrefOf(storagePath, resource.isDirectory)
      request match
        case XmlCodec.PropFindRequest.AllProp =>
          XmlCodec.response(href, List(XmlCodec.propstat(entries.map(_.node), 200)))
        case XmlCodec.PropFindRequest.PropName =>
          XmlCodec.response(href, List(XmlCodec.propstat(entries.map(entry => propElem(entry.qname, Nil)), 200)))
        case XmlCodec.PropFindRequest.Prop(names) =>
          val available = entries.map(entry => key(entry.qname) -> entry).toMap
          val found = names.flatMap(name => available.get(key(name)))
          val missing = names.filterNot(name => available.contains(key(name)))
          val propstats = List(
            Option.when(found.nonEmpty)(XmlCodec.propstat(found.map(_.node), 200)),
            Option.when(missing.nonEmpty)(XmlCodec.propstat(missing.map(name => propElem(name, Nil)), 404))
          ).flatten
          XmlCodec.response(href, propstats)

  private def liveProps(resource: FileResource, lockNodes: List[XmlNode]): List[PropEntry] =
    def davProp(name: String, children: List[XmlNode]): PropEntry =
      PropEntry(XmlCodec.QName(XmlCodec.Dav, name), XmlNode.dav(name)(children*))

    val resourcetype =
      if resource.isDirectory then davProp("resourcetype", List(XmlNode.dav("collection")()))
      else davProp("resourcetype", Nil)

    val base = List(
      resourcetype,
      davProp("creationdate", List(XmlNode.Text(resource.created.truncatedTo(ChronoUnit.SECONDS).toString))),
      davProp("getlastmodified", List(XmlNode.Text(HttpDates.rfc1123(resource.lastModified)))),
      davProp("getetag", List(XmlNode.Text(resource.etag))),
      davProp("supportedlock", childrenOf(XmlCodec.supportedLock)),
      davProp("lockdiscovery", childrenOf(XmlCodec.lockDiscovery(lockNodes)))
    )

    val content =
      if resource.isDirectory then Nil
      else
        List(
          davProp("getcontentlength", List(XmlNode.Text(resource.size.toString))),
          davProp("getcontenttype", List(XmlNode.Text(resource.contentType.getOrElse(OctetStream))))
        )

    base ++ content

  /** XmlCodec 里的 supportedlock / lockdiscovery 已经是完整元素，这里只取其子节点，避免再包一层同名元素。 */
  private def childrenOf(node: XmlNode): List[XmlNode] = node match
    case XmlNode.Elem(_, _, _, children) => children
    case other                           => List(other)

  private def propElem(qname: XmlCodec.QName, children: List[XmlNode]): XmlNode =
    if qname.namespace == XmlCodec.Dav then XmlNode.dav(qname.name)(children*)
    else XmlNode.Elem("", qname.name, List("xmlns" -> qname.namespace), children)

  private def key(qname: XmlCodec.QName): (String, String) = (qname.namespace, qname.name)

  // ---------- PROPPATCH ----------

  private def proppatch(ctx: WebDavContext): IO[Response[IO]] =
    for
      _ <- ctx.requireWritable
      response <- ctx.storage.withPathLocks(List(ctx.storagePath)) {
        for
          current <- ctx.storage.stat(ctx.storagePath).flatMap {
            case Some(found) => IO.pure(found)
            case None        => IO.raiseError(WebDavError.NotFound(s"资源不存在: ${ctx.path}"))
          }
          _ <- ctx.evaluateIfHeader(ctx.path, Some(current.etag))
          _ <- ctx.checkConditionalWrite(Some(current))
          _ <- ctx.requireLockToken(ctx.path)
          bytes <- Bodies.collect(ctx.body, ctx.config.storage.maxXmlBytes)
          update <- IO.blocking(XmlCodec.parsePropertyUpdate(bytes)).flatMap { parsed =>
            IO.fromEither(parsed.left.map(WebDavError.BadRequest(_)))
          }
          writableSets = update.sets.filterNot { case (qname, _) => isProtected(qname) }
          writableRemoves = update.removes.filterNot(isProtected)
          denied = update.sets.map(_._1).filter(isProtected) ++ update.removes.filter(isProtected)
          _ <- if writableSets.isEmpty && writableRemoves.isEmpty then IO.unit
               else
                 ctx.props.update(
                   ctx.storagePath,
                   writableSets.map { case (qname, node) => DeadProperty(qname.namespace, qname.name, node.toString) },
                   writableRemoves.map(qname => (qname.namespace, qname.name))
                 )
        yield
          val applied = (writableSets.map(_._1) ++ writableRemoves).map(qname => propElem(qname, Nil))
          val rejected = denied.map(qname => propElem(qname, Nil))
          val propstats = List(
            Option.when(applied.nonEmpty)(XmlCodec.propstat(applied, 200)),
            Option.when(rejected.nonEmpty)(
              XmlCodec.propstat(rejected, 403, Some("cannot-modify-protected-property"))
            )
          ).flatten
          val href = ctx.hrefOf(ctx.storagePath, current.isDirectory)
          Responses.multistatus(XmlCodec.multistatus(List(XmlCodec.response(href, propstats))))
      }
    yield response

  /** DAV: 命名空间下的活属性全部只读，客户端改它们一律 403。 */
  private def isProtected(qname: XmlCodec.QName): Boolean = qname.namespace == XmlCodec.Dav
