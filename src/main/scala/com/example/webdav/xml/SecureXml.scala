package com.example.webdav.xml

import org.xml.sax.InputSource
import scala.xml.{Elem, Node}
import scala.xml.factory.XMLLoader

import java.io.ByteArrayInputStream
import javax.xml.parsers.{SAXParser, SAXParserFactory}

object SecureXml:

  val MaxDepth = 64
  val MaxNodes = 20000

  private val Loader = new XMLLoader[Elem]:
    override def parser: SAXParser = newParser()

  private def newParser(): SAXParser =
    val factory = SAXParserFactory.newInstance()
    factory.setNamespaceAware(true)
    // 禁用 DTD / 外部实体，避免 XXE 与实体膨胀；sizes 由调用方在读入前限制
    factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true)
    factory.setFeature("http://xml.org/sax/features/external-general-entities", false)
    factory.setFeature("http://xml.org/sax/features/external-parameter-entities", false)
    factory.setFeature("http://apache.org/xml/features/nonvalidating/load-external-dtd", false)
    factory.setXIncludeAware(false)
    factory.newSAXParser()

  def parse(bytes: Array[Byte]): Either[String, Elem] =
    try
      val elem = Loader.loadXML(new InputSource(new ByteArrayInputStream(bytes)), newParser())
      checkLimits(elem)
    catch case e: Exception => Left(s"XML 解析失败: ${e.getMessage}")

  private def checkLimits(root: Elem): Either[String, Elem] =
    var nodes = 0
    var depthExceeded = false

    def walk(node: Node, depth: Int): Unit =
      nodes += 1
      if depth > MaxDepth then depthExceeded = true
      node.child.foreach(child => walk(child, depth + 1))

    walk(root, 1)
    if depthExceeded then Left(s"XML 嵌套深度超过 $MaxDepth")
    else if nodes > MaxNodes then Left(s"XML 节点数超过 $MaxNodes")
    else Right(root)

  /** 取元素的命名空间 URI；无前缀且无默认命名空间时返回空串。 */
  def namespaceOf(elem: Elem): String =
    Option(elem.scope.getURI(elem.prefix)).getOrElse("")

  def localNameOf(elem: Elem): String = elem.label
