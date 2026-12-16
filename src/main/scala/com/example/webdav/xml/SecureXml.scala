package com.example.webdav.xml

import org.xml.sax.{Attributes, InputSource, SAXException}
import scala.xml.Elem
import scala.xml.factory.XMLLoader
import scala.xml.parsing.NoBindingFactoryAdapter

import java.io.ByteArrayInputStream
import javax.xml.parsers.{SAXParser, SAXParserFactory}

object SecureXml:

  val MaxDepth = 64
  val MaxNodes = 20000

  private val Loader = new XMLLoader[Elem]:
    override def parser: SAXParser = newParser()

    /** 限制前移到解析阶段：超限立刻中断，避免先把整棵树建出来再递归检查（递归会爆栈）。 */
    override def adapter: NoBindingFactoryAdapter = new NoBindingFactoryAdapter:
      private var depth = 0
      private var nodes = 0

      override def startElement(uri: String, localName: String, qName: String, atts: Attributes): Unit =
        depth += 1
        nodes += 1
        if depth > MaxDepth then throw new SAXException(s"XML 嵌套深度超过 $MaxDepth")
        if nodes > MaxNodes then throw new SAXException(s"XML 节点数超过 $MaxNodes")
        super.startElement(uri, localName, qName, atts)

      override def endElement(uri: String, localName: String, qName: String): Unit =
        depth -= 1
        super.endElement(uri, localName, qName)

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
    try Right(Loader.loadXML(new InputSource(new ByteArrayInputStream(bytes)), newParser()))
    catch case e: Exception => Left(s"XML 解析失败: ${e.getMessage}")

  /** 取元素的命名空间 URI；无前缀且无默认命名空间时返回空串。 */
  def namespaceOf(elem: Elem): String =
    Option(elem.scope.getURI(elem.prefix)).getOrElse("")

  def localNameOf(elem: Elem): String = elem.label
