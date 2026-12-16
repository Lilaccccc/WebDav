package com.example.webdav.xml

/** 极简 XML 输出模型。WebDAV 响应体结构固定，手写序列化比依赖 scala-xml 的 scope 继承更可控，
  * 也能把已存储的死属性原样（Raw）嵌回响应。
  */
sealed trait XmlNode

object XmlNode:

  final case class Elem(
      prefix: String,
      name: String,
      attrs: List[(String, String)],
      children: List[XmlNode]
  ) extends XmlNode

  final case class Text(value: String) extends XmlNode

  /** 原样输出的 XML 片段，仅用于回显服务端自己存储过的内容。 */
  final case class Raw(xml: String) extends XmlNode

  def elem(name: String, attrs: (String, String)*)(children: XmlNode*): Elem =
    Elem("", name, attrs.toList, children.toList)

  def dav(name: String, attrs: (String, String)*)(children: XmlNode*): Elem =
    Elem("D", name, attrs.toList, children.toList)

object XmlWriter:

  private val Declaration = """<?xml version="1.0" encoding="utf-8"?>"""

  def render(node: XmlNode, declaration: Boolean = true): String =
    val body = write(node)
    if declaration then Declaration + body else body

  private def write(node: XmlNode): String = node match
    case XmlNode.Text(value)  => escape(value)
    case XmlNode.Raw(xml)     => xml
    case XmlNode.Elem(prefix, name, attrs, children) =>
      val tag = if prefix.isEmpty then name else s"$prefix:$name"
      val renderedAttrs = attrs.map((k, v) => s""" $k="${escapeAttr(v)}"""").mkString
      if children.isEmpty then s"<$tag$renderedAttrs/>"
      else s"<$tag$renderedAttrs>${children.map(write).mkString}</$tag>"

  private def escape(value: String): String =
    val sb = new StringBuilder(value.length + 16)
    value.foreach {
      case '&' => sb.append("&amp;")
      case '<' => sb.append("&lt;")
      case '>' => sb.append("&gt;")
      case c   => sb.append(c)
    }
    sb.toString

  private def escapeAttr(value: String): String =
    val sb = new StringBuilder(value.length + 16)
    value.foreach {
      case '&' => sb.append("&amp;")
      case '<' => sb.append("&lt;")
      case '>' => sb.append("&gt;")
      case '"' => sb.append("&quot;")
      case c   => sb.append(c)
    }
    sb.toString
