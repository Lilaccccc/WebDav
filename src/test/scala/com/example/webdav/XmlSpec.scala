package com.example.webdav

import com.example.webdav.xml.SecureXml
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets

class XmlSpec extends CatsEffectSuite:

  private def parse(text: String): Either[String, scala.xml.Elem] =
    SecureXml.parse(text.getBytes(StandardCharsets.UTF_8))

  test("合法文档可以解析") {
    assert(parse("""<D:propfind xmlns:D="DAV:"><D:prop><D:getetag/></D:prop></D:propfind>""").isRight)
  }

  test("嵌套深度超限在解析阶段就被拒绝，不会爆栈") {
    val depth = SecureXml.MaxDepth + 100
    assert(parse("<a>" * depth + "</a>" * depth).isLeft)
  }

  test("节点数超限被拒绝") {
    val xml = "<r>" + "<a/>" * (SecureXml.MaxNodes + 10) + "</r>"
    assert(parse(xml).isLeft)
  }

  test("带 DTD 的文档被拒绝（XXE 防护）") {
    val xml = """<!DOCTYPE foo [<!ENTITY xxe SYSTEM "file:///etc/passwd">]><foo>&xxe;</foo>"""
    assert(parse(xml).isLeft)
  }
