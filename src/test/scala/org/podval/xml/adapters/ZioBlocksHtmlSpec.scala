package org.podval.xml.adapters

import org.podval.xml.{Xml, XmlAttribute, XmlError, XmlName, XmlNamespace, XmlParser}
import Xml.given
import ZioBlocksHtml.given
import org.scalatest.funsuite.AnyFunSuite

final class ZioBlocksHtmlSpec extends AnyFunSuite:
  private val tei: String = "http://www.tei-c.org/ns/1.0"

  private def attr(element: ZioBlocksHtml.Element, attribute: XmlAttribute): Option[String] =
    element.getAttributes.collectFirst { case (name, value) if name.is(attribute) => value }

  test("qualified names keep a declared URI") {
    val el: ZioBlocksHtml.Element = ZioBlocksHtml.element(
      "tei:p",
      Seq("xmlns:tei" -> tei, "xml:id" -> "n1"),
      Seq(ZioBlocksHtml.text("a"))
    )
    assert(el.getName.qName == "tei:p")
    assert(el.getName.uri.contains(tei))
    assert(attr(el, XmlAttribute.XmlId).contains("n1"))
    val renamed: ZioBlocksHtml.Element = ZioBlocksHtml.withName(el, "div")
    assert(renamed.getName.qName == "div")
    assert(renamed.getName.uri.isEmpty)
  }

  test("a custom prefixed attribute keeps its URI from a sibling xmlns declaration") {
    val el: ZioBlocksHtml.Element = ZioBlocksHtml.element(
      "p",
      Seq("xmlns:tei" -> tei, "tei:n" -> "1"),
      Seq.empty
    )
    val n: XmlName = el.getAttributes.collect { case (name, _) if name.qName == "tei:n" => name }.head
    assert(n.uri.contains(tei))
    assert(el.getAttributes.collectFirst { case (name, value) if name.qName == "tei:n" => value }.contains("1"))
  }

  test("to round-trips a prefixed element and an inherited namespace") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      s"""<tei:p xmlns:tei="$tei"><tei:hi>a</tei:hi></tei:p>"""
    )
    val html: ZioBlocksHtml.Element = xml.to[ZioBlocksHtml.Element]
    assert(html.getName.qName == "tei:p")
    assert(html.getName.uri.contains(tei))
    val hi: ZioBlocksHtml.Element = html.getChildren.flatMap(_.asElement).head
    assert(hi.getName.qName == "tei:hi")
    assert(hi.getName.uri.contains(tei))
    val round: Xml.Element = html.to[Xml.Element]
    assert(round.getName.qName == "tei:p")
    assert(round.getName.uri.contains(tei))
    assert(round.get(XmlAttribute.Xmlns("tei")).contains(tei))
    val roundHi: Xml.Element = round.childElements.head
    assert(roundHi.getName.qName == "tei:hi")
    assert(roundHi.getName.uri.contains(tei))
    assert(roundHi.getText == "a")
  }

  test("to keeps a custom prefixed attribute URI without xmlns on that element") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      s"""<p xmlns:tei="$tei"><hi tei:n="1"/></p>"""
    )
    val round: Xml.Element = xml.to[ZioBlocksHtml.Element].to[Xml.Element]
    val hi: Xml.Element = round.childElements.head
    assert(hi.getName.qName == "hi")
    val n: XmlName = hi.getAttributes.collect { case (name, _) if name.qName == "tei:n" => name }.head
    assert(n.uri.contains(tei))
    assert(hi.get("tei:n").contains("1"))
  }

  test("conversion rejects a conflicting namespace declaration") {
    val prefixed: Xml.Element = Xml.element(
      XmlName("p", Some(XmlNamespace(tei, Some("tei")))),
      Seq(XmlAttribute.Xmlns("tei").name -> "http://example.org/other"),
      Seq(Xml.text("a"))
    )
    val prefixError: XmlError = intercept[XmlError](prefixed.to[ZioBlocksHtml.Element])
    assert(prefixError.getMessage.contains("Conflicting binding for prefix tei"), prefixError.getMessage)
    val empty: Xml.Element = Xml.element(
      XmlName("p", Some(XmlNamespace(tei, Some("tei")))),
      Seq(XmlAttribute.Xmlns("tei").name -> ""),
      Seq.empty
    )
    val emptyError: XmlError = intercept[XmlError](empty.to[ZioBlocksHtml.Element])
    assert(emptyError.getMessage.contains("Conflicting binding for prefix tei"), emptyError.getMessage)
    assert(emptyError.getMessage.contains("declared ,"), emptyError.getMessage)
    val defaulted: Xml.Element = Xml.element(
      XmlName("p", Some(XmlNamespace(tei, None))),
      Seq(XmlAttribute.Xmlns.name -> "http://example.org/other"),
      Seq.empty
    )
    val defaultError: XmlError = intercept[XmlError](defaulted.to[ZioBlocksHtml.Element])
    assert(defaultError.getMessage.contains("Conflicting default namespace"), defaultError.getMessage)
    val shared: Xml.Element = Xml.element(
      XmlName("el"),
      Seq(
        XmlName("a", Some(XmlNamespace("urn:a", Some("p")))) -> "1",
        XmlName("b", Some(XmlNamespace("urn:b", Some("p")))) -> "2"
      ),
      Seq.empty
    )
    val sharedError: XmlError = intercept[XmlError](shared.to[ZioBlocksHtml.Element])
    assert(sharedError.getMessage.contains("Conflicting binding for prefix p on p:b"), sharedError.getMessage)
    assert(sharedError.getMessage.contains("declared urn:a"), sharedError.getMessage)
    assert(sharedError.getMessage.contains("expected urn:b"), sharedError.getMessage)
  }

  test("conversion keeps void children") {
    import zio.blocks.html.*
    val tree = div(img(src := "/tea.png"), br, "x", input(`type` := "text"))
    val xml: Xml.Element = tree.to[Xml.Element]
    assert(xml.getChildren.flatMap(_.asElement).map(_.getName.localName) == Seq("img", "br", "input"))
    assert(xml.childElements.head.get("src").contains("/tea.png"))
    assert(xml.getText == "x")
  }
