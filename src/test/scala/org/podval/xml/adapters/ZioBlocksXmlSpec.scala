package org.podval.xml.adapters

import org.podval.xml.{Xml, XmlAttribute, XmlElement, XmlName, XmlNamespace, XmlParser}
import Xml.given
import ZioBlocksXml.given
import org.scalatest.funsuite.AnyFunSuite

final class ZioBlocksXmlSpec extends AnyFunSuite:
  private val tei: String = "http://www.tei-c.org/ns/1.0"

  test("element preserves name, attributes, and order") {
    val el: ZioBlocksXml.Element = ZioBlocksXml.element(
      "p",
      Seq("id" -> "a", "xml:id" -> "b", "class" -> "c"),
      Seq(ZioBlocksXml.text("hello"))
    )
    assert(el.getName.is(XmlElement.P))
    assert(XmlName.asPairs(el.getAttributes) == Seq("id" -> "a", "xml:id" -> "b", "class" -> "c"))
    assert(el.getChildren.flatMap(_.asText) == Seq("hello"))
  }

  test("round-trip through ZioBlocksXml preserves comments, PIs, CDATA, and namespaces") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      s"""<tei:p xmlns:tei="$tei" xmlns:xlink="${XmlNamespace.xlink.uri}" xml:id="n1">a<!--c--><?pi d?><![CDATA[<x>]]><tei:ref xlink:href="a.xml"/></tei:p>"""
    )
    val zioEl: ZioBlocksXml.Element = xml.to[ZioBlocksXml.Element]
    assert(zioEl.getName.qName == "tei:p")
    assert(zioEl.getName.uri.contains(tei))
    assert(zioEl.getChildren.flatMap(_.asComment) == Seq("c"))
    assert(zioEl.getChildren.flatMap(_.asProcessingInstruction) == Seq(("pi", "d")))
    assert(zioEl.getChildren.flatMap(_.asCData) == Seq("<x>"))

    val round: Xml.Element = zioEl.to[Xml.Element]
    assert(round.getName.uri.contains(tei))
    assert(round.get(XmlAttribute.XmlId).contains("n1"))
    assert(round.getChildren.flatMap(_.asComment) == Seq("c"))
    assert(round.getChildren.flatMap(_.asProcessingInstruction) == Seq(("pi", "d")))
    assert(round.getChildren.flatMap(_.asCData) == Seq("<x>"))
    val ref: Xml.Element = round.childElements.head
    assert(ref.getName.uri.contains(tei))
    assert(ref.getAttributes.exists((n, v) => n.qName == "xlink:href" && n.uri.contains(XmlNamespace.xlink.uri) && v == "a.xml"))
  }
