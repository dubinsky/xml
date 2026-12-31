package org.podval.xml.adapters

import org.podval.xml.{Xml, XmlAttribute, XmlElement, XmlName, XmlParser, XmlWriterConfig}
import Xml.given
import ScalaXml.given
import org.scalatest.funsuite.AnyFunSuite

final class ScalaXmlSpec extends AnyFunSuite:
  test("element uses the given name") {
    val el: ScalaXml.Element = ScalaXml.element(XmlElement.P)
    assert(el.getName.qName == "p")
    assert(el.label == "p")
    assert(el.prefix == null)
  }

  test("element takes attributes and children") {
    val el: ScalaXml.Element = ScalaXml.element(
      "p",
      Seq("xml:id" -> "x"),
      Seq(ScalaXml.text("a"))
    )
    assert(el.getName.qName == "p")
    assert(XmlName.asPairs(ScalaXml.getAttributes(el)) == Seq("xml:id" -> "x"))
    assert(ScalaXml.getChildren(el).flatMap(ScalaXml.asText) == Seq("a"))
  }

  test("qualified element names round-trip prefix and label") {
    val el: ScalaXml.Element = ScalaXml.element("tei:p")
    assert(el.getName.qName == "tei:p")
    assert(el.prefix == "tei")
    assert(el.label == "p")
    val renamed: ScalaXml.Element = ScalaXml.withName(el, "div")
    assert(renamed.getName.qName == "div")
    assert(renamed.prefix == null)
    assert(renamed.label == "div")
  }

  test("qName reconstructs prefix from an existing Elem") {
    val existing: scala.xml.Elem = scala.xml.Elem(
      "tei",
      "p",
      scala.xml.Null,
      scala.xml.TopScope,
      false
    )
    assert(existing.getName.qName == "tei:p")
  }

  test("attributes preserve order and prefixes") {
    val el: ScalaXml.Element = ScalaXml.element(
      "p",
      Seq("id" -> "a", "xml:id" -> "b", "class" -> "c"),
      Seq.empty
    )
    assert(XmlName.asPairs(ScalaXml.getAttributes(el)) == Seq("id" -> "a", "xml:id" -> "b", "class" -> "c"))
  }

  test("cdata is PCData") {
    val node: ScalaXml.Node = ScalaXml.cdata("a<b")
    assert(ScalaXml.asCData(node).contains("a<b"))
    assert(ScalaXml.asAtom(node).contains("a<b"))
    assert(ScalaXml.asText(node).isEmpty)
  }

  test("to round-trips Xml through ScalaXml") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("""<p xml:id="x"><q>a</q>b</p>""")
    val round: Xml.Element = ScalaXml.converted(xml.to[ScalaXml.Element])
    assert(round.isElement(XmlElement.P))
    assert(round.get(XmlAttribute.XmlId).contains("x"))
    assert(round.childElements.map(_.getName.qName) == Seq("q"))
    assert(round.getChildren.flatMap(_.asText) == Seq("b"))
  }

  test("to round-trips CDATA through ScalaXml") {
    val xml: Xml.Element = Xml.element(XmlElement.P.qName, Seq.empty, Seq(Xml.cdata("a<b")))
    val scalaXml: ScalaXml.Element = xml.to[ScalaXml.Element]
    assert(ScalaXml.getChildren(scalaXml).flatMap(ScalaXml.asCData) == Seq("a<b"))
    val round: Xml.Element = ScalaXml.converted(scalaXml)
    assert(round.getChildren.flatMap(_.asCData) == Seq("a<b"))
  }

  test("rebound xmlns:xlink and xmlns:xi survive a ScalaXml round-trip") {
    val other: String = "http://example.com/other"
    val xlink: Xml.Element =
      XmlParser.parseXmlOrThrow(s"""<p xmlns:xlink="$other" xlink:href="a"/>""")
    val href: XmlName = xlink.getAttributes.collectFirst { case (n, _) if n.qName == "xlink:href" => n }.get
    assert(href.uri.contains(other))
    val scalaXlink: ScalaXml.Element = xlink.to[ScalaXml.Element]
    val roundXlink: Xml.Element = ScalaXml.converted(scalaXlink)
    val roundHref: XmlName =
      roundXlink.getAttributes.collectFirst { case (n, _) if n.qName == "xlink:href" => n }.get
    assert(roundHref.uri.contains(other))
    val dumped: String = XmlWriterConfig.Plain.render(roundXlink)
    assert(dumped.indexOf("xmlns:xlink=") == dumped.lastIndexOf("xmlns:xlink="), dumped)

    val xi: Xml.Element =
      XmlParser.parseXmlOrThrow(s"""<p xmlns:xi="$other" xi:href="a"/>""")
    val xiHref: XmlName = xi.getAttributes.collectFirst { case (n, _) if n.qName == "xi:href" => n }.get
    assert(xiHref.uri.contains(other))
    val roundXi: Xml.Element = ScalaXml.converted(xi.to[ScalaXml.Element])
    val roundXiHref: XmlName =
      roundXi.getAttributes.collectFirst { case (n, _) if n.qName == "xi:href" => n }.get
    assert(roundXiHref.uri.contains(other))
  }

  test("converted keeps Unparsed, EntityRef, and flattened Group children") {
    val nested: scala.xml.Group = scala.xml.Group(Seq(
      scala.xml.Text("grouped"),
      scala.xml.Group(Seq(scala.xml.Text("nested")))
    ))
    val source: scala.xml.Elem = scala.xml.Elem(
      null,
      "p",
      scala.xml.Null,
      scala.xml.TopScope,
      false,
      scala.xml.Unparsed("<b>raw</b>"),
      scala.xml.EntityRef("nbsp"),
      scala.xml.EntityRef("amp"),
      nested
    )
    val converted: Xml.Element = ScalaXml.converted(source)
    assert(converted.getText == "<b>raw</b>&nbsp;&groupednested")
    assert(converted.getChildren.flatMap(_.asText) == Seq("<b>raw</b>", "&nbsp;", "&", "grouped", "nested"))
  }

  test("converted keeps a raw Atom child as text") {
    val source: scala.xml.Elem = scala.xml.Elem(
      null,
      "p",
      scala.xml.Null,
      scala.xml.TopScope,
      false,
      new scala.xml.Atom("atom-text")
    )
    val converted: Xml.Element = ScalaXml.converted(source)
    assert(converted.getText == "atom-text")
    assert(converted.getChildren.flatMap(_.asText) == Seq("atom-text"))
  }

  test("to round-trips comments and processing instructions through ScalaXml") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a<!--c--><?pi d?>b</p>")
    val round: Xml.Element = ScalaXml.converted(xml.to[ScalaXml.Element])
    assert(round.getChildren.flatMap(_.asText) == Seq("a", "b"))
    assert(round.getChildren.flatMap(_.asComment) == Seq("c"))
    assert(round.getChildren.flatMap(_.asProcessingInstruction) == Seq(("pi", "d")))
  }
