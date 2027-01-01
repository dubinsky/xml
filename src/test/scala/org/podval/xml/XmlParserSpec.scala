package org.podval.xml

import org.podval.xml.adapters.{ScalaXml, ZioBlocksHtml}
import ZioBlocksHtml.given
import ScalaXml.given
import org.scalatest.funsuite.AnyFunSuite
import org.xml.sax.SAXParseException
import java.nio.charset.{Charset, StandardCharsets}
import java.nio.file.Files

final class XmlParserSpec extends AnyFunSuite:
  private def children(element: Xml.Element): Seq[Xml.Element] =
    element.childElements

  test("parseXmlOrThrow returns the document element") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a</p>")
    assert(xml.isNamed("p"))
    assert(xml.getText == "a")
  }

  test("parseXmlOrThrow throws the parseXml XmlError") {
    val source: String = "<root>\n  <child>\n</root>"
    val expected: String = XmlParser.parseXml(source).swap.toOption.get.getMessage
    val thrown: XmlError = intercept[XmlError](XmlParser.parseXmlOrThrow(source))
    assert(thrown.getMessage == expected, thrown.getMessage)
  }

  test("parseXmlDocumentOrThrow keeps the doctype") {
    val document: XmlDocument[Xml.Element] =
      XmlParser.parseXmlDocumentOrThrow("""<!DOCTYPE html SYSTEM "http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd"><html/>""")
    assert(document.root.isNamed("html"))
    assert(document.doctype.contains(XmlDoctype(
      name = "html",
      systemId = Some("http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd")
    )))
  }

  test("parseXmlDocumentOrThrow throws the parseXmlDocument XmlError") {
    val source: String = "<root>\n  <child>\n</root>"
    val expected: String = XmlParser.parseXmlDocument(source).swap.toOption.get.getMessage
    val thrown: XmlError = intercept[XmlError](XmlParser.parseXmlDocumentOrThrow(source))
    assert(thrown.getMessage == expected, thrown.getMessage)
  }

  test("parseResourceOrThrow returns the document element") {
    val xml: Xml.Element = XmlParser.parseResourceOrThrow(classOf[XmlParserSpec], "includer.xml")
    assert(xml.isNamed("includer"))
  }

  test("parseResourceOrThrow throws the parseResource XmlError") {
    val expected: String =
      XmlParser.parseResource(classOf[XmlParserSpec], "no-such.xml").swap.toOption.get.getMessage
    val thrown: XmlError =
      intercept[XmlError](XmlParser.parseResourceOrThrow(classOf[XmlParserSpec], "no-such.xml"))
    assert(thrown.getMessage == expected, thrown.getMessage)
  }

  test("parseHtmlOrThrow returns the fragment root") {
    val xml: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a<b>c</b></p>")
    assert(xml.isElement(XmlElement.P))
    assert(xml.getText == "ac")
  }

  test("parseHtmlOrThrow throws the parseHtml XmlError") {
    val expected: String = XmlParser.parseHtml("").swap.toOption.get.getMessage
    val thrown: XmlError = intercept[XmlError](XmlParser.parseHtmlOrThrow(""))
    assert(thrown.getMessage == expected, thrown.getMessage)
    assert(thrown.getMessage == "HTML has no element")
  }

  test("string parse does not expand xi:include") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      """<includer>
        |  <xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="includee.xml"/>
        |</includer>""".stripMargin
    )
    assert(xml.isNamed("includer"))
    assert(children(xml).map(_.getName.localName) == Seq("include"))
  }

  test("resource parse does not expand xi:include") {
    val xml: Xml.Element = XmlParser.parseResourceOrThrow(classOf[XmlParserSpec], "includer.xml")
    assert(children(xml).map(_.getName.localName) == Seq("include"))
    assert(children(xml).flatMap(_.get(XmlAttribute.Href)) == Seq("includee.xml"))
  }

  test("loadCatalog resource name and wrapper can differ") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val decoded: Seq[Language] = XmlParser.loadCatalog(this, "languages", codec, "Languages")
    assert(decoded.map(_.ident) == Seq("ru", "he"))
  }

  test("missing resource is Left") {
    val result: Either[XmlError, Xml.Element] =
      XmlParser.parseResource(classOf[XmlParserSpec], "no-such.xml")
    assert(result.isLeft)
    assert(result.swap.toOption.get.getMessage ==
      s"Resource not found: no-such.xml (${classOf[XmlParserSpec].getName})")
  }

  test("malformed resource parse error names the resource, line, and column") {
    val result: Either[XmlError, Xml.Element] =
      XmlParser.parseResource(classOf[XmlParserSpec], "malformed.xml")
    assert(result.isLeft)
    val error: XmlError = result.swap.toOption.get
    val message: String = error.getMessage
    assert(message.startsWith("malformed.xml:"), message)
    assert(message.matches("""malformed\.xml:\d+:\d+: .+"""), message)
    assert(error.getCause.isInstanceOf[SAXParseException], String.valueOf(error.getCause))
    val sax: SAXParseException = error.getCause.asInstanceOf[SAXParseException]
    assert(message.contains(sax.getMessage), message)
    assert(sax.getLineNumber >= 0)
    assert(sax.getColumnNumber >= 0)
  }

  test("malformed string parse error includes line and column") {
    val result: Either[XmlError, Xml.Element] = XmlParser.parseXml("<root>\n  <child>\n</root>")
    assert(result.isLeft)
    val error: XmlError = result.swap.toOption.get
    val message: String = error.getMessage
    assert(message.matches("""\d+:\d+: .+"""), message)
    assert(!message.startsWith("malformed.xml:"), message)
    assert(error.getCause.isInstanceOf[SAXParseException], String.valueOf(error.getCause))
    val sax: SAXParseException = error.getCause.asInstanceOf[SAXParseException]
    assert(message.contains(sax.getMessage), message)
    assert(message.startsWith(s"${sax.getLineNumber}:${sax.getColumnNumber}:"), message)
  }

  test("loadCatalog throws on a missing resource") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val thrown: XmlError = intercept[XmlError](XmlParser.loadCatalog(this, "no-such", codec))
    assert(thrown.getMessage ==
      s"Resource not found: no-such.xml (${classOf[XmlParserSpec].getName})")
  }

  test("parseXml does not attach comments outside the root element") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      """<?xml version="1.0"?>
        |<!-- prologue -->
        |<Day><names/></Day>""".stripMargin
    )
    assert(xml.isNamed("Day"))
    assert(children(xml).map(_.getName.qName) == Seq("names"))
  }

  test("parseHtml returns Left when a name is not an XML NCName") {
    val result: Either[XmlError, Xml.Element] = XmlParser.parseHtml("""<p @click="x">y</p>""")
    assert(result.isLeft)
  }

  test("parseHtml follows HTML5 for xml PIs, foster text, and SVG names") {
    val stylesheet: Xml.Nodes =
      XmlParser.parseHtmlFragment("""<?xml-stylesheet href="a.css"?><p>a</p>""").toOption.get
    assert(stylesheet.flatMap(_.asComment) == Seq("?xml-stylesheet href=\"a.css\"?"))
    assert(stylesheet.flatMap(_.asElement).map(_.getName.localName) == Seq("p"))

    val foster: Either[XmlError, Xml.Element] =
      XmlParser.parseHtml("<table>x<tr><td>a</td></tr></table>")
    assert(foster.isLeft)
    assert(foster.swap.toOption.get.getMessage == "HTML fragment is not a single element")

    val svg: Xml.Element = XmlParser.parseHtmlOrThrow("""<svg viewBox="0 0 1 1"><circle /></svg>""")
    assert(svg.isNamed("svg"))
    assert(svg.getName.uri.contains("http://www.w3.org/2000/svg"))
    assert(svg.get("viewBox").contains("0 0 1 1"))
    assert(svg.childElements.head.getName.uri.contains("http://www.w3.org/2000/svg"))

    val svgXmlns: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1 1"><circle /></svg>""")
    assert(svgXmlns.getName.uri.contains("http://www.w3.org/2000/svg"))
    val xmlnsThrown: XmlError = intercept[XmlError](svgXmlns.get("xmlns"))
    assert(xmlnsThrown.getMessage == "xmlns is not an attribute")
    assert(svgXmlns.childElements.head.getName.uri.contains("http://www.w3.org/2000/svg"))

    val divXmlns: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<div xmlns="http://www.w3.org/1999/xhtml">a</div>""")
    assert(divXmlns.getName.uri.contains("http://www.w3.org/1999/xhtml"))
    intercept[XmlError](divXmlns.get("xmlns"))

    val prefixed: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<div xmlns:tei="http://www.tei-c.org/ns/1.0"><tei:n>a</tei:n></div>""")
    val teiN: Xml.Element = prefixed.childElements.head
    assert(teiN.getName.localName == "n")
    assert(teiN.getName.prefix.contains("tei"))
    assert(teiN.getName.uri.isEmpty)
  }

  test("parseHtml binds prefixed names and HtmlXmlWriterConfig writes a remaining unbound prefix") {
    val bound: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<div xmlns:tei="http://www.tei-c.org/ns/1.0"><tei:n>a</tei:n></div>""")
    assert(!HtmlXmlWriterConfig.render(bound).contains("xmlns:tei"))
    assert(HtmlXmlWriterConfig.render(bound).contains("<tei:n>"))
    val boundPlain: XmlError = intercept[XmlError](XmlWriterConfig.Plain.render(bound))
    assert(boundPlain.getMessage.contains("Unbound prefix"), boundPlain.getMessage)

    val unbound: Xml.Element = XmlParser.parseHtmlOrThrow("<div><tei:n>a</tei:n></div>")
    assert(unbound.childElements.head.getName.uri.isEmpty)
    assert(HtmlXmlWriterConfig.render(unbound).contains("<tei:n>"))
    val plain: XmlError = intercept[XmlError](XmlWriterConfig.Plain.render(unbound))
    assert(plain.getMessage.contains("Unbound prefix"), plain.getMessage)

    val inherited: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<div xmlns:tei="http://www.tei-c.org/ns/1.0"><p tei:n="1">a</p></div>""")
    val inheritedName: XmlName =
      inherited.childElements.head.getAttributes.collectFirst { case (name, _) if name.qName == "tei:n" => name }.get
    assert(inheritedName.uri.isEmpty)

    val xlink: Xml.Element = XmlParser.parseHtmlOrThrow("""<svg><a xlink:href="a.xml">x</a></svg>""")
    val href: XmlName =
      xlink.childElements.head.getAttributes.collectFirst { case (name, _) if name.qName == "xlink:href" => name }.get
    assert(href.uri.contains(XmlNamespace.xlink.uri))
    assert(xlink.childElements.head.get("xlink:href").contains("a.xml"))
    assert(!HtmlXmlWriterConfig.render(xlink).contains("xmlns:xlink"))
    assert(HtmlXmlWriterConfig.render(xlink).contains("xlink:href"))
    assert(XmlWriterConfig.Plain.render(xlink).contains("""xmlns:xlink="http://www.w3.org/1999/xlink""""))

    val xi: Xml.Element = XmlParser.parseHtmlOrThrow("""<div><xi:include href="a.xml"/></div>""")
    val include: Xml.Element = xi.childElements.head
    assert(include.getName.uri.contains(XmlNamespace.xinclude.uri))
    assert(include.get("href").contains("a.xml"))
    assert(!HtmlXmlWriterConfig.render(xi).contains("xmlns:xi"))
    assert(HtmlXmlWriterConfig.render(xi).contains("<xi:include"))
    assert(XmlWriterConfig.Plain.render(xi).contains("""xmlns:xi="http://www.w3.org/2001/XInclude""""))

    val declared: Xml.Element = XmlParser.parseHtmlOrThrow(
      """<svg xmlns:xlink="http://example.com/other"><a xlink:href="a.xml">x</a></svg>"""
    )
    val declaredHref: XmlName =
      declared.childElements.head.getAttributes.collectFirst { case (name, _) if name.qName == "xlink:href" => name }.get
    assert(declaredHref.uri.contains(XmlNamespace.xlink.uri))

    val empty: Xml.Element = XmlParser.parseHtmlOrThrow("""<svg xmlns:xlink="" xlink:href="a.xml"></svg>""")
    assert(empty.getAttributes.collectFirst { case (name, _) if name.qName == "xlink:href" => name }.get.uri.contains(XmlNamespace.xlink.uri))
    assert(!HtmlXmlWriterConfig.render(empty).contains("xmlns:xlink"))
    assert(HtmlXmlWriterConfig.render(empty).contains("xlink:href"))
    assert(XmlWriterConfig.Plain.render(empty).contains("""xmlns:xlink="http://www.w3.org/1999/xlink""""))

    val inheritedEmpty: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<svg xmlns:xlink=""><a xlink:href="a.xml">x</a></svg>""")
    val inheritedHref: Xml.Element = inheritedEmpty.childElements.head
    assert(inheritedHref.get("xlink:href").contains("a.xml"))
    assert(inheritedHref.getAttributes.collectFirst { case (name, _) if name.qName == "xlink:href" => name }.get.uri.contains(XmlNamespace.xlink.uri))
    assert(!HtmlXmlWriterConfig.render(inheritedEmpty).contains("xmlns:xlink"))
    assert(HtmlXmlWriterConfig.render(inheritedEmpty).contains("xlink:href"))
    assert(XmlWriterConfig.Plain.render(inheritedEmpty).contains("""xmlns:xlink="http://www.w3.org/1999/xlink""""))

    val emptyXi: Xml.Element = XmlParser.parseHtmlOrThrow("""<div xmlns:xi=""><xi:include href="a.xml"/></div>""")
    val emptyInclude: Xml.Element = emptyXi.childElements.head
    assert(emptyInclude.getName.uri.contains(XmlNamespace.xinclude.uri))
    assert(!HtmlXmlWriterConfig.render(emptyXi).contains("xmlns:xi"))
    assert(HtmlXmlWriterConfig.render(emptyXi).contains("<xi:include"))
    assert(XmlWriterConfig.Plain.render(emptyXi).contains("""xmlns:xi="http://www.w3.org/2001/XInclude""""))

    val xmlId: Xml.Element = XmlParser.parseHtmlOrThrow("""<p xml:id="n1">a</p>""")
    assert(HtmlXmlWriterConfig.render(xmlId).contains("""xml:id="n1""""))

    val emptyXml: Xml.Element = XmlParser.parseHtmlOrThrow("""<p xmlns:xml="" xml:id="n1">a</p>""")
    val boundId: XmlName =
      emptyXml.getAttributes.collectFirst { case (name, _) if name.qName == "xml:id" => name }.get
    assert(boundId.uri.contains(XmlNamespace.xml.uri))
    assert(!emptyXml.getAttributes.exists((name, _) => name.qName == "xmlns:xml"))
    assert(HtmlXmlWriterConfig.render(emptyXml).contains("""xml:id="n1""""))
    assert(XmlWriterConfig.Plain.render(emptyXml).contains("""xml:id="n1""""))

    val loneXml: Xml.Element = XmlParser.parseHtmlOrThrow("""<p xmlns:xml="">a</p>""")
    assert(!loneXml.getAttributes.exists((name, _) => name.qName == "xmlns:xml"))
    assert(HtmlXmlWriterConfig.render(loneXml).contains("<p>a</p>"))

    val descendantXml: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<div xmlns:xml=""><p xml:id="n1">a</p></div>""")
    assert(!descendantXml.getAttributes.exists((name, _) => name.qName == "xmlns:xml"))
  }

  test("parseHtml keeps SVG element case and lower-cases MathML element names") {
    val clip: Xml.Element = XmlParser.parseHtmlOrThrow("<svg><clipPath></clipPath></svg>")
    assert(clip.childElements.head.getName.localName == "clipPath")
    val math: Xml.Element = XmlParser.parseHtmlOrThrow("<math><definitionURL></definitionURL></math>")
    assert(math.childElements.head.getName.localName == "definitionurl")
    val mi: Xml.Element = XmlParser.parseHtmlOrThrow("""<math><mi definitionURL="http://example">x</mi></math>""")
    assert(mi.childElements.head.getAttributes.exists((name, _) => name.qName == "definitionURL"))
  }

  test("parseHtml lower-cases HTML attributes and adjusts foreign attribute names") {
    def html(source: String): Xml.Element = XmlParser.parseHtmlOrThrow(source)
    def fragment(source: String): Xml.Element =
      XmlParser.parseHtmlFragment(source).toOption.get.flatMap(_.asElement).head
    def names(element: Xml.Element): Seq[String] = element.getAttributes.map(_._1.qName)

    Seq(html, fragment).foreach: parse =>
      val paragraph: Xml.Element = parse("<p TITLE='x' DATA-ID='y'>z</p>")
      assert(names(paragraph) == Seq("title", "data-id"))
      assert(paragraph.get("TITLE").isEmpty)
      assert(paragraph.get("title").contains("x"))

      val svg: Xml.Element = parse("<svg VIEWBOX='1' PATHLENGTH='2' UNKNOWN='3' clipPathUnits='4'></svg>")
      assert(names(svg) == Seq("viewBox", "pathLength", "unknown", "clipPathUnits"))

      val math: Xml.Element = parse("<math DEFINITIONURL='1' UNKNOWN='2'></math>")
      assert(names(math) == Seq("definitionURL", "unknown"))
  }

  test("parseHtml sees a head after MathML script and keeps HTML and SVG script raw") {
    val mathHead: Xml.Element =
      XmlParser.parseHtmlOrThrow("<math><script/></math><head><title>t</title></head>")
    assert(mathHead.isElement(XmlElement.Html))
    val fragment: Xml.Nodes =
      XmlParser.parseHtmlFragment("<math><script/></math><head><title>t</title></head>").toOption.get
    assert(fragment.flatMap(_.asElement).map(_.getName.localName) == Seq("html"))
    val nested: Xml.Element = XmlParser.parseHtmlOrThrow("<math><script><mi>x</mi></script></math>")
    assert(nested.childElements.head.getName.localName == "script")
    assert(nested.childElements.head.childElements.map(_.getName.localName) == Seq("mi"))
    assert(XmlParser.parseHtmlOrThrow("""<script>var x = '<head>';</script>""").isElement(XmlElement.Script))
    assert(XmlParser.parseHtmlOrThrow("""<svg><script>var x = '<head>';</script></svg>""").isNamed("svg"))
    assert(XmlParser.parseHtmlOrThrow("<svg><script/></svg><head><title>t</title></head>").isElement(XmlElement.Html))
    val svgPairHead: Xml.Element =
      XmlParser.parseHtmlOrThrow("<svg><script></script></svg><head><title>t</title></head>")
    assert(svgPairHead.isElement(XmlElement.Html))
  }

  test("parseHtml keeps markup after a self-closed SVG script") {
    val fragment: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<svg><script/></svg><p>keep</p>")
    assert(fragment.isLeft)
    assert(fragment.swap.toOption.get.getMessage.contains("Multiple top-level elements"))
    val nodes: Xml.Nodes =
      XmlParser.parseHtmlFragment("<svg><script/></svg><p>keep</p>").toOption.get
    assert(nodes.flatMap(_.asElement).map(_.getName.localName) == Seq("svg", "p"))
    val withSrc: Xml.Nodes =
      XmlParser.parseHtmlFragment("<svg><script src='a.js'/></svg><p>keep</p>").toOption.get
    assert(withSrc.flatMap(_.asElement).map(_.getName.localName) == Seq("svg", "p"))
    val document: Xml.Element = XmlParser.parseHtmlOrThrow(
      "<html><head></head><body><svg><script/></svg><p>keep</p></body></html>"
    )
    val body: Xml.Element = document.childElements.find(_.isElement(XmlElement.Body)).get
    assert(body.childElements.map(_.getName.localName) == Seq("svg", "p"))
    assert(body.childElements.last.getText == "keep")
    val htmlScript: Xml.Element = XmlParser.parseHtmlOrThrow("<script/><p>keep</p>")
    assert(htmlScript.isElement(XmlElement.Script))
    assert(htmlScript.getText.contains("<p>keep</p>"))
  }

  test("parseHtml does not rewrite a self-closed SVG script outside SVG script markup") {
    val commented: Xml.Nodes =
      XmlParser.parseHtmlFragment("<svg><!-- <script/> --><g></g></svg>").toOption.get
    val svg: Xml.Element = commented.flatMap(_.asElement).head
    assert(svg.getChildren.flatMap(_.asComment).exists(_.contains("<script/>")))
    assert(svg.childElements.map(_.getName.localName) == Seq("g"))

    val cdata: Xml.Element =
      XmlParser.parseHtmlOrThrow("<svg><![CDATA[<script/></svg><p>keep</p>]]></svg>")
    assert(cdata.getText.contains("<script/>"))
    assert(cdata.childElements.isEmpty)

    val attributed: Xml.Nodes =
      XmlParser.parseHtmlFragment("""<p title="<svg><script/></svg>"></p><div>keep</div>""").toOption.get
    assert(attributed.flatMap(_.asElement).map(_.getName.localName) == Seq("p", "div"))
    assert(attributed.flatMap(_.asElement).head.get("title").contains("<svg><script/></svg>"))

    val raw: Xml.Element = XmlParser.parseHtmlOrThrow("<script>var x = '<svg><script/></svg>';</script>")
    assert(raw.getText.contains("<svg><script/></svg>"))

    val htmlNs: Xml.Element = XmlParser.parseHtmlOrThrow("<div><script/><p>keep</p></div>")
    assert(htmlNs.childElements.head.isElement(XmlElement.Script))
    assert(htmlNs.getText.contains("<p>keep</p>"))
  }

  test("parseHtml parses a fragment") {
    val xml: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a<b>c</b></p>")
    assert(xml.isElement(XmlElement.P))
    assert(children(xml).map(_.getName.qName) == Seq("b"))
    assert(xml.getText == "ac")
  }

  test("parseHtml rejects a second top-level element") {
    val two: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<p>a</p><div>b</div>")
    assert(two.isLeft)
    assert(two.swap.toOption.get.getMessage.contains("Multiple top-level elements"))

    val wrappedFragment: Xml.Element = XmlParser.parseHtmlOrThrow("<div><p>a</p><div>b</div></div>")
    assert(wrappedFragment.isElement(XmlElement.Div))

    val document: String = "<html><head><title>t</title></head><body><p>a</p><p>b</p></body></html>"
    val parsed: Xml.Element = XmlParser.parseHtmlOrThrow(document)
    assert(parsed.isElement(XmlElement.Html))
    assert(children(parsed).map(_.getName.qName) == Seq("head", "body"))
    assert(children(parsed).head.getText == "t")
    assert(children(children(parsed)(1)).map(_.getText) == Seq("a", "b"))

    val wrapped: Xml.Element = XmlParser.parseHtmlOrThrow(s"<div>$document</div>")
    assert(wrapped.isElement(XmlElement.Html))
    val wrappedDiv: Xml.Element = wrapped.childElements.find(_.isElement(XmlElement.Body)).get.childElements.head
    assert(wrappedDiv.isElement(XmlElement.Div))
    assert(wrappedDiv.childElements.map(_.getName.localName) == Seq("title", "p", "p"))
  }

  test("parseHtml returns html for a document with head or html/body attributes") {
    val withDoctype: Xml.Element =
      XmlParser.parseHtmlOrThrow("<!DOCTYPE html><html><head><title>t</title></head><body><p>a</p></body></html>")
    assert(withDoctype.isElement(XmlElement.Html))
    assert(children(withDoctype).map(_.getName.qName) == Seq("head", "body"))

    val withLang: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<html lang="en"><head><title>t</title></head><body class="x"><p>a</p></body></html>""")
    assert(withLang.isElement(XmlElement.Html))
    assert(withLang.get("lang").contains("en"))
    assert(withLang.childElements.find(_.isElement(XmlElement.Body)).flatMap(_.get("class")).contains("x"))
  }

  test("parseHtml keeps html when a head-less html start tag has an attribute") {
    val xmlns: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<html xmlns="http://www.w3.org/1999/xhtml"><body><p>a</p></body></html>""")
    assert(xmlns.isElement(XmlElement.Html))
    assert(xmlns.getText == "a")
    val minimized: Xml.Element = XmlParser.parseHtmlOrThrow("<html xmlns><body><p>a</p></body></html>")
    assert(minimized.isElement(XmlElement.Html))
    val prefixed: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<html xmlns:tei="http://www.tei-c.org/ns/1.0"><body><p>a</p></body></html>""")
    assert(prefixed.isElement(XmlElement.Html))
  }

  test("parseHtml keeps HTML5 fragment roots and drops table parts in body context") {
    val textarea: Xml.Element = XmlParser.parseHtmlOrThrow("<textarea>x</textarea>")
    assert(textarea.isNamed("textarea"))
    assert(textarea.getText == "x")
    val td: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<td>a</td>")
    assert(td.isLeft)
    assert(td.swap.toOption.get.getMessage == "HTML has no element")
    val tdFragment: Xml.Nodes = XmlParser.parseHtmlFragment("<td>a</td>").toOption.get
    assert(tdFragment.flatMap(_.asText) == Seq("a"))
    val upper: Xml.Element = XmlParser.parseHtmlOrThrow("<LI>a</LI>")
    assert(upper.isNamed("li"))
    val authored: Xml.Element = XmlParser.parseHtmlOrThrow("<ul><li>a</li></ul>")
    assert(authored.isNamed("ul"))
    val two: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<li>a</li><li>b</li>")
    assert(two.swap.toOption.get.getMessage.contains("Multiple top-level elements"))
    val fragment: Xml.Nodes = XmlParser.parseHtmlFragment("<li>a</li><li>b</li>").toOption.get
    assert(fragment.flatMap(_.asElement).map(_.getName.localName) == Seq("li", "li"))
    val mixed: Xml.Nodes = XmlParser.parseHtmlFragment("<p>a</p><li>b</li>").toOption.get
    assert(mixed.flatMap(_.asElement).map(_.getName.localName) == Seq("p", "li"))
    val kept: Xml.Nodes = XmlParser.parseHtmlFragment("<div><p>a</p></div><li>b</li>").toOption.get
    assert(kept.flatMap(_.asElement).map(_.getName.localName) == Seq("div", "li"))
    val quoted: Xml.Nodes =
      XmlParser.parseHtmlFragment("""<div title="</div>"><p>a</p></div><li>b</li>""").toOption.get
    assert(quoted.flatMap(_.asElement).map(_.getName.localName) == Seq("div", "li"))
    val unquoted: Xml.Nodes =
      XmlParser.parseHtmlFragment("<div title=keep><p>a</p></div><li>b</li>").toOption.get
    assert(unquoted.flatMap(_.asElement).map(_.getName.localName) == Seq("div", "li"))
    val spacedEnd: Xml.Nodes = XmlParser.parseHtmlFragment("<div><p>a</p></div ><li>b</li>").toOption.get
    assert(spacedEnd.flatMap(_.asElement).map(_.getName.localName) == Seq("div", "li"))
    val raw: Xml.Nodes =
      XmlParser.parseHtmlFragment("<textarea></textarea></textarea><li>b</li>").toOption.get
    assert(raw.flatMap(_.asElement).map(_.getName.localName) == Seq("textarea", "li"))
    val nested: Xml.Element = XmlParser.parseHtmlOrThrow("<div><li>a</li></div>")
    assert(nested.isNamed("div"))
    assert(nested.childElements.map(_.getName.localName) == Seq("li"))
    val stripped: Xml.Element = XmlParser.parseHtmlOrThrow("<html><body><li>a</li></body></html>")
    assert(stripped.isNamed("li"))
    assert(stripped.getText == "a")
    val afterBreak: Xml.Nodes = XmlParser.parseHtmlFragment("<br><ul><li>a</li></ul>").toOption.get
    assert(afterBreak.flatMap(_.asElement).map(_.getName.localName) == Seq("br", "ul"))
    val nestedBreak: Xml.Element = XmlParser.parseHtmlOrThrow("<div><br><ul><li>a</li></ul></div>")
    assert(nestedBreak.childElements.map(_.getName.localName) == Seq("br", "ul"))
    val implied: Xml.Nodes =
      XmlParser.parseHtmlFragment("<span>x<br><ul><li>a</li></ul></span>").toOption.get
    assert(implied.flatMap(_.asElement).map(_.getName.localName) == Seq("span"))
    assert(implied.flatMap(_.asElement).head.childElements.map(_.getName.localName) == Seq("br", "ul"))
    val documentLi: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<html lang="en"><body><li>a</li></body></html>""")
    assert(documentLi.isElement(XmlElement.Html))
    assert(documentLi.childElements.find(_.isElement(XmlElement.Body)).get.childElements.map(_.getName.localName) == Seq("li"))
    val foster: Xml.Nodes =
      XmlParser.parseHtmlFragment("<table>x<tr><td>a</td></tr></table>").toOption.get
    val fosterTables: Seq[Xml.Element] = foster.flatMap(_.asElement).filter(_.isNamed("table"))
    assert(fosterTables.exists(_.childElements.exists(child =>
      child.isNamed("tr") || child.childElements.exists(_.isNamed("tr"))
    )))
    assert(foster.flatMap(_.asElement).forall(element => !element.isNamed("tr")))
    val afterTable: Xml.Nodes =
      XmlParser.parseHtmlFragment("<table></table><tr><td>b</td></tr>").toOption.get
    assert(afterTable.flatMap(_.asElement).map(_.getName.localName) == Seq("table"))
    assert(afterTable.flatMap(_.asText) == Seq("b"))
    val fosterStyle: Xml.Nodes =
      XmlParser.parseHtmlFragment("<table><style></style>x<tr><td>a</td></tr></table>").toOption.get
    assert(fosterStyle.flatMap(_.asElement).filter(_.isNamed("table")).exists(_.childElements.exists(child =>
      child.isNamed("tr") || child.childElements.exists(_.isNamed("tr"))
    )))
    val fosterBody: Xml.Nodes =
      XmlParser.parseHtmlFragment("<tbody>x<tr><td>a</td></tr></tbody>").toOption.get
    assert(fosterBody.flatMap(_.asText).exists(_.contains("x")))
    assert(fosterBody.flatMap(_.asElement).forall(element => !element.isNamed("tbody") && !element.isNamed("tr")))
    val fosterCell: Xml.Nodes =
      XmlParser.parseHtmlFragment("<table><tr>x<td>a</td></tr></table>").toOption.get
    assert(fosterCell.flatMap(_.asElement).exists(table =>
      table.isNamed("table") && table.childElements.exists(section =>
        section.childElements.exists(row =>
          row.isNamed("tr") && row.childElements.exists(_.isNamed("td"))
        ) || (section.isNamed("tr") && section.childElements.exists(_.isNamed("td")))
      )
    ))
    val fosterRow: Xml.Nodes =
      XmlParser.parseHtmlFragment("<tr>x<td>a</td></tr>").toOption.get
    assert(fosterRow.flatMap(_.asElement).isEmpty)
    assert(fosterRow.flatMap(_.asText).mkString.contains("x"))
    assert(fosterRow.flatMap(_.asText).mkString.contains("a"))
    val nestedFoster: Xml.Nodes = XmlParser.parseHtmlFragment(
      "<table><tr><td><table>y</table></td></tr>x<tr><td>b</td></tr></table>"
    ).toOption.get
    assert(nestedFoster.flatMap(_.asElement).exists(table =>
      table.isNamed("table") && table.getText.contains("b")
    ))
    val fosterHead: Xml.Nodes =
      XmlParser.parseHtmlFragment("<thead>x<tr><td>a</td></tr></thead>").toOption.get
    assert(fosterHead.flatMap(_.asElement).isEmpty)
    assert(fosterHead.flatMap(_.asText).mkString.contains("a"))
  }

  test("parseHtml rejects a lowercase HTML doctype internal subset") {
    val upper: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<!DOCTYPE html []><p>a</p>")
    assert(upper.swap.toOption.get.getMessage.contains("internal subset"))
    val lower: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<!doctype html []><p>a</p>")
    assert(lower.swap.toOption.get.getMessage.contains("internal subset"))
    val fragment: Either[XmlError, Xml.Nodes] = XmlParser.parseHtmlFragment("<!DoCtYpE html []><p>a</p>")
    assert(fragment.swap.toOption.get.getMessage.contains("internal subset"))
    val afterBang: Either[XmlError, Xml.Element] =
      XmlParser.parseHtml("<!--x--!><!DOCTYPE html []><p>a</p>")
    assert(afterBang.swap.toOption.get.getMessage.contains("internal subset"))
    val afterPi: Either[XmlError, Xml.Element] =
      XmlParser.parseHtml("<?pi d><!DOCTYPE html []><p>a</p>")
    assert(afterPi.swap.toOption.get.getMessage.contains("internal subset"))
    val afterBogus: Either[XmlError, Xml.Element] =
      XmlParser.parseHtml("<!foo><!DOCTYPE html []><p>a</p>")
    assert(afterBogus.swap.toOption.get.getMessage.contains("internal subset"))
    val afterCdata: Either[XmlError, Xml.Element] =
      XmlParser.parseHtml("<![CDATA[x]]><!DOCTYPE html []><p>a</p>")
    assert(afterCdata.swap.toOption.get.getMessage.contains("internal subset"))
    val secondDoctype: Either[XmlError, Xml.Element] =
      XmlParser.parseHtml("<!DOCTYPE html><!DOCTYPE html []><p>a</p>")
    assert(secondDoctype.swap.toOption.get.getMessage.contains("internal subset"))
    val twoBomSubset: String = "\uFEFF\uFEFF<!DOCTYPE html []><p>a</p>"
    val twoBomHtml: Either[XmlError, Xml.Element] = XmlParser.parseHtml(twoBomSubset)
    assert(twoBomHtml.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), twoBomHtml.toString)
    val twoBomFragment: Either[XmlError, Xml.Nodes] = XmlParser.parseHtmlFragment(twoBomSubset)
    assert(twoBomFragment.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), twoBomFragment.toString)
    val threeBomSubset: String = "\uFEFF\uFEFF\uFEFF<!DOCTYPE html []><p>a</p>"
    val threeBomHtml: Either[XmlError, Xml.Element] = XmlParser.parseHtml(threeBomSubset)
    assert(threeBomHtml.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), threeBomHtml.toString)
    val threeBomFragment: Either[XmlError, Xml.Nodes] = XmlParser.parseHtmlFragment(threeBomSubset)
    assert(threeBomFragment.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), threeBomFragment.toString)
    val oneBomSubset: Either[XmlError, Xml.Element] =
      XmlParser.parseHtml("\uFEFF<!DOCTYPE html []><p>a</p>")
    assert(oneBomSubset.swap.toOption.get.getMessage.contains("internal subset"))
    Seq(
      " \uFEFF<!DOCTYPE html []><p>a</p>",
      "\t\uFEFF<!DOCTYPE html []><p>a</p>",
      "<!--c-->\uFEFF<!DOCTYPE html []><p>a</p>",
      "<?pi d>\uFEFF<!DOCTYPE html []><p>a</p>",
      "<!DOCTYPE html>\uFEFF<!DOCTYPE html []><p>a</p>",
      "\uFEFF\r\n\uFEFF<!DOCTYPE html []><p>a</p>"
    ).foreach: input =>
      val html: Either[XmlError, Xml.Element] = XmlParser.parseHtml(input)
      assert(html.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), html.toString)
      val fragment: Either[XmlError, Xml.Nodes] = XmlParser.parseHtmlFragment(input)
      assert(fragment.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), fragment.toString)
  }

  test("parseHtml unwraps a head-less attribute-less html/body document") {
    val xml: Xml.Element = XmlParser.parseHtmlOrThrow("<html><body><p>a</p></body></html>")
    assert(xml.isElement(XmlElement.P))
    assert(xml.getText == "a")
  }

  test("parseHtml unwraps a root script or frameset fragment") {
    val script: Xml.Element = XmlParser.parseHtmlOrThrow("<script>x</script>")
    assert(script.isElement(XmlElement.Script))
    assert(script.getText == "x")
    val frameset: Xml.Element = XmlParser.parseHtmlOrThrow("""<frameset><frame src="a"/></frameset>""")
    assert(frameset.isNamed("frameset"))
  }

  test("parseHtml rejects two fragment roots that HTML5 does not both put in body") {
    val scripts: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<script>a</script><script>b</script>")
    assert(scripts.isLeft)
    assert(scripts.swap.toOption.get.getMessage.contains("Multiple top-level elements"))
    val mixed: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<script>x</script><p>a</p>")
    assert(mixed.isLeft)
    assert(mixed.swap.toOption.get.getMessage.contains("Multiple top-level elements"))
  }

  test("parseHtml returns html when body has attributes and there is no head") {
    val xml: Xml.Element = XmlParser.parseHtmlOrThrow("""<body class="x"><p>a</p></body>""")
    assert(xml.isElement(XmlElement.Html))
    assert(xml.childElements.find(_.isElement(XmlElement.Body)).flatMap(_.get("class")).contains("x"))
    val later: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<body><p>a</p></body><body class="x"><p>b</p></body>""")
    assert(later.isElement(XmlElement.Html))
    assert(later.childElements.exists(body => body.isElement(XmlElement.Body) && body.get("class").contains("x")))
  }

  test("keeps text on both sides of a comment") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a<!--c-->b</p>")
    assert(xml.getChildren.flatMap(_.asText) == Seq("a", "b"))
    assert(xml.getChildren.flatMap(_.asComment) == Seq("c"))
    assert(xml.childElements.isEmpty)
  }

  test("keeps a processing instruction as a child") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a<?pi d?>b</p>")
    assert(xml.getChildren.flatMap(_.asText) == Seq("a", "b"))
    assert(xml.getChildren.flatMap(_.asProcessingInstruction) == Seq(("pi", "d")))
  }

  test("to ScalaXml keeps names, text, CDATA, and comments") {
    val xml: ScalaXml.Element = XmlParser.parseXmlOrThrow(
      """<p xml:id="x">a<![CDATA[b]]><!--c--></p>"""
    ).to[ScalaXml.Element]
    assert(xml.getName.qName == "p")
    assert(ScalaXml.getAttributes(xml).collectFirst { case (n, v) if n.is(XmlAttribute.XmlId) => v }.contains("x"))
    assert(ScalaXml.getChildren(xml).flatMap(ScalaXml.asText) == Seq("a"))
    assert(ScalaXml.getChildren(xml).flatMap(ScalaXml.asCData) == Seq("b"))
    assert(ScalaXml.getChildren(xml).flatMap(ScalaXml.asComment) == Seq("c"))
  }

  test("to ZioBlocksHtml keeps tags and text and drops comments") {
    val html: ZioBlocksHtml.Element =
      XmlParser.parseHtmlOrThrow("<p>a<!--c--><b>d</b></p>").to[ZioBlocksHtml.Element]
    assert(html.getName.is(XmlElement.P))
    assert(html.getChildren.flatMap(_.asComment).isEmpty)
    assert(html.getChildren.flatMap(_.asElement).map(_.getName.qName) == Seq("b"))
    assert(html.getText == "ad")
  }

  test("parseXml keeps text and CDATA as distinct children") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a<![CDATA[b]]>c</p>")
    assert(xml.getChildren.flatMap(_.asText) == Seq("a", "c"))
    assert(xml.getChildren.flatMap(_.asCData) == Seq("b"))
  }

  test("parseXml keeps adjacent CDATA sections distinct") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p><![CDATA[a]]><![CDATA[b]]></p>")
    assert(xml.getChildren.flatMap(_.asCData) == Seq("a", "b"))
  }

  test("parseXml keeps an empty CDATA section") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p><![CDATA[]]></p>")
    assert(xml.getChildren.flatMap(_.asCData) == Seq(""))
    assert(xml.getTextOpt.contains(""))
    val dumped: String = XmlWriterConfig.Plain.render(xml)
    assert(dumped.contains("<![CDATA[]]>"), dumped)
    val round: Xml.Element = XmlParser.parseXmlOrThrow(dumped)
    assert(round.getChildren.flatMap(_.asCData) == Seq(""))
  }

  test("parseHtml does not keep a CDATA section") {
    val empty: Xml.Element = XmlParser.parseHtmlOrThrow("<p><![CDATA[]]></p>")
    assert(empty.getChildren.flatMap(_.asCData).isEmpty)
    assert(empty.getChildren.flatMap(_.asComment) == Seq("[CDATA[]]"))
    val text: Xml.Element = XmlParser.parseHtmlOrThrow("<p><![CDATA[x]]></p>")
    assert(text.getChildren.flatMap(_.asCData).isEmpty)
    assert(text.getChildren.flatMap(_.asComment) == Seq("[CDATA[x]]"))
    val svgCdata: Xml.Element = XmlParser.parseHtmlOrThrow("<svg><![CDATA[x<y]]></svg>")
    assert(svgCdata.getChildren.flatMap(_.asCData).isEmpty)
    assert(svgCdata.getText == "x<y")
    val mathCdata: Xml.Element = XmlParser.parseHtmlOrThrow("<math><![CDATA[x<y]]></math>")
    assert(mathCdata.getChildren.flatMap(_.asCData).isEmpty)
    assert(mathCdata.getText == "x<y")
  }

  test("parseHtml keeps SVG and MathML CDATA from hiding a fragment root") {
    def fragment(source: String): Xml.Element = XmlParser.parseHtmlOrThrow(source)
    assert(fragment("<svg><![CDATA[x>y<head>z]]></svg>").isNamed("svg"))
    assert(fragment("<math><![CDATA[x>y<head>z]]></math>").isNamed("math"))
    assert(fragment("<div><svg><![CDATA[x>y<head>z]]></svg></div>").isNamed("div"))
    assert(fragment("<svg><![CDATA[x><html lang=en>]]></svg>").isNamed("svg"))
    assert(fragment("<svg><![CDATA[x>y]]></svg>").isNamed("svg"))
    val nodes: Xml.Nodes = XmlParser.parseHtmlFragment("<svg><![CDATA[x>y<head>z]]></svg>").toOption.get
    assert(nodes.flatMap(_.asElement).map(_.getName.localName) == Seq("svg"))
    assert(XmlParser.parseHtmlOrThrow("<p><![CDATA[x>y<head>z]]></p>").isElement(XmlElement.Html))
    assert(XmlParser.parseHtmlOrThrow("<svg><p><![CDATA[x>y<head>z]]></p></svg>").isElement(XmlElement.Html))
    assert(fragment("<svg><foreignObject><svg><![CDATA[x>y<head>z]]></svg></foreignObject></svg>").isNamed("svg"))
    assert(fragment("<svg><math><mi><foo><![CDATA[x>y<head>z]]></foo></mi></math></svg>").isNamed("svg"))
    assert(XmlParser.parseHtmlOrThrow(
      "<math><annotation-xml><svg><foreignObject><foo><![CDATA[x>y<head>z]]></foo></foreignObject></svg></annotation-xml></math>"
    ).isElement(XmlElement.Html))
    assert(fragment("<math><mi><svg><foo><![CDATA[x>y<head>z]]></foo></svg></mi></math>").isNamed("math"))
    assert(fragment("<svg><script>var x = '<head>';</script></svg>").isNamed("svg"))
    assert(XmlParser.parseHtmlOrThrow(
      "<svg><foreignObject><div/><![CDATA[x>y<head>z]]></foreignObject></svg>"
    ).isElement(XmlElement.Html))
    val prolog: Xml.Nodes =
      XmlParser.parseHtmlFragment("<![CDATA[x>y]]><svg><![CDATA[x>y<head>z]]></svg>").toOption.get
    assert(prolog.flatMap(_.asElement).map(_.getName.localName) == Seq("svg"))
    assert(fragment(
      "<svg><foreignObject><script></script><![CDATA[x>y<head>z]]></foreignObject></svg>"
    ).isNamed("svg"))
    Seq("style", "title", "textarea", "iframe", "xmp", "noembed", "noframes").foreach: tag =>
      assert(fragment(
        s"<svg><foreignObject><$tag></$tag><![CDATA[x>y<head>z]]></foreignObject></svg>"
      ).isNamed("svg"), tag)
    assert(fragment("<svg><font title=\" color=red\"><![CDATA[x>y<head>z]]></font></svg>").isNamed("svg"))
    assert(fragment(
      "<math><annotation-xml foo=\" encoding=text/html \"><foo><![CDATA[x>y<head>z]]></foo></annotation-xml></math>"
    ).isNamed("math"))
  }

  test("parseXml keeps undeclared entity references as text") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a&nbsp;b</p>")
    assert(xml.getChildren.flatMap(_.asText).mkString == "a&nbsp;b")
    val colon: Xml.Element = XmlParser.parseXmlOrThrow("<p>a&foo:bar;b</p>")
    assert(colon.getChildren.flatMap(_.asText).mkString == "a&foo:bar;b")
    val colonAttr: Xml.Element = XmlParser.parseXmlOrThrow("""<p title="a&foo:bar;b"/>""")
    assert(colonAttr.get("title").contains("a&foo:bar;b"))
  }

  test("parseXml keeps an undeclared entity reference in an attribute") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("""<p title="a&nbsp;b"/>""")
    assert(xml.get("title").contains("a&nbsp;b"))
  }

  test("parseXml leaves undeclared entity text in comments and CDATA") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a<!-- &nbsp; --><![CDATA[b&nbsp;c]]></p>")
    assert(xml.getChildren.flatMap(_.asComment) == Seq(" &nbsp; "))
    assert(xml.getChildren.flatMap(_.asCData) == Seq("b&nbsp;c"))
  }

  test("parseXml still expands predefined entities and character references") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a&amp;b&lt;c&#160;d&amp;nbsp;e</p>")
    assert(xml.getText == "a&b<c\u00a0d&nbsp;e")
  }

  test("parseXml rejects an entity reference with no semicolon") {
    val result: Either[XmlError, Xml.Element] = XmlParser.parseXml("<p>&nbsp</p>")
    assert(result.isLeft)
  }

  test("parseXml rewrites undeclared entities in a document with many elements") {
    val body: String = (1 to 20000).map(i => s"<n>$i&nbsp;</n>").mkString
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(s"<r>$body</r>")
    assert(xml.childElements.size == 20000)
    assert(xml.childElements.head.getText == "1&nbsp;")
    assert(xml.childElements.last.getText == "20000&nbsp;")
  }

  test("parseXml reports a later syntax error at the original line and column") {
    val source: String = "<p>a&nbsp;b</q>"
    val result: Either[XmlError, Xml.Element] = XmlParser.parseXml(source)
    assert(result.isLeft)
    val error: XmlError = result.swap.toOption.get
    val sax: SAXParseException = error.getCause.asInstanceOf[SAXParseException]
    val column: Int = source.indexOf("</q>") + 3
    assert(sax.getLineNumber == 1, sax.getLineNumber.toString)
    assert(sax.getColumnNumber == column, s"${sax.getColumnNumber} != $column")
    assert(error.getMessage.startsWith(s"1:$column:"), error.getMessage)
  }

  test("parseXml reports a syntax error on the original column when no entity was rewritten") {
    val source: String = "<root>\n  <child>\n</root>"
    val result: Either[XmlError, Xml.Element] = XmlParser.parseXml(source)
    assert(result.isLeft)
    val sax: SAXParseException = result.swap.toOption.get.getCause.asInstanceOf[SAXParseException]
    assert(sax.getLineNumber == 3, sax.getLineNumber.toString)
    assert(sax.getColumnNumber == 3, sax.getColumnNumber.toString)
    assert(source.linesIterator.drop(2).next().startsWith("</root>"))
  }

  test("parseXml reports a later-line syntax error after an undeclared entity rewrite") {
    val source: String = "<r>\n  <p>a&nbsp;b</p>\n  <q>c</s>\n</r>"
    val result: Either[XmlError, Xml.Element] = XmlParser.parseXml(source)
    assert(result.isLeft)
    val sax: SAXParseException = result.swap.toOption.get.getCause.asInstanceOf[SAXParseException]
    val column: Int = source.linesIterator.drop(2).next().indexOf("</s>") + 3
    assert(sax.getLineNumber == 3, sax.getLineNumber.toString)
    assert(sax.getColumnNumber == column, s"${sax.getColumnNumber} != $column")
  }

  test("parseXml keeps declared entities, numeric references, comments, CDATA, and PIs") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      "<p>a&amp;b&lt;c&#160;d&#xA0;e<!-- &nbsp; --><![CDATA[f&nbsp;g]]><?pi &nbsp; ?>h</p>"
    )
    assert(xml.getChildren.flatMap(_.asText).mkString == "a&b<c\u00a0d\u00a0eh")
    assert(xml.getChildren.flatMap(_.asComment) == Seq(" &nbsp; "))
    assert(xml.getChildren.flatMap(_.asCData) == Seq("f&nbsp;g"))
    assert(xml.getChildren.flatMap(_.asProcessingInstruction) == Seq(("pi", "&nbsp; ")))
  }

  test("parseXml reports a syntax error after comments, CDATA, and PIs at the original column") {
    val source: String = "<p><!-- &nbsp; --><![CDATA[x&nbsp;y]]><?pi &nbsp; ?></q>"
    val result: Either[XmlError, Xml.Element] = XmlParser.parseXml(source)
    assert(result.isLeft)
    val sax: SAXParseException = result.swap.toOption.get.getCause.asInstanceOf[SAXParseException]
    val column: Int = source.indexOf("</q>") + 3
    assert(sax.getLineNumber == 1, sax.getLineNumber.toString)
    assert(sax.getColumnNumber == column, s"${sax.getColumnNumber} != $column")
  }

  test("parseXml does not resolve an external entity from a SYSTEM doctype") {
    val dir = Files.createTempDirectory("xxe")
    val secret = dir.resolve("secret.txt")
    Files.writeString(secret, "TOPSECRET")
    val dtd = dir.resolve("evil.dtd")
    Files.writeString(dtd, s"""<!ENTITY xxe SYSTEM "${secret.toUri}">\n""")
    val result: Either[XmlError, Xml.Element] =
      XmlParser.parseXml(s"""<!DOCTYPE r SYSTEM "${dtd.toUri}"><r>&xxe;</r>""")
    result match
      case Left(_) => succeed
      case Right(xml) =>
        assert(!xml.getText.contains("TOPSECRET"), xml.getText)
        assert(xml.getText.contains("&xxe;"), xml.getText)
  }

  test("parseXml rejects a doctype internal subset") {
    val result: Either[XmlError, Xml.Element] =
      XmlParser.parseXml("""<!DOCTYPE x [<!ENTITY a "b">]><x>&a;</x>""")
    assert(result.isLeft)
    assert(result.swap.toOption.get.getMessage.contains("internal subset"))
  }

  test("parseXml rejects an empty doctype internal subset") {
    val empty: Either[XmlError, Xml.Element] = XmlParser.parseXml("<!DOCTYPE x []><x/>")
    assert(empty.isLeft)
    assert(empty.swap.toOption.get.getMessage.contains("internal subset"))
    val spaced: Either[XmlError, Xml.Element] = XmlParser.parseXml("<!DOCTYPE x [ ]><x/>")
    assert(spaced.isLeft)
    assert(spaced.swap.toOption.get.getMessage.contains("internal subset"))
    val threeBom: Either[XmlError, Xml.Element] =
      XmlParser.parseXml("\uFEFF\uFEFF\uFEFF<!DOCTYPE x []><x/>")
    assert(threeBom.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), threeBom.toString)
    val afterDoctype: Either[XmlError, Xml.Element] =
      XmlParser.parseXml("<!DOCTYPE x>\uFEFF<x/>")
    assert(afterDoctype.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), afterDoctype.toString)
    val afterDoctypeComment: Either[XmlError, Xml.Element] =
      XmlParser.parseXml("<!DOCTYPE x><!--\uFEFF--><x/>")
    assert(afterDoctypeComment.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), afterDoctypeComment.toString)
  }

  test("parseXml rejects an internal-subset entity expansion bomb") {
    val bomb: String =
      """<!DOCTYPE lolz [
        |  <!ENTITY a "1234567890">
        |  <!ENTITY b "&a;&a;&a;&a;&a;&a;&a;&a;&a;&a;">
        |  <!ENTITY c "&b;&b;&b;&b;&b;&b;&b;&b;&b;&b;">
        |  <!ENTITY d "&c;&c;&c;&c;&c;&c;&c;&c;&c;&c;">
        |]><lolz>&d;</lolz>""".stripMargin
    val result: Either[XmlError, Xml.Element] = XmlParser.parseXml(bomb)
    assert(result.isLeft)
    assert(result.swap.toOption.get.getMessage.contains("internal subset"))
  }

  test("parseXml keeps PUBLIC and SYSTEM doctypes without an internal subset") {
    val publicDoc: XmlDocument[Xml.Element] = XmlParser.parseXmlDocumentOrThrow(
      """<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.0 Strict//EN" "http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd"><html/>"""
    )
    assert(publicDoc.doctype.contains(XmlDoctype(
      name = "html",
      publicId = Some("-//W3C//DTD XHTML 1.0 Strict//EN"),
      systemId = Some("http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd")
    )))
    assert(publicDoc.root.isNamed("html"))

    val systemDoc: XmlDocument[Xml.Element] = XmlParser.parseXmlDocumentOrThrow(
      """<!DOCTYPE html SYSTEM "http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd"><html/>"""
    )
    assert(systemDoc.doctype.contains(XmlDoctype(
      name = "html",
      systemId = Some("http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd")
    )))
    assert(systemDoc.root.isNamed("html"))
  }

  test("parseXml does not treat a bracket in a comment or quoted system id as an internal subset") {
    val commented: Xml.Element = XmlParser.parseXmlOrThrow("<!-- [ --><!DOCTYPE x><x/>")
    assert(commented.isNamed("x"))
    val quoted: XmlDocument[Xml.Element] =
      XmlParser.parseXmlDocumentOrThrow("""<!DOCTYPE x SYSTEM "foo[bar].dtd"><x/>""")
    assert(quoted.doctype.contains(XmlDoctype(name = "x", systemId = Some("foo[bar].dtd"))))
  }

  test("parseResource rejects a doctype internal subset") {
    val result: Either[XmlError, Xml.Element] =
      XmlParser.parseResource(classOf[XmlParserSpec], "internal-subset.xml")
    assert(result.isLeft)
    assert(result.swap.toOption.get.getMessage.contains("internal subset"))
  }

  test("parseHtml drops NUL and C0 controls and keeps the first duplicate attribute") {
    val nulText: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a\u0000b</p>")
    assert(nulText.getText == "ab")
    val c0Text: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a\u0001b</p>")
    assert(c0Text.getText == "ab")
    val tabText: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a\tb</p>")
    assert(tabText.getText == "a\tb")
    val nulAttr: Xml.Element = XmlParser.parseHtmlOrThrow("<p title=\"a\u0000b\">x</p>")
    assert(nulAttr.get("title").contains("a\uFFFDb"))
    val c0Attr: Xml.Element = XmlParser.parseHtmlOrThrow("<p title=\"a\u0001b\">x</p>")
    assert(c0Attr.get("title").contains("ab"))
    val dup: Xml.Element = XmlParser.parseHtmlOrThrow("<p id=\"a\" id=\"b\">x</p>")
    assert(dup.getAttributes.map(_._1.qName) == Seq("id"))
    assert(dup.get("id").contains("a"))
    val dupCase: Xml.Element = XmlParser.parseHtmlOrThrow("<p ID=\"a\" id=\"b\">x</p>")
    assert(dupCase.get("id").contains("a"))

    val commentNul: Xml.Element = XmlParser.parseHtmlOrThrow("<p><!--a\u0000b--></p>")
    assert(commentNul.getChildren.flatMap(_.asComment) == Seq("a\uFFFDb"))
    val commentC0: Xml.Element = XmlParser.parseHtmlOrThrow("<p><!--a\u0001b--></p>")
    assert(commentC0.getChildren.flatMap(_.asComment) == Seq("ab"))
    assert(XmlParser.parseHtmlOrThrow("<textarea>a\u0000b</textarea>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<title>a\u0000b</title>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<script>a\u0000b</script>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<style>a\u0000b</style>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<svg>a\u0000b</svg>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<svg><![CDATA[a\u0000b]]></svg>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<math>a\u0000b</math>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<math><![CDATA[a\u0000b]]></math>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<math><mrow>a\u0000b</mrow></math>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<math><script>a\u0000b</script></math>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<math><mi>a\u0000b</mi></math>").getText == "ab")
    assert(XmlParser.parseHtmlOrThrow("<math><mn>a\u0000b</mn></math>").getText == "ab")
    assert(XmlParser.parseHtmlOrThrow("<math><mo>a\u0000b</mo></math>").getText == "ab")
    assert(XmlParser.parseHtmlOrThrow("<math><ms>a\u0000b</ms></math>").getText == "ab")
    assert(XmlParser.parseHtmlOrThrow("<math><mtext>a\u0000b</mtext></math>").getText == "ab")
    assert(XmlParser.parseHtmlOrThrow("<svg><foreignObject>a\u0000b</foreignObject></svg>").getText == "ab")
    assert(XmlParser.parseHtmlOrThrow("<svg><title>a\u0000b</title></svg>").getText == "ab")
    assert(XmlParser.parseHtmlOrThrow("<svg><desc>a\u0000b</desc></svg>").getText == "ab")
    assert(
      XmlParser.parseHtmlOrThrow("<math><annotation-xml encoding='text/html'>a\u0000b</annotation-xml></math>").getText
        == "ab"
    )
    assert(
      XmlParser
        .parseHtmlOrThrow("<math><annotation-xml encoding='application/xhtml+xml'>a\u0000b</annotation-xml></math>")
        .getText == "ab"
    )
    assert(XmlParser.parseHtmlOrThrow("<math><annotation-xml>a\u0000b</annotation-xml></math>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<math><mi><mglyph>a\u0000b</mglyph></mi></math>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<math><mi><![CDATA[a\u0000b]]></mi></math>").getText == "ab")
    assert(XmlParser.parseHtmlOrThrow("<math><mrow><![CDATA[a\u0000b]]></mrow></math>").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<plaintext>a\u0000b").getText == "a\uFFFDb")
    assert(XmlParser.parseHtmlOrThrow("<iframe>a\u0000b</iframe>").getText == "a\uFFFDb")
    val piNul: Xml.Nodes = XmlParser.parseHtmlFragment("<p><?pi a\u0000b?></p>").toOption.get
    assert(piNul.flatMap(_.asElement).head.getChildren.flatMap(_.asProcessingInstruction) == Seq(("pi", "ab")))
  }

  test("parseHtml drops non-Char characters and keeps U+007F and U+0085") {
    def htmlText(source: String): String = XmlParser.parseHtmlOrThrow(source).getText
    def fragmentText(source: String): String =
      XmlParser.parseHtmlFragment(source).toOption.get.flatMap(_.asElement).head.getText
    def htmlAttr(source: String): String = XmlParser.parseHtmlOrThrow(source).get("title").get
    def fragmentAttr(source: String): String =
      XmlParser.parseHtmlFragment(source).toOption.get.flatMap(_.asElement).head.get("title").get
    def htmlComment(source: String): String =
      XmlParser.parseHtmlOrThrow(source).getChildren.flatMap(_.asComment).head
    def fragmentComment(source: String): String =
      XmlParser.parseHtmlFragment(source).toOption.get.flatMap(_.asElement).head.getChildren.flatMap(_.asComment).head

    assert(htmlText("<p>a\uFFFEb</p>") == "ab")
    assert(fragmentText("<p>a\uFFFEb</p>") == "ab")
    assert(htmlText("<p>a\uFFFFb</p>") == "ab")
    assert(fragmentText("<p>a\uFFFFb</p>") == "ab")
    assert(htmlAttr("<p title=\"a\uFFFEb\">x</p>") == "ab")
    assert(fragmentAttr("<p title=\"a\uFFFEb\">x</p>") == "ab")
    assert(htmlComment("<p><!--a\uFFFEb--></p>") == "ab")
    assert(fragmentComment("<p><!--a\uFFFEb--></p>") == "ab")
    assert(htmlText("<script>a\uFFFEb</script>") == "ab")
    assert(fragmentText("<script>a\uFFFEb</script>") == "ab")
    assert(htmlText("<svg><![CDATA[a\uFFFEb]]></svg>") == "ab")
    assert(fragmentText("<svg><![CDATA[a\uFFFEb]]></svg>") == "ab")
    assert(htmlText("<p>a\uD800b</p>") == "ab")
    assert(fragmentText("<p>a\uD800b</p>") == "ab")
    assert(htmlText("<p>a\u007Fb</p>") == "a\u007Fb")
    assert(fragmentText("<p>a\u007Fb</p>") == "a\u007Fb")
    assert(htmlText("<p>a\u0085b</p>") == "a\u0085b")
    assert(fragmentText("<p>a\u0085b</p>") == "a\u0085b")
  }

  test("parseHtml stores an illegal processing-instruction target as a comment") {
    def htmlChild(source: String): Xml.Element = XmlParser.parseHtmlOrThrow(source)
    def fragmentChild(source: String): Xml.Element =
      XmlParser.parseHtmlFragment(source).toOption.get.flatMap(_.asElement).head

    assert(htmlChild("<p><?1bad data?></p>").getChildren.flatMap(_.asComment) == Seq("?1bad data?"))
    assert(fragmentChild("<p><?1bad data?></p>").getChildren.flatMap(_.asComment) == Seq("?1bad data?"))
    assert(htmlChild("<p><?XML data?></p>").getChildren.flatMap(_.asComment) == Seq("?XML data?"))
    assert(fragmentChild("<p><?XML data?></p>").getChildren.flatMap(_.asComment) == Seq("?XML data?"))
    assert(htmlChild("<p><?foo.bar data?></p>").getChildren.flatMap(_.asComment) == Seq("?foo.bar data?"))
    assert(fragmentChild("<p><?foo.bar data?></p>").getChildren.flatMap(_.asComment) == Seq("?foo.bar data?"))
    assert(htmlChild("<p><?foo bar?></p>").getChildren.flatMap(_.asProcessingInstruction) == Seq(("foo", "bar")))
    assert(fragmentChild("<p><?foo bar?></p>").getChildren.flatMap(_.asProcessingInstruction) == Seq(("foo", "bar")))
    assert(htmlChild("<p><?foo a\uFFFEb?></p>").getChildren.flatMap(_.asProcessingInstruction) == Seq(("foo", "ab")))
    assert(fragmentChild("<p><?foo a\uFFFEb?></p>").getChildren.flatMap(_.asProcessingInstruction) == Seq(("foo", "ab")))
    assert(htmlChild("<p><?1bad a\uFFFEb?></p>").getChildren.flatMap(_.asComment) == Seq("?1bad ab?"))
    assert(fragmentChild("<p><?1bad a\uFFFEb?></p>").getChildren.flatMap(_.asComment) == Seq("?1bad ab?"))
    assert(htmlChild("<p><?1--bad?></p>").getChildren.flatMap(_.asComment) == Seq("?1- -bad?"))
    assert(fragmentChild("<p><?1--bad?></p>").getChildren.flatMap(_.asComment) == Seq("?1- -bad?"))
    assert(htmlChild("<p><?1bad a\u0000b?></p>").getChildren.flatMap(_.asComment) == Seq("?1bad a\uFFFDb?"))
    assert(fragmentChild("<p><?1bad a\u0000b?></p>").getChildren.flatMap(_.asComment) == Seq("?1bad a\uFFFDb?"))
    assert(htmlChild("<p><?xml a\u0000b?></p>").getChildren.flatMap(_.asComment) == Seq("?xml a\uFFFDb?"))
    assert(fragmentChild("<p><?xml a\u0000b?></p>").getChildren.flatMap(_.asComment) == Seq("?xml a\uFFFDb?"))
    assert(htmlChild("<p><?1bad").getChildren.flatMap(_.asComment) == Seq("?1bad"))
    assert(fragmentChild("<p><?1bad").getChildren.flatMap(_.asComment) == Seq("?1bad"))
  }

  test("parseHtml ends a processing instruction at > and drops an unclosed one") {
    def htmlChild(source: String): Xml.Element = XmlParser.parseHtmlOrThrow(source)
    def fragmentChild(source: String): Xml.Element =
      XmlParser.parseHtmlFragment(source).toOption.get.flatMap(_.asElement).head

    assert(htmlChild("<p><?foo data></p>").getChildren.flatMap(_.asProcessingInstruction) == Seq(("foo", "data")))
    assert(fragmentChild("<p><?foo data></p>").getChildren.flatMap(_.asProcessingInstruction) == Seq(("foo", "data")))
    assert(htmlChild("<p><?foo data?></p>").getChildren.flatMap(_.asProcessingInstruction) == Seq(("foo", "data")))
    assert(fragmentChild("<p><?foo data?></p>").getChildren.flatMap(_.asProcessingInstruction) == Seq(("foo", "data")))

    val swallowed: Xml.Element = htmlChild("<p><?foo data</p>tail")
    assert(swallowed.getChildren.flatMap(_.asProcessingInstruction) == Seq(("foo", "data</p")))
    assert(swallowed.getChildren.flatMap(_.asText) == Seq("tail"))
    val swallowedFragment: Xml.Element = fragmentChild("<p><?foo data</p>tail")
    assert(swallowedFragment.getChildren.flatMap(_.asProcessingInstruction) == Seq(("foo", "data</p")))
    assert(swallowedFragment.getChildren.flatMap(_.asText) == Seq("tail"))

    assert(htmlChild("<p>hello<?foo data").getChildren.flatMap(_.asProcessingInstruction).isEmpty)
    assert(fragmentChild("<p>hello<?foo data").getChildren.flatMap(_.asProcessingInstruction).isEmpty)
    assert(htmlChild("<p><?foo").getChildren.flatMap(_.asProcessingInstruction).isEmpty)
    assert(fragmentChild("<p><?foo").getChildren.flatMap(_.asProcessingInstruction).isEmpty)
    assert(htmlChild("<p><?foo data?").getChildren.flatMap(_.asProcessingInstruction).isEmpty)
    assert(fragmentChild("<p><?foo data?").getChildren.flatMap(_.asProcessingInstruction).isEmpty)

    assert(htmlChild("<p><?xml").getChildren.isEmpty)
    assert(fragmentChild("<p><?xml").getChildren.isEmpty)
    assert(htmlChild("<p><?xml data").getChildren.flatMap(_.asComment) == Seq("?xml data"))
    assert(fragmentChild("<p><?xml data").getChildren.flatMap(_.asComment) == Seq("?xml data"))
    assert(htmlChild("<p><?xml-stylesheet data").getChildren.flatMap(_.asComment) == Seq("?xml-stylesheet data"))
    assert(fragmentChild("<p><?xml-stylesheet data").getChildren.flatMap(_.asComment) == Seq("?xml-stylesheet data"))
  }

  test("parseXml rejects U+0000, C0 controls, and duplicate attributes") {
    assert(XmlParser.parseXml("<p>a\u0000b</p>").isLeft)
    assert(XmlParser.parseXml("<p>a\u0001b</p>").isLeft)
    assert(XmlParser.parseXml("<p id=\"a\" id=\"b\"/>").isLeft)
    val tab: Xml.Element = XmlParser.parseXmlOrThrow("<p>a\tb</p>")
    assert(tab.getText == "a\tb")
  }

  test("parseHtml still parses a fragment and an HTML doctype") {
    val fragment: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a<b>c</b></p>")
    assert(fragment.isElement(XmlElement.P))
    val document: Xml.Element = XmlParser.parseHtmlOrThrow("<!DOCTYPE html><div>a</div>")
    assert(document.isElement(XmlElement.Div))
    assert(document.getText == "a")
  }

  test("parseHtml rejects empty, whitespace, text, comment, and PI input") {
    Seq("", "   ", "\n\t", "hello", "<!--c-->", "<?pi d?>").foreach: content =>
      val result: Either[XmlError, Xml.Element] = XmlParser.parseHtml(content)
      assert(result.isLeft, content)
      assert(result.swap.toOption.get.getMessage == "HTML has no element", content)
      assert(!result.swap.toOption.get.getMessage.contains("XmlBuilder"), content)
  }

  test("parseHtml unwraps a synthesized head and keeps an explicit head document") {
    val style: Xml.Element = XmlParser.parseHtmlOrThrow("<style>x</style>")
    assert(style.isElement(XmlElement.Style))
    assert(style.getText == "x")
    val title: Xml.Element = XmlParser.parseHtmlOrThrow("<title>t</title>")
    assert(title.isElement(XmlElement.Title))
    val meta: Xml.Element = XmlParser.parseHtmlOrThrow("""<meta charset="utf-8">""")
    assert(meta.isElement(XmlElement.Meta))
    val link: Xml.Element = XmlParser.parseHtmlOrThrow("""<link rel="stylesheet" href="a.css">""")
    assert(link.isElement(XmlElement.Link))
    val base: Xml.Element = XmlParser.parseHtmlOrThrow("""<base href="/">""")
    assert(base.isElement(XmlElement.Base))

    val explicitHead: Xml.Element = XmlParser.parseHtmlOrThrow("<head><title>t</title></head>")
    assert(explicitHead.isElement(XmlElement.Html))
    val explicitBody: Xml.Element = XmlParser.parseHtmlOrThrow("<body><p>a</p></body>")
    assert(explicitBody.isElement(XmlElement.P))
    val emptyHtml: Xml.Element = XmlParser.parseHtmlOrThrow("<html></html>")
    assert(emptyHtml.isElement(XmlElement.Html))
    assert(emptyHtml.getChildren.isEmpty)
    val twoBomEmpty: Either[XmlError, Xml.Element] = XmlParser.parseHtml("\uFEFF\uFEFF<html></html>")
    assert(twoBomEmpty.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), twoBomEmpty.toString)
    val twoBomEmptyFragment: Either[XmlError, Xml.Nodes] = XmlParser.parseHtmlFragment("\uFEFF\uFEFF<html></html>")
    assert(twoBomEmptyFragment.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), twoBomEmptyFragment.toString)
    val authored: Xml.Element =
      XmlParser.parseHtmlOrThrow("<html><head></head><body><p>a</p></body></html>")
    assert(authored.isElement(XmlElement.Html))

    val commentedHead: Xml.Element = XmlParser.parseHtmlOrThrow("<!-- <head fake --><p>a</p>")
    assert(commentedHead.isElement(XmlElement.P))
    val piThenHead: Xml.Element = XmlParser.parseHtmlOrThrow("<?pi d><head><title>t</title></head>")
    assert(piThenHead.isElement(XmlElement.Html))
    val bangCommentHead: Xml.Element = XmlParser.parseHtmlOrThrow("<!--x--!><head><title>t</title></head>")
    assert(bangCommentHead.isElement(XmlElement.Html))
    val abrupt: Xml.Element = XmlParser.parseHtmlOrThrow("<!--><head><title>t</title></head>")
    assert(abrupt.isElement(XmlElement.Html))
    val abruptDash: Xml.Element = XmlParser.parseHtmlOrThrow("<!---><head><title>t</title></head>")
    assert(abruptDash.isElement(XmlElement.Html))
    val iframeHead: Xml.Element = XmlParser.parseHtmlOrThrow("<iframe><head></iframe>")
    assert(iframeHead.isNamed("iframe"))
    val noembedHead: Xml.Element = XmlParser.parseHtmlOrThrow("<noembed><head></noembed>")
    assert(noembedHead.isNamed("noembed"))
    val noframesHead: Xml.Element = XmlParser.parseHtmlOrThrow("<noframes><head></noframes>")
    assert(noframesHead.isNamed("noframes"))
    val xmpHead: Xml.Element = XmlParser.parseHtmlOrThrow("<xmp><head></xmp>")
    assert(xmpHead.isNamed("xmp"))
    val plaintextHead: Xml.Element = XmlParser.parseHtmlOrThrow("<plaintext><head>")
    assert(plaintextHead.isNamed("plaintext"))
    val apostrophe: Xml.Element =
      XmlParser.parseHtmlOrThrow("<p title=it's>a</p><head><title>t</title></head>")
    assert(apostrophe.isElement(XmlElement.Html))
    val attrHead: Xml.Element = XmlParser.parseHtmlOrThrow("""<p title="<head>">a</p>""")
    assert(attrHead.isElement(XmlElement.P))
    val upperHead: Xml.Element = XmlParser.parseHtmlOrThrow("<HEAD><title>t</title></HEAD>")
    assert(upperHead.isElement(XmlElement.Html))
    val scriptHead: Xml.Element = XmlParser.parseHtmlOrThrow("""<script>var x = '<head>';</script>""")
    assert(scriptHead.isElement(XmlElement.Script))
  }

  test("parseHtml accepts surrounding whitespace and comments and rejects mixed text") {
    val spaced: Xml.Element = XmlParser.parseHtmlOrThrow("  <p>a</p>  ")
    assert(spaced.isElement(XmlElement.P))
    val commented: Xml.Element = XmlParser.parseHtmlOrThrow("<!--c--><p>a</p>")
    assert(commented.isElement(XmlElement.P))

    val mixed: Either[XmlError, Xml.Element] = XmlParser.parseHtml("hello<p>a</p>")
    assert(mixed.isLeft)
    assert(mixed.swap.toOption.get.getMessage == "HTML fragment is not a single element")
    val trailing: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<p>a</p>hello")
    assert(trailing.isLeft)
    assert(trailing.swap.toOption.get.getMessage == "HTML fragment is not a single element")
    val withPi: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<?pi d?><p>a</p>")
    assert(withPi.isLeft)
    assert(withPi.swap.toOption.get.getMessage == "HTML fragment is not a single element")
    val trailingPi: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<p>a</p><?pi d?>")
    assert(trailingPi.isLeft)
    assert(trailingPi.swap.toOption.get.getMessage == "HTML fragment is not a single element")

    val stylesheet: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<?xml-stylesheet href="a.css"?><p>a</p>""")
    assert(stylesheet.isElement(XmlElement.P))
    val xmlDecl: Xml.Element = XmlParser.parseHtmlOrThrow("""<?xml version="1.0"?><p>a</p>""")
    assert(xmlDecl.isElement(XmlElement.P))
    val illegal: Xml.Element = XmlParser.parseHtmlOrThrow("<?1bad?><p>a</p>")
    assert(illegal.isElement(XmlElement.P))
    val emptyPi: Xml.Element = XmlParser.parseHtmlOrThrow("<?><p>a</p>")
    assert(emptyPi.isElement(XmlElement.P))
    val trailingStylesheet: Xml.Element =
      XmlParser.parseHtmlOrThrow("""<p>a</p><?xml-stylesheet href="a.css"?>""")
    assert(trailingStylesheet.isElement(XmlElement.P))
    val trailingXml: Xml.Element = XmlParser.parseHtmlOrThrow("""<p>a</p><?xml version="1.0"?>""")
    assert(trailingXml.isElement(XmlElement.P))
    val trailingIllegal: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a</p><?1bad?>")
    assert(trailingIllegal.isElement(XmlElement.P))

    val unclosed: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a</p><?pi d")
    assert(unclosed.isElement(XmlElement.P))
    assert(unclosed.getText == "a")
    val leadingClosedByTag: Either[XmlError, Xml.Element] = XmlParser.parseHtml("<?pi <p>a</p>")
    assert(leadingClosedByTag.isLeft)
    val leadingNodes: Xml.Nodes = XmlParser.parseHtmlFragment("<?pi <p>a</p>").toOption.get
    assert(leadingNodes.flatMap(_.asProcessingInstruction).exists(_._2.contains("<p")), leadingNodes.toString)
    assert(leadingNodes.flatMap(_.asText).exists(_.contains("a")), leadingNodes.toString)
    val finishedXml: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a</p><?xml data")
    assert(finishedXml.isElement(XmlElement.P))
    assert(finishedXml.getText == "a")

    val document: Xml.Element = XmlParser.parseHtmlOrThrow(
      "<!DOCTYPE html><html><head></head><body><p>a</p></body></html><?pi d?>"
    )
    assert(document.isElement(XmlElement.Html))
  }

  test("parseHtmlFragment keeps text, comments, PIs, and several roots") {
    assert(XmlParser.parseHtmlFragment("").toOption.get.isEmpty)
    assert(XmlParser.parseHtmlFragment("  \n").toOption.get.isEmpty)

    val text: Xml.Nodes = XmlParser.parseHtmlFragment("hello").toOption.get
    assert(text.flatMap(_.asText) == Seq("hello"))

    val comment: Xml.Nodes = XmlParser.parseHtmlFragment("<!--c-->").toOption.get
    assert(comment.flatMap(_.asComment) == Seq("c"))

    val pi: Xml.Nodes = XmlParser.parseHtmlFragment("<?pi d?>").toOption.get
    assert(pi.flatMap(_.asProcessingInstruction) == Seq(("pi", "d")))

    val two: Xml.Nodes = XmlParser.parseHtmlFragment("<p>a</p><p>b</p>").toOption.get
    assert(two.flatMap(_.asElement).map(_.getName.localName) == Seq("p", "p"))
    assert(two.flatMap(_.asElement).map(_.getText) == Seq("a", "b"))

    val mixed: Xml.Nodes = XmlParser.parseHtmlFragment("a <b>c</b> d").toOption.get
    assert(mixed.flatMap(_.asText) == Seq("a ", " d"))
    assert(mixed.flatMap(_.asElement).map(_.getName.localName) == Seq("b"))

    val styleAndP: Xml.Nodes = XmlParser.parseHtmlFragment("<style>x</style><p>a</p>").toOption.get
    assert(styleAndP.flatMap(_.asElement).map(_.getName.localName) == Seq("style", "p"))

    val document: Xml.Nodes =
      XmlParser.parseHtmlFragment("<html><head><title>t</title></head><body><p>a</p></body></html>").toOption.get
    assert(document.flatMap(_.asElement).map(_.getName.localName) == Seq("html"))

    val template: Xml.Nodes = XmlParser.parseHtmlFragment("<template>x</template>").toOption.get
    assert(template.flatMap(_.asElement).map(_.getName.localName) == Seq("template"))
    assert(template.flatMap(_.asElement).map(_.getText) == Seq("x"))

    val afterHtml: Xml.Nodes =
      XmlParser.parseHtmlFragment("<html><body><p>a</p></body></html><!--c-->").toOption.get
    assert(afterHtml.flatMap(_.asElement).map(_.getName.localName) == Seq("p"))
    assert(afterHtml.flatMap(_.asComment) == Seq("c"))
    val afterPi: Xml.Nodes =
      XmlParser.parseHtmlFragment("<html><body><p>a</p></body></html><?pi d?>").toOption.get
    assert(afterPi.flatMap(_.asProcessingInstruction) == Seq(("pi", "d")))

    val documentComment: Xml.Nodes = XmlParser.parseHtmlFragment(
      "<!--c--><html><head></head><body><p>a</p></body></html>"
    ).toOption.get
    assert(documentComment.flatMap(_.asElement).map(_.getName.localName) == Seq("html"))
    assert(documentComment.flatMap(_.asComment).isEmpty)
    val documentPi: Xml.Nodes = XmlParser.parseHtmlFragment(
      "<html><head></head><body><p>a</p></body></html><?pi d?>"
    ).toOption.get
    assert(documentPi.flatMap(_.asElement).map(_.getName.localName) == Seq("html"))
    assert(documentPi.flatMap(_.asProcessingInstruction).isEmpty)

    val math: Xml.Element = XmlParser.parseHtmlOrThrow("<math><mi>x</mi></math>")
    assert(math.isNamed("math"))
    assert(math.getName.uri.contains("http://www.w3.org/1998/Math/MathML"))
    assert(math.childElements.map(_.getName.localName) == Seq("mi"))

    val bomText: Xml.Element = XmlParser.parseHtmlOrThrow("<p>\uFEFFx</p>")
    assert(bomText.getText.contains("\uFEFF"), bomText.getText)
    val parsedP: Xml.Element = XmlParser.parseHtmlOrThrow("<p>x</p>")
    assert(parsedP.getName.uri.contains(XmlNamespace.xhtml.uri))
    assert(parsedP != Xml.element("p", Seq.empty, Seq(Xml.text("x"))))
    assert(HtmlXmlWriterConfig.render(parsedP).contains("<p>x</p>"))
    assert(XmlWriterConfig.Plain.render(parsedP).contains("""xmlns="http://www.w3.org/1999/xhtml""""))
    val parsedSvg: Xml.Element = XmlParser.parseHtmlOrThrow("<svg></svg>")
    assert(XmlWriterConfig.Plain.render(parsedSvg).contains("""xmlns="http://www.w3.org/2000/svg""""))
    val htmlXmlns: Xml.Element = XmlParser.parseHtmlOrThrow("""<html xmlns="http://www.w3.org/1999/xhtml"></html>""")
    assert(htmlXmlns.isElement(XmlElement.Html))
    assert(htmlXmlns.childNamed("head").isDefined)
    val bodyXmlns: Xml.Element = XmlParser.parseHtmlOrThrow("""<body xmlns="http://www.w3.org/1999/xhtml"><p>a</p></body>""")
    assert(bodyXmlns.isElement(XmlElement.Html))
  }

  test("parseHtmlFragment does not keep a CDATA section") {
    val empty: Xml.Nodes = XmlParser.parseHtmlFragment("<p><![CDATA[]]></p>").toOption.get
    val emptyP: Xml.Element = empty.flatMap(_.asElement).head
    assert(emptyP.getChildren.flatMap(_.asCData).isEmpty)
    assert(emptyP.getChildren.flatMap(_.asComment) == Seq("[CDATA[]]"))
    val text: Xml.Nodes = XmlParser.parseHtmlFragment("<p><![CDATA[x]]></p>").toOption.get
    val textP: Xml.Element = text.flatMap(_.asElement).head
    assert(textP.getChildren.flatMap(_.asCData).isEmpty)
    assert(textP.getChildren.flatMap(_.asComment) == Seq("[CDATA[x]]"))
  }

  test("SAX parse rejects an internal subset from a systemId-only InputSource") {
    val file = Files.createTempFile("internal-subset", ".xml")
    Files.writeString(file, "<!DOCTYPE x []><x/>")
    val source = org.xml.sax.InputSource(file.toUri.toString)
    val parsed: Either[Throwable, XmlDocument[Xml.Element]] =
      XmlParserSax.parseDocument(XmlParserSax.xmlReader, source)
    assert(parsed.isLeft)
    assert(parsed.swap.toOption.get.getMessage.contains("internal subset"))
  }

  test("SAX parse rejects a UTF-16 internal subset") {
    val xml: String = "<!DOCTYPE x []><x/>"
    val payload: Array[Byte] = xml.getBytes(StandardCharsets.UTF_16BE)
    val bytes: Array[Byte] = Array[Byte](0xFE.toByte, 0xFF.toByte) ++ payload
    val source = org.xml.sax.InputSource(java.io.ByteArrayInputStream(bytes))
    val parsed: Either[Throwable, XmlDocument[Xml.Element]] =
      XmlParserSax.parseDocument(XmlParserSax.xmlReader, source)
    assert(parsed.isLeft)
    assert(parsed.swap.toOption.get.getMessage.contains("internal subset"))
  }

  private def parseBytes(
    bytes: Array[Byte],
    encoding: String = null
  ): Either[Throwable, Xml.Element] =
    val source: org.xml.sax.InputSource = org.xml.sax.InputSource(java.io.ByteArrayInputStream(bytes))
    if encoding != null then source.setEncoding(encoding)
    XmlParserSax.parseDocument(XmlParserSax.xmlReader, source).map(_.root)

  private def latin1(xml: String): Array[Byte] =
    xml.getBytes(StandardCharsets.ISO_8859_1)

  test("ISO-8859-1 byte InputSource honours the declaration encoding") {
    val doubleQuoted: Array[Byte] =
      latin1("""<?xml version="1.0" encoding="ISO-8859-1"?><r>é</r>""")
    val parsedDouble: Xml.Element = parseBytes(doubleQuoted).toOption.get
    assert(parsedDouble.getText == "é")

    val singleQuoted: Array[Byte] =
      latin1("""<?xml version='1.0' encoding='ISO-8859-1'?><r>é</r>""")
    val parsedSingle: Xml.Element = parseBytes(singleQuoted).toOption.get
    assert(parsedSingle.getText == "é")
  }

  test("parseResource honours ISO-8859-1 declaration encoding") {
    val xml: Xml.Element =
      XmlParser.parseResourceOrThrow(classOf[XmlParserSpec], "iso-8859-1.xml")
    assert(xml.isNamed("r"))
    assert(xml.getText == "é")
  }

  test("systemId load honours ISO-8859-1 declaration encoding") {
    val file = Files.createTempFile("latin1", ".xml")
    Files.write(file, latin1("""<?xml version="1.0" encoding="ISO-8859-1"?><r>é</r>"""))
    val source = org.xml.sax.InputSource(file.toUri.toString)
    val parsed: Xml.Element =
      XmlParserSax.parseDocument(XmlParserSax.xmlReader, source).toOption.get.root
    assert(parsed.getText == "é")
    Files.deleteIfExists(file)
  }

  test("parseXml String drops one leading BOM and parseHtml drops one leading BOM") {
    val bomXml: String = "\uFEFF<p>a</p>"
    assert(XmlParser.parseXml(bomXml).toOption.get.getText == "a")
    assert(XmlParser.parseXmlDocument(bomXml).toOption.get.root.getText == "a")
    assert(XmlParser.parseXml("\uFEFF\uFEFF<p>a</p>").isLeft)
    val html: Xml.Element = XmlParser.parseHtmlOrThrow("\uFEFF<p>a</p>")
    assert(html.getName.qName == "p")
    assert(html.getText == "a")
    assert(!html.getText.contains("\uFEFF"))
    val secondHtml: Either[XmlError, Xml.Element] = XmlParser.parseHtml("\uFEFF\uFEFF<p>a</p>")
    assert(secondHtml.isLeft)
    assert(secondHtml.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"))
    val fragment: Xml.Nodes = XmlParser.parseHtmlFragment("\uFEFF<p>a</p>").toOption.get
    assert(fragment.flatMap(_.asElement).map(_.getName.qName) == Seq("p"))
    assert(fragment.flatMap(_.asElement).map(_.getText) == Seq("a"))
    assert(fragment.flatMap(_.asText).forall(!_.contains("\uFEFF")))
    val secondBom: Either[XmlError, Xml.Nodes] = XmlParser.parseHtmlFragment("\uFEFF\uFEFF<p>a</p>")
    assert(secondBom.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), secondBom.toString)
    val documentBom: String = "\uFEFF\uFEFF<html><head></head><body><p>a</p></body></html>"
    val documentHtml: Either[XmlError, Xml.Element] = XmlParser.parseHtml(documentBom)
    assert(documentHtml.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), documentHtml.toString)
    val documentFragment: Either[XmlError, Xml.Nodes] = XmlParser.parseHtmlFragment(documentBom)
    assert(documentFragment.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), documentFragment.toString)
    val keptDoctype: XmlDocument[Xml.Element] =
      HtmlJsoup.parseDocument("<!DOCTYPE html><p>a</p>").toOption.get
    assert(keptDoctype.doctype.isDefined, keptDoctype.toString)
    val lostDoctype: Either[XmlError, Xml.Nodes] =
      XmlParser.parseHtmlFragment("\uFEFF\uFEFF<!DOCTYPE html><p>a</p>")
    assert(lostDoctype.swap.toOption.get.getMessage.contains("U+FEFF is not allowed in the prolog"), lostDoctype.toString)
  }

  test("HTML parse rewrites CR and expands HTML entities") {
    val crText: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a\rb</p>")
    assert(crText.getText == "a\nb")
    val crlfText: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a\r\nb</p>")
    assert(crlfText.getText == "a\nb")
    val crAttr: Xml.Element = XmlParser.parseHtmlOrThrow("<p title=\"a\rb\">x</p>")
    assert(crAttr.get("title").contains("a\nb"))
    val crlfAttr: Xml.Element = XmlParser.parseHtmlOrThrow("<p title='a\r\nb'>x</p>")
    assert(crlfAttr.get("title").contains("a\nb"))
    val tabAttr: Xml.Element = XmlParser.parseHtmlOrThrow("<p title=\"a\tb\">x</p>")
    assert(tabAttr.get("title").contains("a\tb"))
    val lfAttr: Xml.Element = XmlParser.parseHtmlOrThrow("<p title='a\nb'>x</p>")
    assert(lfAttr.get("title").contains("a\nb"))
    val fragment: Xml.Nodes = XmlParser.parseHtmlFragment("<p>a\rb</p>").toOption.get
    assert(fragment.flatMap(_.asElement).head.getText == "a\nb")
    val fragmentCrlf: Xml.Nodes = XmlParser.parseHtmlFragment("<p>a\r\nb</p>").toOption.get
    assert(fragmentCrlf.flatMap(_.asElement).head.getText == "a\nb")
    val fragmentCrAttr: Xml.Nodes = XmlParser.parseHtmlFragment("<p title=\"a\rb\">x</p>").toOption.get
    assert(fragmentCrAttr.flatMap(_.asElement).head.get("title").contains("a\nb"))
    val fragmentCrlfAttr: Xml.Nodes = XmlParser.parseHtmlFragment("<p title='a\r\nb'>x</p>").toOption.get
    assert(fragmentCrlfAttr.flatMap(_.asElement).head.get("title").contains("a\nb"))
    val fragmentTabAttr: Xml.Nodes = XmlParser.parseHtmlFragment("<p title='a\tb'>x</p>").toOption.get
    assert(fragmentTabAttr.flatMap(_.asElement).head.get("title").contains("a\tb"))
    val fragmentLfAttr: Xml.Nodes = XmlParser.parseHtmlFragment("<p title=\"a\nb\">x</p>").toOption.get
    assert(fragmentLfAttr.flatMap(_.asElement).head.get("title").contains("a\nb"))
    val nbsp: Xml.Element = XmlParser.parseHtmlOrThrow("<p>a&nbsp;b</p>")
    assert(nbsp.getText == "a\u00A0b")
    val xmlNbsp: Xml.Element = XmlParser.parseXmlOrThrow("<p>a&nbsp;b</p>")
    assert(xmlNbsp.getChildren.flatMap(_.asText).mkString == "a&nbsp;b")
  }

  test("UTF-8, UTF-16, and UTF-32 BOMs decode") {
    val body: String = """<?xml version="1.0"?><r>é</r>"""
    val utf8: Array[Byte] = Array[Byte](0xEF.toByte, 0xBB.toByte, 0xBF.toByte) ++ body.getBytes(StandardCharsets.UTF_8)
    assert(parseBytes(utf8).toOption.get.getText == "é")

    val utf16be: Array[Byte] =
      Array[Byte](0xFE.toByte, 0xFF.toByte) ++ body.getBytes(StandardCharsets.UTF_16BE)
    assert(parseBytes(utf16be).toOption.get.getText == "é")

    val utf16le: Array[Byte] =
      Array[Byte](0xFF.toByte, 0xFE.toByte) ++ body.getBytes(StandardCharsets.UTF_16LE)
    assert(parseBytes(utf16le).toOption.get.getText == "é")

    val utf32be: Array[Byte] =
      Array[Byte](0x00, 0x00, 0xFE.toByte, 0xFF.toByte) ++ body.getBytes(Charset.forName("UTF-32BE"))
    assert(parseBytes(utf32be).toOption.get.getText == "é")

    val utf32le: Array[Byte] =
      Array[Byte](0xFF.toByte, 0xFE.toByte, 0x00, 0x00) ++ body.getBytes(Charset.forName("UTF-32LE"))
    assert(parseBytes(utf32le).toOption.get.getText == "é")
  }

  test("parseXml(String) ignores declaration encoding") {
    val xml: Xml.Element =
      XmlParser.parseXmlOrThrow("""<?xml version="1.0" encoding="ISO-8859-1"?><r>é</r>""")
    assert(xml.getText == "é")
  }

  test("unknown charset, bad EncName, BOM mismatch, and malformed UTF-8 are Left") {
    val unknown: Either[Throwable, Xml.Element] =
      parseBytes(latin1("""<?xml version="1.0" encoding="not-a-charset"?><r/>"""))
    assert(unknown.isLeft)

    val badEncName: Either[Throwable, Xml.Element] =
      parseBytes("""<?xml version="1.0" encoding="UTF 8"?><r/>""".getBytes(StandardCharsets.US_ASCII))
    assert(badEncName.isLeft)

    val mismatch: Array[Byte] =
      Array[Byte](0xEF.toByte, 0xBB.toByte, 0xBF.toByte) ++
        latin1("""<?xml version="1.0" encoding="ISO-8859-1"?><r>é</r>""")
    assert(parseBytes(mismatch).isLeft)

    val malformed: Array[Byte] =
      """<?xml version="1.0" encoding="UTF-8"?><r>""".getBytes(StandardCharsets.US_ASCII) ++
        Array[Byte](0xE9.toByte) ++
        "</r>".getBytes(StandardCharsets.US_ASCII)
    assert(parseBytes(malformed).isLeft)
  }

  test("Latin-1 bytes still reject an internal subset and rewrite undeclared entities") {
    val subset: Array[Byte] =
      latin1("""<?xml version="1.0" encoding="ISO-8859-1"?><!DOCTYPE x []><x>é</x>""")
    val rejected: Either[Throwable, Xml.Element] = parseBytes(subset)
    assert(rejected.isLeft)
    assert(rejected.swap.toOption.get.getMessage.contains("internal subset"))

    val entity: Array[Byte] =
      latin1("""<?xml version="1.0" encoding="ISO-8859-1"?><r>é&nbsp;x</r>""")
    val parsed: Xml.Element = parseBytes(entity).toOption.get
    assert(parsed.getText == "é&nbsp;x")
  }

  test("InputSource.setEncoding is the fallback when there is no BOM or declaration encoding") {
    val bytes: Array[Byte] = latin1("<r>é</r>")
    val parsed: Xml.Element = parseBytes(bytes, "ISO-8859-1").toOption.get
    assert(parsed.getText == "é")
    assert(parseBytes(bytes).isLeft)
  }

  test("declaration encoding wins over InputSource.setEncoding") {
    val bytes: Array[Byte] =
      """<?xml version="1.0" encoding="UTF-8"?><r>é</r>""".getBytes(StandardCharsets.UTF_8)
    val parsed: Xml.Element = parseBytes(bytes, "ISO-8859-1").toOption.get
    assert(parsed.getText == "é")
  }

  test("UTF-16 and UTF-32 BOMs accept a matching declaration encoding") {
    val utf16: String = """<?xml version="1.0" encoding="UTF-16"?><r>é</r>"""
    val utf16be: Array[Byte] =
      Array[Byte](0xFE.toByte, 0xFF.toByte) ++ utf16.getBytes(StandardCharsets.UTF_16BE)
    assert(parseBytes(utf16be).toOption.get.getText == "é")

    val utf32: String = """<?xml version="1.0" encoding="UTF-32"?><r>é</r>"""
    val utf32le: Array[Byte] =
      Array[Byte](0xFF.toByte, 0xFE.toByte, 0x00, 0x00) ++ utf32.getBytes(Charset.forName("UTF-32LE"))
    assert(parseBytes(utf32le).toOption.get.getText == "é")
  }

  test("BOM-less UTF-16 is Left") {
    val bytes: Array[Byte] =
      """<?xml version="1.0"?><r/>""".getBytes(StandardCharsets.UTF_16BE)
    assert(parseBytes(bytes).isLeft)
    val declared: Array[Byte] =
      """<?xml version="1.0" encoding="UTF-16"?><r/>""".getBytes(StandardCharsets.UTF_16BE)
    assert(parseBytes(declared).isLeft)
  }

  test("EBCDIC declaration encoding is honoured and InputSource is the fallback") {
    val declared: Array[Byte] =
      """<?xml version="1.0" encoding="IBM500"?><r>!</r>""".getBytes(Charset.forName("IBM500"))
    assert(parseBytes(declared).toOption.get.getText == "!")

    val unlabeled: Array[Byte] =
      """<?xml version="1.0"?><r>!</r>""".getBytes(Charset.forName("IBM500"))
    assert(parseBytes(unlabeled, "IBM500").toOption.get.getText == "!")

    val ibm1026: Array[Byte] =
      """<?xml version="1.0" encoding="IBM1026"?><r>!</r>""".getBytes(Charset.forName("IBM1026"))
    assert(parseBytes(ibm1026).toOption.get.getText == "!")

    val badEncName: Array[Byte] =
      """<?xml version="1.0" encoding="UTF 8"?><r/>""".getBytes(Charset.forName("IBM1026"))
    assert(parseBytes(badEncName, "IBM1026").isLeft)
  }
