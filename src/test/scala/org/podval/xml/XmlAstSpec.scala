package org.podval.xml

import Xml.given
import XmlNode.convertElements
import org.podval.xml.adapters.ZioBlocksHtml
import ZioBlocksHtml.given
import org.scalatest.funsuite.AnyFunSuite
import zio.blocks.chunk.Chunk

final class XmlAstSpec extends AnyFunSuite:
  private def parse(input: String): Xml.Element =
    XmlParser.parseXmlOrThrow(input)

  test("convertElements keeps mixed text and elements") {
    val converted: Xml.Nodes = parse("<p>a<x/>b</p>").getChildren.convertElements(_ => None)
    assert(converted.flatMap(_.asText) == Seq("a", "b"))
    assert(converted.flatMap(_.asElement).map(_.getName.qName) == Seq("x"))
  }

  test("convertElements can expand an element among text") {
    val converted: Xml.Nodes = parse("<p>a<note/>b</p>").getChildren.convertElements(
      el => Option.when(el.isNamed("note"))(Chunk(Xml.element(XmlElement.Span), Xml.element("aside")))
    )
    assert(converted.flatMap(_.asText) == Seq("a", "b"))
    assert(converted.flatMap(_.asElement).map(_.getName.qName) == Seq("span", "aside"))
  }

  test("to[ZioBlocksHtml.Element] keeps mixed text and elements") {
    val html: ZioBlocksHtml.Element = parse("<p>a<x/>b</p>").to[ZioBlocksHtml.Element]
    val dumped: String = HtmlXmlWriterConfig.render(html.to[Xml.Element])
    assert(dumped.contains("a"), dumped)
    assert(dumped.contains("b"), dumped)
    assert(dumped.contains("<x"), dumped)
  }

  test("to[ZioBlocksHtml.Element] keeps attributes and nesting") {
    val html: ZioBlocksHtml.Element = parse("""<div xml:id="x" class="y"><p>a</p></div>""").to[ZioBlocksHtml.Element]
    assert(html.getName.is(XmlElement.Div))
    assert(html.getAttributes.collectFirst { case (n, v) if n.is(XmlAttribute.XmlId) => v }.contains("x"))
    assert(html.getAttributes.collectFirst { case (n, v) if n.is(XmlAttribute.CssClass) => v }.contains("y"))
    assert(html.getChildren.flatMap(_.asElement).map(_.getName.qName) == Seq("p"))
  }

  test("to[ZioBlocksHtml.Element] keeps empty elements") {
    val html: ZioBlocksHtml.Element = parse("<x/>").to[ZioBlocksHtml.Element]
    assert(html.getName.matches("x"))
    assert(html.getChildren.isEmpty)
  }

  test("to[ZioBlocksHtml.Element] drops comments and processing instructions") {
    val html: ZioBlocksHtml.Element = parse("<p>a<!--c--><?pi d?>b</p>").to[ZioBlocksHtml.Element]
    assert(html.getChildren.flatMap(_.asAtom) == Seq("a", "b"))
    assert(html.getChildren.flatMap(_.asElement).isEmpty)
  }

  test("to[ZioBlocksHtml.Element] turns CDATA into HTML text encoded on write") {
    val xml: Xml.Element = Xml.element(XmlElement.P.qName, Seq.empty, Seq(Xml.cdata("a<b")))
    val html: ZioBlocksHtml.Element = xml.to[ZioBlocksHtml.Element]
    assert(html.getChildren.flatMap(_.asAtom) == Seq("a<b"))
    val dumped: String = HtmlXmlWriterConfig.render(html.to[Xml.Element])
    assert(dumped.contains("a&lt;b"), dumped)
    assert(!dumped.contains("a<b"), dumped)
  }

  test("xmlId is the non-empty id, otherwise the non-empty xml:id") {
    assert(parse("""<p id="keep" xml:id="other"/>""").xmlId.contains("keep"))
    assert(parse("""<p xml:id="n1"/>""").xmlId.contains("n1"))
    assert(parse("""<p id="" xml:id="n1"/>""").xmlId.contains("n1"))
    assert(parse("<p/>").xmlId.isEmpty)
    assert(parse("""<p xml:id="n1"/>""").copyXmlId.getId.contains("n1"))
    assert(parse("""<p id="keep" xml:id="other"/>""").copyXmlId.getId.contains("keep"))
  }

  test("getById finds a descendant") {
    val xml: Xml.Element = parse("""<div><p id="n1">a</p></div>""")
    assert(xml.getById("n1").map(_.getText).contains("a"))
    assert(xml.getById("missing").isEmpty)
  }

  test("getById finds an id on the receiver itself") {
    val xml: Xml.Element = parse("""<div id="n1"><p>a</p></div>""")
    assert(xml.getById("n1").contains(xml))
  }

  test("getById skips descendants of code and still finds an id on code") {
    val inside: Xml.Element = parse("""<div><code><span id="n1">a</span></code></div>""")
    assert(inside.getById("n1").isEmpty)
    val onCode: Xml.Element = parse("""<div><code id="n1"><span id="n2">a</span></code></div>""")
    assert(onCode.getById("n1").exists(_.isNamed("code")))
    assert(onCode.getById("n2").isEmpty)
    val tei: Xml.Element = parse("""<div xmlns:tei="http://www.tei-c.org/ns/1.0"><tei:code><span id="n1">a</span></tei:code></div>""")
    assert(tei.getById("n1").isEmpty)
  }

  test("getById matches xmlId: non-empty id wins, xml:id is the fallback") {
    val xmlIdOnly: Xml.Element = parse("""<div><p xml:id="n1">a</p></div>""")
    assert(xmlIdOnly.getById("n1").map(_.getText).contains("a"))
    assert(xmlIdOnly.getById("n1").flatMap(_.getId).isEmpty)
    val emptyId: Xml.Element = parse("""<div><p id="" xml:id="n1">a</p></div>""")
    assert(emptyId.getById("n1").map(_.getText).contains("a"))
    val both: Xml.Element = parse("""<div><p id="keep" xml:id="other">a</p></div>""")
    assert(both.getById("keep").map(_.getText).contains("a"))
    assert(both.getById("other").isEmpty)
    assert(both.getById("keep").flatMap(_.getId).contains("keep"))
  }

  test("childrenNamed returns element children with that name") {
    val xml: Xml.Element = parse("""<torah><aliyah n="1"/><aliyah n="2"/></torah>""")
    assert(xml.childrenNamed("aliyah").flatMap(_.get("n")) == Seq("1", "2"))
    assert(xml.childNamed("aliyah").flatMap(_.get("n")).contains("1"))
  }

  test("isInclude requires XInclude namespace or xi prefix") {
    val withNs: Xml.Element = parse(
      s"""<xi:include xmlns:xi="${XmlNamespace.xinclude.uri}" href="a.xml"/>"""
    )
    assert(withNs.isInclude)
    val prefixed: Xml.Element = Xml.element("xi:include", Seq(XmlAttribute.Href.qName -> "a.xml"), Seq.empty)
    assert(prefixed.isInclude)
    val bare: Xml.Element = parse("""<include href="a.xml"/>""")
    assert(!bare.isInclude)
    val noHref: Xml.Element = parse(
      s"""<xi:include xmlns:xi="${XmlNamespace.xinclude.uri}"/>"""
    )
    assert(!noHref.isInclude)
  }

  test("withAttribute matches xml:id by URI and local name") {
    val xml: Xml.Element = parse("""<p xml:id="old" n="1"/>""")
    val updated: Xml.Element = xml.set(XmlAttribute.XmlId, "new")
    assert(updated.get(XmlAttribute.XmlId).contains("new"))
    assert(updated.get("n").contains("1"))
    assert(updated.getAttributes.count((name, _) => name.localName == "id") == 1)
  }

  test("set keeps an empty attribute; remove drops it") {
    val xml: Xml.Element = parse("""<img alt="photo" title="cap"/>""")
    val emptyAlt: Xml.Element = xml.set("alt", "")
    assert(emptyAlt.get("alt").contains(""))
    val dumped: String = XmlWriterConfig.Plain.render(emptyAlt)
    assert(dumped.contains("""alt="""""), dumped)
    val parsed: Xml.Element = parse(dumped)
    assert(parsed.get("alt").contains(""))
    val removed: Xml.Element = emptyAlt.remove("alt").remove(XmlAttribute.Title)
    assert(removed.get("alt").isEmpty)
    assert(removed.get(XmlAttribute.Title).isEmpty)
  }

  test("set with None leaves the current attribute; remove drops it") {
    val xml: Xml.Element = parse("""<img alt="photo" id="keep"/>""")
    val unchanged: Xml.Element = xml.set("alt", None).set(XmlAttribute.Title, None).setId(None)
    assert(unchanged.get("alt").contains("photo"))
    assert(unchanged.getId.contains("keep"))
    val written: Xml.Element = xml.set("alt", Some("")).set(XmlAttribute.Id, Some("next"))
    assert(written.get("alt").contains(""))
    assert(written.getId.contains("next"))
    val removed: Xml.Element = xml.remove("alt").remove(XmlAttribute.Id)
    assert(removed.get("alt").isEmpty)
    assert(removed.getId.isEmpty)
  }

  test("getNonEmpty trims and treats blank as absent") {
    val absent: Xml.Element = parse("<p/>")
    assert(absent.getNonEmpty("n").isEmpty)
    assert(absent.getNonEmpty(XmlAttribute.Id).isEmpty)

    val empty: Xml.Element = parse("""<p n="" id=""/>""")
    assert(empty.get("n").contains(""))
    assert(empty.getNonEmpty("n").isEmpty)
    assert(empty.getNonEmpty(XmlAttribute.Id).isEmpty)

    val blank: Xml.Element = parse("""<p n="  " id="   "/>""")
    assert(blank.get("n").contains("  "))
    assert(blank.getNonEmpty("n").isEmpty)
    assert(blank.getNonEmpty(XmlAttribute.Id).isEmpty)

    val padded: Xml.Element = parse("""<p n="  keep  " id="  n1  "/>""")
    assert(padded.get("n").contains("  keep  "))
    assert(padded.getNonEmpty("n").contains("keep"))
    assert(padded.getNonEmpty(XmlAttribute.Id).contains("n1"))

    val ids: Xml.Element = parse("""<p xml:id="xml" id="plain"/>""")
    assert(ids.getNonEmpty("id").contains("plain"))
    assert(ids.getNonEmpty("xml:id").contains("xml"))
    assert(ids.getNonEmpty(XmlAttribute.Id).contains("plain"))
    assert(ids.getNonEmpty(XmlAttribute.XmlId).contains("xml"))
    val xmlOnly: Xml.Element = parse("""<p xml:id="xml"/>""")
    assert(xmlOnly.getNonEmpty("id").isEmpty)
    assert(xmlOnly.getNonEmpty(XmlAttribute.Id).isEmpty)
    assert(xmlOnly.getNonEmpty("xml:id").contains("xml"))
    assert(xmlOnly.getNonEmpty(XmlAttribute.XmlId).contains("xml"))
  }

  test("XmlAst.fold dispatches node kinds") {
    import Xml.given
    val xml: Xml.Element = parse("<p>a<!--c--><?pi d?><![CDATA[b]]><x/></p>")
    val kinds: Seq[String] = xml.getChildren.map: n =>
      Xml.fold(n)(
        element = _ => "el",
        text = _ => "text",
        cdata = _ => "cdata",
        comment = _ => "comment",
        processingInstruction = (_, _) => "pi",
        unknown = "unknown"
      )
    assert(kinds == Seq("text", "comment", "pi", "cdata", "el"))
  }

  test("get(XmlAttribute) matches expanded names") {
    val xml: Xml.Element = parse("""<p xml:id="n1" id="n2" xml:lang="en" lang="fr"/>""")
    assert(xml.get(XmlAttribute.XmlId).contains("n1"))
    assert(xml.get(XmlAttribute.Id).contains("n2"))
    assert(xml.get(XmlAttribute.XmlLang).contains("en"))
    assert(xml.get(XmlAttribute.Lang).contains("fr"))
    assert(XmlAttribute.XmlId.qName == "xml:id")
    assert(XmlAttribute.XmlId.name.uri.contains(XmlNamespace.xml.uri))
    assert(XmlAttribute.XmlLang.qName == "xml:lang")
    assert(XmlAttribute.XmlSpace.qName == "xml:space")
    assert(XmlAttribute.XmlSpace.name.uri.contains(XmlNamespace.xml.uri))
    assert(XmlAttribute.XmlBase.qName == "xml:base")
    assert(XmlAttribute.Xmlns.qName == "xmlns")
    assert(XmlAttribute.Xmlns.name.prefix.isEmpty)
    assert(XmlAttribute.Xmlns.name.uri.contains(XmlNamespace.xmlns.uri))
    assert(XmlAttribute.Xmlns("xsi").qName == "xmlns:xsi")
    assert(XmlAttribute.Lang.qName == "lang")
    assert(!xml.isElement(XmlElement.A))
    assert(parse("<a/>").isA)
    assert(parse("""<a xmlns="http://docbook.org/ns/docbook"/>""").isA)
    assert(!parse("""<tei:a xmlns:tei="http://www.tei-c.org/ns/1.0"/>""").isA)
  }

  test("CssClass is a token; HtmlClass is the class attribute") {
    val xml: Xml.Element = Xml.element(XmlElement.P).add(CssClass("x")).add(CssClass("x"))
    assert(xml.has(CssClass("x")))
    assert(!xml.has(CssClass("y")))
    assert(xml.get(XmlAttribute.CssClass).contains("x"))
    assert(xml.getClasses == Seq("x"))
  }

  test("renameKeepingClass stamps the old local name as a class") {
    val xml: Xml.Element = parse("""<tei:p xmlns:tei="http://www.tei-c.org/ns/1.0">a</tei:p>""")
    val renamed: Xml.Element = xml.renameKeepingClass("tei-p")
    assert(renamed.getName.qName == "tei-p")
    assert(renamed.getClasses.contains("p"))
    assert(xml.rename("div").getClasses.isEmpty)
  }

  test("transform stopAtCode matches local name") {
    val xml: Xml.Element = parse(
      """<tei:code xmlns:tei="http://www.tei-c.org/ns/1.0"><x/></tei:code>"""
    )
    val transformed: Xml.Element = xml.transform(_.rename("y"))
    assert(transformed.getName.qName == "tei:code")
    assert(transformed.childElements.map(_.getName.qName) == Seq("x"))
  }

  test("rewrite Keep with default stopAtCode does not rename inside tei:code") {
    val xml: Xml.Element = parse(
      """<div><tei:code xmlns:tei="http://www.tei-c.org/ns/1.0"><x/></tei:code></div>"""
    )
    val rewritten: Xml.Element = xml.rewrite((el, _) => Xml.Rewrite.Keep(el.rename("y")))
    assert(rewritten.getName.qName == "y")
    val code: Xml.Element = rewritten.childElements.head
    assert(code.getName.qName == "tei:code")
    assert(code.childElements.map(_.getName.qName) == Seq("x"))
  }

  test("rewrite Emit does not visit the nodes it inserts") {
    val xml: Xml.Element = parse("<p><note/></p>")
    var seen: Seq[String] = Seq.empty
    val rewritten: Xml.Element = xml.rewrite: (el, _) =>
      seen = seen :+ el.getName.qName
      if el.isNamed("note") then
        Xml.Rewrite.Emit(Seq(Xml.element("span", Seq.empty, Seq(Xml.element("inner")))))
      else
        Xml.Rewrite.Keep(el)
    assert(seen == Seq("p", "note"))
    val span: Xml.Element = rewritten.childElements.head
    assert(span.getName.qName == "span")
    assert(span.childElements.map(_.getName.qName) == Seq("inner"))
  }

  test("elements collects elements that match") {
    val xml: Xml.Element = parse("<div><p id=\"a\"/><span/><p id=\"b\"/></div>")
    assert(xml.elements(_.isNamed("p")).flatMap(_.getId) == Seq("a", "b"))
    assert(xml.elements(_.isNamed("span"), stopAtCode = false).map(_.getName.qName) == Seq("span"))
  }

  test("rewrite Replace of a child runs on a nested element inside the replacement") {
    val xml: Xml.Element = parse("<p><note/></p>")
    var seen: Seq[String] = Seq.empty
    val rewritten: Xml.Element = xml.rewrite: (el, _) =>
      seen = seen :+ el.getName.qName
      if el.isNamed("note") then
        Xml.Rewrite.Replace(Seq(Xml.element("span", Seq.empty, Seq(Xml.element("inner")))))
      else if el.isNamed("inner") then
        Xml.Rewrite.Keep(el.rename("done"))
      else
        Xml.Rewrite.Keep(el)
    assert(seen == Seq("p", "note", "span", "inner"))
    val span: Xml.Element = rewritten.childElements.head
    assert(span.getName.qName == "span")
    assert(span.childElements.map(_.getName.qName) == Seq("done"))
  }

  test("rewrite does not double-wrap code when the parent is pre") {
    def wrap(el: Xml.Element, parent: Option[Xml.Element]): Xml.Rewrite =
      if el.isNamed("code") && !parent.exists(_.isNamed("pre")) then
        Xml.Rewrite.Replace(Seq(Xml.element("pre", Seq.empty, Seq(el))))
      else
        Xml.Rewrite.Keep(el)

    val wrapped: Xml.Element = parse("<div><code>x</code></div>").rewrite(wrap, stopAtCode = false)
    val pre: Xml.Element = wrapped.childElements.head
    assert(pre.getName.qName == "pre")
    assert(pre.childElements.map(_.getName.qName) == Seq("code"))
    assert(pre.childElements.head.getText == "x")

    val already: Xml.Element = parse("<pre><code>x</code></pre>").rewrite(wrap, stopAtCode = false)
    assert(already.getName.qName == "pre")
    assert(already.childElements.map(_.getName.qName) == Seq("code"))
    assert(already.childElements.head.getText == "x")
  }

  test("rewrite throws when a root Replace is two nodes") {
    val xml: Xml.Element = parse("<p/>")
    val error: XmlError = intercept[XmlError] {
      xml.rewrite: (el, _) =>
        if el.isNamed("p") then Xml.Rewrite.Replace(Seq(Xml.element("a"), Xml.element("b")))
        else Xml.Rewrite.Keep(el)
    }
    assert(error.getMessage == "rewrite must leave exactly one element")
  }

  test("omitting stopAtCode stops rewrite at code") {
    val xml: Xml.Element = parse("<div><code><x/></code></div>")
    val rewritten: Xml.Element = xml.rewrite((el, _) => Xml.Rewrite.Keep(el.rename("y")))
    assert(rewritten.getName.qName == "y")
    val code: Xml.Element = rewritten.childElements.head
    assert(code.getName.qName == "code")
    assert(code.childElements.map(_.getName.qName) == Seq("x"))
  }
