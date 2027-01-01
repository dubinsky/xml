package org.podval.xml

import org.scalatest.funsuite.AnyFunSuite

final class XmlWriterSpec extends AnyFunSuite:
  private def render(element: Xml.Element): String =
    XmlWriterConfig.Plain.render(element)

  test("CDATA is written as a CDATA section") {
    val xml: Xml.Element = Xml.element(XmlElement.P.qName, Seq.empty, Seq(Xml.cdata("a<b")))
    val dumped: String = render(xml)
    assert(dumped.contains("<![CDATA[a<b]]>"), dumped)
    assert(!dumped.contains("a&lt;b"), dumped)
  }

  test("mixed text and CDATA keep the CDATA section") {
    val xml: Xml.Element = Xml.element(
      "p",
      Seq.empty,
      Seq(Xml.text("a"), Xml.cdata("b"), Xml.text("c"))
    )
    val dumped: String = render(xml)
    assert(dumped.contains("a<![CDATA[b]]>c") || dumped.contains("a<![CDATA[b]]> c"), dumped)
    assert(dumped.contains("<![CDATA[b]]>"), dumped)
  }

  test("adjacent CDATA sections stay two sections") {
    val xml: Xml.Element = Xml.element(
      "p",
      Seq.empty,
      Seq(Xml.cdata("a"), Xml.cdata("b"))
    )
    val dumped: String = render(xml)
    assert(dumped.contains("<![CDATA[a]]>"), dumped)
    assert(dumped.contains("<![CDATA[b]]>"), dumped)
  }

  test("]]> inside CDATA is split into legal sections") {
    def roundTrip(value: String, markup: String): Unit =
      val xml: Xml.Element = Xml.element(XmlElement.P.qName, Seq.empty, Seq(Xml.cdata(value)))
      val dumped: String = render(xml)
      assert(dumped.contains(markup), dumped)
      val parsed: Xml.Element = XmlParser.parseXmlOrThrow(dumped)
      assert(parsed.getChildren.flatMap(_.asAtom).mkString == value)

    roundTrip("a]]>b", "<![CDATA[a]]]]><![CDATA[>b]]>")
    roundTrip("]" * 3 + ">", "<![CDATA[" + "]" * 5 + "><![CDATA[>" + "]" + "]>")
    roundTrip("a]]]>b", "<![CDATA[a]]]]]><![CDATA[>b]]>")
  }

  test("whitespace-only CDATA is not dropped") {
    val xml: Xml.Element = Xml.element(XmlElement.P.qName, Seq.empty, Seq(Xml.cdata("  ")))
    val dumped: String = render(xml)
    assert(dumped.contains("<![CDATA[  ]]>"), dumped)
  }

  test("parseXml round-trip keeps CDATA syntax") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a<![CDATA[b<c]]>d</p>")
    val dumped: String = render(xml)
    assert(dumped.contains("<![CDATA[b<c]]>"), dumped)
  }

  test("comment is written as a comment") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a<!--c-->b</p>")
    val dumped: String = render(xml)
    assert(dumped.contains("<!--c-->"), dumped)
    assert(dumped.contains("a<!--c-->b") || dumped.contains("a<!--c--> b"), dumped)
  }

  test("processing instruction is written as a PI") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a<?pi d?>b</p>")
    val dumped: String = render(xml)
    assert(dumped.contains("<?pi d?>"), dumped)
  }

  test("parseXml round-trip keeps comments and processing instructions") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p>a<!--c--><?pi d?>b</p>")
    val dumped: String = render(xml)
    val round: Xml.Element = XmlParser.parseXmlOrThrow(dumped)
    assert(round.getChildren.flatMap(_.asComment) == Seq("c"), dumped)
    assert(round.getChildren.flatMap(_.asProcessingInstruction) == Seq(("pi", "d")), dumped)
    assert(round.getChildren.flatMap(_.asText) == Seq("a", "b"), dumped)
  }

  test("comment and PI inside preformat") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<pre>a<!--c--><?pi d?>b</pre>")
    val dumped: String = XmlWriterConfig(preformat = Set("pre")).render(xml)
    assert(dumped.contains("<!--c-->"), dumped)
    assert(dumped.contains("<?pi d?>"), dumped)
  }

  test("break forces a newline after the element when a right-side break is allowed") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<l>foo<lb/>\nbar</l>")
    val dumped: String = XmlWriterConfig(break = Set("lb"), cling = Set("lb")).render(xml, 120)
    assert(dumped.contains("<lb></lb>\n"), dumped)
    assert(!dumped.contains("<lb></lb> bar"), dumped)
  }

  test("text encodes & and <") {
    val dumped: String = render(Xml.element(XmlElement.P).setText("a & b < c"))
    assert(dumped.contains("a &amp; b &lt; c"), dumped)
  }

  test("text encodes an entity-shaped ampersand") {
    val dumped: String = render(Xml.element(XmlElement.P).setText("a&nbsp;b"))
    assert(dumped.contains("a&amp;nbsp;b"), dumped)
    assert(!dumped.contains("a&nbsp;b"), dumped)
  }

  test("parsed &amp; round-trips; parsed &lt; is decoded then encoded") {
    val amp: String = render(XmlParser.parseXmlOrThrow("<p>a&amp;b</p>"))
    assert(amp.contains("a&amp;b"), amp)
    val lt: Xml.Element = XmlParser.parseXmlOrThrow("<p>a&lt;b</p>")
    assert(lt.getChildren.flatMap(_.asText).mkString == "a<b")
    assert(render(lt).contains("a&lt;b"))
  }

  test("parsed undeclared &nbsp; is written as &amp;nbsp;") {
    val dumped: String = render(XmlParser.parseXmlOrThrow("<p>a&nbsp;b</p>"))
    assert(dumped.contains("a&amp;nbsp;b"), dumped)
    assert(!dumped.contains("a&nbsp;b"), dumped)
  }

  test("CDATA is not entity-encoded") {
    val dumped: String = render(Xml.element(XmlElement.P.qName, Seq.empty, Seq(Xml.cdata("a&b<c"))))
    assert(dumped.contains("<![CDATA[a&b<c]]>"), dumped)
  }

  test("attribute encodes &, <, and \"") {
    val dumped: String = render(Xml.element(XmlElement.P).set(XmlAttribute.Title, "a & b < \"c\""))
    assert(dumped.contains("a &amp; b &lt; &quot;c&quot;"), dumped)
  }

  test("preformat encodes &, <, and entity-shaped text") {
    val dumped: String = XmlWriterConfig(preformat = Set("pre")).render(
      Xml.element(XmlElement.Pre).setText("a & b < c &nbsp; d")
    )
    assert(dumped.contains("a &amp; b &lt; c &amp;nbsp; d"), dumped)
  }

  test("preformat attributes are space-separated") {
    val dumped: String = XmlWriterConfig(preformat = Set("pre")).render(
      Xml.element(XmlElement.Pre).set("class", "x").set("id", "y").setText("a")
    )
    assert(
      dumped.contains("""<pre class="x" id="y">""") || dumped.contains("""<pre id="y" class="x">"""),
      dumped
    )
    assert(!dumped.contains(","), dumped)
  }

  test("preformat empty non-void keeps an end tag") {
    val dumped: String = XmlWriterConfig(preformat = Set("pre")).render(Xml.element("pre"))
    assert(dumped.contains("<pre></pre>"), dumped)
    assert(!dumped.contains("<pre/>"), dumped)
  }

  test("preformat empty void self-closes") {
    val dumped: String = XmlWriterConfig(preformat = Set("br"), selfClose = Set("br")).render(
      Xml.element("br")
    )
    assert(dumped.contains("<br/>"), dumped)
    assert(!dumped.contains("<br></br>"), dumped)
  }

  test("preformat keeps a literal backslash-n") {
    val dumped: String = XmlWriterConfig(preformat = Set("pre")).render(
      Xml.element(XmlElement.Pre).setText("a\\nb")
    )
    assert(dumped.contains("a\\nb"), dumped)
    val inner: String = dumped.substring(dumped.indexOf('>') + 1, dumped.lastIndexOf('<'))
    assert(!inner.contains('\n'), inner)
  }

  test("plain writer still encodes <script> text") {
    val dumped: String = render(Xml.element(XmlElement.Script).setText("a < b && c"))
    assert(dumped.contains("a &lt; b &amp;&amp; c"), dumped)
    assert(!dumped.contains("a < b"), dumped)
  }

  test("custom rawText does not encode script text") {
    val dumped: String = XmlWriterConfig(rawText = Set("script")).render(
      Xml.element(XmlElement.Script).setText("a < b && c")
    )
    assert(dumped.contains("a < b && c"), dumped)
    assert(!dumped.contains("&lt;"), dumped)
    assert(!dumped.contains("&amp;"), dumped)
  }

  test("rawText wins dual membership with preformat") {
    val dumped: String = XmlWriterConfig(
      preformat = Set("script"),
      rawText = Set("script")
    ).render(Xml.element(XmlElement.Script).setText("a < b"))
    assert(dumped.contains("a < b"), dumped)
    assert(!dumped.contains("&lt;"), dumped)
  }

  test("selfCloseEmpty writes empty tags and leaves a non-empty element paired") {
    val config: XmlWriterConfig = XmlWriterConfig(selfCloseEmpty = true)
    val name: String = config.render(Xml.element("name", Seq("n" -> "a"), Seq.empty))
    assert(name.contains("""<name n="a"/>"""), name)
    val lb: String = config.render(Xml.element("lb"))
    assert(lb.contains("<lb/>"), lb)
    assert(!lb.contains("</lb>"), lb)
    val paragraph: String = config.render(Xml.element("p").setText("text"))
    assert(paragraph.contains("<p>text</p>"), paragraph)
    assert(!paragraph.contains("<p/>"), paragraph)
  }

  test("HtmlXmlWriterConfig still pairs an empty script and self-closes br") {
    val script: String = HtmlXmlWriterConfig.render(Xml.element("script"))
    assert(script.contains("<script></script>"), script)
    assert(!script.contains("<script/>"), script)
    val br: String = HtmlXmlWriterConfig.render(Xml.element("br"))
    assert(br.contains("<br/>"), br)
  }

  test("preformat concatenates adjacent text") {
    val dumped: String = XmlWriterConfig(preformat = Set("pre")).render(
      Xml.element(XmlElement.Pre).setChildren(Seq(Xml.text("a"), Xml.text("b")))
    )
    assert(dumped.contains(">ab<"), dumped)
    assert(!dumped.contains("a\nb"), dumped)
  }

  test("a constructed feed child stays in the parent default namespace") {
    val atom: String = "http://www.w3.org/2005/Atom"
    val feed: Xml.Element = Xml.element("feed")
      .set(XmlAttribute.Xmlns, atom)
      .setChildren(Seq(Xml.element("entry")))
    val dumped: String = render(feed)
    assert(dumped.contains(s"""xmlns="$atom""""), dumped)
    assert(!dumped.contains("xmlns=\"\""), dumped)
    assert(dumped.contains("<entry>"), dumped)
  }

  test("a constructed sitemap url stays in the parent default namespace") {
    val sitemapNs: String = "http://www.sitemaps.org/schemas/sitemap/0.9"
    val urlset: Xml.Element = Xml.element("urlset")
      .set(XmlAttribute.Xmlns, sitemapNs)
      .setChildren(Seq(Xml.element("url", Seq.empty, Seq(Xml.element("loc").setText("http://example.test/")))))
    val dumped: String = render(urlset)
    assert(!dumped.contains("xmlns=\"\""), dumped)
    assert(dumped.contains("<url>"), dumped)
    assert(dumped.contains("<loc>"), dumped)
  }

  test("plain CDATA in script stays a CDATA section") {
    val dumped: String = render(
      Xml.element(XmlElement.Script.qName, Seq.empty, Seq(Xml.cdata("a < b")))
    )
    assert(dumped.contains("<![CDATA[a < b]]>"), dumped)
  }

  private def parseWritten(dumped: String): Xml.Element =
    XmlParser.parseXmlOrThrow(dumped)

  private def textOf(element: Xml.Element): String =
    element.getChildren.flatMap(_.asAtom).mkString

  test("text &amp;amp; round-trips") {
    val written: String = render(Xml.element(XmlElement.P).setText("&amp;"))
    assert(written.contains("&amp;amp;"), written)
    assert(textOf(parseWritten(written)) == "&amp;", written)
    val parsed: String = render(XmlParser.parseXmlOrThrow("<p>&amp;amp;</p>"))
    assert(parsed.contains("&amp;amp;"), parsed)
    assert(textOf(parseWritten(parsed)) == "&amp;", parsed)
  }

  test("attribute &amp;amp; round-trips") {
    val xml: Xml.Element = Xml.element(XmlElement.P).set(XmlAttribute.Title, "&amp;")
    val written: String = render(xml)
    assert(written.contains("title=\"&amp;amp;\""), written)
    assert(parseWritten(written).get(XmlAttribute.Title).contains("&amp;"), written)
    val parsed: Xml.Element = XmlParser.parseXmlOrThrow("<p title=\"&amp;amp;\"/>")
    val round: String = render(parsed)
    assert(parseWritten(round).get(XmlAttribute.Title).contains("&amp;"), round)
  }

  test("text &#160; stays the six characters") {
    val written: String = render(Xml.element(XmlElement.P).setText("&#160;"))
    assert(written.contains("&amp;#160;"), written)
    assert(textOf(parseWritten(written)) == "&#160;", written)
  }

  test("text a & b is written as a &amp; b") {
    val written: String = render(Xml.element(XmlElement.P).setText("a & b"))
    assert(written.contains("a &amp; b"), written)
    assert(textOf(parseWritten(written)) == "a & b", written)
  }

  test("]]> in character data round-trips") {
    def roundTrip(xml: Xml.Element, expected: String): Unit =
      val dumped: String = render(xml)
      assert(!dumped.contains("]]>"), dumped)
      assert(textOf(parseWritten(dumped)) == expected, dumped)

    roundTrip(Xml.element(XmlElement.P).setText("a]]>b"), "a]]>b")
    roundTrip(Xml.element(XmlElement.P).setText("]]>"), "]]>")
    roundTrip(Xml.element(XmlElement.P).setText("]]]]>"), "]]]]>")
    roundTrip(Xml.element(XmlElement.P).setText("a]]]>b"), "a]]]>b")
    roundTrip(
      Xml.element(XmlElement.P.qName, Seq.empty, Seq(Xml.text("a]]"), Xml.text(">b"))),
      "a]]>b"
    )
    val pre: String = XmlWriterConfig(preformat = Set("pre")).render(
      Xml.element(XmlElement.Pre).setText("a]]>b")
    )
    assert(pre.contains("a]]&gt;b"), pre)
    assert(textOf(parseWritten(pre)) == "a]]>b", pre)
  }

  test("attribute a]]>b stays as written") {
    val dumped: String = render(Xml.element(XmlElement.P).set("t", "a]]>b"))
    assert(dumped.contains("t=\"a]]>b\""), dumped)
    assert(parseWritten(dumped).get("t").contains("a]]>b"), dumped)
  }

  test("attribute whitespace and quote round-trip on nested indented elements") {
    val value: String = "a\nb\tc\rd\"e"
    val xml: Xml.Element = Xml.element(
      "div",
      Seq.empty,
      Seq(
        Xml.element("p").set("t", value).setText("x"),
        Xml.element("p").set("t", "a\n\nb").setText("y")
      )
    )
    val dumped: String = render(xml)
    assert(dumped.contains("&#10;"), dumped)
    assert(dumped.contains("&#9;"), dumped)
    assert(dumped.contains("&#13;"), dumped)
    assert(dumped.contains("&quot;"), dumped)
    assert(!dumped.contains("t=\"a\n"), dumped)
    val parsed: Xml.Element = parseWritten(dumped)
    val paragraphs: Seq[Xml.Element] = parsed.childElements.filter(_.isNamed("p")).toSeq
    assert(paragraphs.head.get("t").contains(value), dumped)
    assert(paragraphs(1).get("t").contains("a\n\nb"), dumped)
  }

  test("preformat attribute newline round-trips") {
    val dumped: String = XmlWriterConfig(preformat = Set("pre")).render(
      Xml.element(XmlElement.Pre).set("t", "a\nb").setText("x")
    )
    assert(dumped.contains("&#10;"), dumped)
    assert(parseWritten(dumped).get("t").contains("a\nb"), dumped)
  }

  test("invalid comments are rejected at construction") {
    def rejected(fragment: String)(construct: => Any): Unit =
      val error: IllegalArgumentException = intercept[IllegalArgumentException](construct)
      assert(error.getMessage.contains(fragment), error.getMessage)

    rejected("Xml comment ends with -")(Xml.comment("foo-"))
    rejected("Xml comment contains --")(Xml.comment("a--b"))
    rejected("Xml comment ends with -")(XmlNode.Comment("foo-"))
    rejected("Xml comment contains --")(XmlNode.Comment("a--b"))
  }

  test("valid comments still write") {
    val dumped: String = render(
      Xml.element(XmlElement.P.qName, Seq.empty, Seq(Xml.comment("ok").get, Xml.comment(" a-b ").get))
    )
    assert(dumped.contains("<!--ok-->"), dumped)
    assert(dumped.contains("<!-- a-b -->"), dumped)
  }

  test("processing instructions with ?> in data are rejected at construction") {
    def rejected(construct: => Any): Unit =
      val error: IllegalArgumentException = intercept[IllegalArgumentException](construct)
      assert(error.getMessage.contains("Xml processing instruction data contains ?>"), error.getMessage)

    rejected(Xml.processingInstruction("pi", "a?>b"))
    rejected(Xml.processingInstruction("pi", "?>"))
    rejected(XmlNode.ProcessingInstruction("pi", "a?>b"))
  }

  test("unbound prefixed names are rejected at write time") {
    val unboundName: XmlName = XmlName("bar", XmlNamespace.of(Some("foo"), None))
    val unboundAttr: (XmlName, String) = XmlName("href", XmlNamespace.of(Some("foo"), None)) -> "a.xml"
    val unboundElement: Xml.Element = Xml.element(unboundName, Seq.empty, Seq.empty)
    val elementError: XmlError = intercept[XmlError] { render(unboundElement) }
    assert(elementError.getMessage.contains("Unbound prefix"), elementError.getMessage)
    val unboundAttribute: Xml.Element = Xml.element(XmlName("p"), Seq(unboundAttr), Seq.empty)
    val attributeError: XmlError = intercept[XmlError] { render(unboundAttribute) }
    assert(attributeError.getMessage.contains("Unbound prefix"), attributeError.getMessage)
  }

  test("a constructed element with conflicting xmlns:xlink throws XmlError") {
    val other: String = "http://example.com/other"
    val xml: Xml.Element = Xml.element(
      XmlName("p"),
      Seq(
        XmlName.xmlnsAttribute(Some("xlink"), other),
        XmlName("href", Some(XmlNamespace.xlink)) -> "a"
      ),
      Seq.empty
    )
    val error: XmlError = intercept[XmlError] { render(xml) }
    assert(error.getMessage.contains("Conflicting binding for prefix xlink"), error.getMessage)
  }

  test("a child element rebinding an ancestor prefix emits its own xmlns:p") {
    val child: Xml.Element = Xml.element(
      XmlName("child", Some(XmlNamespace("http://example.com/two", Some("p")))),
      Seq.empty,
      Seq.empty
    )
    val root: Xml.Element = Xml.element("root")
      .set(XmlAttribute.Xmlns("p"), "http://example.com/one")
      .setChildren(Seq(child))
    val dumped: String = render(root)
    assert(dumped.contains("""<root xmlns:p="http://example.com/one""""), dumped)
    assert(dumped.contains("""<p:child xmlns:p="http://example.com/two""""), dumped)
  }

  test("prefixed names under an in-scope xmlns still write") {
    val unboundName: XmlName = XmlName("bar", XmlNamespace.of(Some("foo"), None))
    val unboundAttr: (XmlName, String) = XmlName("href", XmlNamespace.of(Some("foo"), None)) -> "a.xml"
    val underAncestor: Xml.Element = Xml.element("root")
      .set(XmlAttribute.Xmlns("foo"), "http://example.com/foo")
      .setChildren(Seq(
        Xml.element(unboundName, Seq(unboundAttr), Seq.empty[XmlNode])
      ))
    val ancestorDump: String = render(underAncestor)
    assert(ancestorDump.contains("<foo:bar"), ancestorDump)
    assert(ancestorDump.contains("""foo:href="a.xml""""), ancestorDump)
    val ownDecl: Xml.Element = Xml.element(
      unboundName,
      Seq(XmlName.xmlnsAttribute(Some("foo"), "http://example.com/foo"), unboundAttr),
      Seq.empty
    )
    val ownDump: String = render(ownDecl)
    assert(ownDump.contains("<foo:bar"), ownDump)
    assert(ownDump.contains("""xmlns:foo="http://example.com/foo""""), ownDump)
    assert(ownDump.contains("""foo:href="a.xml""""), ownDump)
  }

  test("valid processing instructions still write") {
    val dumped: String = render(
      Xml.element(
        XmlElement.P.qName,
        Seq.empty,
        Seq(Xml.processingInstruction("pi", "d").get, Xml.processingInstruction("pi", "").get)
      )
    )
    assert(dumped.contains("<?pi d?>"), dumped)
    assert(dumped.contains("<?pi?>"), dumped)
  }

  test("xml:space preserve keeps consecutive spaces and newlines") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p xml:space=\"preserve\">a  b\nc</p>")
    val dumped: String = render(xml)
    assert(dumped.contains("a  b\nc"), dumped)
    assert(textOf(parseWritten(dumped)) == "a  b\nc", dumped)
    val collapsed: String = render(XmlParser.parseXmlOrThrow("<p>a  b\nc</p>"))
    assert(!collapsed.contains("a  b"), collapsed)
    assert(!collapsed.contains("a  b\nc"), collapsed)
  }

  test("xml:space preserve keeps tabs") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p xml:space=\"preserve\">a\tb</p>")
    val dumped: String = render(xml)
    assert(dumped.contains("a\tb"), dumped)
    assert(textOf(parseWritten(dumped)) == "a\tb", dumped)
    val collapsed: String = render(XmlParser.parseXmlOrThrow("<p>a\tb</p>"))
    assert(!collapsed.contains("a\tb"), collapsed)
  }

  test("xml:space preserve is inherited by descendants") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      "<root xml:space=\"preserve\"><p>a  b\nc</p></root>"
    )
    val dumped: String = render(xml)
    assert(dumped.contains("a  b\nc"), dumped)
    assert(textOf(parseWritten(dumped).childElements.head) == "a  b\nc", dumped)
  }

  test("nested xml:space default stops preservation") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      "<root xml:space=\"preserve\">a  b<p xml:space=\"default\">c  d\ne</p>f  g</root>"
    )
    val dumped: String = render(xml)
    assert(dumped == "<root xml:space=\"preserve\">a  b<p xml:space=\"default\">c d e</p>f  g</root>\n", dumped)
    val round: Xml.Element = parseWritten(dumped)
    assert(round.getChildren.flatMap(_.asText).mkString == "a  bf  g", dumped)
    val inner: String = textOf(round.childElements.head)
    assert(inner == "c d e", dumped)
  }

  test("xml:space preserve on a child of a mixed parent keeps that child's whitespace") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow(
      "<p>hello <code xml:space=\"preserve\">a  b\nc</code> world</p>"
    )
    val dumped: String = render(xml)
    assert(dumped.contains("a  b\nc"), dumped)
    val code: Xml.Element = parseWritten(dumped).childElements.find(_.isNamed("code")).get
    assert(textOf(code) == "a  b\nc", dumped)
  }

  test("a bare space attribute does not preserve whitespace") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("<p space=\"preserve\">a  b\nc</p>")
    val dumped: String = render(xml)
    assert(!dumped.contains("a  b"), dumped)
    assert(!dumped.contains("\n c") && !dumped.contains("a  b\nc"), dumped)
  }

  test("xml:space preserve still entity-encodes text") {
    val dumped: String = render(
      XmlParser.parseXmlOrThrow("<p xml:space=\"preserve\">a &amp; b  c</p>")
    )
    assert(dumped.contains("a &amp; b  c"), dumped)
    assert(!dumped.contains("a & b"), dumped)
  }

  test("rawText wins over xml:space preserve") {
    val dumped: String = XmlWriterConfig(rawText = Set("script")).render(
      Xml.element(XmlElement.Script).set(XmlAttribute.XmlSpace, "preserve").setText("a < b && c")
    )
    assert(dumped.contains("a < b && c"), dumped)
    assert(!dumped.contains("&lt;"), dumped)
  }

  test("dialect preformat wins over xml:space default") {
    val dumped: String = XmlWriterConfig(preformat = Set("pre")).render(
      XmlParser.parseXmlOrThrow("<pre xml:space=\"default\">a  b\nc</pre>")
    )
    assert(dumped.contains("a  b\nc"), dumped)
    val nested: String = XmlWriterConfig(preformat = Set("pre")).render(
      XmlParser.parseXmlOrThrow("<pre><code xml:space=\"default\">a  b\nc</code></pre>")
    )
    assert(nested.contains("a  b\nc"), nested)
    val nestedPreserve: String = XmlWriterConfig(preformat = Set("pre")).render(
      XmlParser.parseXmlOrThrow(
        "<pre xml:space=\"preserve\"><code xml:space=\"default\">a  b\nc</code></pre>"
      )
    )
    assert(nestedPreserve.contains("a  b\nc"), nestedPreserve)
  }

  test("an unknown xml:space value leaves the inherited flag unchanged") {
    val kept: String = render(
      XmlParser.parseXmlOrThrow(
        "<root xml:space=\"preserve\"><p xml:space=\"other\">a  b\nc</p></root>"
      )
    )
    assert(kept.contains("a  b\nc"), kept)
    val collapsed: String = render(
      XmlParser.parseXmlOrThrow("<p xml:space=\"other\">a  b\nc</p>")
    )
    assert(!collapsed.contains("a  b"), collapsed)
  }

  test("xml:space default matches only the exact value") {
    val notDefault: String = render(
      XmlParser.parseXmlOrThrow(
        "<root xml:space=\"preserve\"><p xml:space=\"not-default\">a  b\nc</p></root>"
      )
    )
    assert(notDefault.contains("a  b\nc"), notDefault)
    val defaultish: String = render(
      XmlParser.parseXmlOrThrow(
        "<root xml:space=\"preserve\"><p xml:space=\"defaultish\">a  b\nc</p></root>"
      )
    )
    assert(defaultish.contains("a  b\nc"), defaultish)
    val exact: String = render(
      XmlParser.parseXmlOrThrow(
        "<root xml:space=\"preserve\"><p xml:space=\"default\">a  b\nc</p></root>"
      )
    )
    assert(!exact.contains("a  b"), exact)
    assert(!exact.contains("a  b\nc"), exact)
  }

  test("nested xml:space default wraps at the caller width") {
    val island: Xml.Element = XmlParser.parseXmlOrThrow(
      "<p xml:space=\"default\">one two three four five six seven eight nine ten eleven twelve</p>"
    )
    val nested: Xml.Element = Xml.element("root")
      .set(XmlAttribute.XmlSpace, "preserve")
      .setChildren(Seq(island))
    val width: Int = 40
    val islandNarrow: String = XmlWriterConfig.Plain.render(island, width).stripSuffix("\n")
    val islandWide: String = XmlWriterConfig.Plain.render(island, XmlWriter.widthDefault).stripSuffix("\n")
    assert(islandNarrow != islandWide, islandNarrow)
    val nestedNarrow: String = XmlWriterConfig.Plain.render(nested, width)
    assert(nestedNarrow.contains(islandNarrow), nestedNarrow)
    assert(!nestedNarrow.contains(islandWide), nestedNarrow)
    val nestedWide: String = XmlWriterConfig.Plain.render(nested, XmlWriter.widthDefault)
    assert(nestedWide.contains(islandWide), nestedWide)
  }

  test("constructed U+0000 is rejected and is not written as a newline") {
    val error: IllegalArgumentException = intercept[IllegalArgumentException] {
      Xml.element(XmlElement.P).setText("a\u0000b")
    }
    assert(error.getMessage.contains("Xml text is not XML Char content"), error.getMessage)
  }

  test("nested pre keeps exact unindented lines") {
    val xml: Xml.Element = Xml.element(
      "div",
      Seq.empty,
      Seq(
        Xml.element("p").setText("x"),
        Xml.element(XmlElement.Pre).setText("a\nb")
      )
    )
    val dumped: String = XmlWriterConfig(preformat = Set("pre")).render(xml)
    assert(dumped.contains("<pre>a\nb</pre>"), dumped)
    assert(!dumped.contains("a\n  b"), dumped)
    assert(!dumped.contains("a\n    b"), dumped)
  }

  test("nested xml:space preserve keeps exact unindented lines") {
    val xml: Xml.Element = Xml.element(
      "div",
      Seq.empty,
      Seq(
        Xml.element("p").setText("x"),
        Xml.element("code").set(XmlAttribute.XmlSpace, "preserve").setText("a\nb")
      )
    )
    val dumped: String = render(xml)
    assert(dumped.contains("a\nb"), dumped)
    assert(!dumped.contains("a\n  b"), dumped)
  }

  test("multiline CDATA inside an indented parent keeps exact lines") {
    val xml: Xml.Element = Xml.element(
      "div",
      Seq.empty,
      Seq(
        Xml.element("p").setText("x"),
        Xml.element(XmlElement.P.qName, Seq.empty, Seq(Xml.cdata("a\nb")))
      )
    )
    val dumped: String = render(xml)
    assert(dumped.contains("<![CDATA[a\nb]]>"), dumped)
    assert(!dumped.contains("<![CDATA[a\n  b]]>"), dumped)
  }

  test("multiline comments inside an indented parent keep exact lines") {
    val xml: Xml.Element = Xml.element(
      "div",
      Seq.empty,
      Seq(
        Xml.element("p").setText("x"),
        Xml.element(XmlElement.P.qName, Seq.empty, Seq(Xml.comment("a\nb").get))
      )
    )
    val dumped: String = render(xml)
    assert(dumped.contains("<!--a\nb-->"), dumped)
    assert(!dumped.contains("<!--a\n  b-->"), dumped)
  }

  test("raw-text elements inside indented parents keep exact lines") {
    val xml: Xml.Element = Xml.element(
      "div",
      Seq.empty,
      Seq(
        Xml.element("p").setText("x"),
        Xml.element(XmlElement.Script).setText("a\nb")
      )
    )
    val dumped: String = XmlWriterConfig(rawText = Set("script")).render(xml)
    assert(dumped.contains("<script>a\nb</script>"), dumped)
    assert(!dumped.contains("a\n  b"), dumped)
  }

  test("nested pre inside pre keeps exact unindented lines") {
    val xml: Xml.Element = Xml.element(
      XmlElement.Pre.qName,
      Seq.empty,
      Seq(
        Xml.text("a\n"),
        Xml.element(XmlElement.Pre).setText("b\nc"),
        Xml.text("\nd")
      )
    )
    val dumped: String = XmlWriterConfig(preformat = Set("pre")).render(xml)
    assert(dumped == "<pre>a\n<pre>b\nc</pre>\nd</pre>\n", dumped)
  }

  test("preformat and xml:space preserve do not insert newlines between adjacent children") {
    val preConfig: XmlWriterConfig = XmlWriterConfig(preformat = Set("pre"))
    val inlinePre: Xml.Element = XmlParser.parseXmlOrThrow(
      "<pre>hello <span>world</span><!-- c --><![CDATA[x]]>!</pre>"
    )
    assert(
      preConfig.render(inlinePre) == "<pre>hello <span>world</span><!-- c --><![CDATA[x]]>!</pre>\n"
    )
    val inlinePreserve: Xml.Element = XmlParser.parseXmlOrThrow(
      "<p xml:space=\"preserve\">a  <span>b</span>  c</p>"
    )
    assert(
      render(inlinePreserve) == "<p xml:space=\"preserve\">a  <span>b</span>  c</p>\n"
    )
  }

  test("conflicting prefix or default namespace binding throws XmlError") {
    val badPrefix: Xml.Element = Xml.element(
      XmlName("el", Some(XmlNamespace("urn:new", Some("p")))),
      Seq(XmlAttribute.Xmlns("p").name -> "urn:old"),
      Seq.empty
    )
    val prefixError: XmlError = intercept[XmlError](render(badPrefix))
    assert(prefixError.getMessage.contains("Conflicting binding for prefix p"), prefixError.getMessage)

    val badAttr: Xml.Element = Xml.element(
      XmlName("el"),
      Seq(
        XmlAttribute.Xmlns("p").name -> "urn:old",
        XmlName("a", Some(XmlNamespace("urn:new", Some("p")))) -> "1"
      ),
      Seq.empty
    )
    val attrError: XmlError = intercept[XmlError](render(badAttr))
    assert(attrError.getMessage.contains("Conflicting binding for prefix p"), attrError.getMessage)

    val badDefault: Xml.Element = Xml.element(
      XmlName("el", Some(XmlNamespace("urn:new", None))),
      Seq(XmlAttribute.Xmlns.name -> ""),
      Seq.empty
    )
    val defaultError: XmlError = intercept[XmlError](render(badDefault))
    assert(defaultError.getMessage.contains("Conflicting default namespace"), defaultError.getMessage)

    val tei: String = "http://www.tei-c.org/ns/1.0"
    val conflict: Xml.Element = Xml.element(
      XmlName("p", Some(XmlNamespace(tei, Some("tei")))),
      Seq(XmlAttribute.Xmlns("tei").name -> "http://example.org/other"),
      Seq(Xml.text("a"))
    )
    val touched: Xml.Element = conflict.set("id", "x")
    assert(touched.getName.uri.contains(tei))
    val setError: XmlError = intercept[XmlError](render(touched))
    assert(setError.getMessage.contains("Conflicting binding for prefix tei"), setError.getMessage)
    val renamed: Xml.Element = conflict.rename("tei:div")
    assert(renamed.getName.uri.contains(tei))
    val renameError: XmlError = intercept[XmlError](render(renamed))
    assert(renameError.getMessage.contains("Conflicting binding for prefix tei"), renameError.getMessage)
    val removed: Xml.Element = conflict.set("id", "x").remove("id")
    assert(removed.getName.uri.contains(tei))
    val removeError: XmlError = intercept[XmlError](render(removed))
    assert(removeError.getMessage.contains("Conflicting binding for prefix tei"), removeError.getMessage)
    val replaced: Xml.Element = conflict.setAttributes(conflict.getAttributes)
    assert(replaced.getName.uri.contains(tei))
    val setAttributesError: XmlError = intercept[XmlError](render(replaced))
    assert(setAttributesError.getMessage.contains("Conflicting binding for prefix tei"), setAttributesError.getMessage)
    val droppedPrefix: Xml.Element = conflict.rename("div")
    assert(droppedPrefix.getName.prefix.isEmpty)
    assert(droppedPrefix.getName.uri.isEmpty)
    assert(render(droppedPrefix).contains("<div"))
  }

  test("carriage returns in mixed content are normalized to spaces") {
    val dumped: String = render(Xml.element("p").setText("a\r\nb\rc"))
    assert(!dumped.contains('\r'), dumped)
    assert(dumped.contains("a b c"), dumped)
  }

  test("XmlWriterConfig.copy preserves unspecified fields and overrides specified ones") {
    val derived: XmlWriterConfig = HtmlXmlWriterConfig.copy(
      unStack = HtmlXmlWriterConfig.unStack + "choice"
    )
    assert(derived.preformat == HtmlXmlWriterConfig.preformat)
    assert(derived.rawText == HtmlXmlWriterConfig.rawText)
    assert(derived.stack == HtmlXmlWriterConfig.stack)
    assert(derived.unStack == HtmlXmlWriterConfig.unStack + "choice")
    assert(derived.nest == HtmlXmlWriterConfig.nest)
    assert(derived.break == HtmlXmlWriterConfig.break)
    assert(derived.cling == HtmlXmlWriterConfig.cling)
    assert(derived.selfClose == HtmlXmlWriterConfig.selfClose)
    assert(derived.selfCloseEmpty == HtmlXmlWriterConfig.selfCloseEmpty)
    assert(derived.stick == HtmlXmlWriterConfig.stick)
    assert(derived.writeUnboundPrefixes == HtmlXmlWriterConfig.writeUnboundPrefixes)
    assert(derived.writeUnboundPrefixes)
    assert(derived.htmlNamespaceRawText == HtmlXmlWriterConfig.htmlNamespaceRawText)
    assert(derived.htmlNamespaceRawText)
    val prefixesOnly: XmlWriterConfig = XmlWriterConfig(
      rawText = Set("script"),
      writeUnboundPrefixes = true
    )
    assert(!prefixesOnly.htmlNamespaceRawText)
    val mathScript: Xml.Element = XmlParser.parseHtmlOrThrow("<math><script><mi>x</mi></script></math>")
    assert(prefixesOnly.render(mathScript).contains("<\\/mi>"))
  }

  test("the previous XmlWriterConfig constructor and copy still link") {
    val previous: XmlWriterConfig = new XmlWriterConfig(
      Set.empty,
      Set.empty,
      Set.empty,
      Set.empty,
      Set.empty,
      Set.empty,
      Set.empty,
      Set.empty,
      false,
      Set.empty
    )
    assert(!previous.writeUnboundPrefixes)
    val copied: XmlWriterConfig = HtmlXmlWriterConfig.copy(
      HtmlXmlWriterConfig.preformat,
      HtmlXmlWriterConfig.rawText,
      HtmlXmlWriterConfig.stack,
      HtmlXmlWriterConfig.unStack,
      HtmlXmlWriterConfig.nest,
      HtmlXmlWriterConfig.break,
      HtmlXmlWriterConfig.cling,
      HtmlXmlWriterConfig.selfClose,
      HtmlXmlWriterConfig.selfCloseEmpty,
      HtmlXmlWriterConfig.stick
    )
    assert(copied.writeUnboundPrefixes)
    assert(copied.htmlNamespaceRawText)
    assert(copied.stick == HtmlXmlWriterConfig.stick)
    val previousHtml: XmlWriterConfig = new XmlWriterConfig(
      Set.empty,
      Set("script"),
      Set.empty,
      Set.empty,
      Set.empty,
      Set.empty,
      Set.empty,
      Set.empty,
      false,
      Set.empty,
      true
    )
    assert(previousHtml.writeUnboundPrefixes)
    assert(!previousHtml.htmlNamespaceRawText)
  }
