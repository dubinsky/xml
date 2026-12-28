package org.podval.xml

import org.scalatest.funsuite.AnyFunSuite

final class XmlNodeMembersSpec extends AnyFunSuite:
  test("getChildren, setChildren, match, and isElement need no Xml.given") {
    val span: Xml.Element = Xml.element(XmlElement.Span)
    val element: Xml.Element = Xml.element(XmlElement.P).setChildren(Seq(
      Xml.text("a"),
      Xml.cdata("b"),
      Xml.comment("c").get,
      Xml.processingInstruction("pi", "d").get,
      span
    ))
    assert(element.getChildren.flatMap(_.asText) == Seq("a"))
    assert(element.childElements == Seq(span))
    assert(element.isElement(XmlElement.P))
    assert(!element.isElement(XmlElement.Div))
    assert(element.isNamed("p"))
    assert(!element.isNamed("div"))

    val replaced: Xml.Element = element.setChildren(Seq(Xml.text("z")))
    assert(replaced.getChildren.flatMap(_.asText) == Seq("z"))
    assert(element.getChildren.flatMap(_.asText) == Seq("a"))
    assert(replaced.setText("ab").getChildren.flatMap(_.asText) == Seq("ab"))

    val kinds: Seq[String] = element.getChildren.map:
      case _: XmlNode.Element => "el"
      case _: XmlNode.Text => "text"
      case _: XmlNode.CData => "cdata"
      case _: XmlNode.Comment => "comment"
      case _: XmlNode.ProcessingInstruction => "pi"
    assert(kinds == Seq("text", "cdata", "comment", "pi", "el"))

    val rich: Xml.Element = Xml.element(XmlElement.P).setChildren(Seq(
      Xml.text("a"),
      Xml.element(XmlElement.Em).setText("b"),
      Xml.text(", c")
    ))
    assert(rich.getText == "ab, c")
    assert(Xml.text("  ").isWhitespace)
    assert(!Xml.cdata("  ").isWhitespace)
    assert(Xml.cdata("  ").isCharacters)
    assert(!Xml.text("  ").isCharacters)
    assert(Xml.text("a").asAtom.contains("a"))
    assert(Xml.cdata("b").asAtom.contains("b"))
    assert(Xml.comment("c").get.asAtom.isEmpty)
  }

  test("transform, attributes, classes, and getById need no Xml.given") {
    val element: Xml.Element = Xml.element(XmlElement.P).setChildren(Seq(
      Xml.element(XmlElement.Span).set(XmlAttribute.Id, "n1").setText("a")
    ))
    val renamed: Xml.Element = element.transform(el =>
      if el.isElement(XmlElement.P) then el.rename("div") else el
    ).addClass("x")
    assert(renamed.isNamed("div"))
    assert(renamed.hasClass("x"))
    assert(renamed.getById("n1").map(_.getText).contains("a"))
    assert(renamed.getById("missing").isEmpty)
    assert(renamed.childrenNamed("span").flatMap(_.getId) == Seq("n1"))
    assert(renamed.childNamed("span").flatMap(_.getId).contains("n1"))
  }

  test("Xml extensions delegate to XmlNode members") {
    import Xml.given

    val element: Xml.Element = Xml.element(XmlElement.P).setChildren(Seq(
      Xml.text("a"),
      Xml.element(XmlElement.Span)
    ))

    def via[E: XmlAst](element: E): (Int, String, String) =
      val kind: String = element.getChildren.head.fold(
        element = _ => "el",
        text = _ => "text",
        cdata = _ => "cdata",
        comment = _ => "comment",
        processingInstruction = (_, _) => "pi",
        unknown = "unknown"
      )
      (element.getChildren.length, kind, element.getText)

    assert(via(element) == (2, "text", "a"))
    assert(element.getName.is(XmlElement.P))
  }

  test("XmlSyntax Char production accepts tab LF CR and supplementary code points") {
    assert(XmlSyntax.isChar(0x9))
    assert(XmlSyntax.isChar(0xA))
    assert(XmlSyntax.isChar(0xD))
    assert(XmlSyntax.isChar(0x20))
    assert(XmlSyntax.isChar(0xD7FF))
    assert(XmlSyntax.isChar(0xE000))
    assert(XmlSyntax.isChar(0xFFFD))
    assert(XmlSyntax.isChar(0x10000))
    assert(XmlSyntax.isChar(0x10FFFF))
    assert(!XmlSyntax.isChar(0x0))
    assert(!XmlSyntax.isChar(0x1))
    assert(!XmlSyntax.isChar(0x8))
    assert(!XmlSyntax.isChar(0xB))
    assert(!XmlSyntax.isChar(0xC))
    assert(!XmlSyntax.isChar(0xE))
    assert(!XmlSyntax.isChar(0x1F))
    assert(!XmlSyntax.isChar(0xD800))
    assert(!XmlSyntax.isChar(0xDFFF))
    assert(!XmlSyntax.isChar(0xFFFE))
    assert(!XmlSyntax.isChar(0xFFFF))
    assert(XmlSyntax.isXmlChars(""))
    assert(XmlSyntax.isXmlChars("a\tb\nc\rd"))
    assert(XmlSyntax.isXmlChars("\uD800\uDC00"))
    assert(!XmlSyntax.isXmlChars("\u0000"))
    assert(!XmlSyntax.isXmlChars("\u0001"))
    assert(!XmlSyntax.isXmlChars("\uFFFE"))
    assert(!XmlSyntax.isXmlChars("\uFFFF"))
    assert(!XmlSyntax.isXmlChars("\uD800"))
    assert(!XmlSyntax.isXmlChars("\uDC00"))
    assert(!XmlSyntax.isXmlChars("a\uD800b"))
  }

  test("XmlSyntax PITarget accepts xml-stylesheet and rejects xml in any case") {
    assert(XmlSyntax.isPiTarget("pi"))
    assert(XmlSyntax.isPiTarget("xml-stylesheet"))
    assert(!XmlSyntax.isPiTarget(""))
    assert(!XmlSyntax.isPiTarget("a b"))
    assert(!XmlSyntax.isPiTarget("a:b"))
    assert(!XmlSyntax.isPiTarget("xml"))
    assert(!XmlSyntax.isPiTarget("XML"))
    assert(!XmlSyntax.isPiTarget("XmL"))
  }

  test("owned nodes accept legal Char content including tab LF CR and supplementary characters") {
    assert(Xml.text("a\tb\nc\rd").asText.contains("a\tb\nc\rd"))
    assert(Xml.cdata("\uD800\uDC00").asCData.contains("\uD800\uDC00"))
    assert(Xml.comment("a-b").get.asComment.contains("a-b"))
    assert(Xml.processingInstruction("xml-stylesheet", "href=\"a.css\"").get.asProcessingInstruction.contains(
      ("xml-stylesheet", "href=\"a.css\"")
    ))
    val element: Xml.Element = Xml.element(
      XmlName("e"),
      Seq(XmlName("id") -> "a", XmlAttribute.XmlId.name -> "b"),
      Seq.empty
    )
    assert(element.get("id").contains("a"))
    assert(element.get(XmlAttribute.XmlId).contains("b"))
  }

  test("updateChildren transforms an element's children") {
    val el: Xml.Element = Xml.element(
      XmlElement.Div.qName,
      Seq.empty,
      Seq(Xml.text(" "), Xml.element(XmlElement.P).setText("a"), Xml.element(XmlElement.Span).setText("b"))
    )
    val stripped: Xml.Element = el.updateChildren(_.filterNot(_.isWhitespace))
    assert(stripped.getChildren.length == 2)
    val mapped: Xml.Element = stripped.updateChildren(_.map(node => node.asElement.fold(node)(_.addClass("x"))))
    assert(mapped.childElements.forall(_.hasClass("x")))
  }

  test("owned nodes reject illegal Char content, comments, PI targets, and duplicate attributes") {
    def rejected(fragment: String)(construct: => Any): Unit =
      val error: IllegalArgumentException = intercept[IllegalArgumentException](construct)
      assert(error.getMessage.contains(fragment), error.getMessage)

    rejected("Xml text is not XML Char content")(Xml.text("a\u0000b"))
    rejected("Xml text is not XML Char content")(XmlNode.Text("\u0001"))
    rejected("Xml text is not XML Char content")(Xml.text("\uD800"))
    rejected("Xml CDATA is not XML Char content")(Xml.cdata("\uFFFF"))
    rejected("Xml comment is not XML Char content")(Xml.comment("\u0000"))
    rejected("Xml comment contains --")(Xml.comment("a--b"))
    rejected("Xml comment ends with -")(Xml.comment("a-"))
    rejected("Xml processing instruction target is not a PITarget")(Xml.processingInstruction("", "d"))
    rejected("Xml processing instruction target is not a PITarget")(Xml.processingInstruction("a b", "d"))
    rejected("Xml processing instruction target is not a PITarget")(Xml.processingInstruction("a:b", "d"))
    rejected("Xml processing instruction target is not a PITarget")(Xml.processingInstruction("xml", "d"))
    rejected("Xml processing instruction target is not a PITarget")(Xml.processingInstruction("XML", "d"))
    rejected("Xml processing instruction target is not a PITarget")(Xml.processingInstruction("XmL", "d"))
    rejected("Xml processing instruction data contains ?>")(Xml.processingInstruction("pi", "a?>b"))
    rejected("Xml processing instruction data is not XML Char content")(
      Xml.processingInstruction("pi", "\u0000")
    )
    rejected("Xml element has duplicate attributes")(
      Xml.element(XmlName("e"), Seq(XmlName("id") -> "a", XmlName("id") -> "b"), Seq.empty)
    )
    val nsP: XmlName = XmlName("a", Some(XmlNamespace("http://example.com", Some("p"))))
    val nsQ: XmlName = XmlName("a", Some(XmlNamespace("http://example.com", Some("q"))))
    rejected("Xml element has duplicate attributes")(
      Xml.element(XmlName("e"), Seq(nsP -> "1", nsQ -> "2"), Seq.empty)
    )
    rejected("Xml attribute value is not XML Char content")(
      Xml.element(XmlName("e"), Seq(XmlName("id") -> "a\u0000b"), Seq.empty)
    )
    val element: Xml.Element = Xml.element(XmlElement.P).set("id", "a")
    rejected("Xml attribute value is not XML Char content")(element.set("id", "\u0000"))
    val copied: IllegalArgumentException = intercept[IllegalArgumentException] {
      element.copy(attributes = Seq(XmlName("id") -> "a", XmlName("id") -> "b"))
    }
    assert(copied.getMessage.contains("Xml element has duplicate attributes"), copied.getMessage)
    val replaced: Xml.Element = element.set("id", "b")
    assert(replaced.getAttributes.map(_._1.qName) == Seq("id"))
    assert(replaced.get("id").contains("b"))
  }

  test("XmlSyntax handles large text and supplementary code points linearly") {
    val large: String = ("abc\uD800\uDC00def" * 20000)
    assert(XmlSyntax.isXmlChars(large))
    assert(Xml.text(large).asText.contains(large))
    assert(!XmlSyntax.isXmlChars(large + "\u0000"))
    assert(!XmlSyntax.isXmlChars(large + "\uD800"))
    assert(XmlSyntax.isName("\uD800\uDC00a"))
    assert(XmlSyntax.isNcName("\uD800\uDC00a"))
    assert(!XmlSyntax.isName("\uD800"))
  }

  test("getClasses splits on HTML ASCII whitespace and xmlId trims") {
    val withClasses: Xml.Element = Xml.element(XmlElement.Div).set(XmlAttribute.CssClass, " \tfoo\nbar\r baz ")
    assert(withClasses.getClasses == Seq("foo", "bar", "baz"))
    assert(withClasses.hasClass("bar"))
    assert(Xml.element(XmlElement.Div).set(XmlAttribute.CssClass, " \t\n ").getClasses.isEmpty)

    val wsId: Xml.Element = Xml.element(XmlElement.Div)
      .set(XmlAttribute.Id, "   ")
      .set(XmlAttribute.XmlId, "  x1  ")
    assert(wsId.xmlId.contains("x1"))
    assert(wsId.copyXmlId.getId.contains("x1"))
    assert(Xml.element(XmlElement.Div).set(XmlAttribute.Id, "  keep  ").copyXmlId.getId.contains("  keep  "))
  }

  test("removeClass, remove, and removeClasses drop matching tokens and leave non-matches untouched") {
    val bare: Xml.Element = Xml.element(XmlElement.Div)
    assert(bare.removeClass("a") eq bare)
    assert(bare.removeClasses(Set("a")) eq bare)
    assert(bare.get(XmlAttribute.CssClass).isEmpty)

    val token: CssClass = new CssClass("b")
    val el: Xml.Element = bare.set(XmlAttribute.CssClass, "a b c")
    assert(el.removeClass("missing") eq el)
    assert(el.remove(token).getClasses == Seq("a", "c"))
    assert(el.removeClasses(Set("a", "c")).getClasses == Seq("b"))
    assert(el.removeClasses(Set("x", "y")) eq el)
  }

  test("isElement(elem, cssClass) matches both element name and class") {
    val cls: CssClass = new CssClass("section")
    val divWith: Xml.Element = Xml.element(XmlElement.Div).add(cls)
    val divWithout: Xml.Element = Xml.element(XmlElement.Div)
    val spanWith: Xml.Element = Xml.element(XmlElement.Span).add(cls)
    assert(divWith.isElement(XmlElement.Div, cls))
    assert(!divWithout.isElement(XmlElement.Div, cls))
    assert(!spanWith.isElement(XmlElement.Div, cls))
  }
