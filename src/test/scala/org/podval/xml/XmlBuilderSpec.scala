package org.podval.xml

import org.scalatest.funsuite.AnyFunSuite

final class XmlBuilderSpec extends AnyFunSuite:
  private def parse(build: XmlBuilder => Unit): Xml.Element =
    val builder: XmlBuilder = XmlBuilder()
    builder.startElement(Xml.element(XmlElement.P))
    build(builder)
    builder.endElement()
    builder.result

  test("consecutive text chunks merge") {
    val xml: Xml.Element = parse: b =>
      b.text("a")
      b.text("b")
    assert(xml.getChildren.flatMap(_.asText) == Seq("ab"))
    assert(xml.getChildren.flatMap(_.asCData).isEmpty)
  }

  test("thousands of small text chunks merge into one node") {
    val chunks: Int = 5000
    val xml: Xml.Element = parse: b =>
      (1 to chunks).foreach(_ => b.text("x"))
    assert(xml.getChildren.size == 1)
    assert(xml.getChildren.flatMap(_.asText) == Seq("x" * chunks))
  }

  test("startElement(element) trailing text merges with later chunks") {
    val copied: Xml.Element = Xml.element("p", Seq.empty, Seq(Xml.text("a")))
    val builder: XmlBuilder = XmlBuilder()
    builder.startElement(copied)
    builder.text("b")
    builder.endElement()
    val xml: Xml.Element = builder.result
    assert(xml.getChildren.size == 1)
    assert(xml.getChildren.flatMap(_.asText) == Seq("ab"))
  }

  test("text and CDATA stay distinct") {
    val xml: Xml.Element = parse: b =>
      b.text("a")
      b.cdata("b")
      b.text("c")
    assert(xml.getChildren.flatMap(_.asText) == Seq("a", "c"))
    assert(xml.getChildren.flatMap(_.asCData) == Seq("b"))
  }

  test("adjacent CDATA sections stay distinct") {
    val xml: Xml.Element = parse: b =>
      b.cdata("a")
      b.cdata("b")
    assert(xml.getChildren.flatMap(_.asCData) == Seq("a", "b"))
  }

  test("text on both sides of a comment stays distinct") {
    val xml: Xml.Element = parse: b =>
      b.text("a")
      b.comment("c")
      b.text("b")
    assert(xml.getChildren.flatMap(_.asText) == Seq("a", "b"))
    assert(xml.getChildren.flatMap(_.asComment) == Seq("c"))
  }

  test("prolog and epilogue character data are ignored") {
    val builder: XmlBuilder = XmlBuilder()
    builder.text("before")
    builder.startElement(Xml.element(XmlElement.P))
    builder.text("inside")
    builder.endElement()
    builder.text("after")
    val xml: Xml.Element = builder.result
    assert(xml.getChildren.flatMap(_.asText) == Seq("inside"))
  }

  test("empty text is dropped and empty CDATA is kept") {
    val xml: Xml.Element = parse: b =>
      b.text("")
      b.cdata("")
      b.text("a")
    assert(xml.getChildren.flatMap(_.asText) == Seq("a"))
    assert(xml.getChildren.flatMap(_.asCData) == Seq(""))
  }

  test("comments before and after the root go on the document") {
    val builder: XmlBuilder = XmlBuilder()
    builder.comment("before")
    builder.startElement(Xml.element(XmlElement.P))
    builder.comment("inside")
    builder.endElement()
    builder.comment("after")
    val doc: XmlDocument[Xml.Element] = builder.document
    assert(doc.prolog == Seq(XmlNode.Comment("before")))
    assert(doc.epilogue == Seq(XmlNode.Comment("after")))
    assert(doc.root.getChildren.flatMap(_.asComment) == Seq("inside"))
  }

  test("nested elements are built from the child buffer") {
    val builder: XmlBuilder = XmlBuilder()
    builder.startElement(Xml.element("outer"))
    builder.startElement(Xml.element("inner"))
    builder.text("a")
    builder.endElement()
    builder.endElement()
    val xml: Xml.Element = builder.result
    assert(xml.isNamed("outer"))
    assert(xml.childElements.map(_.getName.qName) == Seq("inner"))
    assert(xml.childElements.head.getChildren.flatMap(_.asText) == Seq("a"))
  }

  test("result requires a document element") {
    val error: XmlError = intercept[XmlError](XmlBuilder().result)
    assert(error.getMessage == "XmlBuilder has no document element")
  }

  test("endElement with no open element") {
    val error: XmlError = intercept[XmlError](XmlBuilder().endElement())
    assert(error.getMessage == "XmlBuilder.endElement with no open element")
  }

  test("builder rejects illegal Char content, comments, PI targets, and duplicate attributes") {
    def rejected(fragment: String)(construct: => Any): Unit =
      val error: IllegalArgumentException = intercept[IllegalArgumentException](construct)
      assert(error.getMessage.contains(fragment), error.getMessage)

    rejected("Xml text is not XML Char content") {
      parse: b =>
        b.text("a\u0000b")
    }
    rejected("Xml CDATA is not XML Char content") {
      parse: b =>
        b.cdata("\u0001")
    }
    rejected("Xml comment contains --") {
      parse: b =>
        b.comment("a--b")
    }
    rejected("Xml processing instruction target is not a PITarget") {
      parse: b =>
        b.processingInstruction("xml", "d")
    }
    rejected("Xml element has duplicate attributes") {
      val builder: XmlBuilder = XmlBuilder()
      builder.startElement(XmlName("p"), Seq(XmlName("id") -> "a", XmlName("id") -> "b"))
      builder.endElement()
    }
    val kept: Xml.Element = parse: b =>
      b.text("a\tb\nc")
      b.cdata("\uD800\uDC00")
      b.comment("ok")
      b.processingInstruction("xml-stylesheet", "href=\"a.css\"")
    assert(kept.getChildren.flatMap(_.asText).mkString.contains("a\tb\nc"))
    assert(kept.getChildren.flatMap(_.asCData) == Seq("\uD800\uDC00"))
    assert(kept.getChildren.flatMap(_.asComment) == Seq("ok"))
    assert(kept.getChildren.flatMap(_.asProcessingInstruction) == Seq(("xml-stylesheet", "href=\"a.css\"")))
  }

