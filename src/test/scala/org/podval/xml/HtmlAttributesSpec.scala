package org.podval.xml

import Xml.given
import org.podval.xml.adapters.ZioBlocksHtml
import ZioBlocksHtml.given
import org.scalatest.funsuite.AnyFunSuite
import zio.blocks.html.*

final class HtmlAttributesSpec extends AnyFunSuite:
  private def qNames(el: ZioBlocksHtml.Element): Seq[(String, String)] =
    XmlName.asPairs(el.getAttributes)

  test("className += values merge into a single class attribute for XmlWriter") {
    val el: ZioBlocksHtml.Element = span(
      className += "icon-span",
      className += "grey fa-classic fa-regular",
      className += "fa-file"
    )
    val attrs = qNames(el)
    assert(attrs.count(_._1 == "class") == 1)
    assert(attrs.find(_._1 == "class").map(_._2).contains("icon-span grey fa-classic fa-regular fa-file"))
    val rendered = HtmlXmlWriterConfig.render(el.to[Xml.Element])
    assert(rendered.contains("""class="icon-span grey fa-classic fa-regular fa-file""""))
    assert(!rendered.matches("""(?s).*class="[^"]*".*class=".*"""))
  }

  test(":= base then += appends for any attribute name") {
    val el = div(className := "base", className += "extra")
    assert(qNames(el) == Seq("class" -> "base extra"))
  }

  test("duplicate KeyValue last wins without AppendValue") {
    val el = div(className := "a", className := "b")
    assert(qNames(el) == Seq("class" -> "b"))
  }

  test("last := is the base; earlier += are still appended") {
    val el = div(className += "x", className := "b", className += "y")
    assert(qNames(el) == Seq("class" -> "b x y"))
  }

  test("merged class string matches Dom.render") {
    def classOf(html: String): String =
      """class="([^"]*)"""".r.findFirstMatchIn(html).map(_.group(1)).getOrElse("")

    def check(el: ZioBlocksHtml.Element): Unit =
      val fromGet = el.getAttributes.collectFirst { case (n, v) if n.is(XmlAttribute.CssClass) => v }.getOrElse("")
      assert(qNames(el).count(_._1 == "class") == 1, el.render)
      assert(fromGet == classOf(el.render), s"get=$fromGet render=${el.render}")
      val xmlRendered: String = HtmlXmlWriterConfig.render(el.to[Xml.Element])
      assert(fromGet == classOf(xmlRendered), s"get=$fromGet xml=$xmlRendered")

    check(span(className += "icon-span", className += "grey fa-classic fa-regular", className += "fa-file"))
    check(div(className := "base", className += "extra"))
    check(div(className := "a", className := "b"))
    check(div(className += "x", className := "b", className += "y"))
    check(div(className += "a", id := "x", className := "b"))
    check(div(className := ("a", "b"), className += "c"))
    check(div(id := "x", hidden := true, className := "a", className += "b"))
  }

  test("attributes stay in insertion order, not alphabetical") {
    val el = div(id := "x", hidden := true, className := "a")
    assert(qNames(el) == Seq(
      "id" -> "x",
      "hidden" -> "true",
      "class" -> "a"
    ))
  }

  test("round trip through ZioBlocksHtml keeps attribute insertion order") {
    val xml: Xml.Element = XmlParser.parseXmlOrThrow("""<p id="x" class="a" title="t"/>""")
    val html: ZioBlocksHtml.Element = xml.to[ZioBlocksHtml.Element]
    assert(qNames(html) == Seq("id" -> "x", "class" -> "a", "title" -> "t"))
    val round: Xml.Element = html.to[Xml.Element]
    assert(XmlName.asPairs(round.getAttributes) == Seq("id" -> "x", "class" -> "a", "title" -> "t"))
    val rendered: String = HtmlXmlWriterConfig.render(round)
    assert(rendered.indexOf("id=") < rendered.indexOf("class="), rendered)
    assert(rendered.indexOf("class=") < rendered.indexOf("title="), rendered)
  }

  test("BooleanValue false and empty MultiValue are omitted after the last :=") {
    val hiddenFalse: ZioBlocksHtml.Element = zio.blocks.html.Dom.Element.Generic(
      tag = "div",
      attributes = zio.blocks.chunk.Chunk(
        zio.blocks.html.Dom.Attribute.KeyValue("id", zio.blocks.html.Dom.AttributeValue.StringValue("x")),
        zio.blocks.html.Dom.Attribute.KeyValue("hidden", zio.blocks.html.Dom.AttributeValue.BooleanValue(false))
      ),
      children = zio.blocks.chunk.Chunk.empty
    )
    assert(qNames(hiddenFalse) == Seq("id" -> "x"))
    assert(!hiddenFalse.render.contains("hidden"))

    val emptyClass: ZioBlocksHtml.Element = zio.blocks.html.Dom.Element.Generic(
      tag = "div",
      attributes = zio.blocks.chunk.Chunk(
        zio.blocks.html.Dom.Attribute.KeyValue(
          "class",
          zio.blocks.html.Dom.AttributeValue.MultiValue(
            zio.blocks.chunk.Chunk.empty,
            zio.blocks.html.Dom.AttributeSeparator.Space
          )
        )
      ),
      children = zio.blocks.chunk.Chunk.empty
    )
    assert(qNames(emptyClass).isEmpty)
    assert(!emptyClass.render.contains("class"))

    val oneEmpty: ZioBlocksHtml.Element = zio.blocks.html.Dom.Element.Generic(
      tag = "div",
      attributes = zio.blocks.chunk.Chunk(
        zio.blocks.html.Dom.Attribute.KeyValue(
          "class",
          zio.blocks.html.Dom.AttributeValue.MultiValue(
            zio.blocks.chunk.Chunk(""),
            zio.blocks.html.Dom.AttributeSeparator.Space
          )
        )
      ),
      children = zio.blocks.chunk.Chunk.empty
    )
    assert(qNames(oneEmpty) == Seq("class" -> ""))

    val replaced: ZioBlocksHtml.Element = zio.blocks.html.Dom.Element.Generic(
      tag = "div",
      attributes = zio.blocks.chunk.Chunk(
        zio.blocks.html.Dom.Attribute.KeyValue("class", zio.blocks.html.Dom.AttributeValue.StringValue("old")),
        zio.blocks.html.Dom.Attribute.KeyValue(
          "class",
          zio.blocks.html.Dom.AttributeValue.MultiValue(
            zio.blocks.chunk.Chunk.empty,
            zio.blocks.html.Dom.AttributeSeparator.Space
          )
        )
      ),
      children = zio.blocks.chunk.Chunk.empty
    )
    assert(qNames(replaced).isEmpty)

    val appended: ZioBlocksHtml.Element = zio.blocks.html.Dom.Element.Generic(
      tag = "div",
      attributes = zio.blocks.chunk.Chunk(
        zio.blocks.html.Dom.Attribute.KeyValue(
          "class",
          zio.blocks.html.Dom.AttributeValue.MultiValue(
            zio.blocks.chunk.Chunk.empty,
            zio.blocks.html.Dom.AttributeSeparator.Space
          )
        ),
        zio.blocks.html.Dom.Attribute.AppendValue(
          "class",
          zio.blocks.html.Dom.AttributeValue.StringValue("extra"),
          zio.blocks.html.Dom.AttributeSeparator.Space
        )
      ),
      children = zio.blocks.chunk.Chunk.empty
    )
    assert(qNames(appended) == Seq("class" -> "extra"))
    assert(appended.render.contains("""class="extra""""))
  }

  test("false BooleanAttribute is omitted and true is kept") {
    val el: ZioBlocksHtml.Element = zio.blocks.html.Dom.Element.Generic(
      tag = "div",
      attributes = zio.blocks.chunk.Chunk(
        zio.blocks.html.Dom.Attribute.KeyValue("id", zio.blocks.html.Dom.AttributeValue.StringValue("x")),
        zio.blocks.html.Dom.Attribute.BooleanAttribute("hidden", false)
      ),
      children = zio.blocks.chunk.Chunk.empty
    )
    assert(qNames(el) == Seq("id" -> "x"))
    val flipped: ZioBlocksHtml.Element = zio.blocks.html.Dom.Element.Generic(
      tag = "div",
      attributes = zio.blocks.chunk.Chunk(
        zio.blocks.html.Dom.Attribute.BooleanAttribute("hidden", true),
        zio.blocks.html.Dom.Attribute.BooleanAttribute("hidden", false)
      ),
      children = zio.blocks.chunk.Chunk.empty
    )
    assert(qNames(flipped).isEmpty)
    val enabled: ZioBlocksHtml.Element = div(hidden := true)
    assert(qNames(enabled) == Seq("hidden" -> "true"))
  }

  test("mixed AppendValue separators are each preserved") {
    val el: ZioBlocksHtml.Element = zio.blocks.html.Dom.Element.Generic(
      tag = "div",
      attributes = zio.blocks.chunk.Chunk(
        zio.blocks.html.Dom.Attribute.KeyValue("data", zio.blocks.html.Dom.AttributeValue.StringValue("a")),
        zio.blocks.html.Dom.Attribute.AppendValue("data", zio.blocks.html.Dom.AttributeValue.StringValue("b"), zio.blocks.html.Dom.AttributeSeparator.Custom(",")),
        zio.blocks.html.Dom.Attribute.AppendValue("data", zio.blocks.html.Dom.AttributeValue.StringValue("c"), zio.blocks.html.Dom.AttributeSeparator.Custom(";"))
      ),
      children = zio.blocks.chunk.Chunk.empty
    )
    assert(qNames(el) == Seq("data" -> "a,b;c"))
  }
