package org.podval.xml

import org.podval.xml.dsl.{*, given}
import org.scalatest.funsuite.AnyFunSuite
import zio.blocks.html.Dom

final class XmlDslSpec extends AnyFunSuite:
  private def render(element: Xml.Element): String =
    HtmlXmlWriterConfig.render(element)

  private def qNames(element: Xml.Element): Seq[(String, String)] =
    XmlName.asPairs(element.getAttributes)

  test("Option, Seq, nested Option in Seq, and String plus element children flatten") {
    val nested: Seq[Option[Xml.Element]] = Seq(Some(span("a")), None, Some(em("b")))
    val el: Xml.Element = div(
      Option.when(true)(p("p")),
      Option.empty[String],
      nested,
      "text",
      code("c")
    )
    val children: Seq[String] = el.getChildren.map:
      case e: Xml.Element => e.getName.qName
      case XmlNode.Text(text) => text
      case XmlNode.CData(text) => text
      case XmlNode.Comment(text) => text
      case XmlNode.ProcessingInstruction(target, _) => target
    assert(children == Seq("p", "span", "em", "text", "code"))
  }

  test("later className := replaces earlier +=") {
    val el: Xml.Element = div(className += "a", className := "b")
    assert(qNames(el) == Seq("class" -> "b"))
    val dumped: String = render(el)
    assert(dumped.contains("""class="b""""), dumped)
    assert(!dumped.contains("b a"), dumped)
  }

  test("hidden := false is omitted; hidden := true is hidden=\"true\"") {
    val hiddenFalse: String = render(div(hidden := false, id := "x"))
    assert(!hiddenFalse.contains("hidden"), hiddenFalse)
    assert(hiddenFalse.contains("""id="x""""), hiddenFalse)
    val hiddenTrue: String = render(div(hidden := true))
    assert(hiddenTrue.contains("""hidden="true""""), hiddenTrue)
    val unset: String = render(div(hidden := true, hidden := false, id := "x"))
    assert(!unset.contains("hidden"), unset)
    assert(unset.contains("""id="x""""), unset)
  }

  test(":= empty string keeps the attribute; remove drops it") {
    val kept: String = render(img(attr("alt") := "", id := "x"))
    assert(kept.contains("""alt="""""), kept)
    val dropped: String = render(img(attr("alt") := "", attr("alt").remove, id := "x"))
    assert(!dropped.contains("alt="), dropped)
    assert(dropped.contains("""id="x""""), dropped)
  }

  test("attributes stay in insertion order, not alphabetical") {
    val el: Xml.Element = div(id := "x", className := "a")
    assert(qNames(el) == Seq("id" -> "x", "class" -> "a"))
    val dumped: String = render(el)
    assert(dumped.indexOf("id=") < dumped.indexOf("class="), dumped)
  }

  test("http-equiv, itemscope=\"true\", and itemtype qNames") {
    val metaEl: String = render(meta(httpEquiv := "X-UA-Compatible", contentAttr := "IE=edge"))
    assert(metaEl.contains("http-equiv"), metaEl)
    assert(metaEl.contains("""content="IE=edge""""), metaEl)
    val articleEl: String = render(
      article(itemScope := true, itemType := "http://schema.org/WebPage")
    )
    assert(articleEl.contains("""itemscope="true""""), articleEl)
    assert(articleEl.contains("itemtype"), articleEl)
    assert(articleEl.contains("http://schema.org/WebPage"), articleEl)
  }

  test(".when(true) merges into existing lang and body") {
    val el: Xml.Element = html(langAttr := "en", body("x")).when(true)(className := "wide")
    assert(qNames(el) == Seq("lang" -> "en", "class" -> "wide"))
    assert(el.childElements.map(_.getName.qName) == Seq("body"))
  }

  test(".when(false) is identity") {
    val el: Xml.Element = html(langAttr := "en", body())
    assert(el.when(false)(className := "wide") eq el)
  }

  test("inlineJs appends text; externalJs sets src; module type") {
    val inline: Xml.Element = script().inlineJs("if (a < b) {}")
    assert(inline.getChildren.flatMap(_.asText) == Seq("if (a < b) {}"))
    val twice: Xml.Element = script().inlineJs("a();").inlineJs("b();")
    assert(twice.getChildren.flatMap(_.asText) == Seq("a();", "b();"))
    val external: Xml.Element = script().externalJs("https://example.com/x.js")
    assert(qNames(external) == Seq("src" -> "https://example.com/x.js"))
    val module: Xml.Element = script(typeAttr := "module").inlineJs("x()")
    assert(qNames(module) == Seq("type" -> "module"))
    assert(module.getChildren.flatMap(_.asText) == Seq("x()"))
  }

  test("HtmlXmlWriterConfig.render: void br; raw script with < and newline") {
    assert(render(br()).contains("<br/>"))
    val dumped: String = render(script().inlineJs("if (a < b)\n{}"))
    assert(dumped.contains("if (a < b)\n{}"), dumped)
    assert(!dumped.contains("&lt;"), dumped)
  }

  test("button does not take a text-node break around one element child") {
    val dumped: String = HtmlXmlWriterConfig.render(button(span("x")), 10)
    assert(!dumped.contains(">\n<span"), dumped)
    assert(!dumped.contains("</span>\n</button>"), dumped)
  }

  test("every catalog element is a DSL function and a dsl export of that local name") {
    // Nested element objects are declared on the class `XmlElement`, not on the companion module.
    val catalog: Set[String] = classOf[XmlElement].getDeclaredClasses.flatMap { cls =>
      if !classOf[XmlElement].isAssignableFrom(cls) then None
      else
        val module = cls.getField("MODULE$").get(null).asInstanceOf[XmlElement]
        Some(module.localName)
    }.toSet
    assert(catalog.nonEmpty)
    def tagMethods(target: AnyRef, requireElementReturn: Boolean): Map[String, java.lang.reflect.Method] =
      target.getClass.getMethods.iterator
        .filter: method =>
          method.getParameterCount == 2 &&
            method.getParameterTypes.head.getName.contains("Seq") &&
            method.getParameterTypes.last.getName == classOf[XmlNs].getName &&
            (!requireElementReturn || classOf[Xml.Element].isAssignableFrom(method.getReturnType))
        .map(method => method.getName -> method)
        .toMap
    // `Xml` erases the `XmlAst.Element` result to `Object`. `dsl` exports keep `Xml.Element`.
    val functions: Map[String, java.lang.reflect.Method] =
      tagMethods(Xml, requireElementReturn = false).filter((name, _) => catalog.contains(name))
    val exports: Map[String, java.lang.reflect.Method] = tagMethods(dsl, requireElementReturn = true)
    assert(functions.keySet == catalog, s"Xml missing ${catalog.diff(functions.keySet)}")
    assert(exports.keySet == catalog, s"dsl extra ${exports.keySet.diff(catalog)} missing ${catalog.diff(exports.keySet)}")
    catalog.foreach { localName =>
      val fromXml: Xml.Element = functions(localName).invoke(Xml, Seq.empty, XmlNs.empty).asInstanceOf[Xml.Element]
      val built: Xml.Element = exports(localName).invoke(dsl, Seq.empty, XmlNs.empty).asInstanceOf[Xml.Element]
      assert(fromXml.getName.localName == localName)
      assert(built.getName.localName == localName)
      assert(built.getChildren.isEmpty)
    }
  }

  test("to[ZioBlocksHtml.Element] yields Generic") {
    import org.podval.xml.adapters.ZioBlocksHtml
    import ZioBlocksHtml.given
    val el: ZioBlocksHtml.Element = div(className := "x", "y").to[ZioBlocksHtml.Element]
    assert(el.isInstanceOf[Dom.Element.Generic])
    assert(el.getName.qName == "div")
    assert(XmlName.asPairs(el.getAttributes) == Seq("class" -> "x"))
  }

  test("element(name, mods*) builds names without a tag function") {
    val el: Xml.Element = element("urlset", xmlns := "http://www.sitemaps.org/schemas/sitemap/0.9", "x")
    assert(el.isNamed("urlset"))
    assert(el.getName.uri.contains("http://www.sitemaps.org/schemas/sitemap/0.9"))
    intercept[XmlError](el.get(XmlAttribute.Xmlns))
    assert(el.getChildren.flatMap(_.asText) == Seq("x"))
  }

  test("prefixed xmlns rebinds the element and attributes after every mod") {
    val xsi: String = "http://www.w3.org/2001/XMLSchema-instance"
    val sitemapNs: String = "http://www.sitemaps.org/schemas/sitemap/0.9"
    val location: String =
      "http://www.sitemaps.org/schemas/sitemap/0.9 http://www.sitemaps.org/schemas/sitemap/0.9/sitemap.xsd"
    val el: Xml.Element = element(
      "urlset",
      xmlns("xsi") := xsi,
      attr("xsi:schemaLocation") := location,
      xmlns := sitemapNs
    )
    assert(el.getName.uri.contains(sitemapNs))
    intercept[XmlError](el.get("xmlns:xsi"))
    assert(attrName(el, "xsi:schemaLocation").uri.contains(xsi))
    val reversed: Xml.Element = element(
      "urlset",
      attr("xsi:schemaLocation") := location,
      xmlns := sitemapNs,
      xmlns("xsi") := xsi
    )
    assert(reversed.getName.uri.contains(sitemapNs))
    intercept[XmlError](reversed.get("xmlns:xsi"))
    assert(attrName(reversed, "xsi:schemaLocation").uri.contains(xsi))
    val html: Xml.Element = div(xmlns := sitemapNs, hidden := false, id := "x")
    assert(html.getName.uri.contains(sitemapNs))
    assert(attrName(html, "id").uri.isEmpty)
    assert(qNames(html) == Seq("id" -> "x"))
  }

  test(".when updates, appends, and removes already-bound prefixed attributes") {
    val ns: String = "http://example.com/p"
    val base: Xml.Element = div(xmlns("p") := ns, attr("p:a") := "1")
    val updated: Xml.Element = base.when(true)(attr("p:a") := "2")
    assert(qNames(updated) == Seq("p:a" -> "2"))
    assert(attrName(updated, "p:a").uri.contains(ns))

    val removed: Xml.Element = base.when(true)(attr("p:a").remove)
    assert(qNames(removed).isEmpty)

    val multi: Xml.MultiAttr = new Xml.MultiAttr(XmlName.parseQName("p:a"))
    val appended: Xml.Element = base.when(true)(multi += "2")
    assert(qNames(appended) == Seq("p:a" -> "1 2"))
    assert(attrName(appended, "p:a").uri.contains(ns))

    val inherited: Xml.Element = Xml.element(
      XmlName("div"),
      Seq(XmlName("a", Some(XmlNamespace(ns, Some("p")))) -> "1"),
      Seq.empty
    )
    val inheritedUpdated: Xml.Element = inherited.when(true)(attr("p:a") := "2")
    assert(qNames(inheritedUpdated) == Seq("p:a" -> "2"))
    assert(attrName(inheritedUpdated, "p:a").uri.contains(ns))

    val whenBound: Xml.Element = div().when(true)(xmlns("p") := ns, attr("p:a") := "1")
    assert(whenBound.getName.uri.isEmpty)
    assert(attrName(whenBound, "p:a").uri.contains(ns))
  }

  test("a given XmlNs binds names created by element and tag helpers") {
    given XmlNs = XmlNs(Some("http://www.w3.org/2005/Atom"))
    val entry: Xml.Element = element("entry", element("title", "hello"))
    assert(entry.getName.uri.contains("http://www.w3.org/2005/Atom"))
    assert(entry.childElements.head.getName.uri.contains("http://www.w3.org/2005/Atom"))
    val tagged: Xml.Element = link(href := "https://example.test/")
    assert(tagged.getName.uri.contains("http://www.w3.org/2005/Atom"))
    val bare: Xml.Element = Xml.element("entry")
    assert(bare.getName.uri.isEmpty)
  }

  test("a given XmlNs binds a prefixed attribute, and xmlns := replaces that given") {
    val sitemapNs: String = "http://www.sitemaps.org/schemas/sitemap/0.9"
    val xsi: String = "http://www.w3.org/2001/XMLSchema-instance"
    given XmlNs = XmlNs(Some(sitemapNs), Map("xsi" -> xsi))
    val urlset: Xml.Element = element("urlset", attr("xsi:schemaLocation") := "schema")
    assert(urlset.getName.uri.contains(sitemapNs))
    assert(attrName(urlset, "xsi:schemaLocation").uri.contains(xsi))
    val replaced: Xml.Element = element("urlset", xmlns := "http://www.w3.org/2005/Atom")
    assert(replaced.getName.uri.contains("http://www.w3.org/2005/Atom"))
    val cleared: Xml.Element = element("urlset", xmlns := "")
    assert(cleared.getName.uri.isEmpty)
  }

  private def attrName(element: Xml.Element, qName: String): XmlName =
    element.getAttributes.collectFirst { case (name, _) if name.qName == qName => name }.get
