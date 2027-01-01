package org.podval.xml

import Xml.given
import org.podval.xml.adapters.ScalaXml
import ScalaXml.given
import org.scalatest.funsuite.AnyFunSuite
import zio.blocks.schema.{DynamicValue, Modifier, Schema}
import zio.blocks.typeid.TypeId
import scala.collection.immutable.ArraySeq

final class XmlCodecSpec extends AnyFunSuite:
  private def parse(xml: String): Xml.Element = XmlParser.parseXmlOrThrow(xml)

  test("leaf record keeps attributes") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val language: Language = codec.decode(parse("""<Language ident="ru"/>""")).toOption.get
    assert(language.ident == "ru")
    val encoded: Xml.Element = codec.encode(language)
    assert(encoded.get("ident").contains("ru"))
    assert(encoded.childElements.isEmpty)
  }

  test("unwrapped sibling sequences") {
    val codec: XmlCodec[LangUsage] = XmlCodec.derived(using LangUsage.schema)
    val xml: String = """<LangUsage><language ident="ru"/><language ident="he"/></LangUsage>"""
    val decoded: LangUsage = codec.decode(parse(xml)).toOption.get
    assert(decoded.languages.map(_.ident) == Seq("ru", "he"))
    val encoded: Xml.Element = codec.encode(decoded)
    assert(encoded.childElements.map(_.getName.qName) == Seq("language", "language"))
    assert(encoded.childElements.flatMap(_.get("ident")) == Seq("ru", "he"))
  }

  test("text plus attributes on the same element") {
    val codec: XmlCodec[EntityName] = XmlCodec.derived(using EntityName.schema)
    val decoded: EntityName = codec.decode(parse("""<EntityName id="n1">Moses</EntityName>""")).toOption.get
    assert(decoded.id.contains("n1"))
    assert(decoded.ref.isEmpty)
    assert(decoded.name == "Moses")
    val encoded: Xml.Element = codec.encode(decoded)
    assert(encoded.get(XmlAttribute.Id).contains("n1"))
    assert(encoded.getText.trim == "Moses")
  }

  test("boolean decodes true/false/yes/no/1/0 and encodes true/false") {
    val codec: XmlCodec[Flag] = XmlCodec.derived(using Flag.schema)
    assert(codec.decode(parse("""<Flag on="yes"/>""")).toOption.get.on)
    assert(codec.decode(parse("""<Flag on="1"/>""")).toOption.get.on)
    assert(!codec.decode(parse("""<Flag on="no"/>""")).toOption.get.on)
    assert(!codec.decode(parse("""<Flag on="0"/>""")).toOption.get.on)
    val encodedTrue: Xml.Element = codec.encode(Flag(true))
    val encodedFalse: Xml.Element = codec.encode(Flag(false))
    assert(encodedTrue.get("on").contains("true"))
    assert(encodedFalse.get("on").contains("false"))
  }

  test("codec encode rejects U+0000 in an attribute") {
    val codec: XmlCodec[Box] = XmlCodec.derived(using Box.schema)
    val error: IllegalArgumentException = intercept[IllegalArgumentException] {
      codec.encode(Box("a\u0000b"))
    }
    assert(error.getMessage.contains("Xml attribute value is not XML Char content"), error.getMessage)
  }

  test("invalid int attribute wraps NumberFormatException") {
    val codec: XmlCodec[Count] = XmlCodec.derived(using Count.schema)
    val err: XmlError = codec.decode(parse("""<Count n="x"/>""")).swap.toOption.get
    assert(err.getMessage.contains("Invalid"))
    assert(err.getCause != null)
  }

  test("typed primitive decode trims text and attributes; String attributes stay raw") {
    val count: XmlCodec[Count] = XmlCodec.derived(using Count.schema)
    assert(count.decode(parse("""<Count n=" 1 "/>""")).toOption.get.n == 1)
    val textCount: XmlCodec[TextCount] = XmlCodec.derived(using TextCount.schema)
    assert(textCount.decode(parse("<TextCount> 1 </TextCount>")).toOption.get.n == 1)
    val box: XmlCodec[Box] = XmlCodec.derived(using Box.schema)
    assert(box.decode(parse("""<Box n=" 1 "/>""")).toOption.get.n == " 1 ")
  }

  test("unparsed children are an error") {
    val codec: XmlCodec[Box] = XmlCodec.derived(using Box.schema)
    val result: Either[XmlError, Box] = codec.decode(parse("""<Box n="1"><extra/></Box>"""))
    assert(result.isLeft)
    val message: String = result.swap.toOption.get.getMessage
    assert(message.contains("Unparsed elements"))
    assert(message.startsWith("""Box n="1": Unparsed elements: extra"""), message)
  }

  test("unparsed attributes are an error") {
    val codec: XmlCodec[Box] = XmlCodec.derived(using Box.schema)
    val result: Either[XmlError, Box] = codec.decode(parse("""<Box n="1" role="x"/>"""))
    assert(result.isLeft)
    val message: String = result.swap.toOption.get.getMessage
    assert(message.contains("Unparsed attributes"))
    assert(message.startsWith("""Box n="1": Unparsed attributes: role"""), message)
  }

  test("unparsed character content is an error") {
    val codec: XmlCodec[Box] = XmlCodec.derived(using Box.schema)
    val result: Either[XmlError, Box] = codec.decode(parse("""<Box n="1"> leftover</Box>"""))
    assert(result.isLeft)
    val message: String = result.swap.toOption.get.getMessage
    assert(message.startsWith("""Box n="1": Unparsed character content"""), message)
  }

  test("unparsed namespaced leftover elements keep the prefix") {
    val codec: XmlCodec[Box] = XmlCodec.derived(using Box.schema)
    val result: Either[XmlError, Box] = codec.decode(parse(
      """<Box n="1"><ex:extra xmlns:ex="http://example.com/ns"/></Box>"""
    ))
    assert(result.isLeft)
    val message: String = result.swap.toOption.get.getMessage
    assert(message.startsWith("""Box n="1": Unparsed elements: ex:extra"""), message)
  }

  test("sibling record field errors name the failing element") {
    val codec: XmlCodec[CountBag] = XmlCodec.derived(using CountBag.schema)
    val result: Either[XmlError, CountBag] =
      codec.decode(parse("""<CountBag><count n="1"/><count n="x"/></CountBag>"""))
    assert(result.isLeft)
    val message: String = result.swap.toOption.get.getMessage
    assert(message.contains("""count n="x""""), message)
    assert(message.contains(": n:"), message)
    assert(!message.contains("""count n="1""""), message)
  }

  test("identity Xml.Element round-trips mixed content; child tag is the field name") {
    val codec: XmlCodec[Text] = XmlCodec.derived(using Text.schema)
    val xml: String = """<Text lang="ru"><body><!--n--><p>a<hi>b</hi></p></body></Text>"""
    val decoded: Text = codec.decode(parse(xml)).toOption.get
    assert(decoded.lang.contains("ru"))
    assert(decoded.body.isElement(XmlElement.Body))
    assert(decoded.body.getChildren.exists(_.asComment.contains("n")))
    val encoded: Xml.Element = codec.encode(decoded)
    assert(encoded.get(XmlAttribute.Lang).contains("ru"))
    assert(encoded.childElements.map(_.getName.qName) == Seq("body"))
    assert(encoded.childElements.head.getChildren.exists(_.asComment.contains("n")))
    val scalaEl: ScalaXml.Element = codec.encode(decoded).to[ScalaXml.Element]
    assert(scalaEl.getName.qName == "text")
    assert(codec.decode(ScalaXml.converted[Xml.Element](scalaEl)).toOption.get.body.childElements.map(_.getName.qName) == Seq("p"))
  }

  test("IgnoreUnknown skips leftover attributes, elements, and text") {
    val codec: XmlCodec[OpenDoc] = XmlCodec.derived(using OpenDoc.schema)
    val xml: String =
      """<OpenDoc n="1" extra="x"><title>Go</title><noise>z</noise> leftover <xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="a.xml"/></OpenDoc>"""
    val decoded: OpenDoc = codec.decode(parse(xml)).toOption.get
    assert(decoded.n == "1")
    assert(decoded.title.exists(_.getText.contains("Go")))
    assert(decoded.hrefs == Seq("a.xml"))
  }

  test("Include gathers nested xi:include hrefs") {
    val codec: XmlCodec[OpenDoc] = XmlCodec.derived(using OpenDoc.schema)
    val xml: String =
      """<OpenDoc n="1"><by><xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="nested.xml"/></by></OpenDoc>"""
    val decoded: OpenDoc = codec.decode(parse(xml)).toOption.get
    assert(decoded.hrefs == Seq("nested.xml"))
  }

  test("nested tagged codec is used without TypeId.instance") {
    assert(TaggedItem.codec.caseNames == Seq("person", "place"))
    val xml: String = """<TaggedIndex><person n="a"/><place n="b"/></TaggedIndex>"""
    val result: Either[XmlError, TaggedIndex] = TaggedIndex.codec.decode(parse(xml))
    assert(result.isRight, result.swap.toOption.map(_.getMessage).getOrElse(""))
    val decoded: TaggedIndex = result.toOption.get
    assert(decoded.items.map(_.n) == Seq("a", "b"))
    assert(decoded.items.map(_.kind) == Seq(TaggedKind.person, TaggedKind.place))
    val encoded: Xml.Element = TaggedIndex.codec.encode(decoded)
    assert(encoded.childElements.map(_.getName.qName) == Seq("person", "place"))
    val plain: Xml.Element = PlainIndex.codec.encode(PlainIndex(Seq(TaggedItem(TaggedKind.person, "a"))))
    assert(plain.childElements.map(_.getName.qName) == Seq("taggedItem"))
  }

  test("Schema[Xml.Element] does not carry the tree") {
    val failed: XmlError = intercept[XmlError] {
      summon[Schema[Xml.Element]].toDynamicValue(Xml.element("p"))
    }
    assert(failed.getMessage.contains("use XmlCodec"))
  }

  test("identity sequence fields collect mixed sibling tags") {
    val codec: XmlCodec[DayDoc] = XmlCodec.derived(using DayDoc.schema)
    val xml: String =
      """<DayDoc n="x"><torah id="t"/><haftarah id="h1"/><maftir id="m"/><haftarah id="h2"/></DayDoc>"""
    val decoded: DayDoc = codec.decode(parse(xml)).toOption.get
    assert(decoded.n == "x")
    assert(decoded.torah.flatMap(_.getId) == Seq("t"))
    assert(decoded.maftir.flatMap(_.getId) == Seq("m"))
    assert(decoded.haftarah.flatMap(_.getId) == Seq("h1", "h2"))
  }

  test("class element config names a nested record without passing its codec") {
    val encoded: Xml.Element = InlinedBook.codec.encode(InlinedBook(Seq(InlinedChapter(2), InlinedChapter(3))))
    assert(encoded.childElements.map(_.getName.qName) == Seq("chapter", "chapter"))
    assert(encoded.childElements.flatMap(_.get("n")) == Seq("2", "3"))
    val decoded: InlinedBook = InlinedBook.codec.decode(parse(
      """<InlinedBook><chapter n="2"/><chapter n="3"/></InlinedBook>"""
    )).toOption.get
    assert(decoded == InlinedBook(Seq(InlinedChapter(2), InlinedChapter(3))))
  }

  test("derived(element) names that derivation and wins over the class annotation") {
    assert(RenamedRoot.codec.encode(RenamedRoot(1)).getName.qName == "root")
    assert(RenamedRoot.codec.decode(parse("""<root n="1"/>""")).toOption.get == RenamedRoot(1))
  }

  test("sealed trait sequence uses case element names") {
    val codec: XmlCodec[Lesson] = XmlCodec.derived(using Lesson.schema)
    val xml: String = """<Lesson><positive n="1"/><negative n="2"/></Lesson>"""
    val decoded: Lesson = codec.decode(parse(xml)).toOption.get
    assert(decoded.parts == Seq(Positive(1), Negative(2)))
    val encoded: Xml.Element = codec.encode(decoded)
    assert(encoded.childElements.map(_.getName.qName) == Seq("positive", "negative"))
  }

  test("encode converts to Scala XML") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val zioEl: Xml.Element = codec.encode(Language("he"))
    val scalaEl: ScalaXml.Element = zioEl.to[ScalaXml.Element]
    assert(zioEl.get("ident").contains("he"))
    val round: Xml.Element = ScalaXml.converted[Xml.Element](scalaEl)
    assert(round.get("ident").contains("he"))
    assert(codec.decode(zioEl).toOption.get == Language("he"))
    assert(codec.decode(round).toOption.get == Language("he"))
  }

  test("unprefixed attribute does not consume xml:id or xml:lang") {
    val strict: XmlCodec[PlainAttrs] = XmlCodec.derived(using PlainAttrs.schema)
    val raw: String = """<PlainAttrs xml:id="xml" id="plain" xml:lang="he" lang="en"/>"""
    val rejected: Either[XmlError, PlainAttrs] = strict.decode(parse(raw))
    assert(rejected.isLeft)
    val message: String = rejected.swap.toOption.get.getMessage
    assert(message.contains("Unparsed attributes"))
    assert(message.contains("xml:id"))
    assert(message.contains("xml:lang"))

    val open: XmlCodec[OpenAttrs] = XmlCodec.derived(using OpenAttrs.schema)
    val kept: OpenAttrs = open.decode(parse(
      """<OpenAttrs xml:id="xml" id="plain" xml:lang="he" lang="en"/>"""
    )).toOption.get
    assert(kept.id == "plain")
    assert(kept.lang == "en")

    val linked: XmlCodec[XlinkHref] = XmlCodec.derived(using XlinkHref.schema)
    val href: XlinkHref = linked.decode(parse(
      """<XlinkHref xmlns:xlink="http://www.w3.org/1999/xlink" xlink:href="a.xml"/>"""
    )).toOption.get
    assert(href.href == "a.xml")
  }

  test("encode xlink:href declares xmlns:xlink and round-trips") {
    val codec: XmlCodec[XlinkHref] = XmlCodec.derived(using XlinkHref.schema)
    val encoded: Xml.Element = codec.encode(XlinkHref("a.xml"))
    val dumped: String = XmlWriterConfig.Plain.render(encoded)
    assert(dumped.contains("""xmlns:xlink="http://www.w3.org/1999/xlink""""), dumped)
    val parsed: Xml.Element = parse(dumped)
    intercept[XmlError](parsed.get(XmlAttribute.Xmlns("xlink")))
    val hrefName: XmlName = parsed.getAttributes.collectFirst:
      case (name, _) if name.qName == "xlink:href" => name
    .get
    assert(hrefName.uri.contains(XmlNamespace.xlink.uri))
    assert(codec.decode(parsed).toOption.get.href == "a.xml")
  }

  test("parse decode re-encode preserves xmlns:xlink") {
    val codec: XmlCodec[XlinkHref] = XmlCodec.derived(using XlinkHref.schema)
    val decoded: XlinkHref = codec.decode(parse(
      """<XlinkHref xmlns:xlink="http://www.w3.org/1999/xlink" xlink:href="a.xml"/>"""
    )).toOption.get
    val dumped: String = XmlWriterConfig.Plain.render(codec.encode(decoded))
    assert(dumped.contains("""xmlns:xlink="http://www.w3.org/1999/xlink""""), dumped)
    assert(codec.decode(parse(dumped)).toOption.get.href == "a.xml")
  }

  test("encode xi: attribute declares xmlns:xi and round-trips") {
    val codec: XmlCodec[XiHref] = XmlCodec.derived(using XiHref.schema)
    val encoded: Xml.Element = codec.encode(XiHref("a.xml"))
    val dumped: String = XmlWriterConfig.Plain.render(encoded)
    assert(dumped.contains("""xmlns:xi="http://www.w3.org/2001/XInclude""""), dumped)
    val parsed: Xml.Element = parse(dumped)
    val hrefName: XmlName = parsed.getAttributes.collectFirst:
      case (name, _) if name.qName == "xi:href" => name
    .get
    assert(hrefName.uri.contains(XmlNamespace.xinclude.uri))
    assert(codec.decode(parsed).toOption.get.href == "a.xml")
  }

  test("parse decode re-encode preserves xmlns:xi") {
    val codec: XmlCodec[XiHref] = XmlCodec.derived(using XiHref.schema)
    val decoded: XiHref = codec.decode(parse(
      """<XiHref xmlns:xi="http://www.w3.org/2001/XInclude" xi:href="a.xml"/>"""
    )).toOption.get
    val dumped: String = XmlWriterConfig.Plain.render(codec.encode(decoded))
    assert(dumped.contains("""xmlns:xi="http://www.w3.org/2001/XInclude""""), dumped)
    assert(codec.decode(parse(dumped)).toOption.get.href == "a.xml")
  }

  test("Include strips nested xi:include from a typed child") {
    val codec: XmlCodec[IncludeDoc] = XmlCodec.derived(using IncludeDoc.schema)
    val xml: String =
      """<IncludeDoc><includeChild n="1"><xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="nested.xml"/></includeChild></IncludeDoc>"""
    val decoded: IncludeDoc = codec.decode(parse(xml)).toOption.get
    assert(decoded.includeChild.n == "1")
    assert(decoded.hrefs == Seq("nested.xml"))
  }

  test("Include strips a grandchild xi:include") {
    val codec: XmlCodec[IncludeDoc] = XmlCodec.derived(using IncludeDoc.schema)
    val xml: String =
      """<IncludeDoc><includeChild n="1"><includeGrandchild n="2"><xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="grand.xml"/></includeGrandchild></includeChild></IncludeDoc>"""
    val decoded: IncludeDoc = codec.decode(parse(xml)).toOption.get
    assert(decoded.includeChild.includeGrandchild.exists(_.n == "2"))
    assert(decoded.hrefs == Seq("grand.xml"))
  }

  test("Include with an Xml.Element child collects hrefs once") {
    val codec: XmlCodec[IncludeBody] = XmlCodec.derived(using IncludeBody.schema)
    val xml: String =
      """<IncludeBody><body><xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="a.xml"/></body></IncludeBody>"""
    val decoded: IncludeBody = codec.decode(parse(xml)).toOption.get
    assert(decoded.hrefs == Seq("a.xml"))
    assert(decoded.body.childElements.isEmpty)
    val encoded: Xml.Element = codec.encode(decoded)
    val includes: Seq[Xml.Element] = encoded.elements(_.isInclude, stopAtCode = false)
    assert(includes.length == 1)
    assert(includes.head.get(XmlAttribute.Href).contains("a.xml"))
  }

  test("direct and nested xi:include keep document order in hrefs") {
    val codec: XmlCodec[IncludeDoc] = XmlCodec.derived(using IncludeDoc.schema)
    val xml: String =
      """<IncludeDoc>
        |  <xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="direct.xml"/>
        |  <includeChild n="1"><xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="nested.xml"/></includeChild>
        |</IncludeDoc>""".stripMargin
    val decoded: IncludeDoc = codec.decode(parse(xml)).toOption.get
    assert(decoded.hrefs == Seq("direct.xml", "nested.xml"))
  }

  test("prefixed attribute names") {
    val codec: XmlCodec[Named] = XmlCodec.derived(using Named.schema)
    val decoded: Named = codec.decode(parse("""<Named xml:id="x">Ada</Named>""")).toOption.get
    assert(decoded.id.contains("x"))
    assert(decoded.name == "Ada")
    val encoded: Xml.Element = codec.encode(decoded)
    assert(encoded.get(XmlAttribute.XmlId).contains("x"))
    assert(encoded.attributes.find(_._1.qName == "xml:id").get._1.uri.contains(XmlNamespace.xml.uri))
  }

  test("leftover xmlns is not an error") {
    val codec: XmlCodec[Box] = XmlCodec.derived(using Box.schema)
    val decoded: Box = codec.decode(parse("""<Box xmlns:ex="http://example.com/ns" n="1"/>""")).toOption.get
    assert(decoded.n == "1")
  }

  test("namespace modifiers encode xmlns and a prefixed name") {
    val codec: XmlCodec[NsBox] = XmlCodec.derived(using NsBox.schema)
    val encoded: Xml.Element = codec.encode(NsBox("1"))
    assert(encoded.getName.qName == "ex:nsBox")
    assert(encoded.name.localName == "nsBox")
    assert(encoded.name.prefix.contains("ex"))
    assert(encoded.name.uri.contains("http://example.com/ns"))
    intercept[XmlError](encoded.get(XmlAttribute.Xmlns("ex")))
    assert(XmlWriterConfig.Plain.render(encoded).contains("""xmlns:ex="http://example.com/ns""""))
    assert(encoded.get("n").contains("1"))
    val decoded: NsBox = codec.decode(parse("""<ex:nsBox xmlns:ex="http://example.com/ns" n="1"/>""")).toOption.get
    assert(decoded.n == "1")
    val scalaEl: ScalaXml.Element = codec.encode(NsBox("1")).to[ScalaXml.Element]
    assert(scalaEl.getName.qName == "ex:nsBox")
    assert(scalaEl.scope.getURI("ex") == "http://example.com/ns")
  }

  test("optional child is absent when missing") {
    val codec: XmlCodec[Book] = XmlCodec.derived(using Book.schema)
    assert(codec.decode(parse("<book/>")).toOption.get.title.isEmpty)
    val withTitle: Book = codec.decode(parse("<book><title>Go</title></book>")).toOption.get
    assert(withTitle.title.map(_.value).contains("Go"))
  }

  test("decodeOrThrow returns the decoded value") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    assert(codec.decodeOrThrow(parse("""<Language ident="ru"/>""")) == Language("ru"))
  }

  test("decodeOrThrow throws the decode XmlError") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val element: Xml.Element = parse("<Language/>")
    val expected: String = codec.decode(element).swap.toOption.get.getMessage
    val thrown: XmlError = intercept[XmlError](codec.decodeOrThrow(element))
    assert(thrown.getMessage == expected, thrown.getMessage)
  }

  test("decodeCatalog reads wrapper children") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val xml: String = """<Languages>
      |  <Language ident="ru"/>
      |  <Language ident="he"/>
      |</Languages>""".stripMargin
    val decoded: Seq[Language] = codec.decodeCatalog(parse(xml), "Languages").toOption.get
    assert(decoded.map(_.ident) == Seq("ru", "he"))
  }

  test("decodeCatalogOrThrow returns wrapper children") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val xml: String = """<Languages>
      |  <Language ident="ru"/>
      |  <Language ident="he"/>
      |</Languages>""".stripMargin
    assert(codec.decodeCatalogOrThrow(parse(xml), "Languages").map(_.ident) == Seq("ru", "he"))
  }

  test("decodeCatalog rejects the wrong wrapper name") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val result: Either[XmlError, Seq[Language]] =
      codec.decodeCatalog(parse("""<No><Language ident="ru"/></No>"""), "Languages")
    assert(result.isLeft)
    assert(result.swap.toOption.get.getMessage.contains("Expected catalog 'Languages'"))
  }

  test("decodeCatalogOrThrow throws on the wrong wrapper name") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val root: Xml.Element = parse("""<No><Language ident="ru"/></No>""")
    val expected: String = codec.decodeCatalog(root, "Languages").swap.toOption.get.getMessage
    val thrown: XmlError = intercept[XmlError](codec.decodeCatalogOrThrow(root, "Languages"))
    assert(thrown.getMessage == expected, thrown.getMessage)
    assert(thrown.getMessage.contains("Expected catalog 'Languages'"))
  }

  test("decodeCatalog fails on a child that does not decode") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val result: Either[XmlError, Seq[Language]] =
      codec.decodeCatalog(parse("""<Languages><Language ident="ru"/><extra/></Languages>"""), "Languages")
    assert(result.isLeft)
  }

  test("className strips a trailing $") {
    assert(XmlParser.className(classOf[XmlCodecSpec]) == "XmlCodecSpec")
    assert(XmlParser.className(XmlParser.getClass) == "XmlParser")
    assert(XmlParser.className(classOf[Dummy$Name]) == "Dummy$Name")
  }

  test("classpath catalog decodes children of the wrapper") {
    val codec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val root: Xml.Element =
      XmlParser.parseResourceOrThrow(classOf[XmlCodecSpec], "languages.xml")
    val decoded: Seq[Language] = codec.decodeCatalog(root, "Languages").toOption.get
    assert(decoded.map(_.ident) == Seq("ru", "he"))
  }

  test("nested recursive children round-trip") {
    val codec: XmlCodec[Node] = Node.codec
    val xml: String = """<node n="root"><node n="a"/><node n="b"><node n="c"/></node></node>"""
    val decoded: Node = codec.decode(parse(xml)).toOption.get
    assert(decoded == Node("root", Seq(Node("a"), Node("b", Seq(Node("c"))))))
    val encoded: Xml.Element = codec.encode(decoded)
    assert(codec.decode(encoded).toOption.get == decoded)
  }

  test("unannotated primitives are attributes; element, identity, and sequence stay children") {
    val value: AttrDefault = AttrDefault(
      label = "t",
      count = Some(3),
      comment = Some("c"),
      note = Some(Xml.element("p")),
      tags = Seq("a", "b")
    )
    val encoded: Xml.Element = XmlCodec.derived(using AttrDefault.schema).encode(value)
    assert(encoded.get("label").contains("t"))
    assert(encoded.get("count").contains("3"))
    assert(encoded.get("comment").isEmpty)
    assert(encoded.get("note").isEmpty)
    assert(encoded.get("tags").isEmpty)
    val children: Seq[Xml.Element] = encoded.childElements
    assert(children.map(_.getName.qName) == Seq("comment", "note", "tags", "tags"))
    assert(children.head.getText.trim == "c")
    assert(children.drop(2).map(_.getText.trim) == Seq("a", "b"))

    val missing: Either[XmlError, RequiredLabel] =
      XmlCodec.derived(using RequiredLabel.schema).decode(parse("<RequiredLabel/>"))
    val message: String = missing.swap.toOption.get.getMessage
    assert(message.contains("label"))
    assert(message.contains("Missing required attribute"))

    val renamed: Xml.Element = XmlCodec.derived(using RenamedLabel.schema).encode(RenamedLabel("t"))
    assert(renamed.get("n").contains("t"))
    assert(renamed.get("label").isEmpty)
    assert(renamed.childElements.isEmpty)

    val explicit: Xml.Element =
      XmlCodec.derived(using ExplicitQName.schema).encode(ExplicitQName("collection"))
    assert(explicit.get("pageType").contains("collection"))
    assert(explicit.get("renamed").isEmpty)
    assert(explicit.get("pageTypeName").isEmpty)
  }

  test("transient is not read or written; encodeTransient is read and not written") {
    val codec: XmlCodec[TransientRow] = XmlCodec.derived(using TransientRow.schema)
    val decoded: TransientRow = codec.decode(parse("""<TransientRow n="1" note="x"/>""")).toOption.get
    assert(decoded.n == 1)
    assert(!decoded.isCollection)
    assert(decoded.note.contains("x"))
    val encoded: Xml.Element = codec.encode(decoded.copy(isCollection = true, note = Some("kept")))
    assert(encoded.get("n").contains("1"))
    assert(encoded.get("isCollection").isEmpty)
    assert(encoded.get("note").isEmpty)
    assert(encoded.childElements.isEmpty)

    val stray: Either[XmlError, TransientRow] =
      codec.decode(parse("""<TransientRow n="1" isCollection="true"/>"""))
    assert(stray.swap.toOption.get.getMessage.contains("isCollection"))
  }

  test("record tag defaults to the class name, dropping a trailing Dto") {
    val codec: XmlCodec[ChapterDto] = XmlCodec.derived(using ChapterDto.schema)
    val encoded: Xml.Element = codec.encode(ChapterDto(4))
    assert(encoded.getName.qName == "chapter")
    assert(encoded.get("n").contains("4"))
    assert(codec.decode(parse("""<chapter n="4"/>""")).toOption.get == ChapterDto(4))
  }

  test("transformDecode receives the source element") {
    val inner: XmlCodec[ChapterDto] = XmlCodec.derived(using ChapterDto.schema)
    val codec: XmlCodec[(ChapterDto, String)] = inner.transformDecode(
      (element, dto) => (dto, element.getName.qName),
      _._1
    )
    val decoded: (ChapterDto, String) = codec.decode(parse("""<chapter n="7"/>""")).toOption.get
    assert(decoded == ((ChapterDto(7), "chapter")))
    assert(codec.encode(decoded).get("n").contains("7"))
    val textErr: XmlError = intercept[XmlError](codec.encodeText(decoded))
    assert(textErr.getMessage.contains("transformDecode"), textErr.getMessage)
    assert(XmlCodec.derived[Option[Xml.Element]].isIdentity)
  }

  test("recursive record through Seq derives and round-trips cleanly") {
    val codec: XmlCodec[Node] = XmlCodec.derived(element = "node")(using Node.schema)
    val tree: Node = Node("a", Seq(Node("b"), Node("c", Seq(Node("d")))))
    val encoded: Xml.Element = codec.encode(tree)
    assert(codec.decode(encoded).toOption.contains(tree))
  }

  test("field Element config names one record type under several tags") {
    val codec: XmlCodec[NumberedSpans] = XmlCodec.derived(using NumberedSpans.schema)
    val xml: String =
      """<NumberedSpans><day n="1" from="a"/><weekDay n="2" from="b"/></NumberedSpans>"""
    val decoded: NumberedSpans = codec.decode(parse(xml)).toOption.get
    assert(decoded.days == Seq(NumberedSpan(1, Some("a"))))
    assert(decoded.weekDays == Seq(NumberedSpan(2, Some("b"))))
    val encoded: Xml.Element = codec.encode(decoded)
    assert(encoded.childElements.map(_.getName.qName) == Seq("day", "weekDay"))
    val unannotated: XmlCodec[NumberedSpanBag] = XmlCodec.derived(using NumberedSpanBag.schema)
    val missed: Either[XmlError, NumberedSpanBag] =
      unannotated.decode(parse("""<NumberedSpanBag><day n="1"/></NumberedSpanBag>"""))
    assert(missed.isLeft)
  }

  test("two fields bound to the same attribute fail derivation") {
    val error: XmlError = intercept[XmlError] {
      XmlCodec.derived(using DupAttr.schema)
    }
    assert(error.getMessage.contains("ident"), error.getMessage)
    assert(error.getMessage.contains("other"), error.getMessage)
    val renamed: XmlCodec[Box] = XmlCodec.derived(using Box.schema)
    assert(renamed.decode(parse("""<Box n="1"/>""")).toOption.get.n == "1")
    val distinct: XmlCodec[TwoAttrs] = XmlCodec.derived(using TwoAttrs.schema)
    assert(distinct.decode(parse("""<TwoAttrs ident="a" other="b"/>""")).toOption.get == TwoAttrs("a", "b"))
  }

  test("an attribute alias decodes and encode writes the primary name") {
    val codec: XmlCodec[AttrAlias] = XmlCodec.derived(using AttrAlias.schema)
    assert(codec.decode(parse("""<AttrAlias id="x"/>""")).toOption.get == AttrAlias("x"))
    assert(codec.decode(parse("""<AttrAlias ident="x"/>""")).toOption.get == AttrAlias("x"))
    val encoded: Xml.Element = codec.encode(AttrAlias("x"))
    assert(encoded.get("id").contains("x"))
    assert(encoded.get("ident").isEmpty)

    val explicit: XmlCodec[ExplicitAttrAlias] = XmlCodec.derived(using ExplicitAttrAlias.schema)
    assert(explicit.decode(parse("""<ExplicitAttrAlias ident="x"/>""")).toOption.get == ExplicitAttrAlias("x"))
    assert(explicit.encode(ExplicitAttrAlias("x")).get("id").contains("x"))

    val renamed: XmlCodec[RenamedAttrAlias] = XmlCodec.derived(using RenamedAttrAlias.schema)
    assert(renamed.decode(parse("""<RenamedAttrAlias n="x"/>""")).toOption.get == RenamedAttrAlias("x"))
    assert(renamed.decode(parse("""<RenamedAttrAlias ident="x"/>""")).toOption.get == RenamedAttrAlias("x"))
    assert(renamed.decode(parse("""<RenamedAttrAlias label="x"/>""")).isLeft)
    assert(renamed.encode(RenamedAttrAlias("x")).get("n").contains("x"))

    val two: XmlCodec[TwoAttrAlias] = XmlCodec.derived(using TwoAttrAlias.schema)
    assert(two.decode(parse("""<TwoAttrAlias ident="x"/>""")).toOption.get == TwoAttrAlias("x"))
    assert(two.decode(parse("""<TwoAttrAlias key="x"/>""")).toOption.get == TwoAttrAlias("x"))
    assert(two.encode(TwoAttrAlias("x")).get("id").contains("x"))

    val both: Either[XmlError, AttrAlias] = codec.decode(parse("""<AttrAlias id="x" ident="y"/>"""))
    assert(both.swap.toOption.get.getMessage.contains("id"), both.toString)
    assert(both.swap.toOption.get.getMessage.contains("ident"), both.toString)
    val missing: Either[XmlError, AttrAlias] = codec.decode(parse("<AttrAlias/>"))
    assert(missing.swap.toOption.get.getMessage.contains("id|ident"), missing.toString)

    val optional: XmlCodec[OptionalAttrAlias] = XmlCodec.derived(using OptionalAttrAlias.schema)
    assert(optional.decode(parse("""<OptionalAttrAlias ident="x"/>""")).toOption.get == OptionalAttrAlias(Some("x")))
    assert(optional.decode(parse("<OptionalAttrAlias/>")).toOption.get == OptionalAttrAlias(None))

    val collision: XmlError = intercept[XmlError] {
      XmlCodec.derived(using AliasAttrCollision.schema)
    }
    assert(collision.getMessage.contains("id"), collision.getMessage)
    assert(collision.getMessage.contains("other"), collision.getMessage)
  }

  test("a child alias decodes and encode writes the primary name") {
    val primitive: XmlCodec[PrimAliasChild] = XmlCodec.derived(using PrimAliasChild.schema)
    assert(primitive.decode(parse("<PrimAliasChild><title>t</title></PrimAliasChild>")).toOption.get == PrimAliasChild("t"))
    assert(primitive.decode(parse("<PrimAliasChild><aka>t</aka></PrimAliasChild>")).toOption.get == PrimAliasChild("t"))
    assert(primitive.encode(PrimAliasChild("t")).childElements.map(_.getName.qName) == Seq("title"))

    val record: XmlCodec[RecordAliasChild] = XmlCodec.derived(using RecordAliasChild.schema)
    assert(record.decode(parse("""<RecordAliasChild><heading n="a"/></RecordAliasChild>""")).toOption.get == RecordAliasChild(Heading("a")))
    assert(record.decode(parse("""<RecordAliasChild><aka n="a"/></RecordAliasChild>""")).toOption.get == RecordAliasChild(Heading("a")))
    assert(record.decode(parse("""<RecordAliasChild><title n="a"/></RecordAliasChild>""")).isLeft)
    assert(record.encode(RecordAliasChild(Heading("a"))).childElements.map(_.getName.qName) == Seq("heading"))

    val sequence: XmlCodec[SeqAliasChild] = XmlCodec.derived(using SeqAliasChild.schema)
    assert(sequence.decode(parse("""<SeqAliasChild><childItem n="a"/></SeqAliasChild>""")).toOption.get.items == Seq(ChildItem("a")))
    assert(sequence.decode(parse("""<SeqAliasChild><aka n="a"/></SeqAliasChild>""")).toOption.get.items == Seq(ChildItem("a")))
    assert(sequence.encode(SeqAliasChild(Seq(ChildItem("a")))).childElements.map(_.getName.qName) == Seq("childItem"))

    val variant: XmlCodec[VariantAliasChild] = XmlCodec.derived(using VariantAliasChild.schema)
    assert(variant.decode(parse("""<VariantAliasChild><positive n="1"/></VariantAliasChild>""")).toOption.get.part == Positive(1))
    assert(variant.decode(parse("""<VariantAliasChild><aka n="1"/></VariantAliasChild>""")).isLeft)
    assert(variant.encode(VariantAliasChild(Positive(1))).childElements.map(_.getName.qName) == Seq("positive"))

    val identity: XmlCodec[IdentityAliasChild] = XmlCodec.derived(using IdentityAliasChild.schema)
    val identityDecoded: IdentityAliasChild =
      identity.decode(parse("<IdentityAliasChild><aka><p>x</p></aka></IdentityAliasChild>")).toOption.get
    assert(identityDecoded.body.getName.qName == "aka")
    assert(identity.encode(identityDecoded).childElements.map(_.getName.qName) == Seq("body"))

    val optional: XmlCodec[OptionAliasChild] = XmlCodec.derived(using OptionAliasChild.schema)
    assert(optional.decode(parse("""<OptionAliasChild><aka n="a"/></OptionAliasChild>""")).toOption.get.note.contains(Heading("a")))
    assert(optional.decode(parse("""<OptionAliasChild><note n="a"/></OptionAliasChild>""")).isLeft)
    assert(optional.encode(OptionAliasChild(Some(Heading("a")))).childElements.map(_.getName.qName) == Seq("heading"))
  }

  test("a derived enumeration binds by case name") {
    val colour: XmlCodec[Colour] = XmlCodec.derived(using Colour.schema)
    assert(colour.caseNames == Seq("red", "blue"))
    assert(colour.elementName == "colour")
    assert(colour.elementNameOf(Colour.Red) == "colour")
    assert(colour.encode(Colour.Red).getName.qName == "red")
    assert(colour.encode(Colour.Red).getChildren.isEmpty)
    val namedByTag: Xml.Element = colour.encodeNamed(colour.elementName, Colour.Red)
    assert(namedByTag.getName.qName == "colour")
    assert(namedByTag.getText.trim == "red")
    val namedCase: Xml.Element = colour.encodeNamed("red", Colour.Red)
    assert(namedCase.getName.qName == "red")
    assert(namedCase.getText.trim == "red")
    val shade: XmlCodec[Colour] = XmlCodec.derived(element = "shade")(using Colour.schema)
    assert(shade.elementName == "shade")
    assert(shade.encode(Colour.Red).getName.qName == "red")
    assert(shade.encode(Colour.Red).getChildren.isEmpty)
    val shadeNamed: Xml.Element = shade.encodeNamed("shade", Colour.Red)
    assert(shadeNamed.getName.qName == "shade")
    assert(shadeNamed.getText.trim == "red")
    assert(colour.decode(parse("<red/>")).toOption.get == Colour.Red)
    assert(colour.decode(parse("""<red x="1">oops</red>""")).toOption.get == Colour.Red)
    assert(colour.decode(parse("<red><x/></red>")).toOption.get == Colour.Red)
    val redTag: Either[XmlError, Colour] = colour.decode(parse("<Red/>"))
    assert(redTag.swap.toOption.get.getMessage.contains("Unknown enumeration value:  (expected red|blue)"))
    assert(colour.decode(parse("<wrapper>red</wrapper>")).toOption.get == Colour.Red)
    assert(colour.decode(parse("<wrapper><x/>red</wrapper>")).toOption.get == Colour.Red)
    val wrapperRed: Either[XmlError, Colour] = colour.decode(parse("<wrapper>Red</wrapper>"))
    assert(wrapperRed.swap.toOption.get.getMessage.contains("Unknown enumeration value: Red"))
    assert(wrapperRed.swap.toOption.get.getMessage.contains("red|blue"))
    val named: Xml.Element = colour.encodeNamed("wrapper", Colour.Red)
    assert(named.getName.qName == "wrapper")
    assert(named.getText.trim == "red")
    val wrapped: XmlCodec[Colour] = colour.transformDecode((_, value) => value, identity)
    assert(wrapped.isEnumeration)
    assert(wrapped.encode(Colour.Red).getName.qName == "red")
    assert(wrapped.encode(Colour.Red).getChildren.isEmpty)
    val wrappedHolder: XmlCodec[ColourHolder] = XmlCodec.derived(wrapped)(using ColourHolder.schema)
    val wrappedEncoded: Xml.Element = wrappedHolder.encode(ColourHolder(Colour.Red))
    assert(wrappedEncoded.childElements.map(_.getName.qName) == Seq("red"))
    assert(wrappedHolder.decode(wrappedEncoded).toOption.get == ColourHolder(Colour.Red))
    val optionColour: XmlCodec[Option[Colour]] = XmlCodec.derived
    assert(optionColour.encode(Some(Colour.Red)).getName.qName == "red")
    assert(optionColour.encode(Some(Colour.Red)).getChildren.isEmpty)
    val colourWrap: XmlCodec[ColourWrap] = XmlCodec.derived(using ColourWrap.schema)
    assert(colourWrap.isEnumeration)
    assert(colourWrap.encode(ColourWrap(Colour.Red)).getName.qName == "red")
    assert(colourWrap.encode(ColourWrap(Colour.Red)).getChildren.isEmpty)

    val url: XmlCodec[HttpName] = XmlCodec.derived(using HttpName.schema)
    assert(url.caseNames == Seq("HTTP", "FTP"))
    assert(url.encode(HttpName.HTTP).getName.qName == "HTTP")

    val dto: XmlCodec[ColourDto] = XmlCodec.derived(using ColourDto.schema)
    assert(dto.caseNames == Seq("red", "blue"))
    assert(dto.encode(ColourDto.RedDto).getName.qName == "red")

    val elementCase: XmlCodec[ElementCase] = XmlCodec.derived(using ElementCase.schema)
    assert(elementCase.caseNames == Seq("crimson", "blue"))
    assert(elementCase.encode(ElementCase.Red).getName.qName == "crimson")
    assert(elementCase.decode(parse("<crimson/>")).toOption.get == ElementCase.Red)

    val renameCase: XmlCodec[RenameCase] = XmlCodec.derived(using RenameCase.schema)
    assert(renameCase.caseNames == Seq("red", "blue"))
    assert(renameCase.encode(RenameCase.Red).getName.qName == "red")
    assert(renameCase.decode(parse("<crimson/>")).isLeft)

    val bothCase: XmlCodec[BothCase] = XmlCodec.derived(using BothCase.schema)
    assert(bothCase.caseNames == Seq("crimson", "blue"))
    assert(bothCase.encode(BothCase.Red).getName.qName == "crimson")

    val holder: XmlCodec[ColourHolder] = XmlCodec.derived(using ColourHolder.schema)
    assert(holder.decode(parse("<ColourHolder><red/></ColourHolder>")).toOption.get == ColourHolder(Colour.Red))
    val wrong: Either[XmlError, ColourHolder] =
      holder.decode(parse("<ColourHolder><kind>red</kind></ColourHolder>"))
    assert(wrong.swap.toOption.get.getMessage.contains("red|blue"), wrong.toString)
    assert(holder.encode(ColourHolder(Colour.Red)).childElements.map(_.getName.qName) == Seq("red"))

    val aliased: XmlCodec[ColourAlias] = XmlCodec.derived(using ColourAlias.schema)
    assert(aliased.decode(parse("<ColourAlias><aka/></ColourAlias>")).isLeft)

    val optional: XmlCodec[ColourOption] = XmlCodec.derived(using ColourOption.schema)
    assert(optional.decode(parse("<ColourOption><red/></ColourOption>")).toOption.get.kind.contains(Colour.Red))
    assert(optional.decode(parse("<ColourOption/>")).toOption.get.kind.isEmpty)
    val optionalWrong: Either[XmlError, ColourOption] =
      optional.decode(parse("<ColourOption><kind>red</kind></ColourOption>"))
    assert(optionalWrong.swap.toOption.get.getMessage.contains("Unparsed elements"), optionalWrong.toString)

    val sequence: XmlCodec[ColourSeq] = XmlCodec.derived(using ColourSeq.schema)
    assert(sequence.decode(parse("<ColourSeq><red/><blue/></ColourSeq>")).toOption.get.kinds == Seq(Colour.Red, Colour.Blue))
    assert(sequence.encode(ColourSeq(Seq(Colour.Red))).childElements.map(_.getName.qName) == Seq("red"))
    val sequenceWrong: Either[XmlError, ColourSeq] =
      sequence.decode(parse("<ColourSeq><kinds>red</kinds></ColourSeq>"))
    assert(sequenceWrong.swap.toOption.get.getMessage.contains("Unparsed elements"), sequenceWrong.toString)

    val attr: XmlCodec[ColourAttr] = XmlCodec.derived(using ColourAttr.schema)
    assert(attr.decode(parse("""<ColourAttr kind="red"/>""")).toOption.get == ColourAttr(Colour.Red))
    assert(attr.decode(parse("""<ColourAttr colour=" red "/>""")).toOption.get == ColourAttr(Colour.Red))
    val badAttr: Either[XmlError, ColourAttr] = attr.decode(parse("""<ColourAttr colour="Red"/>"""))
    assert(badAttr.swap.toOption.get.getMessage.contains("Unknown enumeration value: Red"))
    assert(badAttr.swap.toOption.get.getMessage.contains("red|blue"))
    val encodedAttr: Xml.Element = attr.encode(ColourAttr(Colour.Blue))
    assert(encodedAttr.get("kind").contains("blue"))
    assert(encodedAttr.get("colour").isEmpty)

    val text: XmlCodec[ColourText] = XmlCodec.derived(using ColourText.schema)
    assert(text.decode(parse("<ColourText> blue </ColourText>")).toOption.get == ColourText(Colour.Blue))
    assert(text.encode(ColourText(Colour.Blue)).getText.trim == "blue")

    val shapeAttr: XmlError = intercept[XmlError] {
      XmlCodec.derived(using AttributeShapeHolder.schema)
    }
    assert(shapeAttr.getMessage.contains("Attribute"), shapeAttr.getMessage)
  }

  test("two Text fields fail derivation") {
    val error: XmlError = intercept[XmlError] {
      XmlCodec.derived(using TwoText.schema)
    }
    assert(error.getMessage.contains("opening"), error.getMessage)
    assert(error.getMessage.contains("closing"), error.getMessage)
    val one: XmlCodec[TextCount] = XmlCodec.derived(using TextCount.schema)
    assert(one.decode(parse("<TextCount>1</TextCount>")).toOption.get.n == 1)
  }

  test("a sequence child name that overlaps a later field fails derivation") {
    val bothSeq: XmlError = intercept[XmlError] {
      XmlCodec.derived(using DupSeqBag.schema)
    }
    assert(bothSeq.getMessage.contains("left"), bothSeq.getMessage)
    assert(bothSeq.getMessage.contains("right"), bothSeq.getMessage)
    val configured: XmlError = intercept[XmlError] {
      XmlCodec.derived(using DupSeqConfigured.schema)
    }
    assert(configured.getMessage.contains("left"), configured.getMessage)
    assert(configured.getMessage.contains("right"), configured.getMessage)
    val seqThenItem: XmlError = intercept[XmlError] {
      XmlCodec.derived(using SeqThenItem.schema)
    }
    assert(seqThenItem.getMessage.contains("rest"), seqThenItem.getMessage)
    assert(seqThenItem.getMessage.contains("head"), seqThenItem.getMessage)
    val aliased: XmlError = intercept[XmlError] {
      XmlCodec.derived(using DupSeqAlias.schema)
    }
    assert(aliased.getMessage.contains("left"), aliased.getMessage)
    assert(aliased.getMessage.contains("right"), aliased.getMessage)
    val prefixed: XmlError = intercept[XmlError] {
      XmlCodec.derived(using DupSeqPrefixed.schema)
    }
    assert(prefixed.getMessage.contains("left"), prefixed.getMessage)
    assert(prefixed.getMessage.contains("right"), prefixed.getMessage)
    assert(prefixed.getMessage.contains("overlapping children"), prefixed.getMessage)

    val pair: XmlCodec[ChildPair] = XmlCodec.derived(using ChildPair.schema)
    val pairXml: String = """<ChildPair><childItem n="a"/><childItem n="b"/></ChildPair>"""
    assert(pair.decode(parse(pairXml)).toOption.get == ChildPair(ChildItem("a"), ChildItem("b")))
    assert(pair.decode(pair.encode(ChildPair(ChildItem("a"), ChildItem("b")))).toOption.get ==
      ChildPair(ChildItem("a"), ChildItem("b")))

    val mixed: XmlCodec[ChildMixed] = XmlCodec.derived(using ChildMixed.schema)
    val mixedXml: String = """<ChildMixed><childItem n="a"/><childItem n="b"/></ChildMixed>"""
    assert(mixed.decode(parse(mixedXml)).toOption.get == ChildMixed(ChildItem("a"), Seq(ChildItem("b"))))

    val numbered: XmlCodec[NumberedSpans] = XmlCodec.derived(using NumberedSpans.schema)
    val numberedXml: String =
      """<NumberedSpans><day n="1" from="a"/><weekDay n="2" from="b"/></NumberedSpans>"""
    assert(numbered.decode(parse(numberedXml)).toOption.get.days == Seq(NumberedSpan(1, Some("a"))))
  }

  test("two Include fields fail derivation") {
    val error: XmlError = intercept[XmlError] {
      XmlCodec.derived(using TwoInclude.schema)
    }
    assert(error.getMessage.contains("opening"), error.getMessage)
    assert(error.getMessage.contains("closing"), error.getMessage)
    val listError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using TwoIncludeList.schema)
    }
    assert(listError.getMessage.contains("opening"), listError.getMessage)
    assert(listError.getMessage.contains("closing"), listError.getMessage)
    val vectorError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using TwoIncludeVector.schema)
    }
    assert(vectorError.getMessage.contains("opening"), vectorError.getMessage)
    assert(vectorError.getMessage.contains("closing"), vectorError.getMessage)
    val one: XmlCodec[IncludeDoc] = XmlCodec.derived(using IncludeDoc.schema)
    assert(one.decode(parse(
      """<IncludeDoc><includeChild n="1"/><xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="a.xml"/></IncludeDoc>"""
    )).toOption.get.hrefs == Seq("a.xml"))
  }

  test("unknown config key fails derivation") {
    val error: XmlError = intercept[XmlError] {
      val codec: XmlCodec[BadConfig] = XmlCodec.derived(using BadConfig.schema)
      codec.encode(BadConfig("x"))
    }
    assert(error.getMessage.contains("xml.nope"), error.getMessage)
  }

  test("Option of a sequence fails derivation unless that type has a registered codec") {
    val fieldError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using OptionalSeqHolder.schema)
    }
    assert(fieldError.getMessage.contains("OptionalSeqHolder.items"), fieldError.getMessage)
    assert(fieldError.getMessage.contains("is not supported"), fieldError.getMessage)
    assert(fieldError.getMessage.contains("Option[Seq[String]]"), fieldError.getMessage)

    val listError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using OptionalListHolder.schema)
    }
    assert(listError.getMessage.contains("OptionalListHolder.items"), listError.getMessage)
    assert(listError.getMessage.contains("is not supported"), listError.getMessage)
    assert(listError.getMessage.contains("Option[List[String]]"), listError.getMessage)

    val rootError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using OptionalSeqHolder.optionSchema)
    }
    assert(rootError.getMessage.contains("is not supported"), rootError.getMessage)
    assert(rootError.getMessage.contains("Option[Seq[String]]"), rootError.getMessage)

    val codec: XmlCodec[OptionalSeqHolder] =
      XmlCodec.derived(OptionalSeqHolder.optionCodec)(using OptionalSeqHolder.schema)
    val decoded: OptionalSeqHolder = codec.decode(parse("<OptionalSeqHolder><items>a</items></OptionalSeqHolder>")).toOption.get
    assert(decoded.items.contains(Seq("a")))
    assert(codec.decode(parse("<OptionalSeqHolder/>")).toOption.get.items.isEmpty)

    val transientOptional: XmlCodec[TransientOptionalSeqHolder] =
      XmlCodec.derived(OptionalSeqHolder.optionCodec)(using TransientOptionalSeqHolder.schema)
    val transientOptionalDecoded: TransientOptionalSeqHolder =
      transientOptional.decode(parse("<TransientOptionalSeqHolder/>")).toOption.get
    assert(transientOptionalDecoded.items.contains(Seq("kept")))
    val transientOptionalEncoded: Xml.Element =
      transientOptional.encode(TransientOptionalSeqHolder(Some(Seq("other"))))
    assert(transientOptionalEncoded.childElements.isEmpty)
    val transientOptionalStray: Either[XmlError, TransientOptionalSeqHolder] =
      transientOptional.decode(parse("<TransientOptionalSeqHolder><items>a</items></TransientOptionalSeqHolder>"))
    assert(transientOptionalStray.swap.toOption.get.getMessage.contains("items"))

    val renamed: XmlCodec[RenamedOptionalSeqHolder] =
      XmlCodec.derived(OptionalSeqHolder.optionCodec)(using RenamedOptionalSeqHolder.schema)
    val renamedDecoded: RenamedOptionalSeqHolder =
      renamed.decode(parse("<RenamedOptionalSeqHolder><vals>a</vals></RenamedOptionalSeqHolder>")).toOption.get
    assert(renamedDecoded.items.contains(Seq("a")))
    val renamedEncoded: Xml.Element = renamed.encode(RenamedOptionalSeqHolder(Some(Seq("a"))))
    assert(renamedEncoded.childElements.map(_.getName.qName) == Seq("vals"))
    assert(renamed.decode(renamedEncoded).toOption.get.items.contains(Seq("a")))

    val elementNamed: XmlCodec[ElementOptionalSeqHolder] =
      XmlCodec.derived(OptionalSeqHolder.optionCodec)(using ElementOptionalSeqHolder.schema)
    val elementDecoded: ElementOptionalSeqHolder =
      elementNamed.decode(parse("<ElementOptionalSeqHolder><vals>a</vals></ElementOptionalSeqHolder>")).toOption.get
    assert(elementDecoded.items.contains(Seq("a")))
    val elementEncoded: Xml.Element = elementNamed.encode(ElementOptionalSeqHolder(Some(Seq("a"))))
    assert(elementEncoded.childElements.map(_.getName.qName) == Seq("vals"))
    assert(elementNamed.decode(elementEncoded).toOption.get.items.contains(Seq("a")))
  }

  test("Set and Array fields round-trip") {
    val setCodec: XmlCodec[SetHolder] = XmlCodec.derived(using SetHolder.schema)
    val setDecoded: SetHolder =
      setCodec.decode(parse("<SetHolder><items>a</items><items>b</items></SetHolder>")).toOption.get
    assert(setDecoded.items == Set("a", "b"))
    val setEncoded: Xml.Element = setCodec.encode(SetHolder(Set("a", "b")))
    assert(setCodec.decode(setEncoded).toOption.get.items == Set("a", "b"))

    val arrayCodec: XmlCodec[ArrayHolder] = XmlCodec.derived(using ArrayHolder.schema)
    val arrayDecoded: ArrayHolder =
      arrayCodec.decode(parse("<ArrayHolder><items>a</items><items>b</items></ArrayHolder>")).toOption.get
    assert(arrayDecoded.items.sameElements(Array("a", "b")))
    val arrayEncoded: Xml.Element = arrayCodec.encode(ArrayHolder(Array("a", "b")))
    assert(arrayCodec.decode(arrayEncoded).toOption.get.items.sameElements(Array("a", "b")))

    val iArrayCodec: XmlCodec[IArrayHolder] = XmlCodec.derived(using IArrayHolder.schema)
    val iArrayDecoded: IArrayHolder =
      iArrayCodec.decode(parse("<IArrayHolder><items>a</items><items>b</items></IArrayHolder>")).toOption.get
    assert(iArrayDecoded.items.toSeq == Seq("a", "b"))
    val iArrayEncoded: Xml.Element = iArrayCodec.encode(IArrayHolder(IArray("a", "b")))
    assert(iArrayCodec.decode(iArrayEncoded).toOption.get.items.toSeq == Seq("a", "b"))

    val arraySeqCodec: XmlCodec[ArraySeqHolder] = XmlCodec.derived(using ArraySeqHolder.schema)
    val arraySeqDecoded: ArraySeqHolder =
      arraySeqCodec.decode(parse("<ArraySeqHolder><items>a</items><items>b</items></ArraySeqHolder>")).toOption.get
    assert(arraySeqDecoded.items == ArraySeq("a", "b"))
    val arraySeqEncoded: Xml.Element = arraySeqCodec.encode(ArraySeqHolder(ArraySeq("a", "b")))
    assert(arraySeqCodec.decode(arraySeqEncoded).toOption.get.items == ArraySeq("a", "b"))
  }

  test("sequence of Option fails derivation unless that type has a registered codec") {
    val fieldError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using SeqOptionHolder.schema)
    }
    assert(fieldError.getMessage.contains("SeqOptionHolder.items"), fieldError.getMessage)
    assert(fieldError.getMessage.contains("is not supported"), fieldError.getMessage)
    assert(fieldError.getMessage.contains("Seq[Option[String]]"), fieldError.getMessage)

    val listError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using ListOptionHolder.schema)
    }
    assert(listError.getMessage.contains("ListOptionHolder.items"), listError.getMessage)
    assert(listError.getMessage.contains("List[Option[String]]"), listError.getMessage)

    val vectorError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using VectorOptionHolder.schema)
    }
    assert(vectorError.getMessage.contains("VectorOptionHolder.items"), vectorError.getMessage)
    assert(vectorError.getMessage.contains("Vector[Option[String]]"), vectorError.getMessage)

    val rootError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using SeqOptionHolder.seqOptionSchema)
    }
    assert(rootError.getMessage.contains("is not supported"), rootError.getMessage)
    assert(rootError.getMessage.contains("Seq[Option[String]]"), rootError.getMessage)

    val nestedError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using NestedSeqOptionHolder.schema)
    }
    assert(nestedError.getMessage.contains("NestedSeqOptionHolder.items"), nestedError.getMessage)
    assert(nestedError.getMessage.contains("is not supported"), nestedError.getMessage)
    assert(nestedError.getMessage.contains("Seq[Option[String]]"), nestedError.getMessage)

    def optionCollectionFails(holder: String, typeName: String)(derive: => Any): Unit =
      val error: XmlError = intercept[XmlError] { derive }
      assert(error.getMessage.contains(s"$holder.items"), error.getMessage)
      assert(error.getMessage.contains("is not supported"), error.getMessage)
      assert(error.getMessage.contains(typeName), error.getMessage)

    optionCollectionFails("SetOptionHolder", "Set[Option[String]]") {
      XmlCodec.derived(using SetOptionHolder.schema)
    }
    optionCollectionFails("ArrayOptionHolder", "Array[Option[String]]") {
      XmlCodec.derived(using ArrayOptionHolder.schema)
    }
    optionCollectionFails("ChunkOptionHolder", "Chunk[Option[String]]") {
      XmlCodec.derived(using ChunkOptionHolder.schema)
    }
    optionCollectionFails("IndexedSeqOptionHolder", "IndexedSeq[Option[String]]") {
      XmlCodec.derived(using IndexedSeqOptionHolder.schema)
    }
    optionCollectionFails("IArrayOptionHolder", "IArray[Option[String]]") {
      XmlCodec.derived(using IArrayOptionHolder.schema)
    }
    optionCollectionFails("ArraySeqOptionHolder", "ArraySeq[Option[String]]") {
      XmlCodec.derived(using ArraySeqOptionHolder.schema)
    }

    val nestedCodec: XmlCodec[NestedSeqOptionHolder] =
      XmlCodec.derived(SeqOptionHolder.seqOptionCodec)(using NestedSeqOptionHolder.schema)
    val nestedDecoded: NestedSeqOptionHolder =
      nestedCodec.decode(parse("<NestedSeqOptionHolder><items>a</items><items>b</items></NestedSeqOptionHolder>")).toOption.get
    assert(nestedDecoded.items == Seq(Seq(Some("a")), Seq(Some("b"))))
    val nestedEncoded: Xml.Element =
      nestedCodec.encode(NestedSeqOptionHolder(Seq(Seq(Some("a")), Seq(Some("b")))))
    assert(nestedEncoded.childElements.map(_.getName.qName) == Seq("items", "items"))
    assert(nestedCodec.decode(nestedEncoded).toOption.get.items == Seq(Seq(Some("a")), Seq(Some("b"))))

    val rootCodec: XmlCodec[Seq[Option[String]]] =
      XmlCodec.derived(SeqOptionHolder.seqOptionCodec)(using SeqOptionHolder.seqOptionSchema)
    val rootDecoded: Seq[Option[String]] =
      rootCodec.decode(parse("<seq>a</seq>")).toOption.get
    assert(rootDecoded == Seq(Some("a")))

    val codec: XmlCodec[SeqOptionHolder] =
      XmlCodec.derived(SeqOptionHolder.seqOptionCodec)(using SeqOptionHolder.schema)
    assert(SeqOptionHolder.seqOptionCodec.isRecordLike)
    val decoded: SeqOptionHolder =
      codec.decode(parse("<SeqOptionHolder><items>a</items></SeqOptionHolder>")).toOption.get
    assert(decoded.items == Seq(Some("a")))
    assert(codec.decode(parse("<SeqOptionHolder/>")).toOption.get.items.isEmpty)
    val encoded: Xml.Element = codec.encode(SeqOptionHolder(Seq(Some("a"))))
    assert(encoded.childElements.map(_.getName.qName) == Seq("items"))
    assert(codec.decode(encoded).toOption.get.items == Seq(Some("a")))

    val defaultCodec: XmlCodec[SeqOptionDefaultHolder] =
      XmlCodec.derived(SeqOptionHolder.seqOptionCodec)(using SeqOptionDefaultHolder.schema)
    assert(defaultCodec.decode(parse("<SeqOptionDefaultHolder/>")).toOption.get.items.isEmpty)

    val transientSeq: XmlCodec[TransientSeqOptionHolder] =
      XmlCodec.derived(SeqOptionHolder.seqOptionCodec)(using TransientSeqOptionHolder.schema)
    val transientSeqDecoded: TransientSeqOptionHolder =
      transientSeq.decode(parse("<TransientSeqOptionHolder/>")).toOption.get
    assert(transientSeqDecoded.items == Seq(Some("kept")))
    val transientSeqEncoded: Xml.Element =
      transientSeq.encode(TransientSeqOptionHolder(Seq(Some("other"))))
    assert(transientSeqEncoded.childElements.isEmpty)
    val transientSeqStray: Either[XmlError, TransientSeqOptionHolder] =
      transientSeq.decode(parse("<TransientSeqOptionHolder><items>a</items></TransientSeqOptionHolder>"))
    assert(transientSeqStray.swap.toOption.get.getMessage.contains("items"))

    val renamed: XmlCodec[RenamedSeqOptionHolder] =
      XmlCodec.derived(SeqOptionHolder.seqOptionCodec)(using RenamedSeqOptionHolder.schema)
    val renamedDecoded: RenamedSeqOptionHolder =
      renamed.decode(parse("<RenamedSeqOptionHolder><vals>a</vals></RenamedSeqOptionHolder>")).toOption.get
    assert(renamedDecoded.items == Seq(Some("a")))
    val renamedEncoded: Xml.Element = renamed.encode(RenamedSeqOptionHolder(Seq(Some("a"))))
    assert(renamedEncoded.childElements.map(_.getName.qName) == Seq("vals"))
    assert(renamed.decode(renamedEncoded).toOption.get.items == Seq(Some("a")))

    val elementNamed: XmlCodec[ElementSeqOptionHolder] =
      XmlCodec.derived(SeqOptionHolder.seqOptionCodec)(using ElementSeqOptionHolder.schema)
    val elementDecoded: ElementSeqOptionHolder =
      elementNamed.decode(parse("<ElementSeqOptionHolder><vals>a</vals></ElementSeqOptionHolder>")).toOption.get
    assert(elementDecoded.items == Seq(Some("a")))
    val elementEncoded: Xml.Element = elementNamed.encode(ElementSeqOptionHolder(Seq(Some("a"))))
    assert(elementEncoded.childElements.map(_.getName.qName) == Seq("vals"))
    assert(elementNamed.decode(elementEncoded).toOption.get.items == Seq(Some("a")))

    val notRecordLike: XmlError = intercept[XmlError] {
      XmlCodec.derived(SeqOptionHolder.plainSeqOptionCodec)(using SeqOptionHolder.schema)
    }
    assert(notRecordLike.getMessage.contains("SeqOptionHolder.items"), notRecordLike.getMessage)
    assert(notRecordLike.getMessage.contains("record-like"), notRecordLike.getMessage)

    val namedPlain: XmlCodec[RenamedSeqOptionHolder] =
      XmlCodec.derived(SeqOptionHolder.plainSeqOptionCodec)(using RenamedSeqOptionHolder.schema)
    val namedPlainEncoded: Xml.Element = namedPlain.encode(RenamedSeqOptionHolder(Seq(Some("a"))))
    assert(namedPlainEncoded.childElements.map(_.getName.qName) == Seq("vals"))
    assert(namedPlain.decode(namedPlainEncoded).toOption.get.items == Seq(Some("a")))

    val elementPlain: XmlCodec[ElementSeqOptionHolder] =
      XmlCodec.derived(SeqOptionHolder.plainSeqOptionCodec)(using ElementSeqOptionHolder.schema)
    val elementPlainEncoded: Xml.Element = elementPlain.encode(ElementSeqOptionHolder(Seq(Some("a"))))
    assert(elementPlainEncoded.childElements.map(_.getName.qName) == Seq("vals"))
    assert(elementPlain.decode(elementPlainEncoded).toOption.get.items == Seq(Some("a")))

    val collideA: XmlCodec[CollideAHolder] =
      XmlCodec.derived(CollideAHolder.codec, CollideBHolder.codec)(using CollideAHolder.schema)
    val collideADecoded: CollideAHolder =
      collideA.decode(parse("<CollideAHolder><items>1</items></CollideAHolder>")).toOption.get
    assert(collideADecoded.items == Seq(Some(CollideA.Item(1))))
    val collideAEncoded: Xml.Element = collideA.encode(CollideAHolder(Seq(Some(CollideA.Item(1)))))
    assert(collideA.decode(collideAEncoded).toOption.get.items == Seq(Some(CollideA.Item(1))))

    val collideB: XmlCodec[CollideBHolder] =
      XmlCodec.derived(CollideAHolder.codec, CollideBHolder.codec)(using CollideBHolder.schema)
    val collideBDecoded: CollideBHolder =
      collideB.decode(parse("<CollideBHolder><items>b</items></CollideBHolder>")).toOption.get
    assert(collideBDecoded.items == Seq(Some(CollideB.Item("b"))))
    val collideBEncoded: Xml.Element = collideB.encode(CollideBHolder(Seq(Some(CollideB.Item("b")))))
    assert(collideB.decode(collideBEncoded).toOption.get.items == Seq(Some(CollideB.Item("b"))))

    val collideOnlyA: XmlError = intercept[XmlError] {
      XmlCodec.derived(CollideAHolder.codec)(using CollideBHolder.schema)
    }
    assert(collideOnlyA.getMessage.contains("CollideBHolder.items"), collideOnlyA.getMessage)
    assert(collideOnlyA.getMessage.contains("is not supported"), collideOnlyA.getMessage)

    val wrongType: XmlError = intercept[XmlError] {
      XmlCodec.derived(SeqOptionHolder.seqOptionCodec)(using SeqOptionIntHolder.schema)
    }
    assert(wrongType.getMessage.contains("SeqOptionIntHolder.items"), wrongType.getMessage)
    assert(wrongType.getMessage.contains("is not supported"), wrongType.getMessage)
  }

  test("Attribute on a sequence field fails derivation") {
    def attributeSeqFails(holder: String, typeName: String)(derive: => Any): Unit =
      val error: XmlError = intercept[XmlError] { derive }
      assert(error.getMessage.contains(s"$holder.items"), error.getMessage)
      assert(error.getMessage.contains("Attribute is not supported"), error.getMessage)
      assert(error.getMessage.contains(typeName), error.getMessage)

    attributeSeqFails("AttributeSeqStringHolder", "Seq[String]") {
      XmlCodec.derived(using AttributeSeqStringHolder.schema)
    }
    attributeSeqFails("AttributeSeqIntHolder", "Seq[Int]") {
      XmlCodec.derived(using AttributeSeqIntHolder.schema)
    }
    attributeSeqFails("AttributeSeqRecordHolder", "Seq[RequiredLabel]") {
      XmlCodec.derived(using AttributeSeqRecordHolder.schema)
    }
    attributeSeqFails("AttributeListHolder", "List[String]") {
      XmlCodec.derived(using AttributeListHolder.schema)
    }
    attributeSeqFails("AttributeVectorHolder", "Vector[String]") {
      XmlCodec.derived(using AttributeVectorHolder.schema)
    }
    attributeSeqFails("AttributeIndexedSeqHolder", "IndexedSeq[String]") {
      XmlCodec.derived(using AttributeIndexedSeqHolder.schema)
    }
    attributeSeqFails("AttributeChunkHolder", "Chunk[String]") {
      XmlCodec.derived(using AttributeChunkHolder.schema)
    }
    attributeSeqFails("AttributeSetHolder", "Set[String]") {
      XmlCodec.derived(using AttributeSetHolder.schema)
    }
    attributeSeqFails("AttributeArrayHolder", "Array[String]") {
      XmlCodec.derived(using AttributeArrayHolder.schema)
    }
    attributeSeqFails("AttributeIArrayHolder", "IArray[String]") {
      XmlCodec.derived(using AttributeIArrayHolder.schema)
    }
    attributeSeqFails("AttributeArraySeqHolder", "ArraySeq[String]") {
      XmlCodec.derived(using AttributeArraySeqHolder.schema)
    }

    val optionalSeq: XmlError = intercept[XmlError] {
      XmlCodec.derived(OptionalSeqHolder.optionCodec)(using AttributeOptionalSeqHolder.schema)
    }
    assert(optionalSeq.getMessage.contains("AttributeOptionalSeqHolder.items"), optionalSeq.getMessage)
    assert(optionalSeq.getMessage.contains("Attribute is not supported"), optionalSeq.getMessage)
    assert(optionalSeq.getMessage.contains("Option[Seq[String]]"), optionalSeq.getMessage)

    val seqOption: XmlError = intercept[XmlError] {
      XmlCodec.derived(SeqOptionHolder.seqOptionCodec)(using AttributeSeqOptionHolder.schema)
    }
    assert(seqOption.getMessage.contains("AttributeSeqOptionHolder.items"), seqOption.getMessage)
    assert(seqOption.getMessage.contains("Attribute is not supported"), seqOption.getMessage)
    assert(seqOption.getMessage.contains("Seq[Option[String]]"), seqOption.getMessage)
  }

  test("Attribute and Text fail derivation when the field codec cannot encode text") {
    def fails(holder: String, field: String, kind: String, typeName: String)(derive: => Any): Unit =
      val error: XmlError = intercept[XmlError] { derive }
      assert(error.getMessage.contains(s"$holder.$field"), error.getMessage)
      assert(error.getMessage.contains(s"$kind is not supported"), error.getMessage)
      assert(error.getMessage.contains(typeName), error.getMessage)

    fails("AttributeRecordHolder", "child", "Attribute", "RequiredLabel") {
      XmlCodec.derived(using AttributeRecordHolder.schema)
    }
    fails("TextSeqHolder", "items", "Text", "Seq[String]") {
      XmlCodec.derived(using TextSeqHolder.schema)
    }
    fails("TextRecordHolder", "child", "Text", "RequiredLabel") {
      XmlCodec.derived(using TextRecordHolder.schema)
    }
    fails("AttributeShapeHolder", "shape", "Attribute", "Shape") {
      XmlCodec.derived(using AttributeShapeHolder.schema)
    }
    fails("TextShapeHolder", "shape", "Text", "Shape") {
      XmlCodec.derived(using TextShapeHolder.schema)
    }
    fails("AttributeOptionShapeHolder", "shape", "Attribute", "Option[Shape]") {
      XmlCodec.derived(using AttributeOptionShapeHolder.schema)
    }
    fails("TextOptionShapeHolder", "shape", "Text", "Option[Shape]") {
      XmlCodec.derived(using TextOptionShapeHolder.schema)
    }
    fails("AttributeWrappedShapeHolder", "shape", "Attribute", "WrappedShape") {
      XmlCodec.derived(using AttributeWrappedShapeHolder.schema)
    }
    fails("TextWrappedShapeHolder", "shape", "Text", "WrappedShape") {
      XmlCodec.derived(using TextWrappedShapeHolder.schema)
    }

    val instant: XmlCodec[InstantHolder] = XmlCodec.derived(InstantHolder.instantCodec)(using InstantHolder.schema)
    val encoded: Xml.Element = instant.encode(InstantHolder(java.time.Instant.parse("2026-12-22T00:00:00Z")))
    assert(encoded.get("at").contains("2026-12-22T00:00:00Z"))

    val chapter: XmlCodec[ChapterDto] = XmlCodec.derived(using ChapterDto.schema)
    val mapped: XmlCodec[ChapterDto] = chapter.transformDecode((_, dto) => dto, identity)
    fails("AttributeTransformHolder", "chapter", "Attribute", "ChapterDto") {
      XmlCodec.derived(mapped)(using AttributeTransformHolder.schema)
    }
    fails("TextTransformHolder", "chapter", "Text", "ChapterDto") {
      XmlCodec.derived(mapped)(using TextTransformHolder.schema)
    }
  }

  test("a non-empty Element name wins over rename, and record UseFieldName keeps the child-name order") {
    val both: XmlCodec[ElementAndRenameHolder] = XmlCodec.derived(using ElementAndRenameHolder.schema)
    val bothEncoded: Xml.Element = both.encode(ElementAndRenameHolder(RequiredLabel("t")))
    assert(bothEncoded.childElements.map(_.getName.qName) == Seq("named"))
    assert(both.decode(bothEncoded).toOption.get.child.label == "t")
    assert(both.decode(parse("<ElementAndRenameHolder><alias label=\"t\"/></ElementAndRenameHolder>")).isLeft)

    val recordTag: XmlCodec[UseFieldRecordHolder] = XmlCodec.derived(using UseFieldRecordHolder.schema)
    val recordEncoded: Xml.Element = recordTag.encode(UseFieldRecordHolder(RequiredLabel("t")))
    assert(recordEncoded.childElements.map(_.getName.qName) == Seq("requiredLabel"))
    assert(recordTag.decode(recordEncoded).toOption.get.child.label == "t")

    val renamed: XmlCodec[UseFieldRenamedRecordHolder] = XmlCodec.derived(using UseFieldRenamedRecordHolder.schema)
    val renamedEncoded: Xml.Element = renamed.encode(UseFieldRenamedRecordHolder(RequiredLabel("t")))
    assert(renamedEncoded.childElements.map(_.getName.qName) == Seq("alias"))
    assert(renamed.decode(renamedEncoded).toOption.get.child.label == "t")

    val variant: XmlCodec[UseFieldVariantHolder] = XmlCodec.derived(using UseFieldVariantHolder.schema)
    val variantEncoded: Xml.Element = variant.encode(UseFieldVariantHolder(Positive(1)))
    assert(variantEncoded.childElements.map(_.getName.qName) == Seq("positive"))
    assert(variant.decode(parse("<UseFieldVariantHolder><positive n=\"1\"/></UseFieldVariantHolder>")).toOption.get.part == Positive(1))
    assert(variant.decode(parse("<UseFieldVariantHolder><part><positive n=\"1\"/></part></UseFieldVariantHolder>")).isLeft)

    val identity: XmlCodec[UseFieldIdentityHolder] = XmlCodec.derived(using UseFieldIdentityHolder.schema)
    val identityEncoded: Xml.Element = identity.encode(UseFieldIdentityHolder(Xml.element("p").setText("a")))
    assert(identityEncoded.childElements.map(_.getName.qName) == Seq("tree"))
    assert(identity.decode(identityEncoded).toOption.get.tree.getText == "a")
  }

  test("Include requires Seq, List, or Vector of String") {
    val stringError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using IncludeOnString.schema)
    }
    assert(stringError.getMessage.contains("IncludeOnString.hrefs"), stringError.getMessage)
    assert(stringError.getMessage.contains("String"), stringError.getMessage)

    val setError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using IncludeOnSet.schema)
    }
    assert(setError.getMessage.contains("IncludeOnSet.hrefs"), setError.getMessage)
    assert(setError.getMessage.contains("Set"), setError.getMessage)

    val seqCodec: XmlCodec[IncludeDoc] = XmlCodec.derived(using IncludeDoc.schema)
    val seqXml: String =
      """<IncludeDoc><includeChild n="1"/><xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="a.xml"/></IncludeDoc>"""
    assert(seqCodec.decode(parse(seqXml)).toOption.get.hrefs == Seq("a.xml"))

    val listCodec: XmlCodec[IncludeListDoc] = XmlCodec.derived(using IncludeListDoc.schema)
    val listDecoded: IncludeListDoc = listCodec.decode(parse(
      """<IncludeListDoc><xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="b.xml"/></IncludeListDoc>"""
    )).toOption.get
    assert(listDecoded.hrefs == List("b.xml"))
    val listEncoded: Xml.Element = listCodec.encode(IncludeListDoc(List("b.xml")))
    assert(listCodec.decode(listEncoded).toOption.get.hrefs == List("b.xml"))

    val vectorCodec: XmlCodec[IncludeVectorDoc] = XmlCodec.derived(using IncludeVectorDoc.schema)
    val vectorDecoded: IncludeVectorDoc = vectorCodec.decode(parse(
      """<IncludeVectorDoc><xi:include xmlns:xi="http://www.w3.org/2001/XInclude" href="c.xml"/></IncludeVectorDoc>"""
    )).toOption.get
    assert(vectorDecoded.hrefs == Vector("c.xml"))
    val vectorEncoded: Xml.Element = vectorCodec.encode(IncludeVectorDoc(Vector("c.xml")))
    assert(vectorCodec.decode(vectorEncoded).toOption.get.hrefs == Vector("c.xml"))
  }

  test("derived encodeNamed rejects a non-NCName name") {
    val recordCodec: XmlCodec[Language] = XmlCodec.derived(using Language.schema)
    val recordError: XmlError = intercept[XmlError] {
      recordCodec.encodeNamed("a b", Language("ru"))
    }
    assert(recordError.getMessage.contains("a b"), recordError.getMessage)

    val seqCodec: XmlCodec[Seq[String]] = XmlCodec.derived(using SeqStringHolder.seqSchema)
    val seqError: XmlError = intercept[XmlError] {
      seqCodec.encodeNamed("a b", Seq("x"))
    }
    assert(seqError.getMessage.contains("a b"), seqError.getMessage)

    val primitiveCodec: XmlCodec[String] = XmlCodec.derived(using Schema[String])
    val primitiveError: XmlError = intercept[XmlError] {
      primitiveCodec.encodeNamed("a b", "x")
    }
    assert(primitiveError.getMessage.contains("a b"), primitiveError.getMessage)

    val identityError: XmlError = intercept[XmlError] {
      XmlCodec.elementCodec.encodeNamed("a b", Xml.element("p"))
    }
    assert(identityError.getMessage.contains("a b"), identityError.getMessage)

    val enumCodec: XmlCodec[TaggedKind] = XmlCodec.derived(using TaggedKind.schema)
    val enumError: XmlError = intercept[XmlError] {
      enumCodec.encodeNamed("a b", TaggedKind.person)
    }
    assert(enumError.getMessage.contains("a b"), enumError.getMessage)

    val variantCodec: XmlCodec[Shape] = XmlCodec.derived(using Shape.schema)
    val variantError: XmlError = intercept[XmlError] {
      variantCodec.encodeNamed("a b", Shape.Circle(1))
    }
    assert(variantError.getMessage.contains("a b"), variantError.getMessage)
    val variantNamed: Xml.Element = variantCodec.encodeNamed("wrapper", Shape.Circle(1))
    assert(variantNamed.getName.localName.equalsIgnoreCase("circle"), variantNamed.getName.qName)
    val unknownCase: Either[XmlError, Shape] = variantCodec.decode(parse("<triangle/>"))
    assert(unknownCase.swap.toOption.get.getMessage.contains("Unknown variant case: triangle"))
    assert(unknownCase.swap.toOption.get.getMessage.contains("circle"))
    assert(unknownCase.swap.toOption.get.getMessage.contains("square"))
  }

  test("non-NCName attribute, child, alias, tag, and derived element fail") {
    val attributeError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using BadAttributeName.schema)
    }
    assert(attributeError.getMessage.contains("NCName"), attributeError.getMessage)

    val childError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using BadChildName.schema)
    }
    assert(childError.getMessage.contains("NCName"), childError.getMessage)

    val elementError: XmlError = intercept[XmlError] {
      XmlCodec.derived(element = "1bad")(using Language.schema)
    }
    assert(elementError.getMessage.contains("NCName"), elementError.getMessage)

    val aliasError: XmlError = intercept[XmlError] {
      XmlCodec.derived(using BadAliasName.schema)
    }
    assert(aliasError.getMessage.contains("NCName"), aliasError.getMessage)
  }

  test("XmlTag.toName outside names fails encode") {
    val codec: XmlCodec[BadTagHolder] = XmlCodec.derived("kind", BadTagHolder.badTag)(using BadTagHolder.schema)
    val error: XmlError = intercept[XmlError] {
      codec.encode(BadTagHolder(BadTagKind.One))
    }
    assert(error.getMessage.contains("toName"), error.getMessage)
  }

  test("record with a Map field fails derivation and names the field") {
    val error: XmlError = intercept[XmlError] {
      XmlCodec.derived(using MapHolder.schema)
    }
    assert(error.getMessage.contains("MapHolder.attrs"), error.getMessage)
    assert(error.getMessage.contains("is not supported"), error.getMessage)
  }

  test("record with a DynamicValue field fails derivation and names the field") {
    val error: XmlError = intercept[XmlError] {
      XmlCodec.derived(using DynamicHolder.schema)
    }
    assert(error.getMessage.contains("DynamicHolder.value"), error.getMessage)
    assert(error.getMessage.contains("is not supported"), error.getMessage)
  }

  test("top-level Map derivation fails eagerly") {
    val error: XmlError = intercept[XmlError] {
      XmlCodec.derived[Map[String, String]]
    }
    assert(error.getMessage.contains("is not supported"), error.getMessage)
    assert(error.getMessage.contains("Map"), error.getMessage)
  }

  test("hand-written Map codec passed to derived still binds the field") {
    val codec: XmlCodec[MapHolder] = XmlCodec.derived(MapHolder.mapCodec)(using MapHolder.schema)
    val decoded: MapHolder = codec.decode(parse("""<MapHolder><attrs lang="he" n="1"/></MapHolder>""")).toOption.get
    assert(decoded.attrs == Map("lang" -> "he", "n" -> "1"))
    val encoded: Xml.Element = codec.encode(MapHolder(Map("lang" -> "he")))
    assert(encoded.childElements.map(_.getName.qName) == Seq("attrs"))
    assert(encoded.childElements.head.get("lang").contains("he"))
  }

  test("top-level Instant, LocalDate, and UUID derivation fails eagerly") {
    val instant: XmlError = intercept[XmlError] {
      XmlCodec.derived[java.time.Instant]
    }
    assert(instant.getMessage.contains("is not supported"), instant.getMessage)
    assert(instant.getMessage.contains("java.time.Instant"), instant.getMessage)
    val localDate: XmlError = intercept[XmlError] {
      XmlCodec.derived[java.time.LocalDate]
    }
    assert(localDate.getMessage.contains("is not supported"), localDate.getMessage)
    assert(localDate.getMessage.contains("java.time.LocalDate"), localDate.getMessage)
    val uuid: XmlError = intercept[XmlError] {
      XmlCodec.derived[java.util.UUID]
    }
    assert(uuid.getMessage.contains("is not supported"), uuid.getMessage)
    assert(uuid.getMessage.contains("java.util.UUID"), uuid.getMessage)
  }

  test("record with an Instant field fails derivation and names the field") {
    val error: XmlError = intercept[XmlError] {
      XmlCodec.derived(using InstantHolder.schema)
    }
    assert(error.getMessage.contains("InstantHolder.at"), error.getMessage)
    assert(error.getMessage.contains("is not supported"), error.getMessage)
  }

  test("hand-written Instant codec passed to derived still binds the field") {
    val codec: XmlCodec[InstantHolder] = XmlCodec.derived(InstantHolder.instantCodec)(using InstantHolder.schema)
    val decoded: InstantHolder = codec.decode(parse("""<InstantHolder at="2026-12-22T00:00:00Z"/>""")).toOption.get
    assert(decoded.at.equals(java.time.Instant.parse("2026-12-22T00:00:00Z")))
    val encoded: Xml.Element = codec.encode(InstantHolder(java.time.Instant.parse("2026-12-22T00:00:00Z")))
    assert(encoded.get("at").contains("2026-12-22T00:00:00Z"))
  }

  test("prefixed attribute decode rejects conflicting namespace URI and encodeNamed rejects conflicting prefix") {
    val linked: XmlCodec[XlinkHref] = XmlCodec.derived(using XlinkHref.schema)
    val rejected: Either[XmlError, XlinkHref] = linked.decode(parse(
      """<XlinkHref xmlns:xlink="http://example.com/other" xlink:href="a.xml"/>"""
    ))
    assert(rejected.isLeft, rejected.toString)

    val nsCodec: XmlCodec[NsBox] = XmlCodec.derived(using NsBox.schema)
    val err: XmlError = intercept[XmlError](nsCodec.encodeNamed("other:box", NsBox("1")))
    assert(err.getMessage.contains("conflicts with configured prefix"), err.getMessage)
    assert(nsCodec.encodeNamed("ex:box", NsBox("1")).getName.qName == "ex:box")
  }

  test("mutually recursive records derive and round-trip") {
    val codec: XmlCodec[MutualA] = XmlCodec.derived
    val value: MutualA = MutualA("a1", MutualB("b1", Some(MutualA("a2", MutualB("b2", None)))))
    val encoded: Xml.Element = codec.encode(value)
    assert(codec.decode(encoded) == Right(value))
  }

  test("wrapper forwards isIdentity and keeps its own elementName") {
    val codec: XmlCodec[WrappedTreeHolder] = XmlCodec.derived
    val raw: Xml.Element = Xml.element("content").setText("hi")
    val holder: WrappedTreeHolder = WrappedTreeHolder(WrappedTree(raw))
    val encoded: Xml.Element = codec.encode(holder)
    assert(encoded.childNamed("content").isDefined, encoded)
    assert(codec.decode(encoded) == Right(holder))
  }

  test("@Modifier.config(XmlCodec.Element, UseFieldName) binds a primitive as a child element") {
    val codec: XmlCodec[ElementFieldPrimitive] = XmlCodec.derived
    val value: ElementFieldPrimitive = ElementFieldPrimitive(Some("hello"))
    val encoded: Xml.Element = codec.encode(value)
    assert(encoded.get("comment").isEmpty)
    assert(encoded.childNamed("comment").map(_.getText).contains("hello"))
    assert(codec.decode(encoded) == Right(value))
  }

final case class Language(
  ident: String
) derives CanEqual
object Language:
  given schema: Schema[Language] = Schema.derived

final case class LangUsage(
  @Modifier.config(XmlCodec.Element, "language") languages: Seq[Language]
) derives CanEqual
object LangUsage:
  given schema: Schema[LangUsage] = Schema.derived

final case class EntityName(
  id: Option[String] = None,
  ref: Option[String] = None,
  @Modifier.config(XmlCodec.Text, "") name: String
) derives CanEqual
object EntityName:
  given schema: Schema[EntityName] = Schema.derived

final case class Flag(
  on: Boolean
) derives CanEqual
object Flag:
  given schema: Schema[Flag] = Schema.derived

final case class Box(
  n: String
) derives CanEqual
object Box:
  given schema: Schema[Box] = Schema.derived

final case class DupAttr(
  ident: String,
  @Modifier.rename("ident") other: String
) derives CanEqual
object DupAttr:
  given schema: Schema[DupAttr] = Schema.derived

final case class TwoAttrs(
  ident: String,
  other: String
) derives CanEqual
object TwoAttrs:
  given schema: Schema[TwoAttrs] = Schema.derived

final case class AttrAlias(
  @Modifier.alias("ident") id: String
) derives CanEqual
object AttrAlias:
  given schema: Schema[AttrAlias] = Schema.derived

final case class ExplicitAttrAlias(
  @Modifier.config(XmlCodec.Attribute, "id")
  @Modifier.alias("ident")
  key: String
) derives CanEqual
object ExplicitAttrAlias:
  given schema: Schema[ExplicitAttrAlias] = Schema.derived

final case class RenamedAttrAlias(
  @Modifier.rename("n")
  @Modifier.alias("ident")
  label: String
) derives CanEqual
object RenamedAttrAlias:
  given schema: Schema[RenamedAttrAlias] = Schema.derived

final case class TwoAttrAlias(
  @Modifier.alias("ident")
  @Modifier.alias("key")
  id: String
) derives CanEqual
object TwoAttrAlias:
  given schema: Schema[TwoAttrAlias] = Schema.derived

final case class OptionalAttrAlias(
  @Modifier.alias("ident") id: Option[String] = None
) derives CanEqual
object OptionalAttrAlias:
  given schema: Schema[OptionalAttrAlias] = Schema.derived

final case class AliasAttrCollision(
  @Modifier.alias("other") id: String,
  other: String
) derives CanEqual
object AliasAttrCollision:
  given schema: Schema[AliasAttrCollision] = Schema.derived

final case class Heading(n: String) derives CanEqual
object Heading:
  given schema: Schema[Heading] = Schema.derived

final case class PrimAliasChild(
  @Modifier.config(XmlCodec.Element, "")
  @Modifier.alias("aka")
  title: String
) derives CanEqual
object PrimAliasChild:
  given schema: Schema[PrimAliasChild] = Schema.derived

final case class RecordAliasChild(
  @Modifier.alias("aka") title: Heading
) derives CanEqual
object RecordAliasChild:
  given schema: Schema[RecordAliasChild] = Schema.derived

final case class SeqAliasChild(
  @Modifier.alias("aka") items: Seq[ChildItem] = Seq.empty
) derives CanEqual
object SeqAliasChild:
  given schema: Schema[SeqAliasChild] = Schema.derived

final case class VariantAliasChild(
  @Modifier.alias("aka") part: Part
) derives CanEqual
object VariantAliasChild:
  given schema: Schema[VariantAliasChild] = Schema.derived

final case class IdentityAliasChild(
  @Modifier.alias("aka") body: Xml.Element
) derives CanEqual
object IdentityAliasChild:
  given schema: Schema[IdentityAliasChild] = Schema.derived

final case class OptionAliasChild(
  @Modifier.alias("aka") note: Option[Heading] = None
) derives CanEqual
object OptionAliasChild:
  given schema: Schema[OptionAliasChild] = Schema.derived

enum Colour derives CanEqual:
  case Red, Blue
object Colour:
  given schema: Schema[Colour] = Schema.derived

final case class ColourWrap(value: Colour) derives CanEqual
object ColourWrap:
  given schema: Schema[ColourWrap] =
    Colour.schema.transform(ColourWrap(_), _.value)(using TypeId.of[ColourWrap])

enum HttpName derives CanEqual:
  case HTTP, FTP
object HttpName:
  given schema: Schema[HttpName] = Schema.derived

enum ColourDto derives CanEqual:
  case RedDto, Blue
object ColourDto:
  given schema: Schema[ColourDto] = Schema.derived

enum ElementCase derives CanEqual:
  @Modifier.config(XmlCodec.Element, "crimson")
  case Red
  case Blue
object ElementCase:
  given schema: Schema[ElementCase] = Schema.derived

enum RenameCase derives CanEqual:
  @Modifier.rename("crimson")
  case Red
  case Blue
object RenameCase:
  given schema: Schema[RenameCase] = Schema.derived

enum BothCase derives CanEqual:
  @Modifier.rename("scarlet")
  @Modifier.config(XmlCodec.Element, "crimson")
  case Red
  case Blue
object BothCase:
  given schema: Schema[BothCase] = Schema.derived

final case class ColourHolder(kind: Colour) derives CanEqual
object ColourHolder:
  given schema: Schema[ColourHolder] = Schema.derived

final case class ColourAlias(
  @Modifier.alias("aka") kind: Colour
) derives CanEqual
object ColourAlias:
  given schema: Schema[ColourAlias] = Schema.derived

final case class ColourOption(kind: Option[Colour] = None) derives CanEqual
object ColourOption:
  given schema: Schema[ColourOption] = Schema.derived

final case class ColourSeq(kinds: Seq[Colour] = Seq.empty) derives CanEqual
object ColourSeq:
  given schema: Schema[ColourSeq] = Schema.derived

final case class ColourAttr(
  @Modifier.config(XmlCodec.Attribute, "kind")
  @Modifier.alias("colour")
  kind: Colour
) derives CanEqual
object ColourAttr:
  given schema: Schema[ColourAttr] = Schema.derived

final case class ColourText(
  @Modifier.config(XmlCodec.Text, "") kind: Colour
) derives CanEqual
object ColourText:
  given schema: Schema[ColourText] = Schema.derived

final case class TwoText(
  @Modifier.config(XmlCodec.Text, "") opening: String,
  @Modifier.config(XmlCodec.Text, "") closing: String
) derives CanEqual
object TwoText:
  given schema: Schema[TwoText] = Schema.derived

final case class TwoInclude(
  @Modifier.config(XmlCodec.Include, "") opening: Seq[String] = Seq.empty,
  @Modifier.config(XmlCodec.Include, "") closing: Seq[String] = Seq.empty
) derives CanEqual
object TwoInclude:
  given schema: Schema[TwoInclude] = Schema.derived

final case class TwoIncludeList(
  @Modifier.config(XmlCodec.Include, "") opening: List[String] = List.empty,
  @Modifier.config(XmlCodec.Include, "") closing: List[String] = List.empty
) derives CanEqual
object TwoIncludeList:
  given schema: Schema[TwoIncludeList] = Schema.derived

final case class TwoIncludeVector(
  @Modifier.config(XmlCodec.Include, "") opening: Vector[String] = Vector.empty,
  @Modifier.config(XmlCodec.Include, "") closing: Vector[String] = Vector.empty
) derives CanEqual
object TwoIncludeVector:
  given schema: Schema[TwoIncludeVector] = Schema.derived

final case class Count(
  n: Int
) derives CanEqual
object Count:
  given schema: Schema[Count] = Schema.derived

final case class TextCount(
  @Modifier.config(XmlCodec.Text, "") n: Int
) derives CanEqual
object TextCount:
  given schema: Schema[TextCount] = Schema.derived

final case class CountBag(
  counts: Seq[Count]
) derives CanEqual
object CountBag:
  given schema: Schema[CountBag] = Schema.derived

final case class Text(
  lang: Option[String],
  body: Xml.Element
) derives CanEqual
object Text:
  given schema: Schema[Text] = Schema.derived

sealed trait Part derives CanEqual
final case class Positive(n: Int) extends Part derives CanEqual
final case class Negative(n: Int) extends Part derives CanEqual
object Part:
  given schema: Schema[Part] = Schema.derived

final case class Lesson(parts: Seq[Part]) derives CanEqual
object Lesson:
  given schema: Schema[Lesson] = Schema.derived

@Modifier.config(XmlCodec.Element, "chapter")
final case class InlinedChapter(n: Int) derives CanEqual
object InlinedChapter:
  given schema: Schema[InlinedChapter] = Schema.derived

final case class InlinedBook(chapters: Seq[InlinedChapter]) derives CanEqual
object InlinedBook:
  given schema: Schema[InlinedBook] = Schema.derived
  val codec: XmlCodec[InlinedBook] = XmlCodec.derived

@Modifier.config(XmlCodec.Element, "ignored")
final case class RenamedRoot(n: Int) derives CanEqual
object RenamedRoot:
  given schema: Schema[RenamedRoot] = Schema.derived
  val codec: XmlCodec[RenamedRoot] = XmlCodec.derived(element = "root")

final case class Named(
  @Modifier.config(XmlCodec.Attribute, "xml:id") id: Option[String],
  @Modifier.config(XmlCodec.Text, "") name: String
) derives CanEqual
object Named:
  given schema: Schema[Named] = Schema.derived

final case class PlainAttrs(id: String, lang: String) derives CanEqual
object PlainAttrs:
  given schema: Schema[PlainAttrs] = Schema.derived

@Modifier.config(XmlCodec.IgnoreUnknown, "")
final case class OpenAttrs(id: String, lang: String) derives CanEqual
object OpenAttrs:
  given schema: Schema[OpenAttrs] = Schema.derived

final case class XlinkHref(
  @Modifier.config(XmlCodec.Attribute, "xlink:href") href: String
) derives CanEqual
object XlinkHref:
  given schema: Schema[XlinkHref] = Schema.derived

final case class XiHref(
  @Modifier.config(XmlCodec.Attribute, "xi:href") href: String
) derives CanEqual
object XiHref:
  given schema: Schema[XiHref] = Schema.derived

final case class IncludeGrandchild(n: String) derives CanEqual
object IncludeGrandchild:
  given schema: Schema[IncludeGrandchild] = Schema.derived

final case class IncludeChild(
  n: String,
  includeGrandchild: Option[IncludeGrandchild] = None
) derives CanEqual
object IncludeChild:
  given schema: Schema[IncludeChild] = Schema.derived

final case class IncludeDoc(
  includeChild: IncludeChild,
  @Modifier.config(XmlCodec.Include, "") hrefs: Seq[String] = Seq.empty
) derives CanEqual
object IncludeDoc:
  given schema: Schema[IncludeDoc] = Schema.derived

final case class IncludeBody(
  body: Xml.Element,
  @Modifier.config(XmlCodec.Include, "") hrefs: Seq[String] = Seq.empty
) derives CanEqual
object IncludeBody:
  given schema: Schema[IncludeBody] = Schema.derived

@Modifier.config(XmlCodec.NamespaceUri, "http://example.com/ns")
@Modifier.config(XmlCodec.NamespacePrefix, "ex")
final case class NsBox(
  n: String
) derives CanEqual
object NsBox:
  given schema: Schema[NsBox] = Schema.derived

final case class Title(@Modifier.config(XmlCodec.Text, "") value: String) derives CanEqual
object Title:
  given schema: Schema[Title] = Schema.derived

final case class Book(title: Option[Title]) derives CanEqual
object Book:
  given schema: Schema[Book] = Schema.derived

@Modifier.config(XmlCodec.IgnoreUnknown, "")
final case class OpenDoc(
  n: String,
  title: Option[Xml.Element] = None,
  @Modifier.config(XmlCodec.Include, "") hrefs: Seq[String] = Seq.empty
) derives CanEqual
object OpenDoc:
  given schema: Schema[OpenDoc] = Schema.derived

enum TaggedKind derives CanEqual:
  case person, place
object TaggedKind:
  given schema: Schema[TaggedKind] = Schema.derived
  val asList: XmlTag[TaggedKind] = XmlTag(
    _.toString,
    name => TaggedKind.values.find(_.toString == name),
    TaggedKind.values.map(_.toString).toSeq
  )

final case class TaggedItem(
  kind: TaggedKind,
  n: String
) derives CanEqual
object TaggedItem:
  given schema: Schema[TaggedItem] = Schema.derived
  val codec: XmlCodec[TaggedItem] = XmlCodec.derived[TaggedItem, TaggedKind]("kind", TaggedKind.asList)

final case class TaggedIndex(items: Seq[TaggedItem] = Seq.empty) derives CanEqual
object TaggedIndex:
  given schema: Schema[TaggedIndex] = Schema.derived
  val codec: XmlCodec[TaggedIndex] = XmlCodec.derived(TaggedItem.codec)

@Modifier.config(XmlCodec.IgnoreUnknown, "")
final case class DayDoc(
  n: String,
  torah: Seq[Xml.Element] = Seq.empty,
  maftir: Seq[Xml.Element] = Seq.empty,
  haftarah: Seq[Xml.Element] = Seq.empty
) derives CanEqual
object DayDoc:
  given schema: Schema[DayDoc] = Schema.derived

final case class Node(
  n: String,
  children: Seq[Node] = Seq.empty
) derives CanEqual
object Node:
  given schema: Schema[Node] = Schema.derived
  val codec: XmlCodec[Node] = XmlCodec.derived(element = "node")

final case class PlainIndex(items: Seq[TaggedItem] = Seq.empty) derives CanEqual
object PlainIndex:
  given schema: Schema[PlainIndex] = Schema.derived
  val codec: XmlCodec[PlainIndex] = XmlCodec.derived

final case class AttrDefault(
  label: String,
  count: Option[Int],
  @Modifier.config(XmlCodec.Element, "comment") comment: Option[String],
  note: Option[Xml.Element],
  tags: Seq[String]
) derives CanEqual
object AttrDefault:
  given schema: Schema[AttrDefault] = Schema.derived

final case class RequiredLabel(label: String) derives CanEqual
object RequiredLabel:
  given schema: Schema[RequiredLabel] = Schema.derived

final case class RenamedLabel(@Modifier.rename("n") label: String) derives CanEqual
object RenamedLabel:
  given schema: Schema[RenamedLabel] = Schema.derived

final case class TransientRow(
  n: Int,
  @Modifier.transient() isCollection: Boolean = false,
  @Modifier.encodeTransient() note: Option[String] = None
) derives CanEqual
object TransientRow:
  given schema: Schema[TransientRow] = Schema.derived

final case class ChapterDto(n: Int) derives CanEqual
object ChapterDto:
  given schema: Schema[ChapterDto] = Schema.derived

final case class NumberedSpan(
  n: Int,
  from: Option[String] = None
) derives CanEqual
object NumberedSpan:
  given schema: Schema[NumberedSpan] = Schema.derived

final case class NumberedSpans(
  @Modifier.config(XmlCodec.Element, "day") days: Seq[NumberedSpan] = Seq.empty,
  @Modifier.config(XmlCodec.Element, "weekDay") weekDays: Seq[NumberedSpan] = Seq.empty
) derives CanEqual
object NumberedSpans:
  given schema: Schema[NumberedSpans] = Schema.derived

final case class NumberedSpanBag(
  spans: Seq[NumberedSpan] = Seq.empty
) derives CanEqual
object NumberedSpanBag:
  given schema: Schema[NumberedSpanBag] = Schema.derived

final case class ChildItem(n: String) derives CanEqual
object ChildItem:
  given schema: Schema[ChildItem] = Schema.derived

final case class DupSeqBag(
  left: Seq[ChildItem] = Seq.empty,
  right: Seq[ChildItem] = Seq.empty
) derives CanEqual
object DupSeqBag:
  given schema: Schema[DupSeqBag] = Schema.derived

final case class DupSeqConfigured(
  @Modifier.config(XmlCodec.Element, "item") left: Seq[ChildItem] = Seq.empty,
  @Modifier.config(XmlCodec.Element, "item") right: Seq[ChildItem] = Seq.empty
) derives CanEqual
object DupSeqConfigured:
  given schema: Schema[DupSeqConfigured] = Schema.derived

final case class SeqThenItem(
  rest: Seq[ChildItem] = Seq.empty,
  head: ChildItem
) derives CanEqual
object SeqThenItem:
  given schema: Schema[SeqThenItem] = Schema.derived

final case class DupSeqAlias(
  @Modifier.alias("item") left: Seq[ChildItem] = Seq.empty,
  @Modifier.config(XmlCodec.Element, "item") right: Seq[ChildItem] = Seq.empty
) derives CanEqual
object DupSeqAlias:
  given schema: Schema[DupSeqAlias] = Schema.derived

final case class DupSeqPrefixed(
  left: Seq[ChildItem] = Seq.empty,
  @Modifier.config(XmlCodec.Element, "tei:childItem") right: Seq[ChildItem] = Seq.empty
) derives CanEqual
object DupSeqPrefixed:
  given schema: Schema[DupSeqPrefixed] = Schema.derived

final case class ChildPair(first: ChildItem, second: ChildItem) derives CanEqual
object ChildPair:
  given schema: Schema[ChildPair] = Schema.derived

final case class ChildMixed(
  head: ChildItem,
  rest: Seq[ChildItem] = Seq.empty
) derives CanEqual
object ChildMixed:
  given schema: Schema[ChildMixed] = Schema.derived

final case class BadConfig(
  @Modifier.config("xml.nope", "") n: String
) derives CanEqual
object BadConfig:
  given schema: Schema[BadConfig] = Schema.derived

final case class ExplicitQName(
  @Modifier.config(XmlCodec.Attribute, "pageType")
  @Modifier.rename("renamed")
  pageTypeName: String
) derives CanEqual
object ExplicitQName:
  given schema: Schema[ExplicitQName] = Schema.derived

final case class MapHolder(
  attrs: Map[String, String]
) derives CanEqual
object MapHolder:
  given schema: Schema[MapHolder] = Schema.derived
  val mapCodec: XmlCodec[Map[String, String]] = new XmlCodec[Map[String, String]]:
    override def registeredType: Option[TypeId[?]] = Some(TypeId.of[Map[String, String]])
    override def elementName: String = "attrs"
    override def unsafeDecode(element: Xml.Element): Map[String, String] =
      element.getAttributes.iterator.map((name, value) => name.qName -> value).toMap
    override def encodeNamed(name: String, value: Map[String, String]): Xml.Element =
      Xml.element(name, value.toSeq, Seq.empty)

final case class DynamicHolder(
  value: DynamicValue
) derives CanEqual
object DynamicHolder:
  given schema: Schema[DynamicHolder] = Schema.derived

final case class SetHolder(items: Set[String]) derives CanEqual
object SetHolder:
  given schema: Schema[SetHolder] = Schema.derived

final case class ArrayHolder(items: Array[String])
object ArrayHolder:
  given schema: Schema[ArrayHolder] = Schema.derived

final case class IArrayHolder(items: IArray[String])
object IArrayHolder:
  given schema: Schema[IArrayHolder] = Schema.derived

final case class ArraySeqHolder(items: ArraySeq[String]) derives CanEqual
object ArraySeqHolder:
  given schema: Schema[ArraySeqHolder] = Schema.derived

final case class SeqOptionHolder(items: Seq[Option[String]]) derives CanEqual
object SeqOptionHolder:
  given schema: Schema[SeqOptionHolder] = Schema.derived
  given seqOptionSchema: Schema[Seq[Option[String]]] = Schema.derived
  val seqOptionCodec: XmlCodec[Seq[Option[String]]] = new XmlCodec[Seq[Option[String]]]:
    override def registeredType: Option[TypeId[?]] = Some(TypeId.of[Seq[Option[String]]])
    override def elementName: String = "items"
    override def isRecordLike: Boolean = true
    override def unsafeDecode(element: Xml.Element): Seq[Option[String]] =
      Seq(Some(element.getText))
    override def encodeNamed(name: String, value: Seq[Option[String]]): Xml.Element =
      Xml.element(name, Seq.empty, Seq(Xml.text(value.flatten.mkString)))
    override def encode(value: Seq[Option[String]]): Xml.Element = encodeNamed(elementName, value)
  val plainSeqOptionCodec: XmlCodec[Seq[Option[String]]] = new XmlCodec[Seq[Option[String]]]:
    override def registeredType: Option[TypeId[?]] = Some(TypeId.of[Seq[Option[String]]])
    override def elementName: String = "items"
    override def unsafeDecode(element: Xml.Element): Seq[Option[String]] =
      Seq(Some(element.getText))
    override def encodeNamed(name: String, value: Seq[Option[String]]): Xml.Element =
      Xml.element(name, Seq.empty, Seq(Xml.text(value.flatten.mkString)))
    override def encode(value: Seq[Option[String]]): Xml.Element = encodeNamed(elementName, value)

final case class SeqOptionDefaultHolder(
  items: Seq[Option[String]] = Seq(Some("default"))
) derives CanEqual
object SeqOptionDefaultHolder:
  given schema: Schema[SeqOptionDefaultHolder] = Schema.derived

final case class TransientSeqOptionHolder(
  @Modifier.transient() items: Seq[Option[String]] = Seq(Some("kept"))
) derives CanEqual
object TransientSeqOptionHolder:
  given schema: Schema[TransientSeqOptionHolder] = Schema.derived

final case class RenamedSeqOptionHolder(
  @Modifier.rename("vals") items: Seq[Option[String]]
) derives CanEqual
object RenamedSeqOptionHolder:
  given schema: Schema[RenamedSeqOptionHolder] = Schema.derived

final case class ElementSeqOptionHolder(
  @Modifier.config(XmlCodec.Element, "vals") items: Seq[Option[String]]
) derives CanEqual
object ElementSeqOptionHolder:
  given schema: Schema[ElementSeqOptionHolder] = Schema.derived

final case class SeqOptionIntHolder(items: Seq[Option[Int]]) derives CanEqual
object SeqOptionIntHolder:
  given schema: Schema[SeqOptionIntHolder] = Schema.derived

final case class ListOptionHolder(items: List[Option[String]]) derives CanEqual
object ListOptionHolder:
  given schema: Schema[ListOptionHolder] = Schema.derived

final case class VectorOptionHolder(items: Vector[Option[String]]) derives CanEqual
object VectorOptionHolder:
  given schema: Schema[VectorOptionHolder] = Schema.derived

final case class NestedSeqOptionHolder(items: Seq[Seq[Option[String]]]) derives CanEqual
object NestedSeqOptionHolder:
  given schema: Schema[NestedSeqOptionHolder] = Schema.derived

final case class SetOptionHolder(items: Set[Option[String]]) derives CanEqual
object SetOptionHolder:
  given schema: Schema[SetOptionHolder] = Schema.derived

final case class ArrayOptionHolder(items: Array[Option[String]])
object ArrayOptionHolder:
  given schema: Schema[ArrayOptionHolder] = Schema.derived

final case class ChunkOptionHolder(items: zio.blocks.chunk.Chunk[Option[String]]) derives CanEqual
object ChunkOptionHolder:
  given schema: Schema[ChunkOptionHolder] = Schema.derived

final case class IndexedSeqOptionHolder(items: IndexedSeq[Option[String]]) derives CanEqual
object IndexedSeqOptionHolder:
  given schema: Schema[IndexedSeqOptionHolder] = Schema.derived

final case class IArrayOptionHolder(items: IArray[Option[String]])
object IArrayOptionHolder:
  given schema: Schema[IArrayOptionHolder] = Schema.derived

final case class ArraySeqOptionHolder(items: ArraySeq[Option[String]]) derives CanEqual
object ArraySeqOptionHolder:
  given schema: Schema[ArraySeqOptionHolder] = Schema.derived

final case class AttributeSeqStringHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: Seq[String]
) derives CanEqual
object AttributeSeqStringHolder:
  given schema: Schema[AttributeSeqStringHolder] = Schema.derived

final case class AttributeSeqIntHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: Seq[Int]
) derives CanEqual
object AttributeSeqIntHolder:
  given schema: Schema[AttributeSeqIntHolder] = Schema.derived

final case class AttributeSeqRecordHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: Seq[RequiredLabel]
) derives CanEqual
object AttributeSeqRecordHolder:
  given schema: Schema[AttributeSeqRecordHolder] = Schema.derived

final case class AttributeListHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: List[String]
) derives CanEqual
object AttributeListHolder:
  given schema: Schema[AttributeListHolder] = Schema.derived

final case class AttributeVectorHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: Vector[String]
) derives CanEqual
object AttributeVectorHolder:
  given schema: Schema[AttributeVectorHolder] = Schema.derived

final case class AttributeIndexedSeqHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: IndexedSeq[String]
) derives CanEqual
object AttributeIndexedSeqHolder:
  given schema: Schema[AttributeIndexedSeqHolder] = Schema.derived

final case class AttributeChunkHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: zio.blocks.chunk.Chunk[String]
) derives CanEqual
object AttributeChunkHolder:
  given schema: Schema[AttributeChunkHolder] = Schema.derived

final case class AttributeSetHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: Set[String]
) derives CanEqual
object AttributeSetHolder:
  given schema: Schema[AttributeSetHolder] = Schema.derived

final case class AttributeArrayHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: Array[String]
)
object AttributeArrayHolder:
  given schema: Schema[AttributeArrayHolder] = Schema.derived

final case class AttributeIArrayHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: IArray[String]
)
object AttributeIArrayHolder:
  given schema: Schema[AttributeIArrayHolder] = Schema.derived

final case class AttributeArraySeqHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: ArraySeq[String]
) derives CanEqual
object AttributeArraySeqHolder:
  given schema: Schema[AttributeArraySeqHolder] = Schema.derived

final case class AttributeOptionalSeqHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: Option[Seq[String]] = None
) derives CanEqual
object AttributeOptionalSeqHolder:
  given schema: Schema[AttributeOptionalSeqHolder] = Schema.derived

final case class AttributeSeqOptionHolder(
  @Modifier.config(XmlCodec.Attribute, "") items: Seq[Option[String]]
) derives CanEqual
object AttributeSeqOptionHolder:
  given schema: Schema[AttributeSeqOptionHolder] = Schema.derived

final case class ElementAndRenameHolder(
  @Modifier.rename("alias")
  @Modifier.config(XmlCodec.Element, "named")
  child: RequiredLabel
) derives CanEqual
object ElementAndRenameHolder:
  given schema: Schema[ElementAndRenameHolder] = Schema.derived

final case class UseFieldRecordHolder(
  @Modifier.config(XmlCodec.Element, XmlCodec.UseFieldName) child: RequiredLabel
) derives CanEqual
object UseFieldRecordHolder:
  given schema: Schema[UseFieldRecordHolder] = Schema.derived

final case class UseFieldRenamedRecordHolder(
  @Modifier.rename("alias")
  @Modifier.config(XmlCodec.Element, XmlCodec.UseFieldName)
  child: RequiredLabel
) derives CanEqual
object UseFieldRenamedRecordHolder:
  given schema: Schema[UseFieldRenamedRecordHolder] = Schema.derived

final case class UseFieldVariantHolder(
  @Modifier.config(XmlCodec.Element, XmlCodec.UseFieldName) part: Part
) derives CanEqual
object UseFieldVariantHolder:
  given schema: Schema[UseFieldVariantHolder] = Schema.derived

final case class UseFieldIdentityHolder(
  @Modifier.config(XmlCodec.Element, XmlCodec.UseFieldName) tree: Xml.Element
) derives CanEqual
object UseFieldIdentityHolder:
  given schema: Schema[UseFieldIdentityHolder] = Schema.derived

final case class IncludeOnString(
  @Modifier.config(XmlCodec.Include, "") hrefs: String
) derives CanEqual
object IncludeOnString:
  given schema: Schema[IncludeOnString] = Schema.derived

final case class IncludeOnSet(
  @Modifier.config(XmlCodec.Include, "") hrefs: Set[String]
) derives CanEqual
object IncludeOnSet:
  given schema: Schema[IncludeOnSet] = Schema.derived

final case class IncludeListDoc(
  @Modifier.config(XmlCodec.Include, "") hrefs: List[String] = List.empty
) derives CanEqual
object IncludeListDoc:
  given schema: Schema[IncludeListDoc] = Schema.derived

final case class IncludeVectorDoc(
  @Modifier.config(XmlCodec.Include, "") hrefs: Vector[String] = Vector.empty
) derives CanEqual
object IncludeVectorDoc:
  given schema: Schema[IncludeVectorDoc] = Schema.derived

final case class SeqStringHolder(items: Seq[String]) derives CanEqual
object SeqStringHolder:
  given schema: Schema[SeqStringHolder] = Schema.derived
  given seqSchema: Schema[Seq[String]] = Schema.derived

enum Shape derives CanEqual:
  case Circle(r: Int)
  case Square(s: Int)
object Shape:
  given schema: Schema[Shape] = Schema.derived

final case class WrappedShape(shape: Shape) derives CanEqual
object WrappedShape:
  given schema: Schema[WrappedShape] = Schema[Shape].transform(WrappedShape(_), _.shape)

final case class AttributeRecordHolder(
  @Modifier.config(XmlCodec.Attribute, "") child: RequiredLabel
) derives CanEqual
object AttributeRecordHolder:
  given schema: Schema[AttributeRecordHolder] = Schema.derived

final case class TextSeqHolder(
  @Modifier.config(XmlCodec.Text, "") items: Seq[String]
) derives CanEqual
object TextSeqHolder:
  given schema: Schema[TextSeqHolder] = Schema.derived

final case class TextRecordHolder(
  @Modifier.config(XmlCodec.Text, "") child: RequiredLabel
) derives CanEqual
object TextRecordHolder:
  given schema: Schema[TextRecordHolder] = Schema.derived

final case class AttributeShapeHolder(
  @Modifier.config(XmlCodec.Attribute, "") shape: Shape
) derives CanEqual
object AttributeShapeHolder:
  given schema: Schema[AttributeShapeHolder] = Schema.derived

final case class TextShapeHolder(
  @Modifier.config(XmlCodec.Text, "") shape: Shape
) derives CanEqual
object TextShapeHolder:
  given schema: Schema[TextShapeHolder] = Schema.derived

final case class AttributeOptionShapeHolder(
  @Modifier.config(XmlCodec.Attribute, "") shape: Option[Shape]
) derives CanEqual
object AttributeOptionShapeHolder:
  given schema: Schema[AttributeOptionShapeHolder] = Schema.derived

final case class TextOptionShapeHolder(
  @Modifier.config(XmlCodec.Text, "") shape: Option[Shape]
) derives CanEqual
object TextOptionShapeHolder:
  given schema: Schema[TextOptionShapeHolder] = Schema.derived

final case class AttributeWrappedShapeHolder(
  @Modifier.config(XmlCodec.Attribute, "") shape: WrappedShape
) derives CanEqual
object AttributeWrappedShapeHolder:
  given schema: Schema[AttributeWrappedShapeHolder] = Schema.derived

final case class TextWrappedShapeHolder(
  @Modifier.config(XmlCodec.Text, "") shape: WrappedShape
) derives CanEqual
object TextWrappedShapeHolder:
  given schema: Schema[TextWrappedShapeHolder] = Schema.derived

final case class AttributeTransformHolder(
  @Modifier.config(XmlCodec.Attribute, "") chapter: ChapterDto
) derives CanEqual
object AttributeTransformHolder:
  given schema: Schema[AttributeTransformHolder] = Schema.derived

final case class TextTransformHolder(
  @Modifier.config(XmlCodec.Text, "") chapter: ChapterDto
) derives CanEqual
object TextTransformHolder:
  given schema: Schema[TextTransformHolder] = Schema.derived

final case class OptionalSeqHolder(
  items: Option[Seq[String]] = None
) derives CanEqual
object OptionalSeqHolder:
  given schema: Schema[OptionalSeqHolder] = Schema.derived
  given optionSchema: Schema[Option[Seq[String]]] = Schema.derived
  val optionCodec: XmlCodec[Option[Seq[String]]] = new XmlCodec[Option[Seq[String]]]:
    override def registeredType: Option[TypeId[?]] = Some(TypeId.of[Option[Seq[String]]])
    override def elementName: String = "items"
    override def isRecordLike: Boolean = true
    override def unsafeDecode(element: Xml.Element): Option[Seq[String]] =
      Some(Seq(element.getText))
    override def encodeNamed(name: String, value: Option[Seq[String]]): Xml.Element =
      Xml.element(name, Seq.empty, Seq(Xml.text(value.getOrElse(Seq.empty).mkString)))
    override def encode(value: Option[Seq[String]]): Xml.Element = encodeNamed(elementName, value)

final case class TransientOptionalSeqHolder(
  @Modifier.transient() items: Option[Seq[String]] = Some(Seq("kept"))
) derives CanEqual
object TransientOptionalSeqHolder:
  given schema: Schema[TransientOptionalSeqHolder] = Schema.derived

final case class RenamedOptionalSeqHolder(
  @Modifier.rename("vals") items: Option[Seq[String]] = None
) derives CanEqual
object RenamedOptionalSeqHolder:
  given schema: Schema[RenamedOptionalSeqHolder] = Schema.derived

final case class ElementOptionalSeqHolder(
  @Modifier.config(XmlCodec.Element, "vals") items: Option[Seq[String]] = None
) derives CanEqual
object ElementOptionalSeqHolder:
  given schema: Schema[ElementOptionalSeqHolder] = Schema.derived

final case class OptionalListHolder(
  items: Option[List[String]] = None
) derives CanEqual
object OptionalListHolder:
  given schema: Schema[OptionalListHolder] = Schema.derived

final case class BadAttributeName(
  @Modifier.rename("1bad") ident: String
) derives CanEqual
object BadAttributeName:
  given schema: Schema[BadAttributeName] = Schema.derived

final case class BadChildName(
  @Modifier.rename("1bad") child: Language
) derives CanEqual
object BadChildName:
  given schema: Schema[BadChildName] = Schema.derived

final case class BadAliasName(
  @Modifier.alias("1bad") id: String
) derives CanEqual
object BadAliasName:
  given schema: Schema[BadAliasName] = Schema.derived

enum BadTagKind derives CanEqual:
  case One

final case class BadTagHolder(kind: BadTagKind) derives CanEqual
object BadTagHolder:
  given schema: Schema[BadTagHolder] = Schema.derived
  val badTag: XmlTag[BadTagKind] = XmlTag(
    toName = _ => "two",
    fromName = name => Option.when(name == "one")(BadTagKind.One),
    names = Seq("one")
  )

final class Dummy$Name

final case class InstantHolder(
  at: java.time.Instant
) derives CanEqual
object InstantHolder:
  given schema: Schema[InstantHolder] = Schema.derived
  val instantCodec: XmlCodec[java.time.Instant] = new XmlCodec[java.time.Instant]:
    override def registeredType: Option[TypeId[?]] = Some(TypeId.of[java.time.Instant])
    override def elementName: String = "instant"
    override def unsafeDecode(element: Xml.Element): java.time.Instant =
      unsafeDecodeText(element.getText)
    override def encodeNamed(name: String, value: java.time.Instant): Xml.Element =
      Xml.element(name, Seq.empty, Seq(Xml.text(value.toString)))
    override def unsafeDecodeText(text: String): java.time.Instant =
      java.time.Instant.parse(text.trim)
    override def encodeText(value: java.time.Instant): String = value.toString

final case class MutualA(n: String, b: MutualB) derives CanEqual
object MutualA:
  given schema: Schema[MutualA] = Schema.derived

final case class MutualB(n: String, a: Option[MutualA] = None) derives CanEqual
object MutualB:
  given schema: Schema[MutualB] = Schema.derived

final case class WrappedTree(element: Xml.Element) derives CanEqual
object WrappedTree:
  given schema: Schema[WrappedTree] =
    XmlTree.schema.transform(WrappedTree(_), _.element)(using TypeId.of[WrappedTree])

final case class WrappedTreeHolder(content: WrappedTree) derives CanEqual
object WrappedTreeHolder:
  given schema: Schema[WrappedTreeHolder] = Schema.derived

final case class ElementFieldPrimitive(
  @Modifier.config(XmlCodec.Element, XmlCodec.UseFieldName) comment: Option[String] = None
) derives CanEqual
object ElementFieldPrimitive:
  given schema: Schema[ElementFieldPrimitive] = Schema.derived

object CollideA:
  final case class Item(n: Int) derives CanEqual
  object Item:
    given schema: Schema[Item] = Schema.derived

object CollideB:
  final case class Item(n: String) derives CanEqual
  object Item:
    given schema: Schema[Item] = Schema.derived

final case class CollideAHolder(items: Seq[Option[CollideA.Item]]) derives CanEqual
object CollideAHolder:
  given schema: Schema[CollideAHolder] = Schema.derived
  val codec: XmlCodec[Seq[Option[CollideA.Item]]] = new XmlCodec[Seq[Option[CollideA.Item]]]:
    override def registeredType: Option[TypeId[?]] = Some(TypeId.of[Seq[Option[CollideA.Item]]])
    override def elementName: String = "items"
    override def isRecordLike: Boolean = true
    override def unsafeDecode(element: Xml.Element): Seq[Option[CollideA.Item]] =
      Seq(Some(CollideA.Item(element.getText.toInt)))
    override def encodeNamed(name: String, value: Seq[Option[CollideA.Item]]): Xml.Element =
      Xml.element(name, Seq.empty, Seq(Xml.text(value.flatten.map(_.n).mkString)))
    override def encode(value: Seq[Option[CollideA.Item]]): Xml.Element = encodeNamed(elementName, value)

final case class CollideBHolder(items: Seq[Option[CollideB.Item]]) derives CanEqual
object CollideBHolder:
  given schema: Schema[CollideBHolder] = Schema.derived
  val codec: XmlCodec[Seq[Option[CollideB.Item]]] = new XmlCodec[Seq[Option[CollideB.Item]]]:
    override def registeredType: Option[TypeId[?]] = Some(TypeId.of[Seq[Option[CollideB.Item]]])
    override def elementName: String = "items"
    override def isRecordLike: Boolean = true
    override def unsafeDecode(element: Xml.Element): Seq[Option[CollideB.Item]] =
      Seq(Some(CollideB.Item(element.getText)))
    override def encodeNamed(name: String, value: Seq[Option[CollideB.Item]]): Xml.Element =
      Xml.element(name, Seq.empty, Seq(Xml.text(value.flatten.map(_.n).mkString)))
    override def encode(value: Seq[Option[CollideB.Item]]): Xml.Element = encodeNamed(elementName, value)
