package org.podval.xml.adapters

import org.podval.xml.{XmlAst, XmlName, XmlNs}
import scala.annotation.unused
import scalatags.Text
import scalatags.generic.{Attr, AttrPair}
import scalatags.text.{Builder, Frag}

// XML AST for ScalaTags (Li Haoyi).
// `import org.podval.xml.adapters.ScalaTags` and `import ScalaTags.given` to convert
// (`element.to[ScalaTags.Element]`).
// Text has no comment, CDATA, or processing instruction. CDATA becomes text.
// `raw` is unparsed markup and is dropped.
// Text has no namespace scope; a URI is kept with an xmlns attribute.
// `nameOf` and `attributesOf` bind those foreign declarations.
// A declaration that disagrees with the name URI is rejected.
// Two names that share a prefix and disagree on URI are rejected.
// ScalaTags has no parser, so generating HTML wrappers for XML parsed from
// files is awkward (https://github.com/lihaoyi/scalatags/issues/102).
// A second HTML AST, including zio-blocks-html as a construction-only tree,
// has the same problem.
object ScalaTags extends XmlAst[Text.TypedTag[String]]:
  given ScalaTags.type = this

  override type Node = Frag

  private val stringAttr: scalatags.generic.AttrValue[Builder, String] = new Text.GenericAttr[String]

  override def text(text: String): Node = Text.StringFrag(text)

  override def cdata(text: String): Node = this.text(text)

  override def comment(text: String): Option[Node] = None

  override def processingInstruction(target: String, data: String): Option[Node] = None

  override def element(
    name: XmlName,
    attributes: Seq[(XmlName, String)],
    children: Nodes
  ): Element =
    val boundName: XmlName =
      if name.uri.isDefined then name else XmlNs.bindForeign(name, attributes, isAttribute = false)
    val boundAttrs: Seq[(XmlName, String)] = attributes.map: (attr, value) =>
      val bound: XmlName =
        if attr.uri.isDefined || attr.isXmlnsDeclaration then attr
        else XmlNs.bindForeign(attr, attributes, isAttribute = true)
      bound -> value
    XmlName.requireMatchingDeclarations(boundName, boundAttrs)
    val stored: Seq[(XmlName, String)] = boundAttrs ++ XmlName.xmlnsDeclarations(boundName, boundAttrs)
    val mods: Seq[Text.Modifier] = stored.map((attr, value) => attribute(attr.qName, value)) ++ children
    Text.TypedTag(tag = boundName.qName, modifiers = List(mods), void = false)

  override def foldNode[A](
    node: Node,
    element: Element => A,
    text: String => A,
    @unused cdata: String => A,
    @unused comment: String => A,
    @unused processingInstruction: (String, String) => A,
    unknown: => A
  ): A = node match
    case value: Element => element(value)
    case Text.StringFrag(value) => text(value)
    case _ => unknown

  override def nameOf(element: Element): XmlName =
    XmlNs.bindForeign(element.tag, rawAttributes(element), isAttribute = false)

  override def childrenOf(element: Element): Nodes =
    val builder: Builder = built(element)
    builder.children.iterator.take(builder.childIndex).toSeq

  override def attributesOf(element: Element): Seq[(XmlName, String)] =
    val builder: Builder = built(element)
    val strings: Seq[(String, String)] = builder.attrs.iterator.take(builder.attrIndex).map { (name, source) =>
      name -> attrValue(source)
    }.toSeq
    strings.map((name, value) => XmlNs.bindForeign(name, strings, isAttribute = true) -> value)

  private def rawAttributes(element: Element): Seq[(String, String)] =
    val builder: Builder = built(element)
    builder.attrs.iterator.take(builder.attrIndex).map { (name, source) =>
      name -> attrValue(source)
    }.toSeq

  // Scalatags rejects some legal XML names. `raw` skips that check.
  private def attribute(name: String, value: String): Text.Modifier =
    AttrPair(Attr(name, raw = true), value, stringAttr)

  // The builder arrays are the inspectable tree. `attrsString` escapes; read the raw sources.
  private def built(element: Element): Builder =
    val builder: Builder = new Builder()
    element.build(builder)
    builder

  private def attrValue(source: Builder.ValueSource): String = source match
    case Builder.GenericAttrValueSource(value) => value
    case Builder.StyleValueSource(style, value) => s"${style.cssName}: $value;"
    case Builder.ChainedAttributeValueSource(head, tail) => s"${attrValue(head)} ${attrValue(tail)}"
    case other =>
      val writer = new java.io.StringWriter
      other.appendAttrValue(writer)
      writer.toString
