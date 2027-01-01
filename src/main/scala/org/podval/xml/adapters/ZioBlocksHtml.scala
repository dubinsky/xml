package org.podval.xml.adapters

import org.podval.xml.{XmlAst, XmlName, XmlNs}
import scala.annotation.unused
import zio.blocks.chunk.Chunk
import zio.blocks.html.Dom as XML

// XML AST for ZIO Blocks HTML.
// `import org.podval.xml.adapters.ZioBlocksHtml` and `import ZioBlocksHtml.given` to convert
// (`element.to[ZioBlocksHtml.Element]`).
// HTML has no namespace scope; a URI is kept with an xmlns attribute.
// `nameOf` and `attributesOf` bind those foreign declarations.
// A declaration that disagrees with the name URI is rejected.
// Two names that share a prefix and disagree on URI are rejected.
object ZioBlocksHtml extends XmlAst[XML.Element]:
  given ZioBlocksHtml.type = this

  override type Node = XML

  override def text(text: String): Node = XML.text(text)

  // HTML has no CDATA; the writer encodes `&` and `<` in the text.
  override def cdata(text: String): Node = ZioBlocksHtml.text(text)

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
    XML.Element.Generic(
      tag = boundName.qName,
      children = Chunk.from(children),
      attributes = Chunk.from(stored).map((name, value) => XML.Attribute.KeyValue(
        name.qName,
        XML.AttributeValue.StringValue(value)
      ))
    )

  override def foldNode[A](
    node: Node,
    element: Element => A,
    text: String => A,
    @unused cdata: String => A,
    @unused comment: String => A,
    @unused processingInstruction: (String, String) => A,
    unknown: => A
  ): A = node match
    case value: XML.Element => element(value)
    case void: XML.Element.Void => element(genericOf(void))
    case XML.Text(content) => text(content)
    case _ => unknown

  override def nameOf(element: Element): XmlName =
    XmlNs.bindForeign(element.tag, rawAttributes(element), isAttribute = false)

  override def childrenOf(element: Element): Nodes =
    element.children.map:
      case void: XML.Element.Void => genericOf(void)
      case child => child

  // zio-blocks-html 0.0.58 Dom.Element.Void extends Dom, not Dom.Element.
  private def genericOf(void: XML.Element.Void): Element =
    XML.Element.Generic(void.tag, void.attributes, Chunk.empty)

  /** Merge ZIO Blocks multi-valued attrs (`className += …` is an AppendValue)
    * as Dom.render does: last `:=` is the base, then every `+=` in order.
    * One pair per name, in first-seen order. Boolean attributes pass through.
    * After that last `:=`, omit the attribute when the resolved value is
    * `BooleanValue(false)` or a `MultiValue` with no values and no later `+=`.
    * A later `+=` after an empty base joins with no leading separator.
    */
  override def attributesOf(element: Element): Seq[(XmlName, String)] =
    val grouped: Map[String, Chunk[XML.Attribute]] = element.attributes.groupBy(attributeName)
    val names: Seq[String] = element.attributes.foldLeft(Seq.empty[String]): (seen, attribute) =>
      val name: String = attributeName(attribute)
      if seen.contains(name) then seen else seen :+ name
    val strings: Seq[(String, String)] = names.flatMap: name =>
      mergeAttribute(grouped(name)).map(name -> _)
    strings.map((name, value) => XmlNs.bindForeign(name, strings, isAttribute = true) -> value)

  private def mergeAttribute(attributes: Chunk[XML.Attribute]): Option[String] =
    val base: Option[XML.AttributeValue] = attributes.collect {
      case XML.Attribute.KeyValue(_, value) => value
    }.lastOption
    val extras: Chunk[(String, String)] = attributes.collect {
      case XML.Attribute.AppendValue(_, value, sep) => (sep.render, attributeValue(value))
    }
    base match
      case Some(value) if extras.isEmpty && omitResolved(value) => None
      case Some(value) => Some(joinAppends(attributeValue(value), extras))
      case None if extras.nonEmpty => Some(joinAppends(extras.head._2, extras.tail))
      case None =>
        attributes.collect {
          case XML.Attribute.BooleanAttribute(_, enabled) => enabled
        }.lastOption.filter(identity).map(_.toString)

  private def joinAppends(start: String, extras: Chunk[(String, String)]): String =
    extras.foldLeft(start): (acc, pair) =>
      val (sep, value) = pair
      if acc.isEmpty then value else s"$acc$sep$value"

  private def omitResolved(value: XML.AttributeValue): Boolean = value match
    case XML.AttributeValue.BooleanValue(false) => true
    case XML.AttributeValue.MultiValue(values, _) => values.isEmpty
    case _ => false

  private def rawAttributes(element: Element): Seq[(String, String)] =
    val grouped: Map[String, Chunk[XML.Attribute]] = element.attributes.groupBy(attributeName)
    val names: Seq[String] = element.attributes.foldLeft(Seq.empty[String]): (seen, attribute) =>
      val name: String = attributeName(attribute)
      if seen.contains(name) then seen else seen :+ name
    names.flatMap: name =>
      mergeAttribute(grouped(name)).map(name -> _)

  private def attributeName(attribute: XML.Attribute): String = attribute match
    case XML.Attribute.BooleanAttribute(name, _) => name
    case XML.Attribute.KeyValue(name, _)         => name
    case XML.Attribute.AppendValue(name, _, _)   => name

  private def attributeValue(value: XML.AttributeValue): String = value match
    case XML.AttributeValue.StringValue(value) => value
    case XML.AttributeValue.BooleanValue(value) => value.toString
    case XML.AttributeValue.MultiValue(values, separator) => values.mkString(separator.render)
    case XML.AttributeValue.JsValue(value) => value.value
