package org.podval.xml

import org.ccil.cowan.tagsoup.Parser as TagSoupParser
import org.xml.sax.{Attributes, XMLFilter, XMLReader}
import org.xml.sax.helpers.{AttributesImpl, XMLFilterImpl}
import scala.collection.mutable

// Note: TagSoup is not suitable for case-sensitive or namespaced XML dialects such as TEI, since it:
// - does not support namespaces at all;
// - lower-cases element and attribute names.
object HtmlTagSoup:
  def reader: XMLReader =
    val tagSoup: XMLReader = TagSoupParser()
    tagSoup.setFeature(TagSoupParser.rootBogonsFeature, true)
    // Do not invent HTML default attributes (e.g. <br clear="none">).
    tagSoup.setFeature(TagSoupParser.defaultAttributesFeature, false)

    val filter: XMLFilter = TagSoupFilter()
    filter.setParent(tagSoup)
    filter

  /** TagSoup, or the filter `reader` puts in front of it.
    * Match the class name so XML parse does not load TagSoup (`compileOnly`). */
  def isReader(reader: XMLReader): Boolean = reader match
    case filter: XMLFilter => Option(filter.getParent).exists(isReader)
    case other => other.getClass.getName == "org.ccil.cowan.tagsoup.Parser"

  /** TagSoup always wraps the parse in `html`.
    * A document with `head`, a nested `html`, or `html`/`body` attributes stays `html`.
    * Otherwise the invented `html`/`body` wrappers unwrap.
    * One remaining element is the fragment root.
    * Two fragment roots stay an error.
    * A head-less, attribute-less `<html><body>…` unwraps like a fragment:
    * TagSoup emits the same tree for both.
    */
  private[xml] def documentRoot(root: Xml.Element): Either[XmlError, Xml.Element] =
    if isHtmlDocument(root) then Right(root)
    else
      fragmentElements(root) match
        case Seq(element) => Right(element)
        case Seq() => Left(XmlError("XmlBuilder has no document element"))
        case first +: second +: _ =>
          Left(XmlError(
            s"Multiple top-level elements: ${first.getName.localName}, ${second.getName.localName}"
          ))

  private def isHtmlDocument(root: Xml.Element): Boolean =
    root.isElement(XmlElement.Html) && (
      root.getAttributes.nonEmpty ||
        root.childElements.exists(_.isElement(XmlElement.Head)) ||
        root.childElements.exists(_.isElement(XmlElement.Html)) ||
        root.childElements.exists(child => child.isElement(XmlElement.Body) && child.getAttributes.nonEmpty)
    )

  // TagSoup puts phrasing under body, and root bogons such as script/frameset beside it.
  private def fragmentElements(root: Xml.Element): Seq[Xml.Element] =
    if !root.isElement(XmlElement.Html) then Seq(root)
    else
      root.childElements.flatMap: child =>
        if child.isElement(XmlElement.Body) && child.getAttributes.isEmpty then child.childElements
        else Seq(child)

  // TagSoup puts the XHTML namespace on every element. This filter drops it.
  private final class TagSoupFilter extends XMLFilterImpl:
    private val suppressedPrefixes: mutable.Set[String] = mutable.Set.empty

    private def dropXhtml(uri: String): String =
      if uri == XmlNamespace.xhtml.uri then "" else uri

    override def startPrefixMapping(prefix: String, uri: String): Unit =
      if uri == XmlNamespace.xhtml.uri then suppressedPrefixes += prefix
      else super.startPrefixMapping(prefix, uri)

    override def endPrefixMapping(prefix: String): Unit =
      if !suppressedPrefixes.remove(prefix) then super.endPrefixMapping(prefix)

    override def startElement(uri: String, localName: String, qName: String, attributes: Attributes): Unit =
      super.startElement(dropXhtml(uri), localName, qName, dropXhtml(attributes))

    override def endElement(uri: String, localName: String, qName: String): Unit =
      super.endElement(dropXhtml(uri), localName, qName)

    private def dropXhtml(attributes: Attributes): Attributes =
      val n: Int = attributes.getLength
      if (0 until n).forall(i => attributes.getURI(i) != XmlNamespace.xhtml.uri) then attributes else
        val copy: AttributesImpl = AttributesImpl()
        (0 until n).foreach: i =>
          copy.addAttribute(
            dropXhtml(attributes.getURI(i)),
            attributes.getLocalName(i),
            attributes.getQName(i),
            attributes.getType(i),
            attributes.getValue(i)
          )
        copy
