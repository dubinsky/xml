package org.podval.xml

import org.ccil.cowan.tagsoup.Parser as TagSoupParser
import org.xml.sax.{Attributes, XMLFilter, XMLReader}
import org.xml.sax.helpers.{AttributesImpl, XMLFilterImpl}
import scala.collection.mutable

// Note: TagSoup is not suitable for case-sensitive or namespaced XML dialects such as TEI, since it:
// - does not support namespaces at all;
// - lower-cases element and attribute names.
// TagSoup strips U+0000 and other C0 controls except tab and LF. CR does not
// survive HTML parsing: CR and CRLF in text become LF, and a newline, CR, or
// tab inside a quoted attribute becomes a space. TagSoup keeps the last of a
// repeated attribute, so those inputs still parse.
// TagSoup 1.2.1 does not report a CDATA section. A `<![CDATA[` section ends in
// action `A_CDATA`, which drops the trailing `]]` and calls `ScanHandler.pcdata`.
// The scanner never calls `ScanHandler.cdsect`. `Parser.pcdata` returns when the
// length is 0, so `<![CDATA[]]>` yields no child and `<![CDATA[x]]>` yields text
// `x`. `HTMLScanner.startCDATA` is the script/style CDATA-element path, not the
// `<![CDATA[` section path.
private[xml] object HtmlTagSoup:
  def reader: XMLReader =
    val tagSoup: XMLReader = TagSoupParser()
    tagSoup.setFeature(TagSoupParser.rootBogonsFeature, true)
    // Do not invent HTML default attributes (e.g. <br clear="none">).
    tagSoup.setFeature(TagSoupParser.defaultAttributesFeature, false)
    tagSoup.setFeature(TagSoupParser.externalGeneralEntitiesFeature, false)
    tagSoup.setFeature(TagSoupParser.externalParameterEntitiesFeature, false)
    tagSoup.setFeature(TagSoupParser.validationFeature, false)
    // TagSoup 1.2.1 throws SAXNotRecognizedException for FEATURE_SECURE_PROCESSING,
    // so the HTML reader leaves that feature unset. Do not catch-and-ignore.
    // It does set TagSoup external-general-entities, external-parameter-entities,
    // and validation to false.

    val filter: XMLFilter = TagSoupFilter()
    filter.setParent(tagSoup)
    filter

  /** TagSoup, or the filter `reader` puts in front of it.
    * Match the class name so XML parse does not load TagSoup (`compileOnly`). */
  def isReader(reader: XMLReader): Boolean = reader match
    case filter: XMLFilter => Option(filter.getParent).exists(isReader)
    case other => other.getClass.getName == "org.ccil.cowan.tagsoup.Parser"

  /** TagSoup always wraps the parse in `html`.
    * A real document stays `html`: `html` attributes, a nested `html`, `body`
    * attributes, an explicit `<head` start tag, authored `html` with both
    * `head` and `body`, or empty `<html></html>`.
    * A synthesized `head` (`<style>`, `<title>`, `<meta>`, `<link>`, `<base>`)
    * is not a document.
    * Otherwise the invented `html` and attribute-less `head`/`body` unwrap.
    * A head-less, attribute-less `<html><body>…` unwraps like a fragment:
    * TagSoup emits the same tree for both.
    */
  private[xml] def htmlRoot(
    document: XmlDocument[Xml.Element],
    source: String
  ): Either[XmlError, Xml.Element] =
    if isHtmlDocument(document.root, source) then Right(document.root) else
      val nodes: Xml.Nodes = unwrappedNodes(document)
      val elements: Seq[Xml.Element] = nodes.flatMap(_.asElement)
      elements match
        case Seq() => Left(XmlError("HTML has no element"))
        case Seq(element) =>
          if nodes.exists(node => !node.isWhitespace && node.asComment.isEmpty && !node.asElement.contains(element))
          then Left(XmlError("HTML fragment is not a single element"))
          else Right(element)
        case first +: second +: _ =>
          Left(XmlError(
            s"Multiple top-level elements: ${first.getName.localName}, ${second.getName.localName}"
          ))

  /** Fragment nodes after unwrapping invented `html` and attribute-less `head`/`body`.
    * A real document stays `Seq(html)`. Whitespace-only input is empty.
    */
  private[xml] def fragmentNodes(
    document: XmlDocument[Xml.Element],
    source: String
  ): Xml.Nodes =
    if isHtmlDocument(document.root, source) then Seq(document.root) else
      val nodes: Xml.Nodes = unwrappedNodes(document)
      if nodes.forall(_.isWhitespace) then Seq.empty else nodes

  private def unwrappedNodes(document: XmlDocument[Xml.Element]): Xml.Nodes =
    document.prolog ++ unwrappedRoot(document.root) ++ document.epilogue

  private def isHtmlDocument(root: Xml.Element, source: String): Boolean =
    root.isElement(XmlElement.Html) && (
      root.getAttributes.nonEmpty ||
        root.childElements.exists(_.isElement(XmlElement.Html)) ||
        root.childElements.exists(child => child.isElement(XmlElement.Body) && child.getAttributes.nonEmpty) ||
        // TagSoup invents both `head` and `body` for `<style>…</style><p>…`.
        // That pair is a document only when the source named `html`.
        (hasHeadAndBody(root) && hasAsciiStartTag(source, "html")) ||
        hasAsciiStartTag(source, "head") ||
        (isEmptyHtml(root) && hasAsciiStartTag(source, "html"))
    )

  private def hasHeadAndBody(root: Xml.Element): Boolean =
    root.childElements.exists(_.isElement(XmlElement.Head)) &&
    root.childElements.exists(_.isElement(XmlElement.Body))

  private def isEmptyHtml(root: Xml.Element): Boolean =
    root.getAttributes.isEmpty && root.getChildren.isEmpty

  // TagSoup puts phrasing under body, head-only content under head, and root
  // bogons such as script/frameset beside them.
  private def unwrappedRoot(root: Xml.Element): Xml.Nodes =
    if !root.isElement(XmlElement.Html) then Seq(root)
    else root.getChildren.flatMap(unwrapHtmlChild)

  private def unwrapHtmlChild(node: XmlNode): Xml.Nodes = node.asElement match
    case Some(element) if isInventedWrapper(element) => element.getChildren
    case _ => Seq(node)

  private def isInventedWrapper(element: Xml.Element): Boolean =
    element.getAttributes.isEmpty && (
      element.isElement(XmlElement.Head) || element.isElement(XmlElement.Body)
    )

  /** ASCII case-insensitive start tag, scanned by index.
    * Comments, PIs, declarations, end tags, quoted attribute values, and raw-text
    * element content are skipped so a `<head` inside those is not an explicit start tag.
    */
  private def hasAsciiStartTag(source: String, name: String): Boolean =
    val len: Int = source.length
    @scala.annotation.tailrec
    def loop(from: Int): Boolean =
      val start: Int = source.indexOf('<', from)
      if start < 0 then false else
        val afterLt: Int = start + 1
        if source.startsWith("!--", afterLt) then
          val end: Int = source.indexOf("-->", afterLt + 3)
          if end < 0 then false else loop(end + 3)
        else if afterLt < len && source.charAt(afterLt) == '?' then
          val end: Int = source.indexOf("?>", afterLt + 1)
          if end < 0 then false else loop(end + 2)
        else if afterLt < len && (source.charAt(afterLt) == '!' || source.charAt(afterLt) == '/') then
          loop(skipTag(source, afterLt + 1))
        else if startsWithAsciiIgnoreCase(source, afterLt, name) && tagNameEnds(source, afterLt + name.length) then true
        else
          var nameEnd: Int = afterLt
          while nameEnd < len && isTagNameChar(source.charAt(nameEnd)) do nameEnd += 1
          val tagName: String = source.substring(afterLt, nameEnd)
          val afterTag: Int = skipTag(source, afterLt)
          if isRawTextElement(tagName) then loop(skipRawText(source, afterTag, tagName))
          else loop(afterTag)
    loop(0)

  private def isTagNameChar(c: Char): Boolean =
    c.isLetterOrDigit || c == '-' || c == ':'

  private def isRawTextElement(tagName: String): Boolean =
    Seq("script", "style", "textarea", "title").exists(tagName.equalsIgnoreCase)

  private def skipRawText(source: String, from: Int, tagName: String): Int =
    val endTag: String = s"</$tagName"
    @scala.annotation.tailrec
    def loop(pos: Int): Int =
      val start: Int = source.indexOf('<', pos)
      if start < 0 then source.length else
        val endAfterName: Int = start + endTag.length
        if source.regionMatches(true, start, endTag, 0, endTag.length) &&
            tagNameEnds(source, endAfterName)
        then skipTag(source, endAfterName)
        else loop(start + 1)
    loop(from)

  private def startsWithAsciiIgnoreCase(text: String, from: Int, name: String): Boolean =
    text.regionMatches(true, from, name, 0, name.length)

  private def tagNameEnds(text: String, index: Int): Boolean =
    index >= text.length || {
      val c: Char = text.charAt(index)
      c <= ' ' || c == '>' || c == '/'
    }

  /** Index after the next unquoted `>` of a tag, or `source.length` if the tag does not close. */
  private def skipTag(source: String, from: Int): Int =
    val close: Int = XmlSyntax.findUnquoted(source, from, '>')
    if close < 0 then source.length else close + 1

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
