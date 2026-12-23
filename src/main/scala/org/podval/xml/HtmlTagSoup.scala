package org.podval.xml

import org.ccil.cowan.tagsoup.Parser as TagSoupParser
import org.xml.sax.{Attributes, XMLFilter, XMLReader}
import org.xml.sax.helpers.{AttributesImpl, XMLFilterImpl}
import scala.collection.mutable

// Note: TagSoup is not suitable for case-sensitive or namespaced XML dialects such as TEI, since it:
// - does not support namespaces at all;
// - lower-cases element and attribute names.
// TagSoup strips U+0000 and other C0 controls except tab, LF, and CR, and keeps
// the last of a repeated attribute, so those inputs still parse.
object HtmlTagSoup:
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
      val nodes: Xml.Nodes = document.prolog ++ unwrappedRoot(document.root) ++ document.epilogue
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

  /** ASCII case-insensitive start tag, scanned by consuming the suffix after `<`.
    * Comments, PIs, declarations, end tags, quoted attribute values, and raw-text
    * element content are skipped so a `<head` inside those is not an explicit start tag.
    */
  private def hasAsciiStartTag(source: String, name: String): Boolean =
    @scala.annotation.tailrec
    def loop(rest: String): Boolean =
      val start: Int = rest.indexOf('<')
      if start < 0 then false else
        val afterLt: String = rest.drop(start + 1)
        if afterLt.startsWith("!--") then
          val end: Int = afterLt.indexOf("-->")
          if end < 0 then false else loop(afterLt.drop(end + 3))
        else if afterLt.startsWith("?") then
          val end: Int = afterLt.indexOf("?>")
          if end < 0 then false else loop(afterLt.drop(end + 2))
        else if afterLt.startsWith("!") || afterLt.startsWith("/") then
          loop(skipTag(afterLt.drop(1)))
        else if startsWithAsciiIgnoreCase(afterLt, name) && tagNameEnds(afterLt.drop(name.length)) then true
        else
          val (tagName: String, _) = afterLt.span(isTagNameChar)
          val afterTag: String = skipTag(afterLt)
          if isRawTextElement(tagName) then loop(skipRawText(afterTag, tagName))
          else loop(afterTag)
    loop(source)

  private def isTagNameChar(c: Char): Boolean =
    c.isLetterOrDigit || c == '-' || c == ':'

  private def isRawTextElement(tagName: String): Boolean =
    Seq("script", "style", "textarea", "title").exists(tagName.equalsIgnoreCase)

  private def skipRawText(rest: String, tagName: String): String =
    @scala.annotation.tailrec
    def loop(remaining: String): String =
      val start: Int = remaining.indexOf('<')
      if start < 0 then "" else
        val afterLt: String = remaining.drop(start)
        val endTag: String = s"</$tagName"
        if afterLt.regionMatches(true, 0, endTag, 0, endTag.length) &&
            tagNameEnds(afterLt.drop(endTag.length))
        then skipTag(afterLt.drop(2 + tagName.length))
        else loop(remaining.drop(start + 1))
    loop(rest)

  private def startsWithAsciiIgnoreCase(text: String, name: String): Boolean =
    text.length >= name.length && text.regionMatches(true, 0, name, 0, name.length)

  private def tagNameEnds(afterName: String): Boolean =
    afterName.headOption.forall(c => c <= ' ' || c == '>' || c == '/')

  /** Suffix after the next unquoted `>` of a tag, or empty if the tag does not close. */
  private def skipTag(rest: String): String =
    @scala.annotation.tailrec
    def loop(remaining: String): String =
      val gt: Int = remaining.indexOf('>')
      if gt < 0 then "" else
        val doubleQuote: Int = remaining.indexOf('"')
        val singleQuote: Int = remaining.indexOf('\'')
        val quoteAt: Option[Int] =
          Seq(doubleQuote, singleQuote).filter(index => index >= 0 && index < gt).minOption
        quoteAt match
          case Some(index) =>
            val quote: String = remaining.substring(index, index + 1)
            val afterOpen: String = remaining.drop(index + 1)
            val close: Int = afterOpen.indexOf(quote)
            if close < 0 then "" else loop(afterOpen.drop(close + 1))
          case None => remaining.drop(gt + 1)
    loop(rest)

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
