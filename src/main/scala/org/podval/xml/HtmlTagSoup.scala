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
    if isHtmlDocument(document.root, source) then Right(unwrapDocument(document.root, source)) else
      val nodes: Xml.Nodes = unwrappedNodes(document, source)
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

  /** Fragment nodes after unwrapping invented `html`, attribute-less `head`/`body`,
    * and TagSoup repair parents the source did not name.
    * A real document stays `Seq(html)`. Whitespace-only input is empty.
    */
  private[xml] def fragmentNodes(
    document: XmlDocument[Xml.Element],
    source: String
  ): Xml.Nodes =
    if isHtmlDocument(document.root, source) then Seq(unwrapDocument(document.root, source)) else
      val nodes: Xml.Nodes = unwrappedNodes(document, source)
      if nodes.forall(_.isWhitespace) then Seq.empty else nodes

  private def unwrappedNodes(document: XmlDocument[Xml.Element], source: String): Xml.Nodes =
    document.prolog ++ unwrapRepairNodes(unwrappedRoot(document.root), source) ++ document.epilogue

  private def isHtmlDocument(root: Xml.Element, source: String): Boolean =
    root.isElement(XmlElement.Html) && (
      root.getAttributes.nonEmpty ||
        htmlStartTagHasAttribute(source) ||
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

  // TagSoup 1.2.1 HTMLSchema.parent values other than html, head, and body.
  private val repairParent: Map[String, String] = Map(
    "area" -> "map",
    "button" -> "form",
    "caption" -> "table",
    "col" -> "table",
    "colgroup" -> "table",
    "dd" -> "dl",
    "dt" -> "dl",
    "fieldset" -> "form",
    "frame" -> "frameset",
    "input" -> "form",
    "label" -> "form",
    "legend" -> "fieldset",
    "li" -> "ul",
    "optgroup" -> "select",
    "option" -> "select",
    "param" -> "object",
    "select" -> "form",
    "tbody" -> "table",
    "td" -> "tr",
    "tfoot" -> "table",
    "th" -> "tr",
    "thead" -> "table",
    "tr" -> "tbody",
    "textarea" -> "form"
  )

  private val repairWrappers: Set[String] = repairParent.values.toSet

  private def unwrapDocument(root: Xml.Element, source: String): Xml.Element =
    unwrapRepairNodes(Seq(root), source).flatMap(_.asElement).head

  private def unwrapRepairNodes(nodes: Xml.Nodes, source: String): Xml.Nodes =
    val present: Set[String] = elementNames(nodes)
    val tags: Seq[SourceTag] = sourceStartTags(source).filterNot: tag =>
      Set("html", "head", "body").contains(tag.name) && !present.contains(tag.name)
    val cursor: TagCursor = TagCursor(tags)
    unwrapRepairSeq(nodes, source, cursor)

  private def elementNames(nodes: Xml.Nodes): Set[String] =
    nodes.flatMap(_.asElement).map(_.getName.localName.toLowerCase).toSet

  private def unwrapRepairSeq(nodes: Xml.Nodes, source: String, cursor: TagCursor): Xml.Nodes =
    nodes match
      case Seq() => Seq.empty
      case node +: rest =>
        node.asElement match
          case Some(element) if cursor.peek.exists(_.name == element.getName.localName.toLowerCase) =>
            val tag: SourceTag = cursor.peek.get
            cursor.consumeStart()
            val kept: Xml.Element =
              element.setChildren(unwrapRepairSeq(element.getChildren, source, cursor))
            val name: String = kept.getName.localName.toLowerCase
            val (continued, remaining) = takeSplitContinuations(rest, name, tag, source, cursor)
            (kept +: continued) ++ unwrapRepairSeq(remaining, source, cursor)
          case _ =>
            unwrapRepairNode(node, source, cursor) ++ unwrapRepairSeq(rest, source, cursor)

  // TagSoup foster-parents text out of a table and reopens the same source element.
  // A later same-name element stays while the next source tag is still inside that element.
  private def takeSplitContinuations(
    nodes: Xml.Nodes,
    name: String,
    tag: SourceTag,
    source: String,
    cursor: TagCursor
  ): (Xml.Nodes, Xml.Nodes) =
    nodes match
      case Seq() => (Seq.empty, Seq.empty)
      case node +: rest =>
        node.asElement match
          case None =>
            val (between, after) = rest.span(_.asElement.isEmpty)
            after.headOption.flatMap(_.asElement) match
              case Some(element) if isSplitContinuation(element, name, tag, source, cursor) =>
                val kept: Xml.Element =
                  element.setChildren(unwrapRepairSeq(element.getChildren, source, cursor))
                val (continued, remaining) =
                  takeSplitContinuations(after.tail, name, tag, source, cursor)
                ((node +: between) ++ (kept +: continued), remaining)
              case _ =>
                (Seq.empty, nodes)
          case Some(element) if isSplitContinuation(element, name, tag, source, cursor) =>
            val kept: Xml.Element =
              element.setChildren(unwrapRepairSeq(element.getChildren, source, cursor))
            val (continued, remaining) = takeSplitContinuations(rest, name, tag, source, cursor)
            (kept +: continued, remaining)
          case _ =>
            (Seq.empty, nodes)

  private def isSplitContinuation(
    element: Xml.Element,
    name: String,
    tag: SourceTag,
    source: String,
    cursor: TagCursor
  ): Boolean =
    element.getName.localName.equalsIgnoreCase(name) &&
      cursor.peek.exists(next => insideSourceElement(source, tag, next))

  private def insideSourceElement(source: String, tag: SourceTag, next: SourceTag): Boolean =
    next.start > tag.start && matchingEnd(source, tag).forall(next.start < _)

  private def unwrapRepairNode(node: XmlNode, source: String, cursor: TagCursor): Xml.Nodes =
    node.asElement match
      case None => Seq(node)
      case Some(element) =>
        val name: String = element.getName.localName.toLowerCase
        cursor.peek match
          case Some(tag) if repairWrappers.contains(name) && onRepairChain(name, tag.name) =>
            unwrapRepairSeq(element.getChildren, source, cursor)
          case None if repairWrappers.contains(name) =>
            unwrapRepairSeq(element.getChildren, source, cursor)
          case _ =>
            Seq(element.setChildren(unwrapRepairSeq(element.getChildren, source, cursor)))

  private def onRepairChain(wrapper: String, child: String): Boolean =
    @scala.annotation.tailrec
    def loop(current: Option[String]): Boolean = current match
      case Some(parent) if parent == wrapper => true
      case Some(parent) => loop(repairParent.get(parent))
      case None => false
    loop(repairParent.get(child))

  private final case class SourceTag(name: String, start: Int, after: Int)

  private final class TagCursor(tags: Seq[SourceTag]):
    private var index: Int = 0

    def peek: Option[SourceTag] = tags.lift(index)

    def consumeStart(): Unit =
      index += 1

  /** A source `<html` start tag with any attribute, including `xmlns` that TagSoup drops. */
  private def htmlStartTagHasAttribute(source: String): Boolean =
    sourceStartTags(source).find(_.name == "html").exists: tag =>
      val afterName: Int = tag.start + 1 + "html".length
      val next: Int = skipSpace(source, afterName)
      next < source.length && source.charAt(next) != '>' && source.charAt(next) != '/'

  private def sourceStartTags(source: String): Seq[SourceTag] =
    val found = Seq.newBuilder[SourceTag]
    val len: Int = source.length
    var from: Int = 0
    while from < len do
      val start: Int = source.indexOf('<', from)
      if start < 0 then from = len
      else
        val afterLt: Int = start + 1
        if source.startsWith("!--", afterLt) then
          val end: Int = source.indexOf("-->", afterLt + 3)
          from = if end < 0 then len else end + 3
        else if afterLt < len && source.charAt(afterLt) == '?' then
          val end: Int = source.indexOf("?>", afterLt + 1)
          from = if end < 0 then len else end + 2
        else if afterLt < len && (source.charAt(afterLt) == '!' || source.charAt(afterLt) == '/') then
          from = skipMarkupTag(source, afterLt + 1)
        else
          val nameEnd: Int = tagNameEnd(source, afterLt)
          val name: String = source.substring(afterLt, nameEnd).toLowerCase
          val afterTag: Int = skipMarkupTag(source, afterLt)
          if name.nonEmpty then found += SourceTag(name, start, afterTag)
          from = if isRawTextElement(name) then skipRawText(source, afterTag, name) else afterTag
    found.result()

  private def matchingEnd(source: String, tag: SourceTag): Option[Int] =
    if isRawTextElement(tag.name) then rawTextEnd(source, tag.after, tag.name)
    else nestedEnd(source, tag.after, tag.name, 1)

  private def rawTextEnd(source: String, from: Int, name: String): Option[Int] =
    val endTag: String = s"</$name"
    @scala.annotation.tailrec
    def loop(pos: Int): Option[Int] =
      val start: Int = source.indexOf('<', pos)
      if start < 0 then None
      else
        val endAfterName: Int = start + endTag.length
        if source.regionMatches(true, start, endTag, 0, endTag.length) && tagNameEnds(source, endAfterName)
        then Some(start)
        else loop(start + 1)
    loop(from)

  private def nestedEnd(source: String, from: Int, name: String, depth: Int): Option[Int] =
    val len: Int = source.length
    var pos: Int = from
    var open: Int = depth
    var found: Option[Int] = None
    while pos < len && found.isEmpty do
      val start: Int = source.indexOf('<', pos)
      if start < 0 then pos = len
      else
        val afterLt: Int = start + 1
        if source.startsWith("!--", afterLt) then
          val end: Int = source.indexOf("-->", afterLt + 3)
          pos = if end < 0 then len else end + 3
        else if afterLt < len && source.charAt(afterLt) == '?' then
          val end: Int = source.indexOf("?>", afterLt + 1)
          pos = if end < 0 then len else end + 2
        else if afterLt < len && source.charAt(afterLt) == '!' then
          pos = skipMarkupTag(source, afterLt + 1)
        else if afterLt < len && source.charAt(afterLt) == '/' then
          val nameEnd: Int = tagNameEnd(source, afterLt + 1)
          val endName: String = source.substring(afterLt + 1, nameEnd).toLowerCase
          val afterEnd: Int = skipEndTag(source, nameEnd)
          if endName == name then
            open -= 1
            if open == 0 then found = Some(start)
          pos = afterEnd
        else
          val nameEnd: Int = tagNameEnd(source, afterLt)
          val child: String = source.substring(afterLt, nameEnd).toLowerCase
          val afterTag: Int = skipMarkupTag(source, afterLt)
          if child == name then open += 1
          pos =
            if isRawTextElement(child) then skipRawText(source, afterTag, child)
            else afterTag
    found

  private def tagNameEnd(source: String, from: Int): Int =
    var nameEnd: Int = from
    while nameEnd < source.length && isTagNameChar(source.charAt(nameEnd)) do nameEnd += 1
    nameEnd

  private def skipSpace(source: String, from: Int): Int =
    var i: Int = from
    while i < source.length && source.charAt(i) <= ' ' do i += 1
    i

  /** Skip a start tag, including quoted and unquoted attribute values. */
  private def skipMarkupTag(source: String, from: Int): Int =
    var i: Int = from
    var quote: Char = 0
    var done: Boolean = false
    while i < source.length && !done do
      val c: Char = source.charAt(i)
      if quote != 0 then
        if c == quote then quote = 0
        i += 1
      else if c == '"' || c == '\'' then
        quote = c
        i += 1
      else if c == '=' then
        i = skipSpace(source, i + 1)
        if i < source.length && (source.charAt(i) == '"' || source.charAt(i) == '\'') then
          quote = source.charAt(i)
          i += 1
        else
          while i < source.length && source.charAt(i) > ' ' && source.charAt(i) != '>' do i += 1
      else if c == '>' then
        i += 1
        done = true
      else i += 1
    i

  /** Skip an end tag, including trailing whitespace before `>`. */
  private def skipEndTag(source: String, from: Int): Int =
    val close: Int = source.indexOf('>', from)
    if close < 0 then source.length else close + 1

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
