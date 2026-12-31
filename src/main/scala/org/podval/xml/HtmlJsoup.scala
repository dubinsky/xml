package org.podval.xml

import org.jsoup.nodes.{Comment, DataNode, Document, DocumentType, Element, Node, ProcessingInstruction, TextNode}
import org.jsoup.parser.Parser
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** jsoup HTML5 parse into xml's tree.
  *
  * jsoup implements the WHATWG HTML parsing algorithm. It synthesizes `html`,
  * `head`, and `body`. It does not invent TagSoup repair parents such as
  * `form`, `table`, or `ul`. A bare `<td>` or `<tr>` in body context is
  * dropped, and leftover text stays. HTML parse stays HTML only: HTML
  * element names are lower-cased, SVG and MathML names keep their case,
  * and the tree keeps local names without namespaces.
  * `xmlns` stays an attribute and does not bind a URI. A colon in an HTML
  * name is stored as prefix and local name, still with no URI.
  *
  * jsoup 1.24.1 `Parser.parseInput(String, String)` keeps a leading `U+FEFF`
  * and a CR. This object strips one leading BOM and rewrites CR and CRLF to
  * LF before the parse. `Xml` cannot store C0 controls other than tab and LF,
  * so those controls are dropped on conversion. A NUL in an attribute is
  * U+FFFD and stays. An HTML comment may contain
  * `--` or end with `-`; conversion rewrites those so the comment is an XML
  * comment.
  */
private[xml] object HtmlJsoup:
  def parseDocument(content: String): Either[Throwable, XmlDocument[Xml.Element]] =
    try
      val doc: Document = Parser.htmlParser.parseInput(prepare(content), "")
      Right(toXmlDocument(doc))
    catch case NonFatal(e) => Left(e)

  private[xml] def prepare(content: String): String =
    val withoutBom: String =
      if content.startsWith("\uFEFF") then content.drop(1) else content
    withoutBom.replace("\r\n", "\n").replace('\r', '\n')

  /** A real document stays `html`: `html` attributes, `body` attributes, an
    * explicit `<head` start tag, authored `html` with an explicit `head`, or
    * empty `<html></html>`.
    * jsoup always synthesizes `head` and `body`, so that pair alone is not a
    * document. A synthesized `head` from `<style>`, `<title>`, `<meta>`,
    * `<link>`, or `<base>` is not a document.
    * Otherwise invented `html` and attribute-less `head`/`body` unwrap.
    * A head-less, attribute-less `<html><body>…` unwraps like a fragment.
    */
  private[xml] def htmlRoot(
    document: XmlDocument[Xml.Element],
    source: String
  ): Either[XmlError, Xml.Element] =
    if isHtmlDocument(document.root, source) then Right(documentRoot(document.root, source)) else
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
    if isHtmlDocument(document.root, source) then Seq(documentRoot(document.root, source)) else
      val nodes: Xml.Nodes = unwrappedNodes(document)
      if nodes.forall(_.isWhitespace) then Seq.empty else nodes

  private def unwrappedNodes(document: XmlDocument[Xml.Element]): Xml.Nodes =
    document.prolog ++ unwrappedRoot(document.root) ++ document.epilogue

  private def isHtmlDocument(root: Xml.Element, source: String): Boolean =
    root.isElement(XmlElement.Html) && (
      root.getAttributes.nonEmpty ||
        htmlStartTagHasAttribute(source) ||
        root.childElements.exists(child => child.isElement(XmlElement.Body) && child.getAttributes.nonEmpty) ||
        (hasAsciiStartTag(source, "html") && hasAsciiStartTag(source, "head")) ||
        hasAsciiStartTag(source, "head") ||
        (isEmptyHtmlDocument(root) && hasAsciiStartTag(source, "html"))
    )

  private def documentRoot(root: Xml.Element, source: String): Xml.Element =
    if isEmptyHtmlDocument(root) && !hasAsciiStartTag(source, "head") && !hasAsciiStartTag(source, "body")
    then root.setChildren(Seq.empty)
    else root

  private def isEmptyHtmlDocument(root: Xml.Element): Boolean =
    root.getAttributes.isEmpty &&
      root.childElements.nonEmpty &&
      root.childElements.forall: child =>
        (child.isElement(XmlElement.Head) || child.isElement(XmlElement.Body)) &&
          child.getAttributes.isEmpty && child.getChildren.isEmpty

  // jsoup puts phrasing under body, head-only content under head, and a
  // frameset beside them.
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

  private def toXmlDocument(doc: Document): XmlDocument[Xml.Element] =
    val html: Element = Option(doc.selectFirst("html")).getOrElse(
      throw XmlError("HTML has no element")
    )
    val children: Seq[Node] = doc.childNodes.asScala.toSeq
    val htmlIndex: Int = children.indexWhere:
      case element: Element => element.tagName == "html"
      case _ => false
    val prolog: Seq[XmlMisc] = children.take(htmlIndex).flatMap(miscNode)
    val epilogue: Seq[XmlMisc] = children.drop(htmlIndex + 1).flatMap(miscNode)
    XmlDocument(
      declaration = None,
      doctype = Option(doc.documentType).flatMap(toDoctype),
      prolog = prolog,
      root = toElement(html),
      epilogue = epilogue
    )

  private def miscNode(node: Node): Seq[XmlMisc] = node match
    case comment: Comment => xmlComment(comment.getData).toSeq
    case pi: ProcessingInstruction => xmlPi(pi.target, pi.data).toSeq
    case _ => Seq.empty

  private def toDoctype(dt: DocumentType): Option[XmlDoctype] =
    val name: String = Option(dt.name).getOrElse("")
    val publicId: Option[String] = Option(dt.publicId).filter(_.nonEmpty)
    val systemId: Option[String] = Option(dt.systemId).filter(_.nonEmpty)
    try Some(XmlDoctype(name, publicId, systemId.orElse(publicId.map(_ => ""))))
    catch case _: IllegalArgumentException => None

  private def toElement(element: Element): Xml.Element =
    val attrs: Seq[(XmlName, String)] = element.attributes.asList.asScala.toSeq.map: attribute =>
      XmlName.parseQName(attribute.getKey) -> xmlChars(attribute.getValue)
    val children: Seq[XmlNode] = element.childNodes.asScala.toSeq.flatMap(toNode)
    Xml.element(XmlName.parseQName(element.tagName), attrs, children)

  private def toNode(node: Node): Seq[XmlNode] = node match
    case element: Element => Seq(toElement(element))
    case text: TextNode => xmlText(text.getWholeText)
    case data: DataNode => xmlText(data.getWholeData)
    case comment: Comment => xmlComment(comment.getData).toSeq
    case pi: ProcessingInstruction => xmlPi(pi.target, pi.data).toSeq
    case _ => Seq.empty

  private def xmlText(value: String): Seq[XmlNode] =
    val cleaned: String = xmlChars(value)
    if cleaned.isEmpty then Seq.empty else Seq(Xml.text(cleaned))

  private def xmlComment(value: String): Option[XmlMisc] =
    val cleaned: String = xmlCommentText(xmlChars(value))
    Xml.comment(cleaned).collect { case comment: XmlMisc => comment }

  private def xmlPi(target: String, data: String): Option[XmlMisc] =
    try Xml.processingInstruction(target, xmlChars(data)).collect { case pi: XmlMisc => pi }
    catch case _: IllegalArgumentException => xmlComment(s"?$target $data")

  private def xmlChars(value: String): String =
    value.codePoints.toArray.filter(cp => cp == '\t' || cp == '\n' || XmlSyntax.isChar(cp))
      .flatMap(Character.toChars)
      .mkString

  private def xmlCommentText(value: String): String =
    val withoutDouble: String = value.replace("--", "- -")
    if withoutDouble.endsWith("-") then withoutDouble + " " else withoutDouble

  /** A source `<html` start tag with any attribute. */
  private def htmlStartTagHasAttribute(source: String): Boolean =
    val prepared: String = prepare(source)
    val start: Int = indexOfStartTag(prepared, "html")
    if start < 0 then false else
      val afterName: Int = start + 1 + "html".length
      val rest: String = prepared.drop(afterName).dropWhile(_ <= ' ')
      rest.nonEmpty && rest.head != '>' && rest.head != '/'

  private def indexOfStartTag(source: String, name: String): Int =
    @scala.annotation.tailrec
    def loop(from: Int): Int =
      val start: Int = source.indexOf('<', from)
      if start < 0 then -1
      else
        val afterLt: Int = start + 1
        if source.startsWith("!--", afterLt) then loop(commentEnd(source, start))
        else if source.startsWith("?", afterLt) then loop(piEnd(source, afterLt + 1))
        else if source.startsWith("!", afterLt) || source.startsWith("/", afterLt) then
          loop(skipHtmlTag(source, afterLt + 1))
        else if startsWithAsciiIgnoreCase(source, afterLt, name) && tagNameEnds(source, afterLt + name.length) then
          start
        else
          val tagName: String = source.drop(afterLt).takeWhile(isTagNameChar)
          val afterTag: Int = skipHtmlTag(source, afterLt)
          loop(
            if tagName.equalsIgnoreCase("plaintext") then source.length
            else if isRawTextElement(tagName) then skipRawText(source, afterTag, tagName)
            else afterTag
          )
    loop(0)

  /** jsoup 1.24.1 `CommentStart` closes `<!-->`; `CommentStartDash` closes `<!--->`.
    * `CommentEnd` closes `-->`; `CommentEndBang` also closes `--!>`.
    */
  private def commentEnd(source: String, start: Int): Int =
    val afterOpen: String = source.drop(start + 4)
    if afterOpen.startsWith(">") then start + 5
    else if afterOpen.startsWith("->") then start + 6
    else
      val from: Int = start + 4
      val dash: Int = source.indexOf("-->", from)
      val bang: Int = source.indexOf("--!>", from)
      (dash, bang) match
        case (-1, -1) => source.length
        case (-1, end) => end + 4
        case (end, -1) => end + 3
        case (dashEnd, bangEnd) => if bangEnd < dashEnd then bangEnd + 4 else dashEnd + 3

  /** jsoup 1.24.1 HTML `ProcessingInstructionData` closes at `>` as well as `?>`. */
  private def piEnd(source: String, from: Int): Int =
    val close: Int = source.indexOf('>', from)
    if close < 0 then source.length else close + 1

  /** ASCII case-insensitive start tag, scanned by index.
    * Comments, PIs, declarations, end tags, quoted attribute values, and raw-text
    * element content are skipped so a `<head` inside those is not an explicit start tag.
    */
  private def hasAsciiStartTag(source: String, name: String): Boolean =
    indexOfStartTag(prepare(source), name) >= 0

  private def isTagNameChar(c: Char): Boolean =
    c.isLetterOrDigit || c == '-' || c == ':'

  /** jsoup 1.24.1 `TagSet.Html` data tags, plus `textarea` and `title` RCDATA, plus `plaintext`. */
  private def isRawTextElement(tagName: String): Boolean =
    Seq("script", "style", "textarea", "title", "iframe", "noembed", "noframes", "xmp", "plaintext")
      .exists(tagName.equalsIgnoreCase)

  private def skipRawText(source: String, from: Int, tagName: String): Int =
    val endTag: String = s"</$tagName"
    @scala.annotation.tailrec
    def loop(pos: Int): Int =
      val start: Int = source.indexOf('<', pos)
      if start < 0 then source.length else
        val endAfterName: Int = start + endTag.length
        if source.regionMatches(true, start, endTag, 0, endTag.length) &&
            tagNameEnds(source, endAfterName)
        then skipHtmlTag(source, endAfterName)
        else loop(start + 1)
    loop(from)

  private def startsWithAsciiIgnoreCase(text: String, from: Int, name: String): Boolean =
    text.regionMatches(true, from, name, 0, name.length)

  private def tagNameEnds(text: String, index: Int): Boolean =
    text.drop(index).headOption.forall(c => c <= ' ' || c == '>' || c == '/')

  /** Index after the next `>` of an HTML tag.
    * jsoup 1.24.1 `AttributeValue_unquoted` keeps `'` and `"` in an unquoted value.
    * A quote starts a quoted value only after `=`.
    */
  private def skipHtmlTag(source: String, from: Int): Int =
    @scala.annotation.tailrec
    def loop(rest: String, quote: Char, afterEquals: Boolean): Int =
      if rest.isEmpty then source.length
      else
        val c: Char = rest.head
        if quote != 0 then
          loop(rest.tail, if c == quote then 0 else quote, afterEquals = false)
        else if c == '>' then source.length - rest.tail.length
        else if c == '=' then loop(rest.tail, quote = 0, afterEquals = true)
        else if afterEquals && c <= ' ' then loop(rest.tail, quote = 0, afterEquals = true)
        else if afterEquals && (c == '"' || c == '\'') then loop(rest.tail, quote = c, afterEquals = false)
        else loop(rest.tail, quote = 0, afterEquals = false)
    loop(source.drop(from), quote = 0, afterEquals = false)

  /** HTML prolog scan for a doctype internal subset.
    * Comments, PIs, and bogus `<!` declarations are skipped. jsoup 1.24.1
    * `MarkupDeclarationOpen` turns `<!foo>` and HTML `<![CDATA[` into a bogus
    * comment that ends at `>`. A doctype without a subset is skipped so a
    * later prolog doctype subset is still seen. The scan stops at the first
    * start tag. HTML ignores a doctype after that.
    */
  private[xml] def hasHtmlInternalSubset(content: String): Boolean =
    val source: String = prepare(content)
    @scala.annotation.tailrec
    def loop(rest: String): Boolean =
      val trimmed: String = rest.dropWhile(c => c <= ' ')
      if trimmed.startsWith("<!--") then loop(source.drop(commentEnd(source, source.length - trimmed.length)))
      else if trimmed.startsWith("<?") then
        loop(source.drop(piEnd(source, source.length - trimmed.length + 2)))
      else if XmlSyntax.startsWithDoctype(trimmed, 0) then
        val hit: Int = XmlSyntax.findUnquoted(trimmed, XmlSyntax.DoctypeOpen.length, '[', '>')
        if hit >= 0 && trimmed.drop(hit).startsWith("[") then true
        else
          val end: Int = XmlSyntax.findUnquoted(trimmed, XmlSyntax.DoctypeOpen.length, '>')
          end >= 0 && loop(trimmed.drop(end + 1))
      else if trimmed.startsWith("<!") then
        val close: Int = trimmed.indexOf('>')
        close >= 0 && loop(trimmed.drop(close + 1))
      else false
    loop(source)
