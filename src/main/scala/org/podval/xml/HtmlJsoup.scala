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
  * element names are lower-cased, SVG element names such as `clipPath`
  * keep their case, and MathML element names are lower-cased. HTML
  * attribute names are ASCII lower-cased. SVG attribute names on the
  * WHATWG adjust-SVG list keep that spelling (`viewBox`, `pathLength`,
  * `clipPathUnits`). The MathML attribute `definitionURL` keeps its case.
  * Every other SVG or MathML attribute name is ASCII lower-cased.
  * Default `xmlns` stays an attribute and does not bind a URI on an
  * unprefixed name. A prefixed name takes the URI from an in-scope
  * `xmlns:prefix`, then the `xlink` or `xi` fallback. An empty
  * `xmlns:prefix` on the element or an ancestor undeclares that prefix,
  * so the fallback does not apply and the name stays unbound. The reserved
  * `xml` prefix is the exception: Namespaces in XML forbids undeclaring it,
  * so an empty `xmlns:xml` leaves `xml:*` bound. A lone empty `xmlns:xml`,
  * with no `xml:*` name on that element or a descendant, is dropped. When an
  * `xml:*` name is present, the empty declaration stays and the writers
  * reject the conflicting declaration.
  *
  * jsoup 1.24.1 `Parser.parseInput(String, String)` keeps a leading `U+FEFF`
  * and a CR. This object strips one leading BOM and rewrites CR and CRLF to
  * LF before the parse. jsoup 1.24.1 pops a self-closed SVG `script` and
  * still enters script data, so a self-closed SVG `script` is rewritten to
  * `<script …></script>` before the parse. A NUL
  * becomes U+FFFD in an attribute, a comment, RCDATA, a raw-text element,
  * plaintext, and foreign SVG or MathML text and CDATA. A NUL in ordinary
  * HTML text, in a PI, at an HTML integration point (`foreignObject`, SVG
  * `desc`/`title`, `annotation-xml` with `text/html` or
  * `application/xhtml+xml`), and at a MathML text integration point (`mi`,
  * `mn`, `mo`, `ms`, `mtext`) is dropped. After that replacement, `Xml`
  * cannot store characters that are not XML 1.0 `Char`, so conversion drops
  * them, including other C0 controls, U+FFFE, U+FFFF, and unpaired
  * surrogates. Tab and LF stay. U+007F and U+0085 are XML `Char` and stay.
  * jsoup 1.24.1 `TokeniserState` starts an HTML processing instruction only
  * when the target starts with an ASCII letter or `_` and continues with
  * ASCII letters, digits, `-`, or `_`. `xml` and `xml-stylesheet` become
  * comments. An illegal target also becomes a comment. The comment uses the
  * same NUL replacement as any other HTML comment: a NUL becomes U+FFFD.
  * Conversion takes that comment from `?` through the character before `>`,
  * or through the end of input when there is no `>`. U+FFFD is an XML 1.0
  * `Char` and stays. Conversion then drops remaining characters that are not
  * XML 1.0 `Char`, and applies the XML comment rewrite.
  * A legal HTML processing instruction ends at the next `>`. `?>` is
  * accepted. A legal processing instruction with no `>` is dropped.
  * `<?xml` or `<?xml-stylesheet` is dropped when end of input arrives
  * before the target is finished. Once that target is finished, an unclosed
  * `xml` or `xml-stylesheet` is a comment through the end of input.
  * An HTML comment may contain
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
    closeSelfClosedSvgScripts(withoutBom.replace("\r\n", "\n").replace('\r', '\n'))

  /** A real document stays `html`: `html` attributes, `body` attributes, an
    * explicit `<head` start tag, authored `html` with an explicit `head`, or
    * empty `<html></html>`. A leftover `U+FEFF` in `body` does not stop
    * authored empty `<html></html>` from being a document; the returned
    * `html` is empty.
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
        (isEmptyHtmlDocument(root, source) && hasAsciiStartTag(source, "html"))
    )

  private def documentRoot(root: Xml.Element, source: String): Xml.Element =
    if isEmptyHtmlDocument(root, source) && !hasAsciiStartTag(source, "head") && !hasAsciiStartTag(source, "body")
    then root.setChildren(Seq.empty)
    else root

  /** Empty `html`, or authored empty `<html></html>` whose `body` holds only leftover `U+FEFF`.
    * The leftover-BOM case requires no `html` attributes and no `head` or `body` start tag,
    * and attribute-less `head`/`body`. An authored `<body>` start tag stays outside that case.
    */
  private def isEmptyHtmlDocument(root: Xml.Element, source: String): Boolean =
    val allowBomOnlyBody: Boolean =
      !htmlStartTagHasAttribute(source) &&
        !hasAsciiStartTag(source, "head") &&
        !hasAsciiStartTag(source, "body")
    root.getAttributes.isEmpty &&
      root.childElements.nonEmpty &&
      root.childElements.forall: child =>
        (child.isElement(XmlElement.Head) || child.isElement(XmlElement.Body)) &&
          child.getAttributes.isEmpty &&
          (child.getChildren.isEmpty || (allowBomOnlyBody && child.isElement(XmlElement.Body) && bomOnly(child)))

  private def bomOnly(body: Xml.Element): Boolean =
    body.getChildren.nonEmpty && body.getChildren.forall: node =>
      node.asText.exists(text => text.nonEmpty && text.forall(_ == '\uFEFF'))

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
      root = toElement(html, Map.empty),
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

  private def toElement(element: Element, inherited: Map[String, Option[String]]): Xml.Element =
    val rawAttrs: Seq[(XmlName, String)] = element.attributes.asList.asScala.toSeq.map: attribute =>
      XmlName.parseQName(attribute.getKey) -> xmlChars(attribute.getValue)
    // `None` is an empty `xmlns:prefix`: the prefix is undeclared, and the fallback does not apply.
    val scope: Map[String, Option[String]] = rawAttrs.foldLeft(inherited): (acc, pair) =>
      val (name, value) = pair
      if name.isXmlnsDeclaration && !name.isDefaultXmlns then
        acc.updated(name.localName, Option(value).filter(_.nonEmpty))
      else acc
    val attrs: Seq[(XmlName, String)] = rawAttrs.map: (name, value) =>
      bindHtmlName(name, isAttribute = true, scope) -> value
    val children: Seq[XmlNode] = element.childNodes.asScala.toSeq.flatMap(toNode(_, scope))
    val name: XmlName = bindHtmlName(XmlName.parseQName(element.tagName), isAttribute = false, scope)
    Xml.element(name, dropLoneEmptyXmlnsXml(name, attrs, children), children)

  /** Drop empty `xmlns:xml` when this element and its descendants have no `xml:*` name. */
  private def dropLoneEmptyXmlnsXml(
    name: XmlName,
    attrs: Seq[(XmlName, String)],
    children: Seq[XmlNode]
  ): Seq[(XmlName, String)] =
    val lone: Boolean = attrs.exists((attr, value) => isEmptyXmlnsXml(attr, value)) &&
      !hasXmlPrefixedName(name, attrs, children)
    if lone then attrs.filterNot((attr, value) => isEmptyXmlnsXml(attr, value)) else attrs

  private def isEmptyXmlnsXml(name: XmlName, value: String): Boolean =
    name.isXmlnsDeclaration && name.localName == "xml" && value.isEmpty

  private def hasXmlPrefixedName(
    name: XmlName,
    attrs: Seq[(XmlName, String)],
    children: Seq[XmlNode]
  ): Boolean =
    isXmlPrefixed(name) ||
      attrs.exists((attr, _) => isXmlPrefixed(attr)) ||
      children.exists:
        case child: Xml.Element =>
          hasXmlPrefixedName(child.getName, child.getAttributes, child.getChildren)
        case _ => false

  private def isXmlPrefixed(name: XmlName): Boolean =
    name.prefix.contains("xml") && !name.isXmlnsDeclaration

  /** Unprefixed HTML names stay without a URI. A prefixed name uses the reserved
    * `xml`/`xmlns` binding, then an in-scope `xmlns:prefix`. The `xlink`/`xi` fallback
    * applies only when that prefix was never declared. An empty declaration undeclares it,
    * except the reserved `xml` prefix, which Namespaces in XML forbids undeclaring.
    */
  private def bindHtmlName(name: XmlName, isAttribute: Boolean, scope: Map[String, Option[String]]): XmlName =
    name.prefix.filter(_.nonEmpty) match
      case None => name
      case Some(prefix) =>
        val uri: Option[String] = scope.get(prefix) match
          case Some(declared) =>
            XmlNamespace.reserved(name.prefix, name.localName, isAttribute).map(_.uri).orElse(declared)
          case None =>
            XmlNamespace.resolve(name.prefix, name.localName, isAttribute, None)
        name.copy(namespace = XmlNamespace.of(name.prefix, uri))

  private def toNode(node: Node, scope: Map[String, Option[String]]): Seq[XmlNode] = node match
    case element: Element => Seq(toElement(element, scope))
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
    val stack: scala.collection.mutable.ArrayBuffer[OpenElement] = scala.collection.mutable.ArrayBuffer.empty
    @scala.annotation.tailrec
    def loop(from: Int): Int =
      val start: Int = source.indexOf('<', from)
      if start < 0 then -1
      else
        val afterLt: Int = start + 1
        if source.startsWith("!--", afterLt) then loop(commentEnd(source, start))
        else if source.startsWith("?", afterLt) then loop(piEnd(source, afterLt + 1))
        else if source.startsWith("![CDATA[", afterLt) && cdataAllowed(stack) then
          loop(cdataEnd(source, afterLt + "![CDATA[".length))
        else if source.startsWith("!", afterLt) then loop(skipHtmlTag(source, afterLt + 1))
        else if source.startsWith("/", afterLt) then
          val tagName: String = source.drop(afterLt + 1).takeWhile(isTagNameChar)
          closeElement(stack, tagName)
          loop(skipHtmlTag(source, afterLt + 1))
        else if startsWithAsciiIgnoreCase(source, afterLt, name) && tagNameEnds(source, afterLt + name.length) then
          start
        else
          val rawName: String = source.drop(afterLt).takeWhile(isTagNameChar)
          val afterTag: Int = skipHtmlTag(source, afterLt)
          val opened: OpenElement = openElement(stack, source, start, afterTag, rawName)
          val next: Int =
            if opened.name.equalsIgnoreCase("plaintext") && opened.ns == HtmlNs then source.length
            else if skipsRawText(opened, tagSelfClosing(source, start, afterTag)) then
              if stack.lastOption.exists(_.name.equalsIgnoreCase(opened.name)) then closeElement(stack, rawName)
              skipRawText(source, afterTag, rawName)
            else afterTag
          loop(next)
    loop(0)

  /** jsoup 1.24.1 enters script data for a self-closed SVG `script`
    * (https://github.com/jhy/jsoup/issues/2655). Rewrite that start tag to
    * `<script …></script>` so the following markup parses. Remove this rewrite
    * once jsoup closes a self-closed SVG `script` without entering script data.
    */
  private def closeSelfClosedSvgScripts(source: String): String =
    val stack: scala.collection.mutable.ArrayBuffer[OpenElement] = scala.collection.mutable.ArrayBuffer.empty
    val out: StringBuilder = StringBuilder()
    @scala.annotation.tailrec
    def loop(from: Int, copied: Int): String =
      val start: Int = source.indexOf('<', from)
      if start < 0 then
        out.append(source.drop(copied))
        out.result()
      else
        val afterLt: Int = start + 1
        if source.startsWith("!--", afterLt) then loop(commentEnd(source, start), copied)
        else if source.startsWith("?", afterLt) then loop(piEnd(source, afterLt + 1), copied)
        else if source.startsWith("![CDATA[", afterLt) && cdataAllowed(stack) then
          loop(cdataEnd(source, afterLt + "![CDATA[".length), copied)
        else if source.startsWith("!", afterLt) then loop(skipHtmlTag(source, afterLt + 1), copied)
        else if source.startsWith("/", afterLt) then
          val tagName: String = source.drop(afterLt + 1).takeWhile(isTagNameChar)
          closeElement(stack, tagName)
          loop(skipHtmlTag(source, afterLt + 1), copied)
        else
          val rawName: String = source.drop(afterLt).takeWhile(isTagNameChar)
          val afterTag: Int = skipHtmlTag(source, afterLt)
          val selfClosing: Boolean = tagSelfClosing(source, start, afterTag)
          val opened: OpenElement = openElement(stack, source, start, afterTag, rawName)
          if opened.ns == SvgNs && opened.name.equalsIgnoreCase("script") && selfClosing &&
              source.substring(start, afterTag).endsWith(">")
          then
            out.append(source.substring(copied, start))
            out.append(pairedSvgScript(source.substring(start, afterTag)))
            loop(afterTag, afterTag)
          else
            val next: Int =
              if opened.name.equalsIgnoreCase("plaintext") && opened.ns == HtmlNs then source.length
              else if skipsRawText(opened, selfClosing) then
                if stack.lastOption.exists(_.name.equalsIgnoreCase(opened.name)) then closeElement(stack, rawName)
                skipRawText(source, afterTag, rawName)
              else afterTag
            loop(next, copied)
    loop(0, 0)

  private def pairedSvgScript(tag: String): String =
    val beforeGt: String = tag.dropRight(1).reverse.dropWhile(_ <= ' ').drop(1).reverse
    s"$beforeGt></script>"

  private val HtmlNs: String = "html"
  private val SvgNs: String = "svg"
  private val MathNs: String = "math"

  private final case class OpenElement(name: String, ns: String, encoding: Option[String])

  /** jsoup 1.24.1 SVG tag-name case. Other foreign names are lower-cased. */
  private val SvgTagNames: Seq[String] = Seq(
    "altGlyph", "altGlyphDef", "altGlyphItem", "animateColor", "animateMotion",
    "animateTransform", "clipPath", "feBlend", "feColorMatrix", "feComponentTransfer",
    "feComposite", "feConvolveMatrix", "feDiffuseLighting", "feDisplacementMap", "feDistantLight",
    "feDropShadow", "feFlood", "feFuncA", "feFuncB", "feFuncG", "feFuncR",
    "feGaussianBlur", "feImage", "feMerge", "feMergeNode", "feMorphology",
    "feOffset", "fePointLight", "feSpecularLighting", "feSpotLight", "feTile",
    "feTurbulence", "foreignObject", "glyphRef", "linearGradient", "radialGradient", "textPath"
  )

  private val HtmlVoid: Set[String] = Set(
    "meta", "link", "base", "frame", "img", "br", "wbr", "embed", "hr", "input",
    "keygen", "col", "area", "basefont", "bgsound", "param", "source", "track"
  )

  private val InForeignToHtml: Set[String] = Set(
    "b", "big", "blockquote", "body", "br", "center", "code", "dd", "div", "dl", "dt",
    "em", "embed", "h1", "h2", "h3", "h4", "h5", "h6", "head", "hr", "i", "img", "li",
    "listing", "menu", "meta", "nobr", "ol", "p", "pre", "ruby", "s", "small", "span",
    "strike", "strong", "sub", "sup", "table", "tt", "u", "ul", "var"
  )

  private def cdataAllowed(stack: scala.collection.mutable.ArrayBuffer[OpenElement]): Boolean =
    stack.lastOption.exists(_.ns != HtmlNs)

  private def cdataEnd(source: String, from: Int): Int =
    val close: Int = source.indexOf("]]>", from)
    if close < 0 then source.length else close + 3

  private def foreignName(rawName: String, ns: String): String =
    if ns == SvgNs then SvgTagNames.find(_.equalsIgnoreCase(rawName)).getOrElse(rawName.toLowerCase)
    else rawName.toLowerCase

  private def isHtmlIntegration(element: OpenElement): Boolean =
    (element.ns == SvgNs && (element.name == "foreignObject" || element.name == "desc" || element.name == "title")) ||
      (element.ns == MathNs && element.name == "annotation-xml" && element.encoding.exists: encoding =>
        encoding.equalsIgnoreCase("text/html") || encoding.equalsIgnoreCase("application/xhtml+xml"))

  private def isMathTextIntegration(element: OpenElement): Boolean =
    element.ns == MathNs && Set("mi", "mn", "mo", "ms", "mtext").contains(element.name)

  private def useHtmlInsertion(
    stack: scala.collection.mutable.ArrayBuffer[OpenElement],
    tag: String
  ): Boolean =
    stack.lastOption match
      case None => true
      case Some(current) =>
        current.ns == HtmlNs ||
          isHtmlIntegration(current) ||
          (isMathTextIntegration(current) && tag != "mglyph" && tag != "malignmark") ||
          (current.ns == MathNs && current.name == "annotation-xml" && tag == "svg")

  private def openElement(
    stack: scala.collection.mutable.ArrayBuffer[OpenElement],
    source: String,
    start: Int,
    afterTag: Int,
    rawName: String
  ): OpenElement =
    val tag: String = rawName.toLowerCase
    if useHtmlInsertion(stack, tag) then insertHtmlStart(stack, source, start, afterTag, tag)
    else insertForeignStart(stack, source, start, afterTag, tag)

  private def insertHtmlStart(
    stack: scala.collection.mutable.ArrayBuffer[OpenElement],
    source: String,
    start: Int,
    afterTag: Int,
    tag: String
  ): OpenElement =
    val ns: String =
      if tag == "svg" then SvgNs
      else if tag == "math" then MathNs
      else HtmlNs
    val opened: OpenElement = OpenElement(foreignName(tag, ns), ns, tagEncoding(source, start, afterTag, tag))
    val selfClosing: Boolean = tagSelfClosing(source, start, afterTag)
    val staysOpen: Boolean =
      if ns != HtmlNs then !selfClosing
      else !HtmlVoid.contains(tag)
    if staysOpen then stack += opened
    opened

  private def insertForeignStart(
    stack: scala.collection.mutable.ArrayBuffer[OpenElement],
    source: String,
    start: Int,
    afterTag: Int,
    tag: String
  ): OpenElement =
    val breaksOut: Boolean =
      InForeignToHtml.contains(tag) ||
        (tag == "font" && Seq("color", "face", "size").exists(attr => tagHasAttribute(source, start, afterTag, attr)))
    if breaksOut then
      breakoutToHtml(stack)
      insertHtmlStart(stack, source, start, afterTag, tag)
    else
      val ns: String = stack.last.ns
      val opened: OpenElement = OpenElement(foreignName(tag, ns), ns, tagEncoding(source, start, afterTag, tag))
      if !tagSelfClosing(source, start, afterTag) then stack += opened
      opened

  @scala.annotation.tailrec
  private def breakoutToHtml(stack: scala.collection.mutable.ArrayBuffer[OpenElement]): Unit =
    stack.lastOption match
      case Some(current) if current.ns != HtmlNs && !isMathTextIntegration(current) && !isHtmlIntegration(current) =>
        stack.remove(stack.length - 1)
        breakoutToHtml(stack)
      case _ => ()

  private def closeElement(stack: scala.collection.mutable.ArrayBuffer[OpenElement], rawName: String): Unit =
    val tag: String = rawName.toLowerCase
    if stack.lastOption.exists(_.ns != HtmlNs) && (tag == "br" || tag == "p") then breakoutToHtml(stack)
    val matchAt: Int = stack.lastIndexWhere(element => element.name.equalsIgnoreCase(rawName) || element.name.equalsIgnoreCase(tag))
    if matchAt >= 0 then stack.remove(matchAt, stack.length - matchAt)

  /** jsoup 1.24.1 enters script data for HTML `script` and SVG `script`.
    * MathML `script` is ordinary markup (`TagSet` marks `script` as data only in SVG).
    * A self-closed SVG `script` is rewritten to a pair, so the scan does not skip it.
    */
  private def skipsRawText(opened: OpenElement, selfClosing: Boolean): Boolean =
    (opened.name.equalsIgnoreCase("script") && opened.ns == HtmlNs) ||
      (opened.name.equalsIgnoreCase("script") && opened.ns == SvgNs && !selfClosing) ||
      (opened.ns == HtmlNs && isRawTextElement(opened.name))

  private def tagSelfClosing(source: String, start: Int, afterTag: Int): Boolean =
    tagSlice(source, start, afterTag).dropRight(1).reverse.dropWhile(_ <= ' ').headOption.contains('/')

  private def tagEncoding(source: String, start: Int, afterTag: Int, tag: String): Option[String] =
    if tag != "annotation-xml" then None
    else tagAttribute(source, start, afterTag, "encoding")

  private def tagHasAttribute(source: String, start: Int, afterTag: Int, name: String): Boolean =
    tagAttribute(source, start, afterTag, name).isDefined

  private def tagSlice(source: String, start: Int, afterTag: Int): String =
    source.substring(start, math.min(source.length, afterTag))

  private def tagAttribute(source: String, start: Int, afterTag: Int, name: String): Option[String] =
    val tag: String = tagSlice(source, start, afterTag).drop(1).dropWhile(isTagNameChar)
    @scala.annotation.tailrec
    def loop(rest: String): Option[String] =
      val trimmed: String = rest.dropWhile(c => c <= ' ' || c == '/')
      if trimmed.isEmpty || trimmed.startsWith(">") then None
      else
        val attr: String = trimmed.takeWhile(c => c > ' ' && c != '=' && c != '/' && c != '>')
        val afterName: String = trimmed.drop(attr.length).dropWhile(_ <= ' ')
        val (value: String, next: String) =
          if !afterName.startsWith("=") then ("", afterName)
          else
            val raw: String = afterName.drop(1).dropWhile(_ <= ' ')
            raw.headOption match
              case Some('"') =>
                val body: String = raw.drop(1)
                (body.takeWhile(_ != '"'), body.dropWhile(_ != '"').drop(1))
              case Some('\'') =>
                val body: String = raw.drop(1)
                (body.takeWhile(_ != '\''), body.dropWhile(_ != '\'').drop(1))
              case _ =>
                (raw.takeWhile(c => c > ' ' && c != '>'), raw.dropWhile(c => c > ' ' && c != '>'))
        if attr.equalsIgnoreCase(name) then Some(value) else loop(next)
    loop(tag)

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
    * Comments, PIs, declarations, end tags, quoted attribute values, raw-text
    * element content, and SVG or MathML CDATA are skipped so a `<head` inside
    * those is not an explicit start tag.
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
    * `prepare` drops one leading `U+FEFF`. The scan then skips `U+FEFF`
    * wherever it skips whitespace, including after comments, PIs, bogus
    * declarations, and a doctype without a subset. Comments, PIs, and bogus
    * `<!` declarations are skipped. jsoup 1.24.1
    * `MarkupDeclarationOpen` turns `<!foo>` and HTML `<![CDATA[` into a bogus
    * comment that ends at `>`. A doctype without a subset is skipped so a
    * later prolog doctype subset is still seen. The scan stops at the first
    * start tag. HTML ignores a doctype after that.
    */
  private[xml] def hasHtmlInternalSubset(content: String): Boolean =
    val source: String = prepare(content).dropWhile(_ == '\uFEFF')
    @scala.annotation.tailrec
    def loop(rest: String): Boolean =
      val trimmed: String = rest.dropWhile(c => c <= ' ' || c == '\uFEFF')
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
