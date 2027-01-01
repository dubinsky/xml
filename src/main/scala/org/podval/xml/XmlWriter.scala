package org.podval.xml

import org.typelevel.paiges.Doc

/** Pretty-printer for [[Xml.Element]].
  *
  * Scala XML's pretty-printer inserts a break between `</e1>` and `<e2>` in
  * `<e1>...</e1><e2>...</e2>` and between `</e1>` and `text` in
  * `<e1>...</e1>text`, which separates notes from what they annotate and
  * punctuation from its content. Attempts to change that behaviour, including
  * `Print.merge`, were not successful.
  * Li Haoyi's compact streaming printer can be tuned only by rewriting the
  * algorithm. This writer uses Typelevel Paiges
  * (https://github.com/typelevel/paiges), after Phil Wadler's
  * "A prettier printer", so dialect layout stays declarative.
  *
  * The XML dialect synthesizes a declaration from name URIs. A declaration is
  * written only when that prefix is not already bound to the same URI. An
  * unprefixed name with no URI under a default namespace writes `xmlns=""`.
  * The HTML dialect never emits `xmlns*`.
  * An empty element is `<e></e>` unless its local name is in `selfClose`, or
  * `selfCloseEmpty` is set.
  * `xml:space="preserve"` writes that subtree like `preformat`: consecutive
  * spaces, newlines, and tabs stay, and text is still entity-encoded.
  * Descendants inherit that until `xml:space="default"`. A bare `space`
  * attribute does not match. `rawText` still wins over `xml:space="preserve"`,
  * and dialect `preformat` still wins over `xml:space="default"`.
  */
object XmlWriter:
  private val indent: Int = 2

  val widthDefault: Int = 120

  // Paiges `Doc.text` turns real newlines into indentable `Line`s, and `Doc.hardLine`
  // still emits the current nesting indent. `Doc.zeroWidth("\n")` writes a literal
  // unindented newline so preformatted, CDATA, comment, and raw-text lines stay exact.
  private def literalDoc(markup: String): Doc =
    val lines: Seq[String] = splitLines(markup)
    lines.drop(1).foldLeft(Doc.text(lines.head)): (doc, line) =>
      doc + Doc.zeroWidth("\n") + Doc.text(line)

  /** In-scope namespace bindings. `None` is the default xmlns. `xml` starts bound. */
  private final case class NsScope(bindings: Map[Option[String], String]) derives CanEqual:
    def get(prefix: Option[String]): Option[String] = bindings.get(prefix.filter(_.nonEmpty))

    def bind(prefix: Option[String], uri: String): NsScope =
      val key: Option[String] = prefix.filter(_.nonEmpty)
      if uri.isEmpty then NsScope(bindings - key) else NsScope(bindings.updated(key, uri))

  private object NsScope:
    val root: NsScope = NsScope(Map(Some(XmlNamespace.xml.prefix.get) -> XmlNamespace.xml.uri))

  /** `Some(None)` is a default `xmlns`. `Some(Some(prefix))` is `xmlns:prefix`. */
  private def declaredPrefix(name: XmlName): Option[Option[String]] =
    if !name.isXmlnsDeclaration then None
    else if name.isDefaultXmlns then Some(None)
    else Some(Some(name.localName))

  private def attributesAndScope(
    element: Xml.Element,
    parent: NsScope
  )(using config: XmlWriterConfig): (Seq[(String, String)], NsScope) =
    val existing: Seq[(XmlName, String)] = element.getAttributes
    if config.htmlNamespaceRawText then
      (XmlName.asPairs(existing), parent)
    else
      val synthesized: Seq[(XmlName, String)] =
        undeclareDefault(element.getName, parent) ++
          (element.getName +: existing.map(_._1)).foldLeft(Seq.empty[(XmlName, String)]): (acc, name) =>
            neededDeclaration(name, parent, acc, existing)
      val child: NsScope = synthesized.foldLeft(parent): (scope, pair) =>
        val (name, value) = pair
        declaredPrefix(name).fold(scope)(prefix => scope.bind(prefix, value))
      requireBoundPrefixes(element.getName, existing.map(_._1), child)
      (XmlName.asPairs(synthesized ++ existing), child)

  private def undeclareDefault(name: XmlName, parent: NsScope): Seq[(XmlName, String)] =
    if name.prefix.forall(_.isEmpty) && name.uri.isEmpty && parent.get(None).isDefined then
      Seq(XmlName.xmlnsAttribute(None, ""))
    else Seq.empty

  /** Prefixed names with no URI are legal only when that prefix is already bound,
    * unless the dialect writes that unbound name. Any name carrying a URI must
    * match the binding in scope. */
  private def requireBoundPrefixes(
    elementName: XmlName,
    attrNames: Seq[XmlName],
    scope: NsScope
  )(using config: XmlWriterConfig): Unit =
    def checkPrefix(name: XmlName): Unit =
      if !name.isXmlnsDeclaration then
        name.prefix.filter(_.nonEmpty).foreach: prefix =>
          val bound: Option[String] = scope.get(Some(prefix))
          name.uri match
            case None if bound.isEmpty =>
              if !config.writeUnboundPrefixes then
                throw XmlError(s"Unbound prefix: $prefix on ${name.qName}")
            case Some(uri) if !bound.contains(uri) =>
              throw XmlError(
                s"Conflicting binding for prefix $prefix on ${name.qName}: declared ${bound.getOrElse("")}, expected $uri"
              )
            case _ => ()
    checkPrefix(elementName)
    if elementName.prefix.forall(_.isEmpty) then
      elementName.uri.foreach: uri =>
        if !scope.get(None).contains(uri) then
          throw XmlError(
            s"Conflicting default namespace on ${elementName.qName}: declared ${scope.get(None).getOrElse("")}, expected $uri"
          )
    attrNames.foreach(checkPrefix)

  private def neededDeclaration(
    name: XmlName,
    scope: NsScope,
    already: Seq[(XmlName, String)],
    existing: Seq[(XmlName, String)]
  ): Seq[(XmlName, String)] =
    if name.isXmlnsDeclaration || name.isXml then already
    else name.uri match
      case Some(uri) =>
        val prefix: Option[String] = name.prefix.filter(_.nonEmpty)
        // Only this element's own xmlns (and declarations already synthesized for it).
        // An ancestor binding must not suppress a child rebinding of the same prefix.
        val declaredHere: Boolean = (existing ++ already).exists: (decl, _) =>
          declaredPrefix(decl).contains(prefix)
        if declaredHere || scope.get(prefix).contains(uri) then already
        else already :+ XmlName.xmlnsAttribute(prefix, uri)
      case None => already

  private def closesEmpty(using config: XmlWriterConfig)(name: XmlName): Boolean =
    config.selfCloseEmpty || name.localNameIn(config.selfClose)

  def render(config: XmlWriterConfig, element: Xml.Element, width: Int): String =
    fromElement(
      element,
      canBreakLeft = true,
      canBreakRight = true,
      NsScope.root,
      xmlSpace = false,
      width,
      HtmlForeign.html
    )(using config)
      .render(width)
      .appended('\n')

  def render(config: XmlWriterConfig, document: XmlDocument[Xml.Element], width: Int): String =
    if config.htmlNamespaceRawText then
      (document.prolog ++ document.epilogue).foreach:
        case pi: XmlNode.ProcessingInstruction => writtenPi(pi)(using config)
        case _ => ()
    document.prefix + render(config, document.root, width) + document.suffix

  /** HTML PI data ends at `>`. The HTML dialect rejects a `>` that XML would keep. */
  private def writtenPi(pi: XmlNode.ProcessingInstruction)(using config: XmlWriterConfig): String =
    if config.htmlNamespaceRawText && pi.data.contains('>') then
      throw XmlError(s"HTML processing instruction '${pi.target}' data contains '>'")
    else pi.markup

  private enum Token:
    case Word(value: String)
    case Space()
    case Tree(node: XmlNode)

  /** `xml:space` is local `space` in the XML namespace. A bare `space` attribute does not match. */
  private def xmlSpaceValue(element: Xml.Element): Option[String] = element.getAttributes.collectFirst:
    case (name, value) if name.localName == XmlAttribute.XmlSpace.localName && name.isXml => value

  /** `"preserve"` turns the flag on; `"default"` turns it off; any other value leaves the inherited flag. */
  private def xmlSpacePreserve(element: Xml.Element, inherited: Boolean): Boolean = xmlSpaceValue(element) match
    case Some("preserve") => true
    case Some("default") => false
    case _ => inherited

  private def fromElement(
    element: Xml.Element,
    canBreakLeft: Boolean,
    canBreakRight: Boolean,
    scope: NsScope,
    xmlSpace: Boolean,
    width: Int,
    foreign: HtmlForeign
  )(using config: XmlWriterConfig): Doc =
    val name: XmlName = element.getName
    val space: Boolean = xmlSpacePreserve(element, xmlSpace)
    val childForeign: HtmlForeign = HtmlForeign.child(foreign, element)
    if writesRawText(element, foreign) then
      literalDoc(rawTextElement(element, scope))
    else if name.localNameIn(config.preformat) || space then
      literalDoc(
        preformatElement(element, scope, space, dialect = name.localNameIn(config.preformat), width, childForeign)
      )
    else
      fromMixedElement(element, canBreakLeft, canBreakRight, scope, space, width, childForeign)

  private def fromMixedElement(
    element: Xml.Element,
    canBreakLeft: Boolean,
    canBreakRight: Boolean,
    scope: NsScope,
    xmlSpace: Boolean,
    width: Int,
    foreign: HtmlForeign
  )(using config: XmlWriterConfig): Doc =
    val (attributeValues: Seq[(String, String)], childScope: NsScope) = attributesAndScope(element, scope)
    val attributes: Doc =
      if attributeValues.isEmpty then Doc.empty
      else Doc.lineOrSpace + Doc.intercalate(
        Doc.lineOrSpace,
        attributeValues.map((name, value) => Doc.text(s"$name=${XmlEncode.quote(value)}"))
      )

    val tokens: List[Token] = tokenize(element.getChildren.toList)
    val chunks: List[List[Token]] = chunkify(tokens)
    val noText: Boolean = !tokens.exists(hasCharacters)
    val whitespaceLeft: Boolean = tokens.headOption.exists(isSpace)
    val whitespaceRight: Boolean = tokens.lastOption.exists(isSpace)
    val charactersLeft: Boolean = tokens.headOption.exists(hasCharacters)
    val charactersRight: Boolean = tokens.lastOption.exists(hasCharacters)
    val canBreakLeft1: Boolean = canBreakLeft || whitespaceLeft
    val canBreakRight1: Boolean = canBreakRight || whitespaceRight
    val children: List[Doc] = mapEnds(chunks)(
      one = fromChunk(_, canBreakLeft1, canBreakRight1, childScope, xmlSpace, width, foreign),
      first = fromChunk(_, canBreakLeft1, true, childScope, xmlSpace, width, foreign),
      middle = fromChunk(_, true, true, childScope, xmlSpace, width, foreign),
      last = fromChunk(_, true, canBreakRight1, childScope, xmlSpace, width, foreign)
    )

    val name: XmlName = element.getName
    val qName: String = name.qName

    if children.isEmpty then
      Doc.text(s"<$qName") + attributes + Doc.lineOrEmpty + (
        if closesEmpty(name)
        then Doc.text("/>")
        else Doc.text(s"></$qName>")
      )
    else
      val start: Doc = Doc.text(s"<$qName") + attributes + Doc.lineOrEmpty + Doc.text(">")
      val end: Doc = Doc.text(s"</$qName>")

      val stack: Boolean =
        noText &&
        !name.localNameIn(config.unStack) &&
        ((children.length >= 2) || ((children.length == 1) && name.localNameIn(config.stack)))

      if stack then
        // If this is clearly a bunch of elements - stack 'em with an indent:
        Doc.cat(Seq(
          start,
          Doc.cat(children.map(child => (Doc.hardLine + child).nested(XmlWriter.indent))),
          Doc.hardLine,
          end
        ))
      else if name.localNameIn(config.nest) then
        // If this is forced-nested element - nest it:
        Doc.intercalate(Doc.lineOrSpace, children).tightBracketBy(left = start, right = end, XmlWriter.indent)
      else
        // Mixed content or non-break-off-able attachments on the side(s) cause flow-style;
        // character content should stick to the opening and closing tags.
        // unStack (phrasing): a break after the start tag or before the end tag is a visible
        // HTML space, e.g. "(<span>\n  <a>posuk</a>" → "( posuk".
        // unStack: a break here would become a visible HTML space.
        // stick: a verse line keeps `<l>` on the first word and `</l>` on the last.
        val breakAtTags: Boolean =
          !name.localNameIn(config.unStack) && !name.localNameIn(config.stick)
        Doc.cat(Seq(
          start,
          if breakAtTags && canBreakLeft && !charactersLeft then Doc.lineOrEmpty else Doc.empty,
          Doc.intercalate(Doc.lineOrSpace, children),
          if breakAtTags && canBreakRight && !charactersRight then Doc.lineOrEmpty else Doc.empty,
          end
        ))

  @scala.annotation.tailrec
  private def tokenize(
    nodes: List[XmlNode],
    acc: List[Token] = Nil
  ): List[Token] = nodes match
    case Nil => acc.reverse
    case n :: ns => n.asText match
      case None => tokenize(ns, Token.Tree(n) :: acc)
      case Some(_) =>
        val (texts, rest) = nodes.span(_.asText.isDefined)
        val more = words(squashBigWhitespace(texts.flatMap(_.asText).mkString))
        tokenize(rest, more.reverse ::: acc)

  private def squashBigWhitespace(what: String): String = what
    .replace("\r\n", " ")
    .replace('\r', ' ')
    .replace('\n', ' ')
    .replace('\t', ' ')

  @scala.annotation.tailrec
  private def words(text: String, acc: List[Token] = Nil): List[Token] =
    if text.isEmpty then acc.reverse else
      val (spaces: String, afterSpaces: String) = text.span(_ == ' ')
      val acc1 = if spaces.isEmpty then acc else Token.Space() :: acc
      val (word: String, afterWord: String) = afterSpaces.span(_ != ' ')
      if word.isEmpty then acc1.reverse
      else words(afterWord, Token.Word(word) :: acc1)

  private def isSpace(token: Token): Boolean = token match
    case Token.Space() => true
    case _ => false

  private def hasCharacters(token: Token): Boolean = token match
    case Token.Word(_) => true
    case Token.Space() => false
    case Token.Tree(node) => node.isCharacters

  private def clings(using config: XmlWriterConfig)(
    prev: Token,
    next: Token
  ): Boolean =
    def elementOf(token: Token): Option[Xml.Element] = token match
      case Token.Tree(node) => node.asElement
      case _ => None
    val nextElement: Option[Xml.Element] = elementOf(next)
    elementOf(prev).isEmpty || nextElement.isEmpty ||
      nextElement.exists: el =>
        val name: XmlName = el.getName
        name.localNameIn(config.cling) || name.localNameIn(config.unStack)

  private def chunkify(using config: XmlWriterConfig)(
    tokens: List[Token]
  ): List[List[Token]] =
    @scala.annotation.tailrec
    def loop(
      remaining: List[Token],
      acc: List[List[Token]]
    ): List[List[Token]] = remaining.dropWhile(isSpace) match
      case Nil => acc.reverse
      case head :: tail =>
        @scala.annotation.tailrec
        def take(
          prev: Token,
          rest: List[Token],
          acc: List[Token]
        ): (List[Token], List[Token]) = rest match
          case Nil => (acc.reverse, Nil)
          case Token.Space() :: ns => (acc.reverse, ns)
          case n :: ns if clings(prev, n) => take(n, ns, n :: acc)
          case _ => (acc.reverse, rest)
        val (chunk, after) = take(head, tail, head :: Nil)
        loop(after, chunk :: acc)
    loop(tokens, Nil)

  private def mapEnds[A, B](xs: List[A])(
    one: A => B,
    first: A => B,
    middle: A => B,
    last: A => B
  ): List[B] = xs match
    case Nil => Nil
    case x :: Nil => List(one(x))
    case head :: tail =>
      first(head) :: tail.dropRight(1).map(middle) ::: last(tail.last) :: Nil

  private def fromChunk(using config: XmlWriterConfig)(
    tokens: List[Token],
    canBreakLeft: Boolean,
    canBreakRight: Boolean,
    scope: NsScope,
    xmlSpace: Boolean,
    width: Int,
    foreign: HtmlForeign
  ): Doc = Doc.cat(mapEnds(tokens)(
    one = token => fromToken(token, canBreakLeft, canBreakRight, scope, xmlSpace, width, foreign),
    first = token => fromToken(token, canBreakLeft, canBreakRight = false, scope, xmlSpace, width, foreign),
    middle = token => fromToken(token, canBreakLeft = false, canBreakRight = false, scope, xmlSpace, width, foreign),
    last = token => fromToken(token, canBreakLeft = false, canBreakRight, scope, xmlSpace, width, foreign)
  ))

  private def fromToken(using config: XmlWriterConfig)(
    token: Token,
    canBreakLeft: Boolean,
    canBreakRight: Boolean,
    scope: NsScope,
    xmlSpace: Boolean,
    width: Int,
    foreign: HtmlForeign
  ): Doc = token match
    case Token.Word(value) => Doc.text(XmlEncode.encodeText(value))
    case Token.Space() => Doc.space
    case Token.Tree(node) => fromNode(node, canBreakLeft, canBreakRight, scope, xmlSpace, width, foreign)

  private def fromNode(using config: XmlWriterConfig)(
    node: XmlNode,
    canBreakLeft: Boolean,
    canBreakRight: Boolean,
    scope: NsScope,
    xmlSpace: Boolean,
    width: Int,
    foreign: HtmlForeign
  ): Doc = node match
    case element: Xml.Element =>
      val result: Doc = fromElement(element, canBreakLeft, canBreakRight, scope, xmlSpace, width, foreign)
      // Note: suppressing extra hardLine when lb is in a stack is non-trivial - and not worth it :)
      if canBreakRight && element.getName.localNameIn(config.break) then result + Doc.hardLine else result
    case XmlNode.Text(value) => Doc.text(XmlEncode.encodeText(value))
    case XmlNode.CData(value) => literalDoc(cdataMarkup(value))
    case comment: XmlNode.Comment => literalDoc(comment.markup)
    case pi: XmlNode.ProcessingInstruction => literalDoc(writtenPi(pi))

  private enum LiteralPart:
    case Run(text: String)
    case Other(node: XmlNode)

  private def coalesce(nodes: Seq[XmlNode], asRun: XmlNode => Option[String]): List[LiteralPart] =
    nodes.foldLeft(List.empty[LiteralPart]): (acc, node) =>
      asRun(node) match
        case Some(text) => acc match
          case LiteralPart.Run(prev) :: rest => LiteralPart.Run(prev + text) :: rest
          case _ => LiteralPart.Run(text) :: acc
        case None => LiteralPart.Other(node) :: acc
    .reverse

  private def splitLines(text: String): Seq[String] =
    text.split("\n", -1).toSeq

  private def attributeText(pairs: Seq[(String, String)]): String =
    if pairs.isEmpty then ""
    else pairs.map((name, value) => s"$name=${XmlEncode.quote(value)}").mkString(" ", " ", "")

  private def wrapLiteral(
    element: Xml.Element,
    attributes: String,
    inner: String
  )(using config: XmlWriterConfig): String =
    val qName: String = element.getName.qName
    if inner.isEmpty then
      if closesEmpty(element.getName)
      then s"<$qName$attributes/>"
      else s"<$qName$attributes></$qName>"
    else s"<$qName$attributes>$inner</$qName>"

  private def rawTextElement(
    element: Xml.Element,
    scope: NsScope
  )(using config: XmlWriterConfig): String =
    val (pairs: Seq[(String, String)], childScope: NsScope) = attributesAndScope(element, scope)
    val attributes: String = attributeText(pairs)
    val inner: String = rawInner(element.getChildren, childScope)
    wrapLiteral(element, attributes, if inner.isEmpty then "" else XmlEncode.protectHtmlRawText(inner))

  private def rawInner(using config: XmlWriterConfig)(
    nodes: Seq[XmlNode],
    scope: NsScope
  ): String =
    coalesce(nodes, node => node.asText.orElse(node.asCData)).map:
      case LiteralPart.Run(text) => text
      case LiteralPart.Other(node) => node match
        case el: Xml.Element => rawTextElement(el, scope)
        case XmlNode.Text(text) => text
        case XmlNode.CData(text) => text
        case comment: XmlNode.Comment => comment.markup
        case pi: XmlNode.ProcessingInstruction => writtenPi(pi)
    .mkString

  private def preformatElement(
    element: Xml.Element,
    scope: NsScope,
    xmlSpace: Boolean,
    dialect: Boolean,
    width: Int,
    foreign: HtmlForeign
  )(using config: XmlWriterConfig): String =
    val (pairs: Seq[(String, String)], childScope: NsScope) = attributesAndScope(element, scope)
    wrapLiteral(
      element,
      attributeText(pairs),
      preformatChildren(element.getChildren, childScope, xmlSpace, dialect, width, foreign)
    )

  private def preformatChildren(using config: XmlWriterConfig)(
    nodes: Seq[XmlNode],
    scope: NsScope,
    xmlSpace: Boolean,
    dialect: Boolean,
    width: Int,
    foreign: HtmlForeign
  ): String =
    coalesce(nodes, _.asText).map:
      case LiteralPart.Run(text) => XmlEncode.encodeText(text)
      case LiteralPart.Other(node) => node match
        case el: Xml.Element => preformatChild(el, scope, xmlSpace, dialect, width, foreign)
        case XmlNode.Text(text) => XmlEncode.encodeText(text)
        case XmlNode.CData(value) => cdataMarkup(value)
        case comment: XmlNode.Comment => comment.markup
        case pi: XmlNode.ProcessingInstruction => writtenPi(pi)
    .mkString

  /** Descendants of a preformatted element stay preformatted unless inherited `xml:space` is
    * turned off with `xml:space="default"`. Dialect `preformat` and `rawText` still win.
    */
  private def preformatChild(using config: XmlWriterConfig)(
    element: Xml.Element,
    scope: NsScope,
    xmlSpace: Boolean,
    dialect: Boolean,
    width: Int,
    foreign: HtmlForeign
  ): String =
    val name: XmlName = element.getName
    val space: Boolean = xmlSpacePreserve(element, xmlSpace)
    val childDialect: Boolean = dialect || name.localNameIn(config.preformat)
    val childForeign: HtmlForeign = HtmlForeign.child(foreign, element)
    if writesRawText(element, foreign) then rawTextElement(element, scope)
    else if childDialect || space then preformatElement(element, scope, space, childDialect, width, childForeign)
    else mixedLiteral(element, scope, space, width, childForeign)

  private def mixedLiteral(using config: XmlWriterConfig)(
    element: Xml.Element,
    scope: NsScope,
    xmlSpace: Boolean,
    width: Int,
    foreign: HtmlForeign
  ): String =
    fromMixedElement(
      element,
      canBreakLeft = true,
      canBreakRight = true,
      scope,
      xmlSpace,
      width,
      foreign
    ).render(width)

  /** HTML dialect raw text is HTML `script`/`style` and SVG `script`.
    * Other configs still match `rawText` by local name.
    */
  private def writesRawText(element: Xml.Element, foreign: HtmlForeign)(using config: XmlWriterConfig): Boolean =
    if !element.getName.localNameIn(config.rawText) then false
    else if !config.htmlNamespaceRawText then true
    else
      val ns: HtmlForeign = HtmlForeign.of(foreign, element)
      val local: String = element.getName.localName
      if local.equalsIgnoreCase("script") then ns == HtmlForeign.Html || ns == HtmlForeign.Svg
      else if local.equalsIgnoreCase("style") then ns == HtmlForeign.Html
      else true

  /** `]]>` is illegal inside one CDATA section; split so the bytes round-trip. */
  private def cdataMarkup(value: String): String =
    s"<![CDATA[${value.replace("]]>", "]]]]><![CDATA[>")}]]>"

/** Foreign-content namespace for HTML dialect raw text.
  * Parsed HTML names carry the jsoup namespace URI. Constructed and inserted
  * nodes stay URI-less, so ancestors and local names still decide for those.
  */
private enum HtmlForeign derives CanEqual:
  case Html, Svg, Math, MathText, MathAnnotation

private object HtmlForeign:
  val html: HtmlForeign = Html

  private val SvgUri: String = "http://www.w3.org/2000/svg"
  private val MathUri: String = "http://www.w3.org/1998/Math/MathML"
  private val XhtmlUri: String = "http://www.w3.org/1999/xhtml"

  /** Parse-scanner breakout tags. A foreign `font` breaks out only with `color`, `face`, or `size`. */
  private val InForeignToHtml: Set[String] = Set(
    "b", "big", "blockquote", "body", "br", "center", "code", "dd", "div", "dl", "dt",
    "em", "embed", "h1", "h2", "h3", "h4", "h5", "h6", "head", "hr", "i", "img", "li",
    "listing", "menu", "meta", "nobr", "ol", "p", "pre", "ruby", "s", "small", "span",
    "strike", "strong", "sub", "sup", "table", "tt", "u", "ul", "var"
  )

  def of(parent: HtmlForeign, element: Xml.Element): HtmlForeign =
    element.getName.uri match
      case Some(SvgUri) => Svg
      case Some(MathUri) => Math
      case Some(XhtmlUri) => Html
      case _ =>
        val local: String = element.getName.localName
        parent match
          case MathText if local == "mglyph" || local == "malignmark" => Math
          case MathText => htmlStart(local)
          case MathAnnotation if local.equalsIgnoreCase("svg") => Svg
          case MathAnnotation if breaksOut(element) => htmlStart(local)
          case MathAnnotation => Math
          case Math | Svg if breaksOut(element) => htmlStart(local)
          case Html => htmlStart(local)
          case _ => parent

  def child(parent: HtmlForeign, element: Xml.Element): HtmlForeign =
    val ns: HtmlForeign = of(parent, element)
    val local: String = element.getName.localName
    ns match
      case Html => Html
      case Svg =>
        if local == "foreignObject" || local == "desc" || local == "title" then Html else Svg
      case Math =>
        if Set("mi", "mn", "mo", "ms", "mtext").contains(local) then MathText
        else if local == "annotation-xml" && htmlEncoding(element) then Html
        else if local == "annotation-xml" then MathAnnotation
        else Math
      case MathText => Html
      case MathAnnotation => MathAnnotation

  /** HTML insertion creates an SVG or MathML element for those start tags. */
  private def htmlStart(local: String): HtmlForeign =
    if local.equalsIgnoreCase("svg") then Svg
    else if local.equalsIgnoreCase("math") then Math
    else Html

  private def breaksOut(element: Xml.Element): Boolean =
    val local: String = element.getName.localName.toLowerCase
    InForeignToHtml.contains(local) ||
      (local == "font" && element.getAttributes.exists: (name, _) =>
        name.localName.equalsIgnoreCase("color") ||
          name.localName.equalsIgnoreCase("face") ||
          name.localName.equalsIgnoreCase("size")
      )

  private def htmlEncoding(element: Xml.Element): Boolean =
    element.getAttributes.exists: (name, value) =>
      name.localName.equalsIgnoreCase("encoding") &&
        (value.equalsIgnoreCase("text/html") || value.equalsIgnoreCase("application/xhtml+xml"))
