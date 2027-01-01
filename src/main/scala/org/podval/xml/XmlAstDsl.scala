package org.podval.xml

/** Construction DSL for [[Xml]]: tag functions, `:=` / `+=`, `ToXmlMod` flattening, `.when`, script helpers.
  * Inspired by ZIO Blocks HTML (`zio-blocks-html`; version in `build.gradle`).
  * Mixed into [[Xml]] only.
  */
private[xml] trait XmlAstDsl[ELEMENT]:
  this: XmlAst[ELEMENT] =>

  enum XmlMod derives CanEqual:
    case SetAttr(name: XmlName, value: String)
    case RemoveAttr(name: XmlName)
    case AppendAttr(name: XmlName, value: String, separator: String)
    case Child(node: Node)
    case Many(mods: Seq[XmlMod])
    case Empty

  trait ToXmlMod[-A]:
    def toMod(a: A): XmlMod

  object ToXmlMod:
    given xmlMod: ToXmlMod[XmlMod]:
      def toMod(a: XmlMod): XmlMod = a
    given string: ToXmlMod[String]:
      def toMod(s: String): XmlMod = XmlMod.Child(text(s))
    given node: ToXmlMod[Node]:
      def toMod(n: Node): XmlMod = XmlMod.Child(n)
    given option: [A] => ToXmlMod[A] => ToXmlMod[Option[A]]:
      def toMod(a: Option[A]): XmlMod = a match
        case None => XmlMod.Empty
        case Some(v) => summon[ToXmlMod[A]].toMod(v)
    given seq: [A] => ToXmlMod[A] => ToXmlMod[Seq[A]]:
      def toMod(as: Seq[A]): XmlMod = XmlMod.Many(as.map(summon[ToXmlMod[A]].toMod))
    given conversion: [A] => ToXmlMod[A] => Conversion[A, XmlMod]:
      def apply(a: A): XmlMod = summon[ToXmlMod[A]].toMod(a)

  final class Attr(val name: XmlName):
    /** Stores `value`, including an empty string (`alt=""`).
      * `xmlns := uri` is construction-context sugar and does not store an attribute.
      */
    def :=(value: String): XmlMod = XmlMod.SetAttr(name, value)
    /** `false` omits the attribute; `true` writes `"true"`.
      * `xmlns := true` and `xmlns := false` throw: a namespace URI is not a Boolean.
      */
    def :=(value: Boolean): XmlMod =
      if name.isXmlnsDeclaration then throw XmlError("xmlns is not an attribute")
      else if value then XmlMod.SetAttr(name, "true")
      else XmlMod.RemoveAttr(name)
    def remove: XmlMod =
      if name.isXmlnsDeclaration then throw XmlError("xmlns is not an attribute")
      else XmlMod.RemoveAttr(name)

  final class MultiAttr(name: XmlName, separator: String = " "):
    def :=(value: String): XmlMod = XmlMod.SetAttr(name, value)
    def +=(value: String): XmlMod = XmlMod.AppendAttr(name, value, separator)

  private def flatten(mods: Seq[XmlMod]): Seq[XmlMod] =
    mods.flatMap:
      case XmlMod.Many(inner) => flatten(inner)
      case XmlMod.Empty => Seq.empty
      case other => Seq(other)

  private def contextOf(base: XmlNs, mods: Seq[XmlMod]): XmlNs =
    val declared: Seq[(XmlName, String)] = flatten(mods).collect:
      case XmlMod.SetAttr(name, value) if name.isXmlnsDeclaration => name -> value
      case XmlMod.RemoveAttr(name) if name.isXmlnsDeclaration =>
        throw XmlError("xmlns is not an attribute")
    declared.foldLeft(base): (ns, pair) =>
      val (name, value) = pair
      if name.isDefaultXmlns then
        declared.collect { case (other, uri) if other.isDefaultXmlns && uri != value => uri }.headOption.foreach: other =>
          throw XmlError(s"Conflicting default namespace: declared $other, expected $value")
        ns.withDefault(value)
      else
        val prefix: String = name.localName
        declared.collect:
          case (other, uri) if other.isXmlnsDeclaration && !other.isDefaultXmlns && other.localName == prefix && uri != value =>
            uri
        .headOption.foreach: other =>
          throw XmlError(s"Conflicting binding for prefix $prefix: declared $other, expected $value")
        ns.withPrefix(prefix, value)

  private def applyMods(ns: XmlNs, element: Element, mods: Seq[XmlMod], created: Boolean): Element =
    val resolvedNs: XmlNs = contextOf(ns, mods)
    val startName: XmlName =
      if created then resolvedNs.resolve(XmlName.parseQName(element.getName.qName), isAttribute = false)
      else element.getName
    val start: (Seq[(XmlName, String)], Nodes) = (element.getAttributes, element.getChildren)
    val (attrs, children) = flatten(mods).foldLeft(start): (state, mod) =>
      applyOne(resolvedNs, state, mod)
    this.element(startName, attrs, children)

  private def resolveModAttr(ns: XmlNs, name: XmlName, attrs: Seq[(XmlName, String)]): XmlName =
    XmlNs.rejectXmlns(name)
    attrs.map(_._1).find(_.qName == name.qName).getOrElse(ns.resolve(XmlName.parseQName(name.qName), isAttribute = true))

  private def applyOne(
    ns: XmlNs,
    state: (Seq[(XmlName, String)], Nodes),
    mod: XmlMod
  ): (Seq[(XmlName, String)], Nodes) =
    val (as, cs) = state
    mod match
      case XmlMod.Empty => state
      case XmlMod.Many(inner) => inner.foldLeft(state)(applyOne(ns, _, _))
      case XmlMod.RemoveAttr(name) if name.isXmlnsDeclaration =>
        throw XmlError("xmlns is not an attribute")
      case XmlMod.SetAttr(name, _) if name.isXmlnsDeclaration => state
      case XmlMod.RemoveAttr(name) =>
        val resolved: XmlName = resolveModAttr(ns, name, as)
        (as.filterNot((n, _) => n.qName == resolved.qName), cs)
      case XmlMod.SetAttr(name, value) =>
        val resolved: XmlName = resolveModAttr(ns, name, as)
        (as.filterNot((n, _) => n.qName == resolved.qName).appended(resolved -> value), cs)
      case XmlMod.AppendAttr(name, value, sep) =>
        val resolved: XmlName = resolveModAttr(ns, name, as)
        as.collectFirst { case (n, v) if n.qName == resolved.qName => v } match
          case None => (as.appended(resolved -> value), cs)
          case Some(prev) =>
            (as.filterNot((n, _) => n.qName == resolved.qName).appended(resolved -> s"$prev$sep$value"), cs)
      case XmlMod.Child(node) => (as, cs.appended(node))

  private def tagged(elem: XmlElement, mods: Seq[XmlMod])(using ns: XmlNs): Element =
    applyMods(ns, element(elem), mods, created = true)

  private def tagged(name: String, mods: Seq[XmlMod])(using ns: XmlNs): Element =
    applyMods(ns, element(ns.name(name, isAttribute = false), Seq.empty, Seq.empty), mods, created = true)

  final def element(name: String, mods: Conversion.into[XmlMod]*)(using XmlNs): Element =
    tagged(name, mods)

  extension (element: Element)
    def when(condition: Boolean)(mods: Conversion.into[XmlMod]*)(using XmlNs): Element =
      if condition then applyMods(summon[XmlNs], element, mods, created = false) else element
    def inlineJs(code: String)(using XmlNs): Element =
      applyMods(summon[XmlNs], element, Seq(XmlMod.Child(text(code))), created = false)
    def externalJs(url: String)(using XmlNs): Element =
      applyMods(summon[XmlNs], element, Seq(XmlMod.SetAttr(XmlAttribute.Src.name, url)), created = false)

  private def attrName(qName: String): XmlName = XmlNs.empty.name(qName, isAttribute = true)

  val className: MultiAttr = MultiAttr(XmlAttribute.CssClass.name)
  val id: Attr = Attr(XmlAttribute.Id.name)
  val href: Attr = Attr(XmlAttribute.Href.name)
  val src: Attr = Attr(XmlAttribute.Src.name)
  val rel: MultiAttr = MultiAttr(XmlAttribute.Rel.name)
  val titleAttr: Attr = Attr(XmlAttribute.Title.name)
  val contentAttr: Attr = Attr(XmlAttribute.Content.name)
  val langAttr: Attr = Attr(XmlAttribute.Lang.name)
  val `type`: Attr = Attr(XmlAttribute.Type.name)
  val typeAttr: Attr = `type`
  val `for`: Attr = Attr(XmlAttribute.For.name)
  val forAttr: Attr = `for`
  val target: Attr = Attr(XmlAttribute.Target.name)
  val role: Attr = Attr(XmlAttribute.Role.name)
  val name: Attr = Attr(XmlAttribute.Name.name)
  val charset: Attr = Attr(XmlAttribute.Charset.name)
  val httpEquiv: Attr = Attr(XmlAttribute.HttpEquiv.name)
  val itemProp: Attr = Attr(XmlAttribute.ItemProp.name)
  val itemType: Attr = Attr(XmlAttribute.ItemType.name)
  val itemScope: Attr = Attr(XmlAttribute.ItemScope.name)
  val hidden: Attr = Attr(XmlAttribute.Hidden.name)
  val datetime: Attr = Attr(XmlAttribute.Datetime.name)
  val xmlns: Attr = Attr(XmlAttribute.Xmlns.name)
  def xmlns(prefix: String): Attr = Attr(XmlAttribute.Xmlns(prefix).name)

  def aria(name: String): Attr = Attr(attrName(s"aria-$name"))
  def attr(qName: String): Attr = Attr(attrName(qName))

  // One function per [[XmlElement]], named by local name. `object` and `var` are keywords.
  def a(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.A, mods)
  def abbr(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Abbr, mods)
  def area(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Area, mods)
  def article(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Article, mods)
  def aside(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Aside, mods)
  def audio(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Audio, mods)
  def b(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.B, mods)
  def base(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Base, mods)
  def bdi(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Bdi, mods)
  def bdo(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Bdo, mods)
  def blockquote(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Blockquote, mods)
  def body(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Body, mods)
  def br(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Br, mods)
  def button(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Button, mods)
  def cite(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Cite, mods)
  def code(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Code, mods)
  def col(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Col, mods)
  def data(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Data, mods)
  def dd(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Dd, mods)
  def del(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Del, mods)
  def details(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Details, mods)
  def dfn(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Dfn, mods)
  def div(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Div, mods)
  def dl(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Dl, mods)
  def dt(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Dt, mods)
  def em(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Em, mods)
  def embed(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Embed, mods)
  def figcaption(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Figcaption, mods)
  def figure(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Figure, mods)
  def footer(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Footer, mods)
  def h1(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.H1, mods)
  def h2(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.H2, mods)
  def h3(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.H3, mods)
  def head(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Head, mods)
  def header(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Header, mods)
  def hr(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Hr, mods)
  def html(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Html, mods)
  def i(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.I, mods)
  def iframe(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Iframe, mods)
  def img(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Img, mods)
  def input(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Input, mods)
  def kbd(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Kbd, mods)
  def label(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Label, mods)
  def li(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Li, mods)
  def link(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Link, mods)
  def main(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Main, mods)
  def mark(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Mark, mods)
  def meta(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Meta, mods)
  def nav(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Nav, mods)
  def noscript(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Noscript, mods)
  def `object`(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Object, mods)
  def ol(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Ol, mods)
  def option(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Option, mods)
  def p(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.P, mods)
  def picture(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Picture, mods)
  def pre(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Pre, mods)
  def q(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Q, mods)
  def s(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.S, mods)
  def samp(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Samp, mods)
  def script(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Script, mods)
  def small(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Small, mods)
  def source(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Source, mods)
  def span(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Span, mods)
  def strong(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Strong, mods)
  def style(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Style, mods)
  def sub(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Sub, mods)
  def summary(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Summary, mods)
  def sup(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Sup, mods)
  def table(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Table, mods)
  def td(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Td, mods)
  def th(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Th, mods)
  def time(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Time, mods)
  def title(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Title, mods)
  def tr(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Tr, mods)
  def track(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Track, mods)
  def u(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.U, mods)
  def ul(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Ul, mods)
  def `var`(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Var, mods)
  def video(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Video, mods)
  def wbr(mods: Conversion.into[XmlMod]*)(using XmlNs): Element = tagged(XmlElement.Wbr, mods)
