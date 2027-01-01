package org.podval.xml

/** Namespace context used when a name is created.
  *
  * The tree has no namespace inheritance. A name keeps the URI it was given
  * at creation. `xmlns :=` on a DSL call fills this context for that call
  * only and does not store an attribute.
  */
final case class XmlNs(
  defaultUri: Option[String] = None,
  prefixes: Map[String, String] = Map.empty
):
  private val boundDefault: Option[String] = defaultUri.filter(_.nonEmpty)
  private val boundPrefixes: Map[String, String] = prefixes.filter((_, uri) => uri.nonEmpty)

  def element(
    name: String,
    attributes: Seq[(String, String)] = Seq.empty,
    children: Seq[Xml.Node] = Seq.empty
  ): Xml.Element =
    attributes.foreach((attr, _) => XmlNs.rejectXmlns(attr))
    Xml.element(
      this.name(name, isAttribute = false),
      attributes.map((attr, value) => this.name(attr, isAttribute = true) -> value),
      children
    )

  def name(qName: String, isAttribute: Boolean): XmlName =
    XmlNs.rejectXmlns(qName)
    val parsed: XmlName = XmlName.parseQName(qName)
    resolve(parsed, isAttribute)

  def resolve(parsed: XmlName, isAttribute: Boolean): XmlName =
    val inScope: Option[String] = parsed.prefix.filter(_.nonEmpty) match
      case Some(prefix) => boundPrefixes.get(prefix)
      case None if !isAttribute => boundDefault
      case None => None
    val uri: Option[String] =
      XmlNamespace.resolve(parsed.prefix, parsed.localName, isAttribute, inScope)
    parsed.copy(namespace = XmlNamespace.of(parsed.prefix, uri))

  def withDefault(uri: String): XmlNs =
    copy(defaultUri = Option(uri).filter(_.nonEmpty))

  def withPrefix(prefix: String, uri: String): XmlNs =
    if uri.isEmpty then copy(prefixes = prefixes - prefix)
    else copy(prefixes = prefixes.updated(prefix, uri))

object XmlNs extends XmlNsLowPriority:
  val empty: XmlNs = XmlNs()

  def rejectXmlns(name: String): Unit =
    if isXmlnsQName(name) then throw XmlError("xmlns is not an attribute")

  def rejectXmlns(name: XmlName): Unit =
    if name.isXmlnsDeclaration then throw XmlError("xmlns is not an attribute")

  def isXmlnsQName(name: String): Boolean =
    name == "xmlns" || name.startsWith("xmlns:")

  def rejectXmlnsAttributes(attributes: Seq[(XmlName, String)]): Unit =
    attributes.foreach((name, _) => rejectXmlns(name))

  /** Bind a foreign-tree name from that tree's own `xmlns*` declarations. */
  def bindForeign(
    qName: String,
    attributes: Seq[(String, String)],
    isAttribute: Boolean
  ): XmlName =
    val parsed: XmlName = XmlName.parseQName(qName)
    val declared: Option[String] = parsed.prefix.filter(_.nonEmpty) match
      case Some(prefix) =>
        attributes.collectFirst { case (n, v) if n == s"xmlns:$prefix" => v }
      case None if !isAttribute =>
        attributes.collectFirst { case (n, v) if n == "xmlns" => v }
      case None => None
    val uri: Option[String] =
      XmlNamespace.resolve(parsed.prefix, parsed.localName, isAttribute, declared.filter(_.nonEmpty))
    parsed.copy(namespace = XmlNamespace.of(parsed.prefix, uri))

  def bindForeign(
    name: XmlName,
    attributes: Seq[(XmlName, String)],
    isAttribute: Boolean
  ): XmlName =
    bindForeign(name.qName, XmlName.asPairs(attributes), isAttribute)

/** Empty namespace context. A `given XmlNs` in scope wins. */
private[xml] trait XmlNsLowPriority:
  given emptyXmlNs: XmlNs = XmlNs.empty
