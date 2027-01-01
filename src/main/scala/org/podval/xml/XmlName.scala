package org.podval.xml

import zio.blocks.schema.Schema

/** Expanded name: local part and optional namespace (URI + prefix).
  *
  * `xmlns*` stay attributes (declarations for the writer). This is the
  * in-scope name of an element or attribute, including URIs inherited from
  * ancestors. */
final case class XmlName(
  localName: String,
  namespace: Option[XmlNamespace] = None
) derives CanEqual:
  require(XmlSyntax.isNcName(localName), s"XmlName localName is not an NCName: $localName")
  prefix.filter(_.nonEmpty).foreach: p =>
    require(XmlSyntax.isNcName(p), s"XmlName prefix is not an NCName: $p")

  def prefix: Option[String] = namespace.flatMap(_.prefix)

  def uri: Option[String] = namespace.map(_.uri).filter(_.nonEmpty)

  def qName: String =
    prefix.filter(_.nonEmpty).fold(localName)(p => s"$p:$localName")

  def isDefaultXmlns: Boolean =
    prefix.isEmpty && (XmlNamespace.xmlns.prefix.contains(localName) || uri.contains(XmlNamespace.xmlns.uri))

  def isXmlnsDeclaration: Boolean =
    prefix == XmlNamespace.xmlns.prefix || isDefaultXmlns

  def isXml: Boolean =
    prefix == XmlNamespace.xml.prefix || uri.contains(XmlNamespace.xml.uri)

  def isInclude: Boolean =
    localName == "include" &&
    (uri.contains(XmlNamespace.xinclude.uri) || prefix.contains("xi"))

  /** Same in-scope name: local part and URI, ignoring prefix. */
  def sameAs(other: XmlName): Boolean =
    localName == other.localName && uri == other.uri

  def sameAs(attr: XmlAttribute): Boolean = sameAs(attr.name)

  /** Catalog element: local + prefix, URI ignored (default-namespace DocBook `a` is still `A`). */
  def is(elem: XmlElement): Boolean =
    localName == elem.localName && prefix == elem.name.prefix

  /** Catalog attribute: Clark identity (`xml:id` ≠ `id`). */
  def is(attr: XmlAttribute): Boolean = sameAs(attr.name)

  /** A pattern that contains `:` matches this qualified name.
    * A pattern with no colon matches this local name, whatever the prefix.
    * A `tei:p` name matches `"p"` and `"tei:p"`.
    * An unprefixed `p` does not match `"tei:p"`.
    */
  def matches(expected: String): Boolean =
    if expected.contains(':') then qName == expected else localName == expected

  def matchesAny(expected: Iterable[String]): Boolean = expected.exists(matches)

  def localNameIn(names: Set[String]): Boolean = names.contains(localName)

object XmlName:
  given schema: Schema[XmlName] = Schema.derived

  def parseQName(name: String): XmlName = name.span(_ != ':') match
    case (prefix, rest) if prefix.nonEmpty && rest.nonEmpty =>
      XmlName(localName = rest.drop(1), namespace = XmlNamespace.of(Some(prefix), None))
    case _ => XmlName(name)

  def parse(
    name: String,
    attributes: Seq[(String, String)] = Seq.empty,
    isAttribute: Boolean = false,
    existing: Option[XmlName] = None
  ): XmlName =
    val parsed: XmlName = parseQName(name)
    bind(parsed, isAttribute, xmlnsUri(parsed.prefix, attributes, isAttribute), existing)

  /** Like `parse`, with xmlns taken from already-expanded attributes (`declaredUri`). */
  def parseDeclared(
    name: String,
    attributes: Seq[(XmlName, String)],
    isAttribute: Boolean = false,
    existing: Option[XmlName] = None
  ): XmlName =
    val parsed: XmlName = parseQName(name)
    bind(parsed, isAttribute, declaredUri(parsed.prefix, attributes, isAttribute), existing)

  def parseDeclared(
    name: XmlName,
    attributes: Seq[(XmlName, String)],
    isAttribute: Boolean
  ): XmlName =
    bind(name, isAttribute, declaredUri(name.prefix, attributes, isAttribute), Some(name))

  private def bind(
    parsed: XmlName,
    isAttribute: Boolean,
    declared: Option[String],
    existing: Option[XmlName]
  ): XmlName =
    val inScope: Option[String] =
      declared.orElse(existing.filter(_.prefix == parsed.prefix).flatMap(_.uri))
    val uri: Option[String] =
      XmlNamespace.resolve(parsed.prefix, parsed.localName, isAttribute, inScope)
    parsed.copy(namespace = XmlNamespace.of(parsed.prefix, uri))

  def attributes(attributes: Seq[(String, String)]): Seq[(XmlName, String)] =
    attributes.map((name, value) => parse(name, attributes, isAttribute = true) -> value)

  def xmlnsUri(
    prefix: Option[String],
    attributes: Seq[(String, String)],
    isAttribute: Boolean
  ): Option[String] = prefix match
    case Some(p) => attributes.collectFirst { case (n, v) if n == s"xmlns:$p" => v }
    case None if !isAttribute => attributes.collectFirst { case (n, v) if n == "xmlns" => v }
    case None => None

  def declaredUri(
    prefix: Option[String],
    attributes: Seq[(XmlName, String)],
    isAttribute: Boolean
  ): Option[String] = prefix match
    case Some(p) =>
      attributes.collectFirst { case (n, v) if n.isXmlnsDeclaration && n.localName == p => v }
    case None if !isAttribute =>
      attributes.collectFirst { case (n, v) if n.isDefaultXmlns => v }
    case None => None

  def asPairs(attributes: Seq[(XmlName, String)]): Seq[(String, String)] =
    attributes.map((name, value) => name.qName -> value)

  def xmlnsAttribute(prefix: Option[String], uri: String): (XmlName, String) = prefix.filter(_.nonEmpty) match
    case Some(p) => XmlName(localName = p, namespace = Some(XmlNamespace.xmlns)) -> uri
    case None => XmlName(localName = "xmlns", namespace = Some(XmlNamespace.xmlns.unprefixed)) -> uri

  /** Reject a name URI that disagrees with an `xmlns*` already on this element,
    * or two names on this element that share a prefix and disagree on URI.
    * HTML trees store the URI only as that declaration, so conversion cannot
    * keep both. The messages match the writer. The first URI seen for a
    * prefix, walking the element name and then attributes, is the declared URI.
    */
  def requireMatchingDeclarations(
    name: XmlName,
    attributes: Seq[(XmlName, String)]
  ): Unit =
    requireMatchingDeclaration(name, attributes, isAttribute = false)
    attributes.foreach: (attribute, _) =>
      requireMatchingDeclaration(attribute, attributes, isAttribute = true)
    requireSharedPrefixUris(name, attributes)

  private def requireSharedPrefixUris(
    name: XmlName,
    attributes: Seq[(XmlName, String)]
  ): Unit =
    (name +: attributes.map(_._1)).foldLeft(Map.empty[String, String]): (seen, n) =>
      n.prefix.filter(_.nonEmpty).flatMap(prefix => n.uri.filter(_ => !n.isXmlnsDeclaration && !n.isXml).map(prefix -> _)) match
        case Some((prefix, uri)) =>
          seen.get(prefix) match
            case Some(declared) if declared != uri =>
              throw XmlError(
                s"Conflicting binding for prefix $prefix on ${n.qName}: declared $declared, expected $uri"
              )
            case Some(_) => seen
            case None => seen.updated(prefix, uri)
        case None => seen
    ()

  private def requireMatchingDeclaration(
    name: XmlName,
    attributes: Seq[(XmlName, String)],
    isAttribute: Boolean
  ): Unit =
    name.uri.foreach: uri =>
      declaredUri(name.prefix, attributes, isAttribute).foreach: declared =>
        if declared != uri then
          name.prefix.filter(_.nonEmpty) match
            case Some(prefix) =>
              throw XmlError(
                s"Conflicting binding for prefix $prefix on ${name.qName}: declared $declared, expected $uri"
              )
            case None =>
              throw XmlError(
                s"Conflicting default namespace on ${name.qName}: declared $declared, expected $uri"
              )

  /** `xmlns*` for URIs on `name` and attributes that are not already declared. */
  def xmlnsDeclarations(
    name: XmlName,
    attributes: Seq[(XmlName, String)]
  ): Seq[(XmlName, String)] =
    (name +: attributes.map(_._1)).foldLeft(Seq.empty[(XmlName, String)]): (acc, n) =>
      n.uri match
        case Some(uri) if !n.isXmlnsDeclaration && !n.isXml =>
          val all: Seq[(XmlName, String)] = attributes ++ acc
          if declaredUri(n.prefix, all, isAttribute = false).isDefined then acc
          else acc :+ xmlnsAttribute(n.prefix, uri)
        case _ => acc
