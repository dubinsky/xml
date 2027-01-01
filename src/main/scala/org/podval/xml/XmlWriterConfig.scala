package org.podval.xml

object XmlWriterConfig:
  object Plain extends XmlWriterConfig()

/** How to write an XML dialect. Element-name sets match local names.
  *
  * `render` writes [[Xml.Element]] and needs no given.
  * An empty element is `<e></e>` unless its local name is in `selfClose`, or
  * `selfCloseEmpty` is set.
  * `writeUnboundPrefixes` writes a prefixed name that has no URI and no
  * binding as that qName. The default rejects that name.
  */
// Describes how to write an XML dialect. Element-name sets match local names.
open class XmlWriterConfig(
  val preformat: Set[String] = Set.empty,
  // HTML raw-text: preserve layout like preformat, do not entity-encode text, break `</`.
  val rawText: Set[String] = Set.empty,
  val stack: Set[String] = Set.empty,
  // Phrasing: do not indent children, and glue to the previous element (same as cling).
  val unStack: Set[String] = Set.empty,
  val nest: Set[String] = Set.empty,
  val break: Set[String] = Set.empty,
  // Glue to the previous element even when both sides are elements.
  val cling: Set[String] = Set.empty,
  // Empty tags: local names written as <br/>; others as <script></script>.
  val selfClose: Set[String] = Set.empty,
  // Every empty element is `<e/>`. `selfClose` still applies when this is false.
  val selfCloseEmpty: Boolean = false,
  // Keep the tags on the content's first and last line. Does not cling to the previous element.
  val stick: Set[String] = Set.empty,
  // HTML dialect: write a still-unbound prefixed name as its qName.
  val writeUnboundPrefixes: Boolean = false,
  // HTML dialect: raw text is HTML script/style and SVG script, not MathML script or foreign style.
  private[xml] val htmlNamespaceRawText: Boolean = false
):
  /** Constructor through `writeUnboundPrefixes`. Namespace-aware HTML raw text stays off. */
  def this(
    preformat: Set[String],
    rawText: Set[String],
    stack: Set[String],
    unStack: Set[String],
    nest: Set[String],
    break: Set[String],
    cling: Set[String],
    selfClose: Set[String],
    selfCloseEmpty: Boolean,
    stick: Set[String],
    writeUnboundPrefixes: Boolean
  ) = this(
    preformat,
    rawText,
    stack,
    unStack,
    nest,
    break,
    cling,
    selfClose,
    selfCloseEmpty,
    stick,
    writeUnboundPrefixes,
    htmlNamespaceRawText = false
  )

  /** Previous constructor. A caller compiled against it still links, and unbound prefixes stay rejected. */
  def this(
    preformat: Set[String],
    rawText: Set[String],
    stack: Set[String],
    unStack: Set[String],
    nest: Set[String],
    break: Set[String],
    cling: Set[String],
    selfClose: Set[String],
    selfCloseEmpty: Boolean,
    stick: Set[String]
  ) = this(
    preformat,
    rawText,
    stack,
    unStack,
    nest,
    break,
    cling,
    selfClose,
    selfCloseEmpty,
    stick,
    writeUnboundPrefixes = false,
    htmlNamespaceRawText = false
  )

  def copy(
    preformat: Set[String] = this.preformat,
    rawText: Set[String] = this.rawText,
    stack: Set[String] = this.stack,
    unStack: Set[String] = this.unStack,
    nest: Set[String] = this.nest,
    break: Set[String] = this.break,
    cling: Set[String] = this.cling,
    selfClose: Set[String] = this.selfClose,
    selfCloseEmpty: Boolean = this.selfCloseEmpty,
    stick: Set[String] = this.stick,
    writeUnboundPrefixes: Boolean = this.writeUnboundPrefixes,
    htmlNamespaceRawText: Boolean = this.htmlNamespaceRawText
  ): XmlWriterConfig = XmlWriterConfig(
    preformat = preformat,
    rawText = rawText,
    stack = stack,
    unStack = unStack,
    nest = nest,
    break = break,
    cling = cling,
    selfClose = selfClose,
    selfCloseEmpty = selfCloseEmpty,
    stick = stick,
    writeUnboundPrefixes = writeUnboundPrefixes,
    htmlNamespaceRawText = htmlNamespaceRawText
  )

  /** Previous `copy`. A caller compiled against it still links and keeps this config's unbound-prefix flag. */
  def copy(
    preformat: Set[String],
    rawText: Set[String],
    stack: Set[String],
    unStack: Set[String],
    nest: Set[String],
    break: Set[String],
    cling: Set[String],
    selfClose: Set[String],
    selfCloseEmpty: Boolean,
    stick: Set[String]
  ): XmlWriterConfig = copy(
    preformat = preformat,
    rawText = rawText,
    stack = stack,
    unStack = unStack,
    nest = nest,
    break = break,
    cling = cling,
    selfClose = selfClose,
    selfCloseEmpty = selfCloseEmpty,
    stick = stick,
    writeUnboundPrefixes = writeUnboundPrefixes,
    htmlNamespaceRawText = htmlNamespaceRawText
  )

  /** `copy` through `writeUnboundPrefixes`. Keeps this config's HTML raw-text flag. */
  def copy(
    preformat: Set[String],
    rawText: Set[String],
    stack: Set[String],
    unStack: Set[String],
    nest: Set[String],
    break: Set[String],
    cling: Set[String],
    selfClose: Set[String],
    selfCloseEmpty: Boolean,
    stick: Set[String],
    writeUnboundPrefixes: Boolean
  ): XmlWriterConfig = copy(
    preformat = preformat,
    rawText = rawText,
    stack = stack,
    unStack = unStack,
    nest = nest,
    break = break,
    cling = cling,
    selfClose = selfClose,
    selfCloseEmpty = selfCloseEmpty,
    stick = stick,
    writeUnboundPrefixes = writeUnboundPrefixes,
    htmlNamespaceRawText = htmlNamespaceRawText
  )

  def render(element: Xml.Element): String =
    XmlWriter.render(this, element, XmlWriter.widthDefault)

  def render(element: Xml.Element, width: Int): String =
    XmlWriter.render(this, element, width)

  def render(document: XmlDocument[Xml.Element]): String =
    XmlWriter.render(this, document, XmlWriter.widthDefault)

  def render(document: XmlDocument[Xml.Element], width: Int): String =
    XmlWriter.render(this, document, width)
