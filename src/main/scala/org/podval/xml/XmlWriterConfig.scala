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
open class XmlWriterConfig private[xml] (
  val preformat: Set[String],
  // HTML raw-text: preserve layout like preformat, do not entity-encode text, break `</`.
  val rawText: Set[String],
  val stack: Set[String],
  // Phrasing: do not indent children, and glue to the previous element (same as cling).
  val unStack: Set[String],
  val nest: Set[String],
  val break: Set[String],
  // Glue to the previous element even when both sides are elements.
  val cling: Set[String],
  // Empty tags: local names written as <br/>; others as <script></script>.
  val selfClose: Set[String],
  // Every empty element is `<e/>`. `selfClose` still applies when this is false.
  val selfCloseEmpty: Boolean,
  // Keep the tags on the content's first and last line. Does not cling to the previous element.
  val stick: Set[String],
  // HTML dialect: write a still-unbound prefixed name as its qName.
  val writeUnboundPrefixes: Boolean,
  // HTML dialect: raw text is HTML script/style and SVG script, not MathML script or foreign style.
  private[xml] val htmlNamespaceRawText: Boolean
):
  /** Public constructor through `writeUnboundPrefixes`. Namespace-aware HTML raw text stays off. */
  def this(
    preformat: Set[String] = Set.empty,
    rawText: Set[String] = Set.empty,
    stack: Set[String] = Set.empty,
    unStack: Set[String] = Set.empty,
    nest: Set[String] = Set.empty,
    break: Set[String] = Set.empty,
    cling: Set[String] = Set.empty,
    selfClose: Set[String] = Set.empty,
    selfCloseEmpty: Boolean = false,
    stick: Set[String] = Set.empty,
    writeUnboundPrefixes: Boolean = false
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

  /** Public `copy` through `writeUnboundPrefixes`. Keeps this config's HTML raw-text flag. */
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
    writeUnboundPrefixes: Boolean = this.writeUnboundPrefixes
  ): XmlWriterConfig = new XmlWriterConfig(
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

  private[xml] def copy(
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
    writeUnboundPrefixes: Boolean,
    htmlNamespaceRawText: Boolean
  ): XmlWriterConfig = new XmlWriterConfig(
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
    writeUnboundPrefixes = writeUnboundPrefixes
  )

  def render(element: Xml.Element): String =
    XmlWriter.render(this, element, XmlWriter.widthDefault)

  def render(element: Xml.Element, width: Int): String =
    XmlWriter.render(this, element, width)

  def render(document: XmlDocument[Xml.Element]): String =
    XmlWriter.render(this, document, XmlWriter.widthDefault)

  def render(document: XmlDocument[Xml.Element], width: Int): String =
    XmlWriter.render(this, document, width)
