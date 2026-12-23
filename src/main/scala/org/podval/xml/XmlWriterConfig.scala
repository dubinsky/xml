package org.podval.xml

object XmlWriterConfig:
  object Plain extends XmlWriterConfig()

/** How to write an XML dialect. Element-name sets match local names.
  *
  * `render` writes [[Xml.Element]] and needs no given.
  * An empty element is `<e></e>` unless its local name is in `selfClose`, or
  * `selfCloseEmpty` is set.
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
  val stick: Set[String] = Set.empty
):
  def render(element: Xml.Element): String =
    XmlWriter.render(this, element, XmlWriter.widthDefault)

  def render(element: Xml.Element, width: Int): String =
    XmlWriter.render(this, element, width)

  def render(document: XmlDocument[Xml.Element]): String =
    XmlWriter.render(this, document, XmlWriter.widthDefault)

  def render(document: XmlDocument[Xml.Element], width: Int): String =
    XmlWriter.render(this, document, width)
