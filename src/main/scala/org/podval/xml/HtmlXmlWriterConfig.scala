package org.podval.xml

/** HTML dialect. `selfCloseEmpty` stays off, so an empty `script` stays
  * `<script></script>` and `br` stays `<br/>`. HTML `script`/`style` and SVG
  * `script` are raw text. MathML `script` and SVG/MathML `style` are markup.
  * This HTML dialect never emits `xmlns*`. A prefixed name is written as
  * that qName. A processing instruction whose data contains `>` is
  * rejected: HTML ends the instruction at that `>`. A copy that keeps
  * this HTML dialect rejects the same way. `render` writes [[Xml.Element]]
  * and needs no given.
  */
object HtmlXmlWriterConfig extends XmlWriterConfig(
  preformat = XmlElement.preformat.map(_.localName).toSet,
  rawText = XmlElement.rawText.map(_.localName).toSet,
  stack = XmlElement.stack.map(_.localName).toSet,
  unStack = XmlElement.unStack.map(_.localName).toSet,
  nest = Set.empty,
  break = XmlElement.break.map(_.localName).toSet,
  cling = Set.empty,
  selfClose = XmlElement.selfClose.map(_.localName).toSet,
  selfCloseEmpty = false,
  stick = Set.empty,
  writeUnboundPrefixes = true,
  htmlNamespaceRawText = true
)
