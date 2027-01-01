package org.podval.xml

/** HTML dialect. `selfCloseEmpty` stays off, so an empty `script` stays
  * `<script></script>` and `br` stays `<br/>`. HTML `script`/`style` and SVG
  * `script` are raw text. MathML `script` and SVG/MathML `style` are markup.
  * A prefixed name that still has no URI and no binding is written as
  * that qName. `render` writes [[Xml.Element]] and needs no given.
  */
object HtmlXmlWriterConfig extends XmlWriterConfig(
  preformat = XmlElement.preformat.map(_.localName).toSet,
  rawText = XmlElement.rawText.map(_.localName).toSet,
  stack = XmlElement.stack.map(_.localName).toSet,
  unStack = XmlElement.unStack.map(_.localName).toSet,
  break = XmlElement.break.map(_.localName).toSet,
  selfClose = XmlElement.selfClose.map(_.localName).toSet,
  writeUnboundPrefixes = true,
  htmlNamespaceRawText = true
)
