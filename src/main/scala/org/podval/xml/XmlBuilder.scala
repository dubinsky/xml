package org.podval.xml

import scala.collection.mutable

/** Builds an [[Xml]] document. Consecutive text chunks merge; CDATA stays a
  * separate child, including an empty section. See [[text]] and [[cdata]].
  */
private[xml] final class XmlBuilder:
  private final class Frame(
    val name: XmlName,
    val attributes: Seq[(XmlName, String)],
    val children: mutable.ArrayBuffer[XmlNode],
    val text: StringBuilder = StringBuilder()
  )

  private val frames: mutable.Stack[Frame] = mutable.Stack.empty

  private var root: Option[Xml.Element] = None

  private val prologBuf: mutable.ArrayBuffer[XmlMisc] = mutable.ArrayBuffer.empty

  private val epilogueBuf: mutable.ArrayBuffer[XmlMisc] = mutable.ArrayBuffer.empty

  private var doctypeValue: Option[XmlDoctype] = None

  private def done: Boolean = root.nonEmpty

  def result: Xml.Element =
    if !done then throw XmlError("XmlBuilder has no document element")
    root.get

  def documentOption: Option[XmlDocument[Xml.Element]] = root.map: element =>
    XmlDocument(
      declaration = None,
      doctype = doctypeValue,
      prolog = prologBuf.toSeq,
      root = element,
      epilogue = epilogueBuf.toSeq
    )

  def document: XmlDocument[Xml.Element] =
    documentOption.getOrElse(throw XmlError("XmlBuilder has no document element"))

  def startElement(name: XmlName, attributes: Seq[(XmlName, String)]): Unit =
    flushOpenText()
    frames.push(Frame(name, attributes, mutable.ArrayBuffer.empty))

  def startElement(element: Xml.Element): Unit =
    startElement(element.getName, element.getAttributes)
    element.getChildren.foreach(addChild)

  def endElement(): Unit =
    if frames.isEmpty then throw XmlError("XmlBuilder.endElement with no open element")
    val frame: Frame = frames.pop()
    flushText(frame)
    val element: Xml.Element = Xml.element(frame.name, frame.attributes, frame.children.toSeq)
    if frames.nonEmpty
    then addChild(element)
    else root match
      case Some(existing) =>
        throw XmlError(
          s"Multiple top-level elements: ${existing.getName.localName}, ${element.getName.localName}"
        )
      case None =>
        root = Some(element)

  private def addChild(child: XmlNode): Unit =
    if frames.nonEmpty then appendChild(frames.top, child)

  def doctype(name: String, publicId: Option[String], systemId: Option[String]): Unit =
    if root.isEmpty then
      doctypeValue = Some(XmlDoctype(name, publicId, systemId))

  def processingInstruction(target: String, data: String): Unit =
    val instruction: XmlNode.ProcessingInstruction = XmlNode.ProcessingInstruction(target, data)
    if frames.nonEmpty then addChild(instruction) else addMisc(instruction)

  def comment(text: String): Unit =
    val node: XmlNode.Comment = XmlNode.Comment(text)
    if frames.nonEmpty then addChild(node) else addMisc(node)

  private def addMisc(misc: XmlMisc): Unit =
    if root.isEmpty then prologBuf += misc else epilogueBuf += misc

  /** Parser character chunks of one text run. Consecutive Text nodes merge;
    * CDATA stays a separate child (a CDATA section is delimited), including
    * an empty section. Empty text is dropped. */
  def text(value: String): Unit =
    if value.nonEmpty then addChild(Xml.text(value))

  /** CDATA child, including an empty section. Empty text is still dropped
    * by [[text]].
    */
  def cdata(value: String): Unit =
    addChild(Xml.cdata(value))

  private def flushOpenText(): Unit =
    if frames.nonEmpty then flushText(frames.top)

  private def flushText(frame: Frame): Unit =
    if frame.text.nonEmpty then
      val value: String = frame.text.toString
      frame.text.clear()
      frame.children += Xml.text(value)

  private def appendText(frame: Frame, more: String): Unit =
    if frame.text.isEmpty then
      frame.children.lastOption.flatMap(_.asText).foreach: prev =>
        frame.children.dropRightInPlace(1)
        frame.text.append(prev)
    frame.text.append(more)

  private def appendChild(frame: Frame, child: XmlNode): Unit = child.asText match
    case Some(more) => appendText(frame, more)
    case None =>
      flushText(frame)
      frame.children += child
