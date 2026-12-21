package org.podval.xml

import org.xml.sax.{Attributes, InputSource, XMLReader}
import org.xml.sax.ext.LexicalHandler
import org.xml.sax.helpers.DefaultHandler
import javax.xml.XMLConstants
import javax.xml.parsers.{SAXParser, SAXParserFactory}
import java.io.{ByteArrayInputStream, StringReader}
import java.nio.charset.{Charset, StandardCharsets}

// Note: written by Grok, re-written by me ;)
private[xml] object XmlParserSax:
  // JDK FEATURE_SECURE_PROCESSING defaults for these limits.
  private val EntityExpansionLimit: String = "2500"
  private val TotalEntitySizeLimit: String = "100000"
  private val MaxGeneralEntitySizeLimit: String = "100000"
  private val EntityReplacementLimit: String = "100000"

  /** JDK SAX. `LexicalHandler` reports CDATA as a distinct node kind. */
  def xmlReader: XMLReader =
    val factory: SAXParserFactory = SAXParserFactory.newInstance
    factory.setNamespaceAware(true)
    factory.setValidating(false)
    factory.setXIncludeAware(false)
    factory.setFeature(XMLConstants.FEATURE_SECURE_PROCESSING, true)
    val parser: SAXParser = factory.newSAXParser
    parser.setProperty(XMLConstants.ACCESS_EXTERNAL_DTD, "")
    parser.setProperty("jdk.xml.entityExpansionLimit", EntityExpansionLimit)
    parser.setProperty("jdk.xml.totalEntitySizeLimit", TotalEntitySizeLimit)
    parser.setProperty("jdk.xml.maxGeneralEntitySizeLimit", MaxGeneralEntitySizeLimit)
    parser.setProperty("jdk.xml.entityReplacementLimit", EntityReplacementLimit)
    val reader: XMLReader = parser.getXMLReader
    reader.setFeature("http://apache.org/xml/features/nonvalidating/load-external-dtd", false)
    reader
  
  def parseDocument(
    reader: => XMLReader,
    source: InputSource
  ): Either[Throwable, XmlDocument[Xml.Element]] =
    var rewritten: Option[XmlUndeclaredEntities.Rewritten] = None
    try
      val xmlReader: XMLReader = reader
      // TagSoup accepts HTML entity references. Rewrite only the JDK XML reader.
      val rewriteEntities: Boolean = !HtmlTagSoup.isReader(xmlReader)
      val prepared: InputSource =
        val preparedSourceResult = preparedSource(source, rewriteEntities)
        rewritten = preparedSourceResult._2
        preparedSourceResult._1
      xmlReader.setFeature("http://xml.org/sax/features/namespaces", true)
      // Include xmlns:* in the attribute list so namespace declarations become attributes
      xmlReader.setFeature("http://xml.org/sax/features/namespace-prefixes", true)
      // Put xmlns:* in the xmlns namespace (off by default for SAX1 compatibility).
      xmlReader.setFeature("http://xml.org/sax/features/xmlns-uris", true)
      xmlReader.setFeature("http://xml.org/sax/features/external-general-entities", false)
      xmlReader.setFeature("http://xml.org/sax/features/external-parameter-entities", false)
      // TagSoup does not recognise this Apache feature.
      if !HtmlTagSoup.isReader(xmlReader) then
        xmlReader.setFeature("http://apache.org/xml/features/nonvalidating/load-external-dtd", false)

      val builder: XmlBuilder = XmlBuilder()
      val handler: XmlParserSax = XmlParserSax(builder)

      xmlReader.setContentHandler(handler)
      xmlReader.setErrorHandler(handler)
      xmlReader.setProperty("http://xml.org/sax/properties/lexical-handler", handler)
      xmlReader.parse(prepared)

      Right(builder.document)
    catch
      case e: org.xml.sax.SAXParseException =>
        Left(rewritten.fold(e)(_.relocate(e)))
      case e: Throwable => Left(e)

  /** Buffer the source, reject a doctype internal subset, and keep a fresh stream for SAX. */
  private def preparedSource(
    source: InputSource,
    rewriteEntities: Boolean
  ): (InputSource, Option[XmlUndeclaredEntities.Rewritten]) =
    val copy: InputSource = InputSource()
    copy.setPublicId(source.getPublicId)
    copy.setSystemId(source.getSystemId)
    copy.setEncoding(source.getEncoding)
    val text: String =
      if source.getCharacterStream != null then
        val chars: String = readCharacters(source.getCharacterStream)
        copy.setCharacterStream(StringReader(chars))
        chars
      else if source.getByteStream != null then
        val bytes: Array[Byte] = source.getByteStream.readAllBytes()
        copy.setByteStream(ByteArrayInputStream(bytes))
        String(bytes, scanCharset(bytes, source.getEncoding))
      else
        val systemId: String = Option(source.getSystemId).filter(_.nonEmpty).getOrElse(
          throw XmlError("XML source has no character stream, byte stream, or system id")
        )
        val bytes: Array[Byte] =
          val stream = java.net.URI.create(systemId).toURL.openStream()
          try stream.readAllBytes()
          finally stream.close()
        copy.setByteStream(ByteArrayInputStream(bytes))
        String(bytes, scanCharset(bytes, source.getEncoding))
    if hasInternalSubset(text) then
      throw XmlError("Doctype internal subset is not supported")
    if !rewriteEntities then (copy, None)
    else
      // The decoded text is what the subset check already scanned. Pass characters
      // so SAX sees the rewritten references, not the original bytes.
      val rewritten: XmlUndeclaredEntities.Rewritten = XmlUndeclaredEntities.rewrite(text)
      copy.setByteStream(null)
      copy.setCharacterStream(StringReader(rewritten.text))
      (copy, Some(rewritten))

  private def readCharacters(reader: java.io.Reader): String =
    val out: java.io.StringWriter = java.io.StringWriter()
    reader.transferTo(out)
    out.toString

  private def scanCharset(bytes: Array[Byte], encoding: String): Charset =
    Option(encoding).filter(_.nonEmpty).map(Charset.forName).getOrElse(detectedCharset(bytes))

  private def detectedCharset(bytes: Array[Byte]): Charset =
    if startsWith(bytes, 0xEF, 0xBB, 0xBF) then StandardCharsets.UTF_8
    else if startsWith(bytes, 0xFE, 0xFF) then StandardCharsets.UTF_16BE
    else if startsWith(bytes, 0xFF, 0xFE) then StandardCharsets.UTF_16LE
    else if startsWith(bytes, 0x00, 0x3C) then StandardCharsets.UTF_16BE
    else if startsWith(bytes, 0x3C, 0x00) then StandardCharsets.UTF_16LE
    else StandardCharsets.UTF_8

  private def startsWith(bytes: Array[Byte], octets: Int*): Boolean =
    bytes.length >= octets.length && octets.zipWithIndex.forall: (octet, i) =>
      (bytes(i) & 0xff) == octet

  private def hasInternalSubset(text: String): Boolean =
    scanProlog(if text.startsWith("\uFEFF") then text.drop(1) else text)

  private def scanProlog(rest: String): Boolean =
    val trimmed: String = rest.dropWhile(_.isWhitespace)
    if trimmed.startsWith("<!--") then
      val end: Int = trimmed.indexOf("-->")
      end >= 0 && scanProlog(trimmed.drop(end + 3))
    else if trimmed.startsWith("<?") then
      val end: Int = trimmed.indexOf("?>")
      end >= 0 && scanProlog(trimmed.drop(end + 2))
    else if trimmed.startsWith("<!DOCTYPE") then
      doctypeHasInternalSubset(trimmed.drop("<!DOCTYPE".length))
    else false

  private def doctypeHasInternalSubset(rest: String): Boolean =
    def loop(remaining: String, quote: Option[Char]): Boolean =
      remaining.headOption match
        case None => false
        case Some(c) =>
          quote match
            case Some(q) => loop(remaining.tail, Option.when(c != q)(q))
            case None => c match
              case '"' | '\'' => loop(remaining.tail, Some(c))
              case '[' => true
              case '>' => false
              case _ => loop(remaining.tail, None)
    loop(rest, None)

private final class XmlParserSax(
  builder: XmlBuilder
) extends DefaultHandler with LexicalHandler:
  private var inCData: Boolean = false
  private var inDtd: Boolean = false
  private val cdata: StringBuilder = StringBuilder()

  private def charactersToBuilder(characters: Array[Char], start: Int, length: Int): Unit =
    val text: String = String(characters, start, length)
    if inCData then cdata.addAll(text) else builder.text(text)

  override def startElement(
    uri: String,
    localName: String,
    qName: String,
    attributes: Attributes
  ): Unit = builder.startElement(
    fromName(uri, localName, qName, isAttribute = false),
    fromAttributes(attributes)
  )

  override def endElement(uri: String, localName: String, qName: String): Unit =
    builder.endElement()

  override def characters(characters: Array[Char], start: Int, length: Int): Unit =
    charactersToBuilder(characters, start, length)

  override def ignorableWhitespace(characters: Array[Char], start: Int, length: Int): Unit =
    charactersToBuilder(characters, start, length)

  override def processingInstruction(target: String, data: String): Unit =
    if !inDtd then builder.processingInstruction(target = target, data = data)

  // LexicalHandler

  override def startDTD(name: String, publicId: String, systemId: String): Unit =
    inDtd = true
    builder.doctype(
      name,
      Option(publicId).filter(_.nonEmpty),
      Option(systemId).filter(_.nonEmpty)
    )

  override def endDTD(): Unit =
    inDtd = false

  override def startEntity(name: String): Unit = ()

  override def endEntity(name: String): Unit = ()

  override def skippedEntity(name: String): Unit =
    // A skipped entity stays as the characters `&name;`.
    builder.text(s"&$name;")

  override def startCDATA(): Unit =
    inCData = true

  override def endCDATA(): Unit =
    inCData = false
    builder.cdata(cdata.toString)
    cdata.clear()

  override def comment(characters: Array[Char], start: Int, length: Int): Unit =
    if !inDtd then builder.comment(String(characters, start, length))

private def fromName(
  uri: String,
  localName: String,
  qName: String,
  isAttribute: Boolean
): XmlName =
  val (prefix: Option[String], local: String) =
    val (pre, rest) = qName.span(_ != ':')
    if localName.nonEmpty then (Option.when(rest.nonEmpty)(pre).filter(_.nonEmpty), localName)
    else if rest.nonEmpty then (Some(pre), rest.drop(1))
    else (None, qName)

  XmlName(
    localName = local,
    namespace = XmlNamespace.of(
      prefix,
      XmlNamespace
        .wellKnown(prefix, local, isAttribute)
        .map(_.uri)
        .orElse(Option.when(uri.nonEmpty)(uri))
    )
  )

private def fromAttributes(
  attributes: Attributes
): Seq[(XmlName, String)] = (0 until attributes.getLength).map: i =>
  (
    fromName(
      uri = attributes.getURI(i),
      localName = attributes.getLocalName(i),
      qName = attributes.getQName(i),
      isAttribute = true
    ),
    attributes.getValue(i)
  )
