package org.podval.xml

import org.xml.sax.{Attributes, InputSource, XMLReader}
import org.xml.sax.ext.LexicalHandler
import org.xml.sax.helpers.DefaultHandler
import javax.xml.XMLConstants
import javax.xml.parsers.{SAXParser, SAXParserFactory}
import java.io.StringReader
import java.nio.ByteBuffer
import java.nio.charset.{CharacterCodingException, Charset, CodingErrorAction, StandardCharsets}
import java.nio.charset.{IllegalCharsetNameException, UnsupportedCharsetException}

// Note: written by Grok, re-written by me ;)
private[xml] object XmlParserSax:
  // JDK FEATURE_SECURE_PROCESSING defaults for these limits.
  private val EntityExpansionLimit: String = "2500"
  private val TotalEntitySizeLimit: String = "100000"
  private val MaxGeneralEntitySizeLimit: String = "100000"
  private val EntityReplacementLimit: String = "100000"

  /** JDK SAX. `LexicalHandler` reports CDATA as a distinct node kind.
    *
    * SAX parse enables `FEATURE_SECURE_PROCESSING`, sets `ACCESS_EXTERNAL_DTD`
    * to `""`, and turns off external general entities, external parameter
    * entities, and `load-external-dtd`. A failure to set `load-external-dtd`
    * is fatal on the JDK parser. JAXP limits are `jdk.xml.entityExpansionLimit`
    * 2500, `jdk.xml.totalEntitySizeLimit` 100000,
    * `jdk.xml.maxGeneralEntitySizeLimit` 100000, and
    * `jdk.xml.entityReplacementLimit` 100000.
    *
    * JDK SAX is XInclude-unaware (`setXIncludeAware(false)`). Xerces nested
    * `xml:base` is still wrong (https://issues.apache.org/jira/browse/XERCESJ-1102).
    */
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
    parseDocumentOption(reader, source).flatMap:
      case Some(document) => Right(document)
      case None => Left(XmlError("XmlBuilder has no document element"))

  def parseDocumentOption(
    reader: => XMLReader,
    source: InputSource
  ): Either[Throwable, Option[XmlDocument[Xml.Element]]] =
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
      // parseHtml skips it because TagSoup does not recognise it.
      if !HtmlTagSoup.isReader(xmlReader) then
        xmlReader.setFeature("http://apache.org/xml/features/nonvalidating/load-external-dtd", false)

      val builder: XmlBuilder = XmlBuilder()
      val handler: XmlParserSax = XmlParserSax(builder)

      xmlReader.setContentHandler(handler)
      xmlReader.setErrorHandler(handler)
      xmlReader.setProperty("http://xml.org/sax/properties/lexical-handler", handler)
      xmlReader.parse(prepared)

      Right(builder.documentOption)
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
    val fromCharacters: Boolean = source.getCharacterStream != null
    val decoded: String =
      if fromCharacters then
        val chars: String = readCharacters(source.getCharacterStream)
        copy.setCharacterStream(StringReader(chars))
        chars
      else
        val bytes: Array[Byte] =
          if source.getByteStream != null then source.getByteStream.readAllBytes()
          else
            val systemId: String = Option(source.getSystemId).filter(_.nonEmpty).getOrElse(
              throw XmlError("XML source has no character stream, byte stream, or system id")
            )
            val stream = java.net.URI.create(systemId).toURL.openStream()
            try stream.readAllBytes()
            finally stream.close()
        decodeXmlBytes(bytes, source.getEncoding)
    // Character streams are already decoded. Byte and systemId loads detect encoding
    // and drop one leading U+FEFF before the subset scan and the entity rewrite.
    // A doctype with an internal subset, including empty `[]`, is rejected.
    // PUBLIC and SYSTEM doctypes without a subset still parse; the external DTD is not loaded.
    if hasInternalSubset(decoded) then
      throw XmlError("Doctype internal subset is not supported")
    if !rewriteEntities then
      if !fromCharacters then
        copy.setByteStream(null)
        copy.setCharacterStream(StringReader(decoded))
      (copy, None)
    else
      // The decoded text is what the subset check already scanned. Pass characters
      // so SAX sees the rewritten references, not the original bytes.
      val rewritten: XmlUndeclaredEntities.Rewritten = XmlUndeclaredEntities.rewrite(decoded)
      copy.setByteStream(null)
      copy.setCharacterStream(StringReader(rewritten.text))
      (copy, Some(rewritten))

  private def readCharacters(reader: java.io.Reader): String =
    val out: java.io.StringWriter = java.io.StringWriter()
    reader.transferTo(out)
    out.toString

  /** XML 1.0 Appendix F: BOM / first octets, then the declaration, then `InputSource` encoding, then UTF-8. */
  private def decodeXmlBytes(bytes: Array[Byte], inputEncoding: String): String =
    val detected: DetectedEncoding = detectEncoding(bytes)
    val initialText: String = stripLeadingBom(decode(bytes, detected.charset))
    val declared: Option[String] = declarationEncoding(bytes, detected, initialText)
    val charset: Charset = resolveCharset(detected, declared, inputEncoding)
    if charset.name.equalsIgnoreCase(detected.charset.name) then initialText
    else stripLeadingBom(decode(bytes, charset))

  private enum BomKind derives CanEqual:
    case Utf8, Utf16Be, Utf16Le, Utf32Be, Utf32Le

  private enum EncodingFamily derives CanEqual:
    case Utf8, Utf16, Utf32, Other

  private final case class DetectedEncoding(
    charset: Charset,
    bom: Option[BomKind],
    family: EncodingFamily
  )

  private def detectEncoding(bytes: Array[Byte]): DetectedEncoding =
    // Four-octet patterns before two-octet ones so UTF-32 LE BOM `FF FE 00 00`
    // is not mistaken for UTF-16 LE.
    if startsWith(bytes, 0x00, 0x00, 0xFE, 0xFF) then
      DetectedEncoding(Charset.forName("UTF-32BE"), Some(BomKind.Utf32Be), EncodingFamily.Utf32)
    else if startsWith(bytes, 0xFF, 0xFE, 0x00, 0x00) then
      DetectedEncoding(Charset.forName("UTF-32LE"), Some(BomKind.Utf32Le), EncodingFamily.Utf32)
    else if startsWith(bytes, 0x00, 0x00, 0xFF, 0xFE) then
      throw XmlError("Unsupported UCS-4 octet order 2143")
    else if startsWith(bytes, 0xFE, 0xFF, 0x00, 0x00) then
      throw XmlError("Unsupported UCS-4 octet order 3412")
    else if startsWith(bytes, 0x00, 0x00, 0x00, 0x3C) then
      DetectedEncoding(Charset.forName("UTF-32BE"), None, EncodingFamily.Utf32)
    else if startsWith(bytes, 0x3C, 0x00, 0x00, 0x00) then
      DetectedEncoding(Charset.forName("UTF-32LE"), None, EncodingFamily.Utf32)
    else if startsWith(bytes, 0xEF, 0xBB, 0xBF) then
      DetectedEncoding(StandardCharsets.UTF_8, Some(BomKind.Utf8), EncodingFamily.Utf8)
    else if startsWith(bytes, 0xFE, 0xFF) then
      DetectedEncoding(StandardCharsets.UTF_16BE, Some(BomKind.Utf16Be), EncodingFamily.Utf16)
    else if startsWith(bytes, 0xFF, 0xFE) then
      DetectedEncoding(StandardCharsets.UTF_16LE, Some(BomKind.Utf16Le), EncodingFamily.Utf16)
    else if startsWith(bytes, 0x00, 0x3C, 0x00, 0x3F) then
      DetectedEncoding(StandardCharsets.UTF_16BE, None, EncodingFamily.Utf16)
    else if startsWith(bytes, 0x3C, 0x00, 0x3F, 0x00) then
      DetectedEncoding(StandardCharsets.UTF_16LE, None, EncodingFamily.Utf16)
    else if startsWith(bytes, 0x4C, 0x6F, 0xA7, 0x94) then
      DetectedEncoding(Charset.forName("Cp037"), None, EncodingFamily.Other)
    else
      // ASCII-compatible: scan the prolog as ISO-8859-1 so a Latin-1 body is not
      // rejected before the declaration encoding is known.
      DetectedEncoding(StandardCharsets.ISO_8859_1, None, EncodingFamily.Other)

  private def resolveCharset(
    detected: DetectedEncoding,
    declared: Option[String],
    inputEncoding: String
  ): Charset = declared match
    case Some(name) =>
      val charset: Charset = charsetForName(name)
      checkBomConsistency(detected, charset)
      charsetForBom(detected.bom, charset)
    case None =>
      detected.bom match
        case Some(_) => detected.charset
        case None if detected.family == EncodingFamily.Utf16 || detected.family == EncodingFamily.Utf32 =>
           throw XmlError(s"${familyName(detected.family)} requires a byte-order mark")
        case None =>
          // EBCDIC first octets only choose the prolog charset. With no declaration
          // encoding, InputSource encoding then UTF-8 still apply.
          val fallback: Charset =
             Option(inputEncoding).filter(_.nonEmpty).map(charsetForName).getOrElse(StandardCharsets.UTF_8)
          checkBomConsistency(detected, fallback)
          fallback

  private def checkBomConsistency(detected: DetectedEncoding, charset: Charset): Unit =
    val charsetFamily: EncodingFamily = familyOf(charset)
    detected.bom match
      case Some(BomKind.Utf8) =>
        if charsetFamily != EncodingFamily.Utf8 then
          throw XmlError(s"UTF-8 BOM requires UTF-8 encoding, not ${charset.name}")
      case Some(BomKind.Utf16Be) =>
        checkUtf16Bom(charset, charsetFamily, bigEndian = true)
      case Some(BomKind.Utf16Le) =>
        checkUtf16Bom(charset, charsetFamily, bigEndian = false)
      case Some(BomKind.Utf32Be) =>
        checkUtf32Bom(charset, charsetFamily, bigEndian = true)
      case Some(BomKind.Utf32Le) =>
        checkUtf32Bom(charset, charsetFamily, bigEndian = false)
      case None =>
        if charsetFamily == EncodingFamily.Utf16 || charsetFamily == EncodingFamily.Utf32 then
          throw XmlError(s"${charset.name} requires a byte-order mark")

  private def checkUtf16Bom(declared: Charset, declaredFamily: EncodingFamily, bigEndian: Boolean): Unit =
    if declaredFamily != EncodingFamily.Utf16 then
      throw XmlError(s"UTF-16 BOM requires UTF-16 encoding, not ${declared.name}")
    if declared.name.equalsIgnoreCase(StandardCharsets.UTF_16BE.name) && !bigEndian then
      throw XmlError("UTF-16LE BOM does not match encoding UTF-16BE")
    if declared.name.equalsIgnoreCase(StandardCharsets.UTF_16LE.name) && bigEndian then
      throw XmlError("UTF-16BE BOM does not match encoding UTF-16LE")

  private def checkUtf32Bom(declared: Charset, declaredFamily: EncodingFamily, bigEndian: Boolean): Unit =
    if declaredFamily != EncodingFamily.Utf32 then
      throw XmlError(s"UTF-32 BOM requires UTF-32 encoding, not ${declared.name}")
    val be: Charset = Charset.forName("UTF-32BE")
    val le: Charset = Charset.forName("UTF-32LE")
    if declared.name.equalsIgnoreCase(be.name) && !bigEndian then
      throw XmlError("UTF-32LE BOM does not match encoding UTF-32BE")
    if declared.name.equalsIgnoreCase(le.name) && bigEndian then
      throw XmlError("UTF-32BE BOM does not match encoding UTF-32LE")

  private def charsetForBom(bom: Option[BomKind], declared: Charset): Charset = bom match
    case Some(BomKind.Utf16Be) if familyOf(declared) == EncodingFamily.Utf16 => StandardCharsets.UTF_16BE
    case Some(BomKind.Utf16Le) if familyOf(declared) == EncodingFamily.Utf16 => StandardCharsets.UTF_16LE
    case Some(BomKind.Utf32Be) if familyOf(declared) == EncodingFamily.Utf32 => Charset.forName("UTF-32BE")
    case Some(BomKind.Utf32Le) if familyOf(declared) == EncodingFamily.Utf32 => Charset.forName("UTF-32LE")
    case _ => declared

  private def familyOf(charset: Charset): EncodingFamily =
    val name: String = charset.name.toUpperCase
    if name == "UTF-8" then EncodingFamily.Utf8
    else if name.startsWith("UTF-16") then EncodingFamily.Utf16
    else if name.startsWith("UTF-32") then EncodingFamily.Utf32
    else EncodingFamily.Other

  private def familyName(family: EncodingFamily): String = family match
    case EncodingFamily.Utf16 => "UTF-16"
    case EncodingFamily.Utf32 => "UTF-32"
    case EncodingFamily.Utf8 => "UTF-8"
    case EncodingFamily.Other => "This encoding"

  private def charsetForName(name: String): Charset = try Charset.forName(name) catch
    case e: IllegalCharsetNameException =>
      throw XmlError(s"Unsupported XML encoding: $name", e)
    case e: UnsupportedCharsetException =>
      throw XmlError(s"Unsupported XML encoding: $name", e)

  private def decode(bytes: Array[Byte], charset: Charset): String =
    val decoder = charset
      .newDecoder()
      .onMalformedInput(CodingErrorAction.REPORT)
      .onUnmappableCharacter(CodingErrorAction.REPORT)
    try decoder.decode(ByteBuffer.wrap(bytes)).toString catch
      case e: CharacterCodingException =>
        throw XmlError(s"Malformed ${charset.name} XML bytes", e)

  private def stripLeadingBom(text: String): String =
    if text.startsWith("\uFEFF") then text.drop(1) else text

  /** Cp037 reads most EBCDIC declarations. IBM1026 uses a different `"` byte, so probe that page too. */
  private def declarationEncoding(
    bytes: Array[Byte],
    detected: DetectedEncoding,
    initialText: String
  ): Option[String] =
    declarationEncoding(initialText).orElse:
      if detected.charset.name.equalsIgnoreCase(Charset.forName("Cp037").name) then
        ebcdicDeclarationEncoding(bytes)
      else None

  private def ebcdicDeclarationEncoding(bytes: Array[Byte]): Option[String] =
    Seq("IBM500", "IBM1026").iterator.map: name =>
      val decoded: Option[String] =
        try Some(stripLeadingBom(decode(bytes, Charset.forName(name)))) catch
          case _: XmlError => None
      decoded.flatMap(declarationEncoding)
    .collectFirst { case Some(encoding) => encoding }

  private def declarationEncoding(text: String): Option[String] =
    if !text.startsWith("<?xml") then None else
      val afterTarget: String = text.drop(5)
      if afterTarget.isEmpty || !isXmlWhitespace(afterTarget.head) then None else
        val end: Int = afterTarget.indexOf("?>")
        if end < 0 then None
        else encodingPseudoAttribute(afterTarget.take(end))

  private def encodingPseudoAttribute(decl: String): Option[String] =
    @scala.annotation.tailrec
    def loop(rest: String): Option[String] =
      val trimmed: String = rest.dropWhile(isXmlWhitespace)
      if trimmed.isEmpty then None else
        val (name: String, afterName: String) = trimmed.span(c => !isXmlWhitespace(c) && c != '=')
        val afterEq: String = afterName.dropWhile(isXmlWhitespace)
        if !afterEq.startsWith("=") then None else
          val afterEqWs: String = afterEq.drop(1).dropWhile(isXmlWhitespace)
          afterEqWs.headOption match
            case Some(quote) if quote == '"' || quote == '\'' =>
              val quoted: String = afterEqWs.drop(1)
              val close: Int = quoted.indexOf(quote)
              if close < 0 then None else
                val value: String = quoted.take(close)
                val next: String = quoted.drop(close + 1)
                if name == "encoding" then
                  if !XmlSyntax.isEncName(value) then
                    throw XmlError(s"XML encoding is not an EncName: $value")
                  Some(value)
                else loop(next)
            case _ => None
    loop(decl)

  private def isXmlWhitespace(c: Char): Boolean =
    c == ' ' || c == '\t' || c == '\n' || c == '\r'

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
      XmlNamespace.resolve(prefix, local, isAttribute, Option.when(uri.nonEmpty)(uri))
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
