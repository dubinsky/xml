package org.podval.xml

import org.xml.sax.{InputSource, SAXParseException}
import scala.util.Using
import java.io.StringReader

/** Load XML and HTML into [[Xml]].
  *
  * `parseXml`, `parseHtml`, `parse`, and `parseResource` return
  * `Either[XmlError, Xml.Element]` and need no given.
  * `parseXmlDocument` returns `Either[XmlError, XmlDocument[Xml.Element]]`.
  * `parseHtmlFragment` returns `Either[XmlError, Xml.Nodes]`.
  * `parseXml(String)` and `parseHtml(String)` take already-decoded characters.
  * `parseXml(String)` and `parseXmlDocument(String)` drop one leading
  * `U+FEFF` before the parse. A second leading `U+FEFF` is character data
  * and fails the parse. TagSoup 1.2.1 drops one leading `U+FEFF` on
  * `parseHtml` and `parseHtmlFragment`. A second leading `U+FEFF` stays as
  * character data: `parseHtml` then fails because that leftover is
  * non-whitespace text, and `parseHtmlFragment` keeps it.
  * Byte streams, `parseResource`, and `systemId` loads detect encoding from
  * the BOM or first octets, then the XML declaration, then `InputSource`
  * encoding, then UTF-8.
  *
  * `xi:include` is not expanded. The element stays in the tree. HTML uses
  * TagSoup (`parseHtml`, `parseHtmlFragment`): HTML only, no namespaces,
  * names lower-cased; not for TEI. HTML parse expands TagSoup HTML entities,
  * so `&nbsp;` becomes U+00A0. XML parse leaves external DTD and entity
  * resolution off. A doctype with an internal subset, including empty `[]`,
  * is rejected. PUBLIC and SYSTEM doctypes without a subset still parse; the
  * external DTD is not loaded. On XML parse, undeclared entity references
  * such as `&nbsp;` and `&foo:bar;` stay in the tree as text, including in
  * attribute values.
  *
  * `parseHtml` returns one element: a real HTML document as `html`, or the
  * single fragment root after unwrapping TagSoup's invented wrappers,
  * including repair parents `form`, `table`, `tbody`, `tr`, `ul`, `dl`,
  * `select`, `map`, `object`, `fieldset`, and `frameset` that the source
  * did not name.
  * Empty, text-only, comment-only, and PI-only input is
  * `Left("HTML has no element")`. Mixed non-whitespace text plus one element
  * is `Left("HTML fragment is not a single element")`. Two fragment roots
  * stay `Left(Multiple top-level elements: ...)`.
  *
  * `parseHtmlFragment` always uses fragment semantics and returns every
  * top-level node, including text, comments, and PIs. A real document is
  * `Seq(html)`. Empty or whitespace-only input is `Seq.empty`.
  *
  * `parseXml` / `parseResource` return the document element. Prolog/epilogue
  * comments, PIs, and the doctype are on [[XmlDocument]] from
  * `parseXmlDocument`, so a document can round-trip through the writer.
  * SAX does not report the XML declaration, so `parseXmlDocument` stores the
  * canonical [[XmlDeclaration]] (`<?xml version="1.0" encoding="UTF-8"?>`,
  * standalone omitted) on every successful parse, and that is what the
  * writer emits. Every authored `*.xml` file this writer would rewrite
  * already has that declaration.
  * Another tree is `element.to[TO]` after parse (`import Xml.given` for
  * `element.to[Xml.Element]`).
  *
  * I/O returns `Either[XmlError, _]`. Parse/decode I/O wraps the cause in
  * [[XmlError]]. A `SAXParseException` and other non-fatal failures become
  * `Left`. Fatal errors (`InterruptedException`, `LinkageError`,
  * `VirtualMachineError`) propagate. `parseXmlOrThrow`, `parseXmlDocumentOrThrow`,
  * `parseResourceOrThrow`, and `parseHtmlOrThrow` throw that `XmlError`.
  * A SAX parse error keeps the parser message and the `SAXParseException`
  * cause, and prefixes the classpath resource name (or the system id) and
  * `line:column` when those are known, as `malformed.xml:3:8: …`.
  * `loadCatalog` / `loadResources` throw
  * (programmer catalogs, like `Stores.resolve`). The `Either` path is
  * `parseResource` plus `decodeCatalog` or `decode`.
  */
object XmlParser:
  def parse(content: String, isXml: Boolean): Either[XmlError, Xml.Element] =
    if isXml then parseXml(content) else parseHtml(content)

  /** Parse HTML as one element.
    *
    * TagSoup wraps the tree in `html`. A document with `html` attributes, a
    * nested `html`, `body` attributes, an explicit `<head` start tag, authored
    * `html` with both `head` and `body`, or empty `<html></html>` returns that
    * `html`. A source `<html` start tag with any attribute, including
    * `xmlns` that TagSoup 1.2.1 drops, is a document even without `head`.
    * A synthesized `head` from `<style>`, `<title>`, `<meta>`,
    * `<link>`, or `<base>` is not a document. Otherwise invented `html` and
    * attribute-less `head`/`body` unwrap, including a head-less,
    * attribute-less `<html><body>…`. Invented repair parents the source did
    * not name unwrap the same way. Surrounding whitespace and comments may
    * sit beside the single fragment element. Invented repair parents the
    * source did not name unwrap the same way. No element is
    * `Left(XmlError("HTML has no element"))`. Non-whitespace text beside that
    * element is `Left(XmlError("HTML fragment is not a single element"))`.
    * TagSoup drops one leading `U+FEFF`. A second leading `U+FEFF` stays as
    * character data, so `parseHtml` fails because that leftover is
    * non-whitespace text. TagSoup strips U+0000 and other C0 controls except
    * tab and LF. CR does not survive HTML parsing: CR and CRLF in text become
    * LF, and a newline, CR, or tab inside a single-quoted or double-quoted
    * attribute becomes a space. TagSoup keeps the last of a repeated
    * attribute, so those inputs still parse.
    */
  def parseHtml(content: String): Either[XmlError, Xml.Element] =
    parseHtmlDocument(content).flatMap(document => HtmlTagSoup.htmlRoot(document, content))

  def parseHtmlOrThrow(content: String): Xml.Element =
    parseHtml(content).fold(throw _, identity)

  /** Parse HTML as a node sequence.
    *
    * Always fragment semantics: unwrap invented `html`, attribute-less
    * `head`/`body`, and repair parents the source did not name, and keep
    * text, comments, PIs, and prolog/epilogue misc.
    * A real document is `Right(Seq(html))`. Empty or whitespace-only input is
    * `Right(Seq.empty)`. Several roots stay in order. TagSoup drops one
    * leading `U+FEFF`. A second leading `U+FEFF` stays as a text node. CR
    * does not survive: text CR and CRLF become LF, and a newline, CR, or tab
    * inside a single-quoted or double-quoted attribute becomes a space.
    */
  def parseHtmlFragment(content: String): Either[XmlError, Xml.Nodes] =
    parseHtmlDocumentAllowEmpty(content).map:
      case None => Seq.empty
      case Some(document) => HtmlTagSoup.fragmentNodes(document, content)

  private def parseHtmlDocument(content: String): Either[XmlError, XmlDocument[Xml.Element]] =
    parseHtmlDocumentAllowEmpty(content).flatMap:
      case None => Left(XmlError("HTML has no element"))
      case Some(document) => Right(document)

  private def parseHtmlDocumentAllowEmpty(
    content: String
  ): Either[XmlError, Option[XmlDocument[Xml.Element]]] = XmlParserSax
    .parseDocumentOption(reader = HtmlTagSoup.reader, toInputSource(content))
    .left.map(asXmlError())

  /** SAX, not StAX: JDK SAX preserves CDATA via `LexicalHandler`.
    * An empty CDATA section is kept as an empty CDATA child.
    * `content` is already-decoded characters. Returns the document element.
    */
  def parseXml(content: String): Either[XmlError, Xml.Element] =
    parseXmlDocument(toInputSource(content)).map(_.root)

  def parseXmlOrThrow(content: String): Xml.Element =
    parseXml(content).fold(throw _, identity)

  /** Document element plus declaration, doctype, and prolog/epilogue misc.
    * The stored declaration is the canonical [[XmlDeclaration]].
    */
  def parseXmlDocument(content: String): Either[XmlError, XmlDocument[Xml.Element]] =
    parseXmlDocument(toInputSource(content))

  def parseXmlDocumentOrThrow(content: String): XmlDocument[Xml.Element] =
    parseXmlDocument(content).fold(throw _, identity)

  private def parseXmlDocument(
    source: InputSource,
    resourceName: Option[String] = None
  ): Either[XmlError, XmlDocument[Xml.Element]] = XmlParserSax
    .parseDocument(XmlParserSax.xmlReader, source)
    .left.map(asXmlError(resourceName))
    .map(_.copy(declaration = Some(XmlDeclaration())))

  /** Classpath resource next to `loader` (`Class.getResource`). */
  def parseResource(loader: Class[?], name: String): Either[XmlError, Xml.Element] =
    Option(loader.getResource(name)) match
      case None => Left(XmlError(s"Resource not found: $name (${loader.getName})"))
      case Some(url) =>
        Using(url.openStream()): stream =>
          val source: InputSource = InputSource(stream)
          source.setSystemId(url.toString)
          parseXmlDocument(source, Some(name)).map(_.root)
        .fold(e => Left(asXmlError()(e)), identity)

  def parseResourceOrThrow(loader: Class[?], name: String): Xml.Element =
    parseResource(loader, name).fold(throw _, identity)

  private def asXmlError(resourceName: Option[String] = None)(error: Throwable): XmlError = error match
    case e: XmlError => e
    case e: SAXParseException =>
      val saxMessage: String = Option(e.getMessage).getOrElse(e.toString)
      val location: String = saxLocation(e, resourceName)
      val message: String = if location.isEmpty then saxMessage else s"$location: $saxMessage"
      XmlError(message, e)
    case e => XmlError(Option(e.getMessage).getOrElse(e.toString), e)

  /** `malformed.xml:3:8` when the resource (or system id), line, and column are known. */
  private def saxLocation(error: SAXParseException, resourceName: Option[String]): String =
    val source: Option[String] =
      resourceName.filter(_.nonEmpty).orElse(Option(error.getSystemId).filter(_.nonEmpty))
    val line: Option[String] = Option.when(error.getLineNumber >= 0)(error.getLineNumber.toString)
    val column: Option[String] = Option.when(error.getColumnNumber >= 0)(error.getColumnNumber.toString)
    (source.toSeq ++ line.toSeq ++ column.toSeq).mkString(":")

  private def toInputSource(content: String): InputSource = InputSource(StringReader(content))

  /** Class simple name without a trailing `$` (`Terms$` → `Terms`). */
  def className(loader: Class[?]): String = loader.getSimpleName.stripSuffix("$")

  /** Catalog of `codec` children. File and wrapper name come from
    * `from.getClass` (`object Terms` → `Terms.xml` / `<Terms>` next to that
    * class, not a library-wide path): resource
    * `from.getClass.getResource(name + ".xml")`, wrapper element named `name`.
    * Child tags come from the codec (`Term.codec` → `<term>`, `Names.codec` →
    * `<names>`). Comments and whitespace between children are ignored;
    * leftover character content is an error.
    * Throws on a missing resource or decode error (programmer catalog).
    * The `Either` path is `parseResource` plus `decodeCatalog`.
    * Pass an explicit name when the Scala object is not named after the file
    * (`loadCatalog(from, name, codec)`).
    * Catalog helpers pin `Xml`.
    */
  def loadCatalog[A](from: AnyRef, codec: XmlCodec[A]): Seq[A] =
    loadCatalog(from, className(from.getClass), codec)

  /** Like `loadCatalog(from, codec)` with an explicit resource and wrapper `name`. */
  def loadCatalog[A](from: AnyRef, name: String, codec: XmlCodec[A]): Seq[A] =
    loadCatalog(from, name, codec, name)

  /** Resource `name.xml` next to `from`; catalog wrapper `wrapperName`.
    * Use this when the file and the root tag differ.
    */
  def loadCatalog[A](from: AnyRef, name: String, codec: XmlCodec[A], wrapperName: String): Seq[A] =
    parseResource(from.getClass, s"$name.xml")
      .flatMap(root => codec.decodeCatalog(root, wrapperName))
      .fold(error => throw error, identity)

  /** Each `name.xml` next to `from` decoded as one document (the root element). Throws.
    * The `Either` path is `parseResource` plus `decode`.
    */
  def loadResources[A](from: AnyRef, codec: XmlCodec[A], names: String*): Seq[A] = names
    .foldLeft(Right(Vector.empty[A]): Either[XmlError, Vector[A]]): (acc, name) =>
      for
        items <- acc
        item <- parseResource(from.getClass, s"$name.xml").flatMap(codec.decode)
      yield items :+ item
    .map(_.toSeq)
    .fold(error => throw error, identity)
