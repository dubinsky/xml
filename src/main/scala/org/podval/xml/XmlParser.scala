package org.podval.xml

import org.xml.sax.{InputSource, SAXParseException}
import scala.util.Using
import java.io.StringReader

/** Load XML and HTML into [[Xml]].
  *
  * `xi:include` is not expanded. The element stays in the tree. HTML uses
  * TagSoup (`parseHtml`, `parseHtmlFragment`). External DTD and entity
  * resolution are off. A doctype with an internal subset is rejected.
  *
  * `parseHtml` returns one element: a real HTML document as `html`, or the
  * single fragment root after unwrapping TagSoup's invented wrappers.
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
  * `parseXmlDocument`.
  * Another tree is `element.to[TO]` after parse.
  *
  * I/O returns `Either[XmlError, _]`. `parseXmlOrThrow`,
  * `parseXmlDocumentOrThrow`, `parseResourceOrThrow`, and `parseHtmlOrThrow`
  * throw that `XmlError`. `loadCatalog` / `loadResources` throw
  * (programmer catalogs, like `Stores.resolve`); use `attemptCatalog` /
  * `attemptResources` to stay in `Either`.
  */
object XmlParser:
  def parse(content: String, isXml: Boolean): Either[XmlError, Xml.Element] =
    if isXml then parseXml(content) else parseHtml(content)

  /** Parse HTML as one element.
    *
    * TagSoup wraps the tree in `html`. A document with `html` attributes, a
    * nested `html`, `body` attributes, an explicit `<head` start tag, authored
    * `html` with both `head` and `body`, or empty `<html></html>` returns that
    * `html`. A synthesized `head` from `<style>`, `<title>`, `<meta>`,
    * `<link>`, or `<base>` is not a document. Otherwise invented `html` and
    * attribute-less `head`/`body` unwrap, including a head-less,
    * attribute-less `<html><body>…`. Surrounding whitespace and comments may
    * sit beside the single fragment element. No element is
    * `Left(XmlError("HTML has no element"))`. Non-whitespace text beside that
    * element is `Left(XmlError("HTML fragment is not a single element"))`.
    */
  def parseHtml(content: String): Either[XmlError, Xml.Element] =
    parseHtmlDocument(content).flatMap(document => HtmlTagSoup.htmlRoot(document, content))

  def parseHtmlOrThrow(content: String): Xml.Element =
    parseHtml(content).fold(throw _, identity)

  /** Parse HTML as a node sequence.
    *
    * Always fragment semantics: unwrap invented `html` and attribute-less
    * `head`/`body`, and keep text, comments, PIs, and prolog/epilogue misc.
    * A real document is `Right(Seq(html))`. Empty or whitespace-only input is
    * `Right(Seq.empty)`. Several roots stay in order.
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
  ): Either[XmlError, Option[XmlDocument[Xml.Element]]] =
    XmlParserSax
      .parseDocument(reader = HtmlTagSoup.reader, toInputSource(content))
      .left.map(asXmlError()) match
        case Left(error) if error.getMessage == "XmlBuilder has no document element" =>
          Right(None)
        case Left(error) => Left(error)
        case Right(document) => Right(Some(document))

  /** SAX, not StAX: JDK SAX preserves CDATA via `LexicalHandler`. */
  def parseXml(content: String): Either[XmlError, Xml.Element] =
    parseXmlDocument(toInputSource(content)).map(_.root)

  def parseXmlOrThrow(content: String): Xml.Element =
    parseXml(content).fold(throw _, identity)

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
    * `from.getClass` (`object Terms` → `Terms.xml` / `<Terms>` next to that class).
    * Throws on a missing resource or decode error (programmer catalog).
    * I/O without throwing is [[attemptCatalog]].
    * Pass an explicit name when the Scala object is not named after the file
    * (`loadCatalog(from, name, codec)`). */
  def loadCatalog[A](from: AnyRef, codec: XmlCodec[A]): Seq[A] =
    loadCatalog(from, className(from.getClass), codec)

  /** Like `loadCatalog(from, codec)` with an explicit resource and wrapper `name`. */
  def loadCatalog[A](from: AnyRef, name: String, codec: XmlCodec[A]): Seq[A] =
    loadCatalog(from, name, codec, name)

  /** Resource `name.xml` next to `from`; catalog wrapper `wrapperName`. */
  def loadCatalog[A](from: AnyRef, name: String, codec: XmlCodec[A], wrapperName: String): Seq[A] =
    attemptCatalog(from, name, codec, wrapperName).fold(error => throw error, identity)

  def attemptCatalog[A](from: AnyRef, codec: XmlCodec[A]): Either[XmlError, Seq[A]] =
    attemptCatalog(from, className(from.getClass), codec)

  def attemptCatalog[A](from: AnyRef, name: String, codec: XmlCodec[A]): Either[XmlError, Seq[A]] =
    attemptCatalog(from, name, codec, name)

  def attemptCatalog[A](
    from: AnyRef,
    name: String,
    codec: XmlCodec[A],
    wrapperName: String
  ): Either[XmlError, Seq[A]] =
    parseResource(from.getClass, s"$name.xml")
      .flatMap(root => codec.decodeCatalog(root, wrapperName))

  /** Each `name.xml` next to `from` decoded as one document (the root element). Throws. */
  def loadResources[A](from: AnyRef, codec: XmlCodec[A], names: String*): Seq[A] =
    attemptResources(from, codec, names*).fold(error => throw error, identity)

  def attemptResources[A](from: AnyRef, codec: XmlCodec[A], names: String*): Either[XmlError, Seq[A]] =
    names.foldLeft(Right(Vector.empty[A]): Either[XmlError, Vector[A]]): (acc, name) =>
      for
        items <- acc
        item <- parseResource(from.getClass, s"$name.xml").flatMap(codec.decode)
      yield items :+ item
    .map(_.toSeq)
