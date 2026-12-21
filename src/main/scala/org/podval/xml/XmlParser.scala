package org.podval.xml

import org.xml.sax.{InputSource, SAXParseException}
import scala.util.Using
import java.io.StringReader

/** Load XML and HTML into [[Xml]].
  *
  * `xi:include` is not expanded. The element stays in the tree. HTML uses
  * TagSoup (`parseHtml`). External DTD and entity resolution are off.
  * A doctype with an internal subset is rejected.
  *
  * `parseXml` / `parseResource` return the document element. Prolog/epilogue
  * comments, PIs, and the doctype are on [[XmlDocument]] from
  * `parseXmlDocument`.
  * Another tree is `element.to[TO]` after parse.
  *
  * I/O returns `Either[XmlError, _]`. `loadCatalog` / `loadResources` throw
  * (programmer catalogs, like `Stores.resolve`); use `attemptCatalog` /
  * `attemptResources` to stay in `Either`.
  */
object XmlParser:
  def parse(content: String, isXml: Boolean): Either[XmlError, Xml.Element] =
    if isXml then parseXml(content) else parseHtml(content)

  def parseHtml(content: String): Either[XmlError, Xml.Element] =
    XmlParserSax
      .parseDocument(reader = HtmlTagSoup.reader, toInputSource(content))
      .left.map(asXmlError())
      .flatMap(document => HtmlTagSoup.documentRoot(document.root))

  /** SAX, not StAX: JDK SAX preserves CDATA via `LexicalHandler`. */
  def parseXml(content: String): Either[XmlError, Xml.Element] =
    parseXmlDocument(toInputSource(content)).map(_.root)

  def parseXmlDocument(content: String): Either[XmlError, XmlDocument[Xml.Element]] =
    parseXmlDocument(toInputSource(content))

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
      case None => Left(XmlError(s"Resource not found: $name"))
      case Some(url) =>
        Using(url.openStream()): stream =>
          val source: InputSource = InputSource(stream)
          source.setSystemId(url.toString)
          parseXmlDocument(source, Some(name)).map(_.root)
        .fold(e => Left(asXmlError()(e)), identity)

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
  def className(loader: Class[?]): String = loader.getSimpleName.replace("$", "")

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
