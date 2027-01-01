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
  * and fails the parse. `parseHtml` and `parseHtmlFragment` drop one leading
  * `U+FEFF`. A second leading `U+FEFF` stays as character data. On fragment
  * unwrap, `parseHtml` then fails because that leftover is non-whitespace
  * text, and `parseHtmlFragment` keeps it. A real HTML document still
  * returns `html`, and jsoup 1.24.1 places that leftover BOM in `body`.
  * `parseHtmlFragment` of that document returns `Seq(html)` with the BOM
  * inside `body`. Authored empty `<html></html>` stays a document when
  * `body` holds only that leftover BOM, and both entry points return empty
  * `html`. After the first BOM is dropped, a remaining leading
  * `U+FEFF` makes jsoup 1.24.1 ignore a following doctype, so a two-BOM
  * input with a doctype and no subset can lose that doctype. jsoup 1.24.1
  * `Parser.parseInput(String, String)` does not consume a leading `U+FEFF`
  * (https://github.com/jhy/jsoup/issues/1070). A parse of a string that
  * starts with that leftover `U+FEFF` and a doctype keeps no document type.
  * The HTML subset scan skips `U+FEFF` in the prolog the same way it skips
  * whitespace, so a two-BOM or three-BOM prolog subset is still rejected.
  * The XML subset scan skips every remaining leading `U+FEFF` only.
  * Byte streams, `parseResource`, and `systemId` loads detect encoding from
  * the BOM or first octets, then the XML declaration, then `InputSource`
  * encoding, then UTF-8.
  *
  * `xi:include` is not expanded. The element stays in the tree. HTML uses
  * jsoup (`parseHtml`, `parseHtmlFragment`): HTML only, not for TEI.
  * Those methods, `parseHtmlOrThrow`, and `parse` with HTML need
  * `org.jsoup:jsoup` on the runtime classpath. jsoup is `compileOnly` and
  * is not on the POM; a caller declares it.
  * HTML element names are lower-cased. SVG element names such as
  * `clipPath` keep their case. MathML element names are lower-cased.
  * HTML attribute names are ASCII lower-cased. SVG attribute names on the
  * WHATWG adjust-SVG list keep that spelling (`viewBox`, `pathLength`,
  * `clipPathUnits`). The MathML attribute `definitionURL` keeps its case.
  * Every other SVG or MathML attribute name is ASCII lower-cased.
  * A self-closed SVG `script` is rewritten to `<script …></script>` before
  * the jsoup 1.24.1 parse, so following markup is kept
  * (https://github.com/jhy/jsoup/issues/2655).
  * Default `xmlns` stays an attribute and does not bind a URI on an
  * unprefixed name. A prefixed name, such as `tei:n`, takes the URI from
  * an in-scope `xmlns:prefix`, then the `xlink` or `xi` fallback. An empty
  * `xmlns:prefix` on the element or an ancestor undeclares that prefix, so
  * the fallback does not apply and the name stays unbound. The reserved
  * `xml` prefix is the exception: Namespaces in XML forbids undeclaring it,
  * so an empty `xmlns:xml` leaves `xml:*` bound. A lone empty `xmlns:xml`,
  * with no `xml:*` name on that element or a descendant, is dropped. When an
  * `xml:*` name is present, the empty declaration stays and the writers
  * reject the conflicting declaration. A name whose parts are not XML
  * NCNames is `Left`.
  * An HTML comment that contains `--` or ends with `-` is rewritten so
  * the comment is an XML comment: `--` becomes `- -`, and a trailing `-`
  * gains a space. After the NUL replacement, HTML conversion drops
  * characters that are not XML 1.0 `Char`, including other C0 controls,
  * U+FFFE, U+FFFF, and unpaired surrogates. U+007F and U+0085 stay.
  * HTML parse expands HTML entities,
  * so `&nbsp;` becomes U+00A0. XML parse leaves external DTD and entity
  * resolution off. A prolog doctype with an internal subset, including empty
  * `[]`, is rejected. The HTML scan skips `U+FEFF` in the prolog the same
  * way it skips whitespace, including after comments, PIs, and a doctype
  * without a subset, and stops at the first start tag. The XML scan skips
  * every remaining leading `U+FEFF` only.
  * HTML ignores a doctype after the first start tag. PUBLIC and SYSTEM
  * doctypes without a subset still parse; the
  * external DTD is not loaded. On XML parse, undeclared entity references
  * such as `&nbsp;` and `&foo:bar;` stay in the tree as text, including in
  * attribute values.
  *
  * `parseHtml` returns one element: a real HTML document as `html`, or the
  * single fragment root after unwrapping the `html`, `head`, and `body`
  * that HTML5 synthesizes. A bare `<td>` or `<tr>` is dropped in body
  * context, and leftover text stays. Text in front of a table row is
  * foster-parented beside the table.
  * Surrounding whitespace and comments may sit beside the single fragment
  * element. A closed legal HTML processing instruction that remains beside
  * that fragment element is `Left("HTML fragment is not a single element")`,
  * before or after the element. A legal processing instruction ends at the
  * next `>`. An unclosed legal processing instruction is dropped only when
  * no later `>` closes it, so it does not remain beside the element. A
  * leading `<?pi` with no `>` of its own ends at the next `>`, including
  * the `>` of a following tag. A `<?` that HTML parse turns into a comment
  * may sit beside the fragment element, the same as any other comment:
  * `xml`, `xml-stylesheet`, an illegal target, and `<?>`. A real HTML
  * document returns `html`, including when a processing instruction follows
  * that document.
  * Empty, text-only, comment-only, and PI-only input is
  * `Left("HTML has no element")`. Mixed non-whitespace text plus one element
  * is `Left("HTML fragment is not a single element")`. Two fragment roots
  * stay `Left(Multiple top-level elements: ...)`.
  *
  * `parseHtmlFragment` uses fragment semantics and, for a fragment, returns
  * every top-level node, including text, comments, PIs, and prolog or
  * epilogue misc. A real document returns only `Seq(html)` and drops
  * surrounding comments and processing instructions. `<?xml …?>` and
  * `<?xml-stylesheet …?>` are comments. A `<?` whose target is not an HTML
  * processing-instruction target is also a comment. A legal HTML processing
  * instruction ends at the next `>`. `?>` is accepted. A legal processing
  * instruction with no `>` is dropped. `<?xml` or `<?xml-stylesheet` is
  * dropped when end of input arrives before the target is finished. Once
  * that target is finished, an unclosed `xml` or `xml-stylesheet` is a
  * comment through the end of input. A real document is `Seq(html)`.
  * Empty or whitespace-only input is `Seq.empty`.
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
    * Needs `org.jsoup:jsoup` on the runtime classpath. jsoup is
    * `compileOnly` and is not on the POM; a caller declares it.
    * jsoup wraps the tree in `html` and synthesizes `head` and `body`. A
    * document with `html` attributes, `body` attributes, an
    * explicit `<head` start tag, authored `html` with an explicit `head`, or
    * empty `<html></html>` returns that `html`. A leftover `U+FEFF` in
    * `body` does not stop authored empty `<html></html>` from being a
    * document, and the returned `html` is empty. A synthesized `head` from
    * `<style>`, `<title>`, `<meta>`, `<link>`, or `<base>` is not a document.
    * Otherwise invented `html` and attribute-less `head`/`body` unwrap,
    * including a head-less, attribute-less `<html><body>…`. Surrounding
    * whitespace and comments may sit beside the single fragment element.
    * A closed legal HTML processing instruction that remains beside that
    * fragment element is `Left(XmlError("HTML fragment is not a single
    * element"))`, before or after the element. A legal processing
    * instruction ends at the next `>`. An unclosed legal processing
    * instruction is dropped only when no later `>` closes it, so it does
    * not remain beside the element. A leading `<?pi` with no `>` of its
    * own ends at the next `>`, including the `>` of a following tag. A
    * `<?` that HTML parse turns into a comment may sit beside the fragment
    * element, the same as any other comment: `xml`, `xml-stylesheet`, an
    * illegal target, and `<?>`. A real HTML document returns `html`,
    * including when a processing instruction follows that document. No
    * element is `Left(XmlError("HTML has no element"))`. Non-whitespace text
    * beside that element is `Left(XmlError("HTML fragment is not a single
    * element"))`. One leading `U+FEFF` is dropped. A second leading
    * `U+FEFF` stays as character data. On fragment unwrap, `parseHtml` fails
    * because that leftover is non-whitespace text. A real HTML document
    * still returns `html`, and jsoup 1.24.1 places that leftover BOM in
    * `body`. Authored empty `<html></html>` stays a document when `body`
    * holds only that leftover BOM, and the returned `html` is empty. After
    * the first BOM is dropped, a remaining leading `U+FEFF`
    * makes jsoup 1.24.1 ignore a following doctype, so a two-BOM input with
    * a doctype and no subset can lose that doctype. jsoup 1.24.1
    * `Parser.parseInput(String, String)` does not consume a leading `U+FEFF`
    * (https://github.com/jhy/jsoup/issues/1070). A parse of a string that
    * starts with that leftover `U+FEFF` and a doctype keeps no document type.
    * The HTML subset scan
    * skips `U+FEFF` in the prolog the same way it skips whitespace, so a
    * two-BOM or three-BOM prolog subset is still rejected. A self-closed SVG `script` is rewritten to
    * `<script …></script>` before the parse, so following markup is kept.
    * CR and CRLF become LF. A NUL becomes U+FFFD in an
    * attribute, a comment, RCDATA, a raw-text element, plaintext, and foreign
    * SVG or MathML text and CDATA. A NUL in ordinary HTML text, in a PI, at an
    * HTML integration point (`foreignObject`, SVG `desc`/`title`,
    * `annotation-xml` with `text/html` or `application/xhtml+xml`), and at a
    * MathML text integration point (`mi`, `mn`, `mo`, `ms`, `mtext`) is dropped.
    * After that replacement, conversion drops characters that are not XML 1.0
    * `Char`, including other C0 controls, U+FFFE, U+FFFF, and unpaired
    * surrogates, so the tree stays XML. Tab and LF stay. U+007F and U+0085
    * are XML `Char` and stay.
    * The first of a repeated
    * attribute wins. HTML attribute names are ASCII lower-cased. SVG
    * attribute names on the WHATWG adjust-SVG list keep that spelling
    * (`viewBox`, `pathLength`, `clipPathUnits`). The MathML attribute
    * `definitionURL` keeps its case. Every other SVG or MathML attribute
    * name is ASCII lower-cased. `<?xml …?>` and `<?xml-stylesheet …?>` are comments.
    * A `<?` whose target is not an HTML processing-instruction target is also
    * a comment: the target starts with an ASCII letter or `_` and continues
    * with ASCII letters, digits, `-`, or `_`. The comment uses the same NUL
    * replacement as any other HTML comment: a NUL becomes U+FFFD. Conversion
    * takes that comment from `?` through the character before `>`, or through
    * the end of input when there is no `>`. U+FFFD is an XML 1.0 `Char` and
    * stays. Conversion then drops remaining characters that are not XML 1.0
    * `Char`, and applies the XML comment rewrite. A target HTML accepts stays
    * a processing instruction, except `xml` and `xml-stylesheet`. A legal
    * HTML processing instruction ends at the next `>`. `?>` is accepted.
    * A legal processing instruction with no `>` is dropped. `<?xml` or
    * `<?xml-stylesheet` is dropped when end of input arrives before the
    * target is finished. Once that target is finished, an unclosed `xml` or
    * `xml-stylesheet` is a comment through the end of input.
    * A prefixed name such as `tei:n` takes the URI from an in-scope
    * `xmlns:prefix`, then the `xlink` or `xi` fallback. An empty
    * `xmlns:prefix` on the element or an ancestor undeclares that prefix,
    * so the fallback does not apply and the name stays unbound. The reserved
    * `xml` prefix is the exception: Namespaces in XML forbids undeclaring it,
    * so an empty `xmlns:xml` leaves `xml:*` bound. A lone empty `xmlns:xml`,
    * with no `xml:*` name on that element or a descendant, is dropped. When an
    * `xml:*` name is present, the empty declaration stays and the writers
    * reject the conflicting declaration. A name whose parts
    * are not XML NCNames is `Left`.
    * An HTML comment that contains `--` or ends with `-` is rewritten so
    * the comment is an XML comment.
    */
  def parseHtml(content: String): Either[XmlError, Xml.Element] =
    parseHtmlDocument(content).flatMap(document => HtmlJsoup.htmlRoot(document, HtmlJsoup.prepare(content)))

  def parseHtmlOrThrow(content: String): Xml.Element =
    parseHtml(content).fold(throw _, identity)

  /** Parse HTML as a node sequence.
    *
    * Needs `org.jsoup:jsoup` on the runtime classpath. jsoup is
    * `compileOnly` and is not on the POM; a caller declares it.
    * Fragment unwrap keeps text, comments, PIs, and prolog/epilogue misc.
    * A real document is `Right(Seq(html))` and drops surrounding comments
    * and processing instructions. A head-less, attribute-less
    * `<html><body>` is fragment unwrap, so a trailing comment or PI stays.
    * Empty or whitespace-only input is
    * `Right(Seq.empty)`. Several roots stay in order. One leading `U+FEFF` is
    * dropped. A second leading `U+FEFF` stays as character data. On fragment
    * unwrap it stays as a text node. A real document keeps that BOM inside
    * `body`. Authored empty `<html></html>` stays a document when `body`
    * holds only that leftover BOM, and both entry points return empty
    * `html`. After the first BOM is dropped, a remaining leading `U+FEFF`
    * makes jsoup 1.24.1 ignore a following doctype, so a two-BOM input with
    * a doctype and no subset can lose that doctype. jsoup 1.24.1
    * `Parser.parseInput(String, String)` does not consume a leading `U+FEFF`
    * (https://github.com/jhy/jsoup/issues/1070). A parse of a string that
    * starts with that leftover `U+FEFF` and a doctype keeps no document type.
    * The HTML subset scan
    * skips `U+FEFF` in the prolog the same way it skips whitespace, so a
    * two-BOM or three-BOM prolog subset is still rejected. A self-closed
    * SVG `script` is rewritten to `<script …></script>` before the parse, so
    * following markup is kept. CR and CRLF
    * become LF. A NUL becomes
    * U+FFFD in an attribute, a comment, RCDATA, a raw-text element, plaintext,
    * and foreign SVG or MathML text and CDATA. A NUL in ordinary HTML text,
    * in a PI, at an HTML integration point (`foreignObject`, SVG
    * `desc`/`title`, `annotation-xml` with `text/html` or
    * `application/xhtml+xml`), and at a MathML text integration point (`mi`,
    * `mn`, `mo`, `ms`, `mtext`) is dropped. After that replacement, conversion
    * drops characters that are not XML 1.0 `Char`, including other C0 controls,
    * U+FFFE, U+FFFF, and unpaired surrogates. Tab and LF stay. U+007F and
    * U+0085 are XML `Char` and stay. The first of a repeated attribute wins.
    * HTML attribute names are ASCII lower-cased. SVG attribute names on the
    * WHATWG adjust-SVG list keep that spelling (`viewBox`, `pathLength`,
    * `clipPathUnits`). The MathML attribute `definitionURL` keeps its case.
    * Every other SVG or MathML attribute name is ASCII lower-cased.
    * `<?xml …?>` and `<?xml-stylesheet …?>` are comments. A `<?` whose target
    * is not an HTML processing-instruction target is also a comment: the
    * target starts with an ASCII letter or `_` and continues with ASCII
    * letters, digits, `-`, or `_`. The comment uses the same NUL replacement
    * as any other HTML comment: a NUL becomes U+FFFD. Conversion takes that
    * comment from `?` through the character before `>`, or through the end of
    * input when there is no `>`. U+FFFD is an XML 1.0 `Char` and stays.
    * Conversion then drops remaining characters that are not XML 1.0 `Char`,
    * and applies the XML comment rewrite. A target HTML accepts stays a
    * processing instruction, except `xml` and `xml-stylesheet`. A legal
    * HTML processing instruction ends at the next `>`. `?>` is accepted.
    * A legal processing instruction with no `>` is dropped. `<?xml` or
    * `<?xml-stylesheet` is dropped when end of input arrives before the
    * target is finished. Once that target is finished, an unclosed `xml` or
    * `xml-stylesheet` is a comment through the end of input.
    * A prefixed name such as `tei:n` takes the URI from an in-scope
    * `xmlns:prefix`, then the `xlink` or `xi` fallback. An empty
    * `xmlns:prefix` on the element or an ancestor undeclares that prefix,
    * so the fallback does not apply and the name stays unbound. The reserved
    * `xml` prefix is the exception: Namespaces in XML forbids undeclaring it,
    * so an empty `xmlns:xml` leaves `xml:*` bound. A lone empty `xmlns:xml`,
    * with no `xml:*` name on that element or a descendant, is dropped. When an
    * `xml:*` name is present, the empty declaration stays and the writers
    * reject the conflicting declaration. A name whose parts
    * are not XML NCNames is `Left`.
    * An HTML comment that contains `--` or ends with `-` is rewritten so
    * the comment is an XML comment.
    */
  def parseHtmlFragment(content: String): Either[XmlError, Xml.Nodes] =
    parseHtmlDocumentAllowEmpty(content).map: document =>
      HtmlJsoup.fragmentNodes(document, HtmlJsoup.prepare(content))

  private def parseHtmlDocument(content: String): Either[XmlError, XmlDocument[Xml.Element]] =
    parseHtmlDocumentAllowEmpty(content)

  private def parseHtmlDocumentAllowEmpty(
    content: String
  ): Either[XmlError, XmlDocument[Xml.Element]] =
    if HtmlJsoup.hasHtmlInternalSubset(content) then
      Left(XmlError("Doctype internal subset is not supported"))
    else
      HtmlJsoup.parseDocument(content).left.map(asXmlError())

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
