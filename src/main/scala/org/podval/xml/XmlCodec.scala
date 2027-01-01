package org.podval.xml

import org.podval.metadata.Name
import zio.blocks.schema.Schema
import zio.blocks.schema.derive.Deriver
import zio.blocks.typeid.TypeId
import scala.util.control.NonFatal

/** Identity codec field type. Same as `Xml.Element`.
 *  It has to have a Schema instance, so it must be a real type.
 *  The schema discards the tree: [[XmlCodec]] carries the XML, not `Schema`.
 */
type XmlTree = Xml.Element

object XmlTree:
  given schema: Schema[XmlTree] =
    val toTree: Unit => XmlTree = _ =>
      throw XmlError("Schema[Xml.Element] does not carry XML; use XmlCodec")
    val fromTree: XmlTree => Unit = _ =>
      throw XmlError("Schema[Xml.Element] does not carry XML; use XmlCodec")
    Schema[Unit].transform(toTree, fromTree)(using TypeId.of[XmlNode.Element])

/** Same as [[XmlCodec.xmlElementSchema]]. In this package automatically. */
given xmlElementSchema: Schema[Xml.Element] = XmlTree.schema

/** Document-shaped XML codec for [[Xml.Element]].
  *
  * Derive with `XmlCodec.derived` from a `Schema`. Binding hints are Schema modifiers
  * (`Modifier` is sealed, so `@xmlAttribute` is not visible to `Schema.derived`):
  *
  * {{{
  * final case class Language(ident: String)
  * given Schema[Language] = Schema.derived
  * val codec: XmlCodec[Language] = XmlCodec.derived
  * val el: Xml.Element = codec.encode(Language("ru"))
  * }}}
  *
  * Decode and encode take `Xml.Element`. `decode` and `decodeCatalog` return
  * `Either[XmlError, _]`. `decodeOrThrow` and `decodeCatalogOrThrow` throw that
  * `XmlError`. `encode` and `encodeNamed` throw `XmlError` for codec failures.
  * Owned-tree construction still throws `IllegalArgumentException` for ill-formed content.
  * A foreign tree is `element.to[Xml.Element]` before decode
  * (`ScalaXml.converted` when `NodeSeq.to` would shadow it), and
  * `codec.encode(value).to[TO]` after encode.
  * Other packages `import XmlCodec.given` (or `import org.podval.xml.given`)
  * for `Schema[Xml.Element]`.
  *
  * Child fields use one name rule. Decode accepts the primary child name and
  * each `@Modifier.alias`. The Scala field name is a decode name only when it
  * is the primary name or an alias. Encode writes the primary name. When the
  * child codec has non-empty `caseNames`, those case names are the only decode
  * names (`positive` / `negative`). Encode calls `codec.encode`, which writes
  * the case name. A field `@Modifier.rename`, a non-empty `Element` config,
  * and a field `@Modifier.alias` do not override them. Otherwise the primary
  * name is a non-empty `Element` config, else `@Modifier.rename`, else the
  * field name when the codec is identity, else `elementName` when the codec
  * is record-like, else the field name.
  *
  * Binding:
  *  - Unannotated primitive, or `Option` of a primitive: attribute. An absent
  *    `Option` is `None` and is omitted on encode. A missing required attribute
  *    uses its default or fails. Name is the field name. `@Modifier.rename`
  *    renames it. A non-empty `@Modifier.config(XmlCodec.Attribute, qName)`
  *    wins over rename. [[UseFieldName]] (`""`) means rename or the field name.
  *    Each `@Modifier.alias` is an extra decode name. Encode writes the primary
  *    attribute name. The Scala field name is a decode name only when it is
  *    that primary name or an alias.
  *  - `@Modifier.config(XmlCodec.Text, "")`: character content of this element,
  *    not an attribute and not a child tag. [[UseFieldName]] is the required
  *    dummy string. `Text` on a sequence, record, identity, non-enumeration
  *    variant, or `transformDecode` field fails derivation, naming the field
  *    and the type.
  *  - `@Modifier.config(XmlCodec.Element, name)` on a primitive: child element
  *    of that `name`. This is how a primitive stops being an attribute.
  *    The child-field name rule above applies.
  *  - The same field `Element` config on a record, `Option` of a record, or
  *    `Seq` of records names that child. Use this when one type is several
  *    tags. A non-empty `Element` name wins over `@Modifier.rename`.
  *    The child-field name rule above applies.
  *  - `Option` of a record, or a nested record: child element. The primary
  *    name uses the same order as the child-field rule above.
  *  - `Option[Seq[A]]`, `Option[List[A]]`, and `Option[Vector[A]]` fail
  *    derivation, including as the root type. `Some(Seq.empty)` and `None`
  *    encode the same way, so the round-trip is not symmetric. A registered
  *    codec for that full optional-sequence type is used instead.
  *    `@Modifier.config(XmlCodec.Attribute, _)` and `Include` do not rescue
  *    the field.
  *  - A sequence of `Option` fails derivation, including as the root type
  *    and as a nested sequence element: `Seq[Option[A]]`, `List`, `Vector`,
  *    `IndexedSeq`, `Chunk`, `Set`, `Array`, `IArray`, and `ArraySeq` of
  *    `Option`, when that schema derives. `None` cannot encode as an
  *    element, and decode never restores `None`. A registered codec for
  *    that full sequence-of-Option type is used instead. On a record field
  *    that codec owns the field as one child. The codec is record-like, or
  *    the field names the child with `@Modifier.rename` or a non-empty
  *    `@Modifier.config(XmlCodec.Element, name)`, so decode `itemNames` and
  *    encode agree. A missing child stores the empty collection of the
  *    field type. Derivation fails when that registered codec is not
  *    record-like and the field does not name the child.
  *  - Attribute names, child names, aliases, record tags,
  *    `XmlCodec.derived(element = ...)`, variant case names, namespace
  *    prefixes, and `XmlTag.names` must be NCNames or QNames at derivation.
  *    `XmlTag.toName` must return a name in `names` that is an NCName or
  *    QName; otherwise encode throws `XmlError`.
  *  - Unannotated sequence field: repeated child elements, not an attribute.
  *    That includes `Seq`, `List`, `Vector`, `IndexedSeq`, `Chunk`, `Set`,
  *    `Array`, `IArray`, and `ArraySeq` when those schemas derive. `Set`
  *    child order is the set's iteration order.
  *    `@Modifier.config(XmlCodec.Attribute, _)` on a sequence field fails
  *    derivation, naming the field and the type. An attribute holds one text
  *    value, not a collection. The same rejection applies to a record,
  *    identity, non-enumeration variant, or `transformDecode` field. `@Modifier.config(XmlCodec.Include, "")`
  *    gathers `xi:include/@href` instead of repeating the item. The
  *    child-field name rule above applies, including the `caseNames`
  *    exception. A primitive sequence uses the field name as the primary
  *    name (`tags` → `<tags>`). A record sequence uses the record tag
  *    (`Name` is `<name>`).
  *  - `Xml.Element` (alias [[XmlTree]]): one child. Mixed content is kept. The
  *    codec copies the element. Child tag is the field name, because
  *    `isIdentity` is checked before `isRecordLike`. `elementCodec.elementName`
  *    is `"element"` and is not used. Rename or a non-empty `Element` config
  *    still overrides. The child-field name rule above applies.
  *    `Schema[Xml.Element]` does not carry the tree.
  *  - Record tag: the element this codec encodes. Class name, trailing `Dto`
  *    removed, first character lower-cased. Two leading capitals stay
  *    (`ChapterDto` is `chapter`, `URL` stays `URL`).
  *    `@Modifier.config(XmlCodec.Element, "week")` on the class overrides that.
  *    `XmlCodec.derived(element = "wrapper")` wins over the class annotation
  *    for that derivation only.
  *  - A derived enumeration is a variant whose cases are empty records.
  *    The default case name uses the record-tag rule: a trailing `Dto` is
  *    removed, the first character is lower-cased, and two leading capitals
  *    stay (`Red` is `red`, `RedDto` is `red`, `HTTP` stays `HTTP`). A case-level
  *    `@Modifier.config(XmlCodec.Element, "crimson")` names that case.
  *    A case-level `@Modifier.rename` does not change the case name. A
  *    non-empty case-level `Element` config wins when both are present.
  *    A derived enumeration overrides `encode`. Root `encode` writes an
  *    empty element named by the case (`<red/>`). `transformDecode`, a
  *    derived `Option` wrapper, and a Schema wrapper of an enumeration
  *    forward that `encode`. `elementName` and
  *    `elementNameOf` stay the type tag (`Colour` is `colour`).
  *    `XmlCodec.derived(element = "shade")` sets that tag and does not
  *    change `encode`.
  *    Root decode accepts that element and ignores its attributes,
  *    character data, and child elements: `<red x="1">oops</red>` and
  *    `<red><x/></red>` decode as `Red`. `<Red/>` fails because `Red` is
  *    not a case name, so decode reads the empty character data and
  *    reports `Unknown enumeration value:  (expected red|blue)`.
  *    Root decode also accepts an element whose name is not a case name
  *    when the trimmed character data is a case name. That wrapper form
  *    uses only trimmed character data and ignores child elements:
  *    `<wrapper>red</wrapper>` and `<wrapper><x/>red</wrapper>` decode,
  *    and `<wrapper>Red</wrapper>` fails. `encodeNamed("wrapper", …)` writes the
  *    case name as text, so `encode` is not
  *    `encodeNamed(elementNameOf(value), value)`. `encodeNamed` of the case
  *    name itself also writes text: `encodeNamed("red", Red)` is
  *    `<red>red</red>`. An unannotated field, an `Option` field, or a
  *    sequence field of an enumeration is a child. `caseNames` is non-empty,
  *    so the child tags are the case names and encode writes `<red/>`, not
  *    a wrapper named by the field. A required child with another tag
  *    reports every case name. An `Option` or sequence field treats that
  *    other tag as leftover. A field `@Modifier.alias` is not a decode name
  *    for those child fields. `@Modifier.config(XmlCodec.Attribute, …)` and
  *    `@Modifier.config(XmlCodec.Text, …)` are allowed, because an
  *    enumeration encodes as text. Attribute and text values are trimmed
  *    and matched case-sensitively to the case name. An attribute alias is
  *    a decode name. Encode writes the primary attribute name, with the
  *    case name as its value. A non-enumeration variant still cannot be an
  *    attribute or text.
  *
  * A parent `XmlCodec.derived` inlines the child. It reads a class
  * `@Modifier.config(XmlCodec.Element, …)` and does not use a codec value
  * defined beside the class. Pass the child codec when inlining would drop
  * it: `XmlCodec.derived(tagField, tag)`, a tagged derivation, or a
  * hand-written codec. `Name` is registered, so `Seq[Name]` needs neither an
  * annotation nor a passed codec.
  *
  * A Boolean field accepts `true`/`yes`/`1` and `false`/`no`/`0`. Encode writes
  * `true`/`false`. Element character data is trimmed before decode. A String
  * attribute keeps leading and trailing spaces. A numeric or `Char` attribute
  * is trimmed the same way as element text, so `n=" 1 "` and element text
  * ` 1 ` both decode as `1`.
  *
  * Leftover parent content is an error unless
  * `@Modifier.config(XmlCodec.IgnoreUnknown, "")`.
  * `@Modifier.config(XmlCodec.Include, "")` on a `Seq[String]`, `List[String]`,
  * or `Vector[String]` gathers `xi:include/@href` from the subtree and
  * removes those includes before child fields decode. Derivation rejects
  * more than one `Include` field on one record.
  * Derivation also rejects two child fields that can match the same element
  * when the earlier field is a sequence that takes every remaining match.
  * A later sequence after a single field of that name still derives.
  * Derivation rejects two attribute fields that share a primary name or an
  * alias. Decode fails when more than one accepted name of one attribute
  * field is present.
  * `@Modifier.transient` skips a field on decode and encode; the default is used.
  * `@Modifier.encodeTransient` decodes the field and omits it on encode.
  * An unknown `@Modifier.config` key fails derivation.
  * `@Modifier.config(XmlCodec.NamespaceUri, uri)` and optional
  * `@Modifier.config(XmlCodec.NamespacePrefix, prefix)` set the xmlns. An empty
  * prefix is the default namespace.
  *
  * `transformDecode` maps a decoded value and the inverse on encode. The decode
  * map also receives the source element. The wrap keeps the inner element name.
  *
  * An unannotated `Seq` of a record binds the record's default tag. A field
  * `@Modifier.config(XmlCodec.Element, …)` is how one type is several tags.
  *
  * `XmlParser.loadCatalog(from, resourceName, codec, wrapperName)` when the
  * file and root tag differ. `loadResources` decodes one document per
  * `name.xml`.
  */
object XmlCodec:
  /** `@Modifier.config` value with no extra XML name.
    * On `Attribute`, this uses `@Modifier.rename` or the Scala field name.
    * On `Element`, an empty value falls through to the usual child-name order:
    * when the codec has `caseNames`, those case names are the child tags;
    * otherwise rename, then the field name when the codec is identity, then
    * the record tag, then the field name. A primitive `Element` field still
    * uses rename or the field name.
    * On `Text`, `Include`, and `IgnoreUnknown` it is the required dummy string.
    */
  final val UseFieldName: String = ""

  /** Attribute qName, or [[UseFieldName]] for `@Modifier.rename` or the field name.
    * A non-empty value (`"xml:id"`) wins over rename.
    * An unannotated primitive is already an attribute of that name.
    * `@Modifier.rename` is enough to rename it.
    */
  final val Attribute = "xml.attribute"
  /** Element name on a type, or the child tag of a field.
    * `@Modifier.config(XmlCodec.Element, "week")` when the default class-name tag is wrong.
    * On a field, a non-empty value names that child, including a record or `Seq` of records.
    * That is how one type is several tags (`day`, `weekDay`) without a second codec.
    * A non-empty value wins over `@Modifier.rename`.
    */
  final val Element = "xml.element"
  /** Character content of this element: `@Modifier.config(XmlCodec.Text, UseFieldName)`. */
  final val Text = "xml.text"
  /** Record xmlns URI: `@Modifier.config(XmlCodec.NamespaceUri, uri)`. */
  final val NamespaceUri = "xml.namespace.uri"
  /** Optional xmlns prefix. An empty prefix is the default namespace. */
  final val NamespacePrefix = "xml.namespace.prefix"
  /** Record: do not fail on leftover attributes, elements, or character content. */
  final val IgnoreUnknown = "xml.ignoreUnknown"
  /** `Seq[String]`, `List[String]`, or `Vector[String]` field: `xi:include/@href` from this element and descendants. */
  final val Include = "xml.include"

  /** NCName, or `prefix:local` with both parts NCNames. */
  private[xml] def requireCodecName(name: String, where: String): Unit =
    val valid: Boolean =
      name.span(_ != ':') match
        case (prefix, rest) if rest.nonEmpty =>
          prefix.nonEmpty && XmlSyntax.isNcName(prefix) && XmlSyntax.isNcName(rest.drop(1)) &&
            !rest.drop(1).contains(':')
        case _ => XmlSyntax.isNcName(name)
    if !valid then throw XmlError(s"$where: XML name is not an NCName or QName: $name")

  /** Keys accepted by `@Modifier.config`. Any other key fails derivation. */
  private[xml] val configKeys: Set[String] = Set(
    Attribute,
    Element,
    Text,
    NamespaceUri,
    NamespacePrefix,
    IgnoreUnknown,
    Include
  )

  /** Identity field `Schema`. `import XmlCodec.given` when deriving outside this package. */
  given xmlElementSchema: Schema[Xml.Element] = XmlTree.schema

  /** Identity field: copy a named child as [[Xml.Element]]. */
  val elementCodec: XmlCodec[XmlTree] = new XmlCodec[XmlTree]:
    override def elementName: String = "element"
    override def isRecordLike: Boolean = true
    override def isIdentity: Boolean = true
    override private[xml] def supportsText: Boolean = false
    override def unsafeDecode(element: Xml.Element): XmlTree = element
    override def encodeNamed(name: String, value: XmlTree): Xml.Element =
      requireCodecName(name, "Xml.Element")
      val parsed: XmlName = XmlName.parseQName(name)
      val renamed: XmlName = parsed.copy(namespace = XmlNamespace.of(parsed.prefix, value.getName.uri))
      Xml.element(renamed, value.getAttributes, value.getChildren)
    override def encode(value: XmlTree): Xml.Element = value

  val deriver: Deriver[XmlCodec] = XmlCodecDeriver

  def derived[A](using schema: Schema[A]): XmlCodec[A] = derive(schema, None, Seq.empty)

  /** Tag for this derivation. Wins over `@Modifier.config(XmlCodec.Element, …)` on the class. */
  def derived[A](element: String)(using schema: Schema[A]): XmlCodec[A] =
    derive(schema, Some(element), Seq.empty)

  /** Use these codecs for their registered types in this derivation only.
    * Inlining reads a class's `@Modifier.config(XmlCodec.Element, …)`.
    * Pass a codec when inlining would drop it: a tagged derivation, or a hand-written codec.
    */
  def derived[A](nested: XmlCodec[?], rest: XmlCodec[?]*)(using schema: Schema[A]): XmlCodec[A] =
    derive(schema, None, nested +: rest)

  /** Element name and child codecs for one derivation. */
  def derived[A](
    element: String,
    nested: XmlCodec[?],
    rest: XmlCodec[?]*
  )(using schema: Schema[A]): XmlCodec[A] =
    derive(schema, Some(element), nested +: rest)

  private def derive[A](schema: Schema[A], element: Option[String], codecs: Seq[XmlCodec[?]]): XmlCodec[A] =
    val overrides: Seq[(TypeId[?], XmlCodec[?])] = codecs.map: codec =>
      codec.registeredType match
        case Some(id) => (id, codec)
        case None =>
          throw XmlError("XmlCodec.derived expects a codec with registeredType set (e.g. from XmlCodec.derived)")
    element.foreach(name => requireCodecName(name, schema.reflect.typeId.fullName))
    val rootName: Option[(String, String)] = element.map(schema.reflect.typeId.fullName -> _)
    // Deriving `Name` itself cannot read `Name.codec`: that value is this derivation.
    val registerName: Boolean = schema.reflect.typeId.fullName != TypeId.of[Name].fullName
    val deriver = new XmlCodecDeriver(overrides, rootName, registerName)
    try schema.derive(deriver)
    finally deriver.clearRecursiveRecordCache()

  /** Derive a record whose XML tag comes from `tagField` via `tag`.
    * Pass `Child.codec` to the parent `XmlCodec.derived` so that parent uses this codec.
    */
  def derived[A, K](tagField: String, tag: XmlTag[K])(using schema: Schema[A]): XmlCodec[A] =
    val deriver = XmlCodecDeriver.tagged(tagField, tag)(using schema.reflect.typeId)
    try schema.derive(deriver)
    finally deriver.clearRecursiveRecordCache()

trait XmlCodec[A]:
  def elementName: String

  /** Decode each element child of `root`. Whitespace and comments are ignored;
    * leftover character content is an error. */
  private[xml] def decodeChildren(root: Xml.Element): Either[XmlError, Seq[A]] =
    val nodes: Seq[XmlNode] = root.getChildren
    val leftover: Seq[String] = nodes
      .filter(_.asElement.isEmpty)
      .flatMap(_.asAtom)
      .map(_.trim)
      .filter(_.nonEmpty)
    if leftover.nonEmpty then Left(XmlError(s"Unparsed characters: ${leftover.mkString}")) else
      nodes.flatMap(_.asElement).foldLeft(Right(Vector.empty[A]): Either[XmlError, Vector[A]]): (acc, element) =>
        for
          items <- acc
          item <- decode(element)
        yield items :+ item
      .map(_.toSeq)

  /** Require wrapper element `name`, then [[decodeChildren]].
    * A catalog is a wrapper element whose children are one record type.
    * Use this when the tree is already in hand.
    * `XmlParser.loadCatalog` uses this after loading `name.xml`.
    * Catalog helpers pin `Xml`.
    */
  def decodeCatalog(root: Xml.Element, name: String): Either[XmlError, Seq[A]] =
    if !root.isNamed(name) then
      Left(XmlError(s"Expected catalog '$name', found '${root.getName.qName}'"))
    else decodeChildren(root)

  /** Decode catalog children, or throw the `XmlError` that [[decodeCatalog]] returns as `Left`. */
  def decodeCatalogOrThrow(root: Xml.Element, name: String): Seq[A] =
    decodeCatalog(root, name).fold(throw _, identity)

  /** catches failure and returns `Left`. */
  def decode(element: Xml.Element): Either[XmlError, A] =
    try Right(unsafeDecode(element)) catch
      case e: XmlError => Left(e)
      case e if NonFatal(e) => Left(XmlError(Option(e.getMessage).getOrElse(e.toString), e))

  /** Decode, or throw the `XmlError` that [[decode]] returns as `Left`. */
  def decodeOrThrow(element: Xml.Element): A = decode(element).fold(throw _, identity)

  def elementNameOf(value: A): String = elementName

  def encode(value: A): Xml.Element = encodeNamed(elementNameOf(value), value)

  /** Encode with `name` as the element tag. Throws `XmlError` when `name` is not an NCName or QName,
    * and for other codec failures. Owned-tree construction still throws `IllegalArgumentException`
    * for ill-formed content.
    * A derived non-enumeration variant checks `name` and still writes the case name as the tag.
    * A derived enumeration writes the case name as text in an element named `name`.
    */
  def encodeNamed(name: String, value: A): Xml.Element

  def unsafeDecode(element: Xml.Element): A

  /** Map a decoded value, and the inverse on encode. The decode map also receives the source element.
    * Element name and flags stay. Text decode is not supported: there is no element to pass.
    */
  inline def transformDecode[B](to: (Xml.Element, A) => B, from: B => A): XmlCodec[B] =
    transformDecodeCodec(to, from)

  private def transformDecodeCodec[B](
    to: (Xml.Element, A) => B,
    from: B => A
  )(using typeId: TypeId[B]): XmlCodec[B] =
    val inner: XmlCodec[A] = this
    new XmlCodec[B]:
      override def registeredType: Option[TypeId[?]] =
        inner.registeredType.map(_ => typeId)
      override def explicitElementName: Option[String] = inner.explicitElementName
      override def elementName: String = inner.elementName
      override def elementNameOf(value: B): String = inner.elementNameOf(from(value))
      override def caseNames: Seq[String] = inner.caseNames
      override def isEnumeration: Boolean = inner.isEnumeration
      override def isRecordLike: Boolean = inner.isRecordLike
      override def isIdentity: Boolean = inner.isIdentity
      override def unsafeDecode(element: Xml.Element): B =
        to(element, inner.unsafeDecode(element))
      override def encode(value: B): Xml.Element = inner.encode(from(value))
      override def encodeNamed(name: String, value: B): Xml.Element =
        XmlCodec.requireCodecName(name, typeId.fullName)
        inner.encodeNamed(name, from(value))
      override def unsafeDecodeText(text: String): B =
        throw XmlError("XmlCodec.transformDecode does not decode from text")
      override def encodeText(value: B): String =
        throw XmlError("XmlCodec.transformDecode does not encode as text")
      override private[xml] def supportsText: Boolean = false

  def unsafeDecodeText(text: String): A =
    throw XmlError("Type does not decode from text")

  def encodeText(value: A): String =
    throw XmlError("Type does not encode as text")

  def caseNames: Seq[String] = Seq.empty

  def isEnumeration: Boolean = false

  /** Nested record/identity: child name comes from the type (or an override), not from a primitive wrapper. */
  def isRecordLike: Boolean = false

  /** Identity `Xml.Element` field: child tag is the Scala field name unless overridden. */
  def isIdentity: Boolean = false

  /** True when this codec can encode and decode text. Hand-written codecs default to true. */
  private[xml] def supportsText: Boolean = true

  /** Set on a derived record, non-Option variant, or wrapper codec.
    * Derived sequence, `Option`, and primitive codecs leave this empty.
    * `XmlCodec.derived(codec)` overrides the registered type.
    */
  def registeredType: Option[TypeId[?]] = None

  /** Name passed to `XmlCodec.derived(element = ...)`, when this codec is that root. */
  def explicitElementName: Option[String] = None
