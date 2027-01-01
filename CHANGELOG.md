# Changelog
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/), and this project adheres to
[Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

- The HTML internal-subset scan skips `U+FEFF` in the prolog the same way
  it skips whitespace, including after comments, PIs, and a doctype without
  a subset, so a two-BOM or three-BOM prolog subset is rejected on
  `parseHtml` and `parseHtmlFragment`. `prepare` still drops only the first
  BOM; after that rewrite, a CR/LF case is a newline then `U+FEFF`. The XML
  subset scan skips every remaining leading `U+FEFF` only, so a three-BOM
  XML prolog subset reports the internal-subset error. Second-BOM docs say
  fragment unwrap fails `parseHtml`, a real document still returns `html`
  with the BOM in `body`, authored empty `<html></html>` stays a document
  and both entry points return empty `html`, and a two-BOM input with a
  doctype and no subset can lose that doctype. jsoup 1.24.1
  `Parser.parseInput(String, String)` does not consume a leading `U+FEFF`
  (https://github.com/jhy/jsoup/issues/1070). That leftover BOM is leading
  in the string jsoup receives, and `HtmlTreeBuilderState.Initial` treats
  it as content.
- Authored empty `<html></html>` stays a document when `body` holds only a
  leftover `U+FEFF`, and `parseHtml` and `parseHtmlFragment` return empty
  `html`. A document with a `head`, or with other body content, still keeps
  a leftover BOM in `body`.
- `transformDecode`, a derived `Option` wrapper, and a Schema wrapper of an
  enumeration forward `encode`, so root encode writes the empty case
  element and a nested record round-trips.
- `ZioBlocksHtml` and `ScalaTags` conversion reject two names on one
  element that share a prefix and disagree on URI, with the writer's
  `Conflicting binding` error.
- `set`, `remove`, `setAttributes`, and `rename` keep a name URI that
  disagrees with `xmlns*`. `rename` keeps that URI only when the new name
  keeps the same prefix; `rename("div")` drops it. A later `Plain.render`
  still throws. The construction DSL still rebinds after `xmlns` mods.
- README and Scaladoc say a caller of `parseHtml`, `parseHtmlFragment`,
  `parseHtmlOrThrow`, and `parse` with HTML declares `org.jsoup:jsoup` so
  it is on the runtime classpath. jsoup stays `compileOnly`.
- `parseHtmlFragment` docs say a real document returns only `html` and
  drops surrounding comments and processing instructions.
- `XmlCodec` docs say a derived enumeration overrides `encode`: `encode`
  writes the empty case element, `elementName` stays the type tag, and
  `encodeNamed` writes the case name as text. Root decode of a case-named
  element ignores attributes, character data, and child elements.
  `<Red/>` fails because `Red` is not a case name, so decode reads the
  empty character data and reports
  `Unknown enumeration value:  (expected red|blue)`. The README Codec
  section describes root decode and says an `Option` or sequence
  enumeration field is a child.
- `Name` trims `flavour`. A flavour that is blank after trim is absent.
  `satisfies` treats a blank lookup flavour as absent.
- `ZioBlocksHtml` and `ScalaTags` conversion reject a name URI that
  disagrees with an `xmlns*` already on that element. A prefixed name uses
  the writer's `Conflicting binding` error. An unprefixed name uses the
  writer's `Conflicting default namespace` error.
- `Unknown enumeration value` and `Unknown variant case` name the allowed
  case names.
- The `XmlParser` object Scaladoc summary of `parseHtmlFragment` says that
  once the target is finished, an unclosed `xml` or `xml-stylesheet` is a
  comment through the end of input.
- `parseHtml` docs say a closed legal processing instruction beside the
  single fragment element is the single-element error, an unclosed legal
  processing instruction is dropped only when no later `>` closes it, and a
  `<?` that becomes a comment may sit beside that element. A real HTML
  document still returns `html`.
- `XmlCodec` Scaladoc and the README Codec section describe enumeration
  binding: default case names, including trailing `Dto` removal, case-level
  `Element` and `rename`, root encode and decode, child tags, and attribute
  or text values. Root decode of a case-named element ignores attributes,
  character data, and child elements. The wrapper form uses only trimmed
  character data.
- `XmlCodec` Scaladoc states the child `@Modifier.alias` rule once for every
  child field, including the `caseNames` exception.
- `XmlCodec` decode accepts an attribute `@Modifier.alias` and still encodes
  the primary attribute name. Derivation rejects two attribute fields that
  share a primary name or an alias. Decode fails when more than one accepted
  name of one attribute field is present.
- `XmlCodec` docs say each `@Modifier.alias` is an extra decode name, encode
  writes the primary name, and a child with `caseNames` accepts only those
  case names.
- HTML parse docs say a legal processing instruction ends at the next `>`,
  `?>` is accepted, a legal processing instruction with no `>` is dropped,
  and `<?xml` or `<?xml-stylesheet` is dropped when end of input arrives
  before the target is finished. Once that target is finished, an unclosed
  `xml` or `xml-stylesheet` is a comment through the end of input.
- `HtmlXmlWriterConfig` rejects a processing instruction whose data contains
  `>`. `XmlWriterConfig.Plain` still writes it.
- `XmlCodec` derivation rejects two child fields that can match the same
  element when the earlier field is a sequence that takes every remaining
  match. A later sequence after a single field of that name still derives.
- HTML parse docs say HTML attribute names are ASCII lower-cased, SVG
  attribute names on the WHATWG adjust-SVG list keep that spelling, MathML
  `definitionURL` keeps its case, and every other SVG or MathML attribute
  name is ASCII lower-cased.
- HTML parse docs say conversion drops characters that are not XML 1.0
  `Char`, including U+FFFE, U+FFFF, and unpaired surrogates, after the NUL
  replacement. U+007F and U+0085 stay.
- HTML parse docs say a `<?` whose target is not an HTML
  processing-instruction target becomes a comment. The comment uses the
  same NUL replacement as any other HTML comment, so a NUL is already
  U+FFFD and stays. Conversion then drops remaining non-`Char` characters
  and applies the XML comment rewrite. The comment runs from `?` through
  the character before `>`, or through the end of input when there is no
  `>`. `xml` and `xml-stylesheet` stay comments.
- `XmlWriterConfig` keeps `htmlNamespaceRawText` off the public constructor
  and `copy`. `HtmlXmlWriterConfig` still sets it.
- `HtmlXmlWriterConfig` writes MathML `script` and SVG/MathML `style` as
  markup. HTML `script`/`style` and SVG `script` stay raw text.
- HTML parse docs say a NUL is dropped at HTML integration points and
  MathML text integration points, and becomes U+FFFD in foreign SVG or
  MathML text and CDATA.
- `parseHtml` and `parseHtmlFragment` rewrite a self-closed SVG `script`
  to `<script …></script>` before the jsoup 1.24.1 parse, so following
  markup is kept. The document scan does not skip that self-closed tag.
  jsoup issue: https://github.com/jhy/jsoup/issues/2655.
- HTML conversion drops a lone empty `xmlns:xml` declaration. An empty
  `xmlns:xml` stays when that element or a descendant has an `xml:*` name,
  and the writers reject the conflicting declaration.
- `parseHtml` and `parseHtmlFragment` skip `script` as raw text only where
  jsoup 1.24.1 enters script data: HTML `script` and SVG `script`. MathML
  `script` is ordinary markup, so
  `parseHtml("<math><script/></math><head>…")` returns `html`.
- HTML conversion binds a prefixed name from an in-scope `xmlns:prefix`,
  then the `xlink` or `xi` fallback. An empty `xmlns:prefix` on the element
  or an ancestor undeclares that prefix, so the fallback does not apply.
  The reserved `xml` prefix is the exception: Namespaces in XML forbids
  undeclaring it, so an empty `xmlns:xml` leaves `xml:*` bound and the
  writers reject the conflicting declaration.
  Default `xmlns` still does not bind an unprefixed name.
  `HtmlXmlWriterConfig` writes a remaining unbound prefix as that qName.
  XML writers still reject it.
- HTML parse docs say where a NUL becomes U+FFFD, and that SVG element
  names keep their case while MathML element names are lower-cased.
- `XmlCodec` derivation rejects more than one `Include` field on one record.
- `parseHtml` and `parseHtmlFragment` skip SVG and MathML CDATA through `]]>`,
  so a `<head` inside that CDATA does not turn a fragment into a document.
- XML parse keeps a declared empty doctype public or system identifier.
- `XmlCodec` derivation rejects two fields bound to the same attribute name,
  and more than one `Text` field on one record.
- Nested alias resolve returns the canonical path from the resolve root, so
  `toUrl` round-trips.
- `XmlCodec` Scaladoc says `encode` and `encodeNamed` throw `XmlError` for
  codec failures. Owned-tree construction still throws
  `IllegalArgumentException` for ill-formed content.
- `parseHtml` and `parseHtmlFragment` use jsoup 1.24.1 instead of TagSoup 1.2.1.
  HTML5 synthesizes `html`, `head`, and `body` and does not invent TagSoup
  repair parents. A bare `<td>`, `<tr>`, `<tbody>`, or `<thead>` is dropped in
  body context. Text in front of a row is foster-parented beside the table, so
  `parseHtml("<table>x<tr>…")` is `Left("HTML fragment is not a single element")`.
  `<![CDATA[` in HTML is a comment. `<?xml …?>` and `<?xml-stylesheet …?>` are
  comments. A `<?` whose target is not an HTML processing-instruction
  target is also a comment. The first duplicate attribute wins. CR and CRLF become LF. A NUL
  becomes U+FFFD in an attribute, a comment, RCDATA, a raw-text element,
  plaintext, and foreign SVG or MathML text and CDATA. A NUL in ordinary
  HTML text, in a PI, at an HTML integration point, and at a MathML text
  integration point is dropped. After that replacement, conversion drops
  characters that are not XML 1.0 `Char`, including other C0 controls,
  U+FFFE, U+FFFF, and unpaired surrogates, so the tree stays XML. U+007F
  and U+0085 stay. HTML element names are lower-cased. SVG element
  names such as `clipPath` keep their case. MathML element names are
  lower-cased. HTML attribute names are ASCII lower-cased. SVG attribute
  names on the WHATWG adjust-SVG list keep that spelling. The MathML
  attribute `definitionURL` keeps its case. Every other SVG or MathML
  attribute name is ASCII lower-cased. A
  prefixed name such as `tei:n` takes the URI from an in-scope
  `xmlns:prefix`, then the `xlink` or `xi` fallback. An empty
  `xmlns:prefix` undeclares that prefix, so the fallback does not apply.
  The reserved `xml` prefix is the exception: Namespaces in XML forbids
  undeclaring it, so an empty `xmlns:xml` leaves `xml:*` bound. A lone
  empty `xmlns:xml` is dropped. When an `xml:*` name is present, the
  writers reject the conflicting declaration.
  A name whose parts are not XML NCNames is `Left`.
  An HTML comment that contains `--` or ends with `-` is rewritten so the
  comment is an XML comment. SVG element names such as `clipPath` keep
  their case. The SVG attribute `viewBox` keeps that spelling. Default
  `xmlns` stays an attribute and does not bind a URI on
  an unprefixed name.
  HTML-namespace `<![CDATA[` is a comment. SVG and MathML `<![CDATA[` is
  text. jsoup is `compileOnly`, like TagSoup was.
- A doctype internal subset is rejected when the doctype keyword is ASCII
  case-insensitive, including HTML `<!doctype html []>`. The HTML scan skips
  comments, PIs, and bogus `<!` declarations before that doctype, and stops
  at the first start tag.
- A source `<html` start tag with any attribute, including `xmlns`, is an HTML
  document.
- `ZioBlocksHtml` conversion keeps `Dom.Element.Void` children such as `img`,
  `br`, and `input`.
- `ScalaXml` conversion keeps a raw `Atom` child as text.
- Deriving `XmlCodec.Attribute` or `XmlCodec.Text` on a field whose codec cannot
  encode text fails, naming the field and the type. `Text` on a sequence fails
  the same way.
- `Language.forDefaultName` trims the lookup string. `Name` decode accepts a
  padded `lang`.
- `TermCatalog.getById` trims the id.
- `parseXml` keeps an undeclared entity reference whose name contains `:`,
  such as `&foo:bar;`, as text.
- Deriving `@Modifier.config(XmlCodec.Attribute, _)` on a sequence field fails,
  naming the field and the type.
- `parseHtml` and `parseHtmlFragment` drop one leading `U+FEFF`. A second
  leading `U+FEFF` stays as character data. On fragment unwrap, `parseHtml`
  fails and `parseHtmlFragment` keeps that leftover text. A real HTML
  document still returns `html` with the BOM in `body`. Authored empty
  `<html></html>` stays a document when `body` holds only that leftover
  BOM, and both entry points return empty `html`.
- CR and CRLF become LF in HTML text and attributes. Tab and LF stay in a
  quoted attribute.
- `ZioBlocksHtml` omits an attribute whose resolved value is `BooleanValue(false)`
  or a `MultiValue` with no values, matching `Dom.render`.
- `ScalaXml` conversion keeps `Unparsed` and `EntityRef` as text and flattens
  `Group` children from `Group.nodes`.
- `TermCatalog.forName` and `Stores.findByName` trim the lookup string.
- `Xml.Element.getById` documents that it starts at this element and skips
  descendants of `code`, including `tei:code`. The walk is unchanged.
- Default numbered-store names add a Hebrew name only when `1 <= number < 10000`.
  `Language.Hebrew.numberToString(0)` is the empty string: `0` has no Hebrew
  letters. That empty string is not a store name, so `namesForNumber(0)` is
  the digit name only. Numbers `10000` and above, and negative numbers, keep
  the digit name only, and reading them does not throw.
- `NumberedStores.parseNumber("")` is empty. `Language.Hebrew.numberFromString("")`
  stays `0`.
- XML parse keeps an empty CDATA section. Empty text is still dropped.
  HTML parse reports `<![CDATA[` as a comment.
- `Name` construction and `copy` trim `name` and the grammatical attributes,
  matching decode. The constructor is private. `Names` compares the trimmed
  names, so a padded spelling and the trimmed spelling are duplicates.
  `Names.find` and `Names.hasName` trim the lookup string.
- `XmlAstDsl` no longer names a zio-blocks-html version. The version is in
  `build.gradle`.
- `XmlCodec.encode` of a `Set`, `Array`, `IArray`, or `ArraySeq` field succeeds.
  Sequence fields deconstruct with the collection's own deconstructor.
- Deriving a sequence of `Option` fails unless a codec is registered for that
  full type, including as the root type and as a nested sequence element. A
  registered record field codec owns that field as one child. That codec must
  be record-like, or the field must name the child. A missing child stores the
  empty collection of the field type. `@Modifier.transient` on that field, or
  on a registered `Option[Seq]` field, keeps the default and does not read the
  child.
- `XmlCodec.Include` requires `Seq[String]`, `List[String]`, or `Vector[String]`.
- Derived `encodeNamed` throws `XmlError` for a name that is not an NCName or
  QName, including a non-enumeration variant. That variant still writes the
  case name as the element tag.
- Option-of-sequence derivation errors name the field type.
- Registered codecs are matched by the full normalized type, including owner,
  name, and type arguments.
- `XmlCodec` Scaladoc says `encode` and `encodeNamed` throw `XmlError`.
- `parseXml(String)` and `parseXmlDocument(String)` drop one leading `U+FEFF`.
  A second leading `U+FEFF` still fails the XML parse.
- `Term` construction and `copy` trim `id`, matching decode.
- XML parse returns `Left` for a `SAXParseException` and other non-fatal failures.
  Fatal errors propagate.
- A standalone build accepts published conventions `0.6.0`, which has no
  `developerId` fields, and still sets those fields when the plugin has them.
- Deriving `Option[Seq[A]]`, `Option[List[A]]`, or `Option[Vector[A]]` fails
  unless a codec is registered for that full type.
- Codec derivation rejects names that are not NCNames or QNames. `XmlTag.toName`
  must return a name from `names`.
- chore: dependency updates
- `@Modifier.config(XmlCodec.Element, XmlCodec.UseFieldName)` binds a primitive field as a child element named after
  `@Modifier.rename` or the Scala field name (consistent with `XmlCodec.Attribute`).
- `HasValues.Distance.distance` requires both arguments to be in `valuesSeq`, matching `Stores.distance`.
- `Xml.Element` adds `updateChildren(f: Seq[XmlNode] => Seq[XmlNode])` and `isElement(XmlElement, CssClass)`.
- `XmlWriterConfig` adds `copy(...)`.
- `XmlWriter` concatenates literal/preformatted child markup directly instead of inserting `\n` between adjacent
  children in `preformat` and `xml:space="preserve"` elements.
- `XmlUndeclaredEntities.copyThrough` skips past opening delimiters (`<!--`, `<?`, `<![CDATA[`) when searching for
  closing delimiters.
- `XmlAstDsl` resolves prefixed attributes against existing namespace declarations and bound attributes in `applyOne`
  so `.when` updates, appends, and removals work on already-bound prefixed attributes.
- `XmlCodecDeriver.containsDeferred` recurses into `Reflect.Record` fields so mutually recursive records derive without
  overflowing the stack, and `deriveWrapper` forwards `isIdentity` and `elementNameOf`.
- Breaking: `HtmlTagSoup` and `XmlTag.erased` are `private[xml]`. `fromName` / `fromAttributes` moved into
  `object XmlParserSax`, `extension (catalog: TermCatalog) def selector` moved from `By.scala` to `Selector.scala`,
  `decodeChildren` / `decodeCatalog` / `decodeCatalogOrThrow` are methods on `trait XmlCodec[A]`, duplicate-key checks
  share `private[podval] org.podval.checkNoDuplicates`, and `ZioBlocksXmlSpec` is added.
- `Term` enforces non-blank `id`, non-empty `names`, first-name grammatical attributes, and `requireSelectorEnglish()`
  at construction. `Name` rejects blank grammatical attributes (`plural`, `few`, `many`, `two`) at construction.
  `Alias.apply(names, to: String)` throws `ResolveError.BadEncoding` on bad percent-encoding.
  `By.Numbered.apply` guards `max >= min` and `Int` overflow.
- `XmlCodecDeriver` forwards `isIdentity` in the `Option` wrapper, `XmlCodec.transformDecode` rejects `encodeText`
  consistently with `unsafeDecodeText`, and `XmlCodec.derived` mentions `registeredType` in its override error.
- `Xml.Element` adds `remove(CssClass)`, `removeClass(String)`, and `removeClasses(Set[String])` (no-op when nothing
  matches).
- `XmlBuilder.documentOption` and `XmlParserSax.parseDocumentOption` return `Option[XmlDocument[Xml.Element]]`;
  `XmlParser.parseHtmlDocumentAllowEmpty` no longer matches `XmlBuilder`'s error message text.
- `XmlUndeclaredEntities`, `HtmlTagSoup`, and `XmlParserSax.scanProlog` scan by `Int` index using shared `XmlSyntax`
  helpers (`DoctypeOpen`, `findUnquoted`, `skipThrough`). `XmlUndeclaredEntities.relocate` treats CRLF, standalone CR,
  and LF each as one line break, reuses `XmlSyntax.isNcNameStart` / `isNcNameChar` (supporting combining marks and
  supplementary code points), and `scanProlog` uses `isXmlWhitespace`.
  Undeclared names that contain `:` are rewritten the same way as `&nbsp;`.
- `ZioBlocksHtml.mergeAttribute` omits `BooleanAttribute(_, false)` and honors each `AppendValue` separator.
- `XmlCodec` clears `recursiveRecordCache` in a `finally` block around derivation and detects `Reflect.Deferred`
  nested inside `Sequence`, `Variant`, `Wrapper`, and `Map`.
- `XmlCodecRecord` resolves prefixed attributes against the record namespace declarations on decode and encode,
  requires Clark URI equality when a URI is known, and throws `XmlError` when `encodeNamed` passes a prefix that
  conflicts with the configured `NamespacePrefix`.
- Breaking: `XmlWriter` throws `XmlError` when a prefixed element or attribute URI conflicts with the prefix binding
  in scope, or when an unprefixed element carries a default-namespace URI that conflicts with `xmlns=""` (or another
  default `xmlns`) on the same element. `XmlWriter` also normalizes `\r\n` and standalone `\r` to spaces in mixed text.
- `XmlAst.withAttribute` and `withoutAttribute` by string `qName` preserve an inherited prefix URI from an existing
  attribute on the element instead of creating a duplicate attribute.
- `Xml.Element.getClasses` splits on HTML ASCII whitespace (`[ \t\n\f\r]+`) instead of only `' '`.
- `Xml.Element.xmlId` and `copyXmlId` use `getNonEmpty`, so whitespace-only `id` falls back to `xml:id`.
- `TermCatalog.forName` uses an indexed selector-name map instead of linearly scanning `terms`.
- `Numbered.compare` and `NumberedStore.compare` use `Integer.compare` to avoid `Int` overflow.
- `NumberedStores.findByName` checks `name2number` before building `nameIndex`, and `Stores.sameStores` fast-paths
  reference equality (`eq`).
- Breaking: `XmlNode.fold` (instance method and companion helper) is removed. Pattern-match `XmlNode` directly;
  `XmlAst.fold` stays for foreign AST conversion.
- `XmlSyntax` scans code points by index instead of slicing substrings per code point, and `XmlWriter` pattern-matches
  `XmlNode` directly so `Comment` and `ProcessingInstruction` reuse `.markup` without re-validation.
- README uses a live Maven Central badge and `<version>` in the library coordinate.
  `check` no longer runs `checkReadmeVersion`.
- README is the user-facing map (coordinates, start-up, extra dependencies). Parse, write, codec, catalog, name, and
  walk contracts moved to Scaladoc; parser, writer, and pretty-printer implementation notes moved to code comments.
- Breaking: `ScalaXml`, `ScalaTags`, `ZioBlocksXml`, and `ZioBlocksHtml` move from `org.podval.xml` to
  `org.podval.xml.adapters`. Import the object from that package, then `import ScalaXml.given` (and the matching given
  for the other adapters). The artifact stays `org.podval:org.podval.xml`.
- Breaking: `XmlParser.attemptCatalog` and `attemptResources` are removed. `loadCatalog` and `loadResources` still throw.
  The `Either` path is `parseResource` plus `decodeCatalog` or `decode`.
- `XmlNode` node predicates (`asElement`, `asText`, `asCData`, `asComment`, `asProcessingInstruction`, `asAtom`, `fold`,
  `isWhitespace`, `isCharacters`, `getText`) forward to the `XmlAst` node extensions.
- `decodeOrThrow` and `decodeCatalogOrThrow` throw the `XmlError` that `decode` and `decodeCatalog` return as `Left`.
- `getNonEmpty` on `Xml.Element` returns the trimmed attribute value, or `None` when the attribute is missing, empty, or
  whitespace-only. `getNonEmpty("id")` does not see `xml:id`; `getNonEmpty(XmlAttribute)` is Clark identity.
- `set(attribute, None)` and `setId(None)` leave the current value unchanged. `remove` drops an attribute.
- Breaking: `XmlCodec.transform` is removed. `XmlCodec.transformDecode` still maps a decoded value and receives the source
  element.
- Breaking: `XmlCodec.decodeChildren` is `private[xml]`. Callers use `decodeCatalog` or decode each child.
- Breaking: `XmlBuilder` is `private[xml]`.
- `parseXml` returns a document unchanged when it has no undeclared named entity to rewrite, copies unchanged
  slices when a rewrite is needed, and maps parse-error columns only after a rewrite.
  The rewrite scan consumes unchanged tag, attribute, and doctype spans instead of one character at a time.
- `parseXmlOrThrow`, `parseXmlDocumentOrThrow`, `parseResourceOrThrow`, and `parseHtmlOrThrow` throw the `XmlError`
  that the `Either` parse methods return as `Left`.
- `XmlCodec.derived` fails at derivation time when a type is a Schema primitive this library does not decode
  (`java.time.Instant`, `java.time.LocalDate`, `java.util.UUID`, and the other time, currency, and calendar primitives).
  The error names the type (`java.time.Instant is not supported`).
  A record field prefixes that failure with the record and field name (`InstantHolder.at: …`).
  A hand-written codec passed to `XmlCodec.derived(codec)` still overrides that type.
- `XmlParser.className` strips only a trailing `$`.
  An internal `$` stays (`Dummy$Name` stays `Dummy$Name`).
- `Xml.Element.getById` matches `xmlId`: a non-empty `id`, otherwise a non-empty `xml:id`.
  `getId` stays the HTML `id` only.
  `TermCatalog.getById` is unchanged.
- Empty `XmlBuilder.result` throws `XmlError` (`XmlBuilder has no document element`) instead of `IllegalArgumentException`.
- Record codec leftover errors are prefixed with the element qName and an identifier attribute when present (`id`,
  `xml:id`, `n`, or `ident`), matching field errors.
  Leftover elements are reported with `qName` (`ex:extra`).
- `parseResource` names the loader class when a resource is missing (`Resource not found: no-such.xml (org.podval.xml.XmlParserSpec)`).
- Breaking: `NumberedStores.parseNumber` accepts a decimal name only when it is the canonical `Int` spelling
  (`"1"`, not `"01"` or `"+1"`).
  Hebrew parsing is unchanged.
  A path such as `/verse/01` no longer resolves as verse 1.
- `Stores.findByName` caches the name index in one `@volatile` immutable `(stores, index)` snapshot.
- Empty `n` on `<name>` is a valid catalog placeholder.
  Whitespace-only `n` trims to empty.
- `parseHtml` returns `html` for a real document: `html` attributes, `body` attributes, an explicit
  `<head` start tag, authored `html` with an explicit `head`, or empty `<html></html>`.
  A synthesized `head` from `<style>`, `<title>`, `<meta>`, `<link>`, or `<base>` unwraps to that element.
  Empty, whitespace-only, text-only, comment-only, and PI-only input is `Left(HTML has no element)`.
  Non-whitespace text beside one fragment element is `Left(HTML fragment is not a single element)`.
  Two fragment roots stay `Left(Multiple top-level elements)`.
- `parseHtmlFragment` returns every top-level HTML node, including text, comments, and PIs.
  Invented `html` and attribute-less `head`/`body` unwrap.
  A real document is `Seq(html)`.
  Empty or whitespace-only input is `Seq.empty`.
- HTML parse no longer uses a TagSoup SAX reader.
- Owned `Xml` nodes reject ill-formed content at construction with `IllegalArgumentException`, matching `XmlName`,
  `XmlDoctype`, and `XmlDeclaration`. Text, CDATA, comments, processing instructions, and attribute values must be XML
  `Char`s. Comments must not contain `--` or end with `-`. Processing-instruction targets must be NCNames other than
  `xml` in any case (`xml-stylesheet` stays valid). An element must not repeat an attribute by Clark name or by
  qualified name (`id` and `xml:id` stay distinct). Invalid comments and processing instructions used to fail at write
  time with `XmlError`; they now fail when the node is built. `Xml.comment` and `Xml.processingInstruction` still return
  `Option` (`None` means an HTML adapter cannot represent them). XML writers still report unbound prefixes as `XmlError`. `HtmlXmlWriterConfig` writes a remaining unbound prefix as that qName.
- The writer no longer uses U+0000 as a newline sentinel. Preformatted, `xml:space="preserve"`, CDATA, comment, and
  raw-text lines keep their exact unindented newlines, including inside nested elements.
- Byte and resource XML parsing detect encoding per XML 1.0 Appendix F: BOM or first octets, then the declaration
  `encoding`, then `InputSource` encoding, then UTF-8. `parseXml(String)` and `parseHtml(String)` stay already-decoded
  character streams. Unknown charset names, illegal EncNames, BOM mismatches, BOM-less UTF-16/UTF-32, and malformed
  bytes are `Left(XmlError)` instead of replacement characters.
- `xlink` and `xi` are fallback prefixes: a declared `xmlns` wins. `xml` and `xmlns` stay reserved. The writer does not
  emit a second `xmlns:prefix` when that prefix is already declared on the current element, and a child still synthesizes
  `xmlns:prefix` when it rebinds an ancestor prefix.
- `ZioBlocksHtml` keeps attribute insertion order.
  A round trip through that adapter no longer sorts names.
- `parseXml` keeps an undeclared entity reference such as `&nbsp;` as text in element content and in attribute values.
  The JDK parser no longer continues after a fatal error, and the handler no longer matches that error text.
- `XmlDslSpec` checks that every `XmlElement` catalog name is a function on `Xml` and an export on `dsl`.
- README adapter dependencies name the artifacts and leave versions to `build.gradle`.
  The library coordinate `org.podval:org.podval.xml` stays.
  The Build section lists `./gradlew check`.
- Pushing a `v*` tag no longer starts Maven Central publication.
  `publish.yaml` (`workflow_dispatch` on `master`) is the publishing entry.
- Breaking: `set` and `:=` keep an empty attribute value.
  `remove` drops an attribute.
  A Boolean `:= false` still omits the attribute.
- Numeric and `Char` codec decode trims attribute values, matching element text.
  A String attribute keeps leading and trailing spaces.
- Boolean decode still accepts `true`/`yes`/`1` and `false`/`no`/`0`.
  Encode writes `true`/`false`.
- `XmlAst.parseBoolean` throws `XmlError`.
  `XmlCodec.decode` returns that failure as `Left`.
- `XmlError` extends `Exception`.
  Java callers of `loadCatalog` catch `XmlError`; `attemptCatalog` stays in `Either`.
- `XmlCodec.transformDecode` maps a derived codec after decode and before encode, keeping the element name, and passes the
  source element to the decode map.
- `Name`, `Term`, and `Alias` derive their codecs from the public `Schema.transform`.
  `Names` derives from `Schema.derived`.
- A field `@Modifier.config(XmlCodec.Element, name)` names a record or sequence child.
  One type can be several tags without a second codec.
- `XmlName` construction requires `localName` and a present prefix to be NCNames.
  `XmlDoctype` construction requires `name` to be a Name and `publicId` to be a PubidLiteral.
  A `systemId` may contain `"` or `'`; markup then uses the other delimiter.
  A `systemId` that contains both quotes is rejected.
  `XmlDeclaration` construction requires `version` `1.0` or `1.1` and an `encoding` that is an EncName.
  Invalid values throw `IllegalArgumentException`.
- The writer treats `xml:space="preserve"` like `preformat`: consecutive spaces, newlines, and tabs stay, and text is still entity-encoded.
  Descendants inherit that until `xml:space="default"`.
  Matching is the expanded name (`space` in the XML namespace); a bare `space` attribute does not preserve.
  `rawText` still wins over `xml:space="preserve"`, and dialect `preformat` still wins over `xml:space="default"`.
  A nested `xml:space="default"` island wraps at the caller's render width.
  Only the exact `xml:space="default"` value turns preservation off.
- `ZioBlocksHtml` binds prefixed element and attribute names from sibling `xmlns` declarations, and writes `xmlns*`
  for URIs that are not already declared, matching `ScalaTags`.
- `Stores.findByName` looks up a name-to-store index. The index rebuilds when `stores` changes.
  Duplicate names on one node throw `IllegalArgumentException`.
- `Names.combine` keeps first-seen `Language.Spec` order: specs from `one.names`, then specs from `other.names`.
- `XmlDoctype` construction rejects a `PUBLIC` id without a `systemId`.
  Markup no longer emits `<!DOCTYPE name PUBLIC "publicId">`.
- `XmlCodec.derived` fails at derivation time when a type is a `Map` or `DynamicValue`.
  The error names the type (`scala.collection.immutable.Map is not supported`).
  A record field prefixes that failure with the record and field name (`MapHolder.attrs: …`).
  A hand-written codec passed to `XmlCodec.derived(codec)` still overrides that type.
- SAX parse enables `FEATURE_SECURE_PROCESSING`, denies external DTD access, and sets JAXP entity limits
  (`jdk.xml.entityExpansionLimit` 2500, `jdk.xml.totalEntitySizeLimit` 100000, `jdk.xml.maxGeneralEntitySizeLimit` 100000,
  `jdk.xml.entityReplacementLimit` 100000).
  `load-external-dtd` is off, and a failure to set that feature is fatal on the JDK parser.
  A doctype with an internal subset, including empty `[]`, is rejected.
  PUBLIC and SYSTEM doctypes without a subset still parse.
- SAX `XmlBuilder` accumulates character chunks in a `StringBuilder` and freezes one text node, so a long text run
  delivered in many chunks is linear.
- SAX parse errors keep the parser message and `SAXParseException` cause, and include the resource name or system id plus
  line and column when known (`malformed.xml:3:8: …`).
- Record codec field decode errors are prefixed with the element qName, an identifier attribute when present (`id`,
  `xml:id`, `n`, or `ident`), and the field name.
- `XmlBuilder.endElement` on an empty frame stack throws `XmlError` (`XmlBuilder.endElement with no open element`) instead
  of `NoSuchElementException`.
- Codec encode of `xlink:` and `xi:` names fills those well-known URIs, so the writer emits `xmlns:xlink` and `xmlns:xi`.
  A prefixed element or attribute with no URI whose prefix is not bound in scope throws `XmlError` when written.
- A record `Include` field still gathers descendant `xi:include/@href`, and those includes are removed before child fields decode.
- A literal `+` in a store URL path segment stays `+`. `%2B` still decodes to `+`.
- Every `&` in text and attributes is written as `&amp;`.
  Character data writes `]]>` as `]]&gt;`.
  Attribute values write newline, tab, and carriage return as `&#10;`, `&#9;`, and `&#13;`.
  A comment that contains `--` or ends with `-`, and a processing instruction whose data contains `?>`, throw `XmlError` when written.
- Apply plugin id `org.podval.tools.scala` 2.5.0.
- Pin org.podval.tools.scala 2.5.0.

## [0.10.0] - 2026-12-14

- An Option schema that is not `None` followed by a one-field `Some` throws `XmlError` (`Option schema for <type> is not None followed by a one-field Some`).
- chore: dependency updates

## [0.9.1] - 2026-12-02

- Lithuanian, Polish, French, German, and Latin have a self-name: lietuvių, polski, français, Deutsch, latine.

## [0.9.0] - 2026-11-28

- `TermCatalog.heading`, `TermCatalog.pluralHeading`, and `Term.cardinal` throw `IllegalArgumentException` (`No language for term <id> (<spec>)`)
  when `Language.Spec.language` is missing, instead of `NoSuchElementException`.
  A missing plural category is unchanged (`Missing <category> for term <id>`).
  `Names.doFind` is unchanged.
- The README codec section is now one table plus the inlining exception.

## [0.8.0] - 2026-11-10
- `Names.doFind` on an empty list throws `IllegalArgumentException` naming the requested spec and the names present,
  instead of `NoSuchElementException("None.get")`.
- DSL functions `button`, `option`, `audio`, `picture`, and `noscript`.
  `button` is in `unStack`, so a one-element button does not take a text-node break when the line does not fit.
- README leads with the owned `Xml` tree.
  Adapter coordinates move to a later section.
- chore: podval-gradle 0.4.0;
- chore: Gradle 9.9.0

## [0.7.0] - 2026-10-21

- Breaking: `trait Selectors` and `Selectors.apply` are removed.
  The string overloads of `By` and `By.Numbered` take `selectorId: String` and `using TermCatalog`, and call
  `TermCatalog.selector`.
  `By(selector, stores)` is unchanged.
  `By("книга")` still throws.
  `By("book")` still resolves the id.
- `Language.sentenceCase` is the default method.
  Hebrew and Yiddish override it with identity.
  `pluralCategory` stays one match.
  `Locale.ROOT` stays.
- Breaking: `Selector.plural`, `pluralOrNames`, and nested `<plural>` are removed.
  `Selector` is an id plus `names`.
  `Selector(id)` is `Selector(id, Names(id))`.
  Axis catalogs are `<Terms>` / `<term id="...">` in `Terms.xml`, not `<Selector>` / `<selector>`.
  `By(id)` resolves that id.
  `By("книга")` throws.
  `forName` still matches names of selector terms.
  While the major version is 0, a break ships as a minor bump (0.7.0), not 1.0.0.
- `<name>` takes optional `plural`, `few`, `many`, and `two`.
  `one` is the `n` (or text).
  There is no `one` attribute.
  `hasName` matches `n` and text only.
  A grammatical attribute has to be on the first `<name>` of its language spec.
  Blank text in a present attribute is an error.
- `Term` and `TermCatalog` live in `org.podval.metadata`.
  Absent `selector` is false.
  Catalogs author `selector="yes"`.
  `getById` throws `Unknown term: <id>`.
  `forName` sees terms with `selector` set, so messages may share an `n` and axes may not.
  `word`, `heading`, `pluralWord`, `pluralHeading`, and `cardinal` return strings.
  `heading` and `pluralHeading` use `Language.sentenceCase`.
- `Language.sentenceCase` capitalizes the first character for languages that have case and leaves the rest untouched.
  Hebrew and Yiddish are unchanged.
- `Language.pluralCategory` picks `one`, `two`, `few`, `many`, or `other` for a count.
  Russian `21` is `one`.
  Polish `21` is `many`.
  French `0` is `one`.
  Hebrew `2` is `two`.
  Lithuanian's integer remainder is `many` (the stored attribute), not CLDR `other`.
  A missing form is reported when `cardinal` is called, not when the term is loaded.
- Breaking: `Xml2Html` is removed.
  Reserved-name rewriting for TEI and DocBook lives in site-publisher.
  `renameKeepingClass` stays on `Xml.Element`.
- Breaking: `XmlAst.toId` is removed.
- `Xml.Element.xmlId` is the non-empty `id`, otherwise the non-empty `xml:id`.
  `copyXmlId` still writes `id` from `xml:id` when `id` is empty.

## [0.6.0] - 2026-10-15
- Language catalog adds `sv` (svenska) and `yi` (ייִדיש).
- Hebrew names in the language catalog are unpointed.
  French is `צרפתית` and German is `גרמנית`.
- Hebrew `numberToString` accepts 400–999 and a thousands remainder of 400 or more.
  Values that already succeeded are unchanged, including `טו`, `טז`, `תקנה`, `תתקצט`, and `ו׳`.
  The argument must satisfy `0 <= n < 10000`.
- A codec attribute matches by Clark identity (`XmlName.sameAs`).
  Qualified-name equality is used only when the field name contains `:`.
  An unprefixed `id` does not consume `xml:id`.
- `Stores.attempt` on a bad percent-escape returns `Left(ResolveError.BadEncoding)` instead of throwing.
- CDATA containing `]]>` is written by replacing that sequence with `]]]]><![CDATA[>`, so `]]]>` round-trips.
- `parseHtml` of a second top-level element is `Left(XmlError)` instead of keeping the last element.

## [0.5.0] - 2026-10-07
- `ScalaTags` adapts Li Haoyi's ScalaTags (`scalatags.Text`).
  `import ScalaTags.given`.
  Comments, processing instructions, and CDATA are not represented; CDATA becomes text.
  `raw` is dropped.
  A prefix URI is kept with an `xmlns` attribute.
  The dependency is `compileOnly`.
- cleanup;
- chore: dependency updates;

## [0.4.0] - 2026-09-23
- Breaking: `XmlName.matches` and `isNamed` treat a pattern that contains `:` as a qualified name.
  A pattern with no colon matches the local name, so `tei:p` matches `p`, and an unprefixed `p` does not match `tei:p`.
- A codec record's tag defaults to its class name with a trailing `Dto` removed and the first character lower-cased.
  Two leading capitals are left as written.
  `@Modifier.config(XmlCodec.Element, …)` on the class still overrides that default.
  `XmlCodec.derived(element = …)` still wins over the annotation.
- `@Modifier.transient` fields are not read or written.
  Decode uses the default.
  `@Modifier.encodeTransient` fields are read and omitted on encode.
  An unknown `@Modifier.config` key fails derivation.
- Breaking: `requireName`, `requireNoOther`, `requireAttr`, and `positiveInt` are removed from `Xml.Element`.
- Breaking: `XmlParser`, `XmlWriter`, and `XmlBuilder` take `Xml` only.
  A foreign tree is `element.to[TO]`, and `to[Xml.Element]` the other way.
  `XmlWriterConfig.render` no longer accepts another AST.
- Construction DSL functions cover every `XmlElement`, named by local name.
  `import org.podval.xml.dsl.{*, given}` exports them.
  `object` and `var` are backtick names.
- A type with one XML tag names it on the class with `@Modifier.config(XmlCodec.Element, "chapter")`.
  A parent `XmlCodec.derived` inlines that tag.
  `XmlCodec.derived(element = …)` still names one derivation and wins over the class annotation.
  Pass a child codec when inlining would drop it: a tagged derivation, or a hand-written codec.
- `XmlParser.parse`, `parseXml`, `parseXmlDocument`, `parseHtml`, and `parseResource` return `Xml.Element` with no
  given.
- `XmlWriterConfig.render` of an `Xml.Element` or `XmlDocument[Xml.Element]` needs no given.
- `rewrite` accepts `Emit`, which inserts nodes and does not walk them.
  `Keep` and `Replace` are still walked.
- `Xml.Element.elements` collects elements that match a predicate.
  `gather` still extracts a value.
- `XmlCodec.derived(element = "chapter")` sets that type's tag.
  Codecs passed to `XmlCodec.derived(Child.codec)` apply to that derivation only.
- `Schema[Xml.Element]` fails.
  `XmlCodec` carries the tree.
- `flatMapNodes` and `convertElements` build the result with a list builder.
- Breaking: `XmlCodec` decode and encode take `Xml.Element`.
  Convert a foreign tree with `to[Xml.Element]` before decode, and the encode result with `to[TO]`.
- Breaking: walk, attribute, and CSS operations exist only on `Xml.Element`.
  Rebuild (`withName` / `withAttribute`) and `to[TO]` stay on `XmlAst`.
- `childElements` lists the element children.
  `flatMapNodes` and `convertElements` extend `Seq[XmlNode]` and need no `XmlAst` given.
- Walk, attribute, and CSS operations on `Xml.Element` are members.
  `import Xml.given` is for `to[Xml.Element]` from another tree.
- Breaking: `elementById` is `getById` and returns `Option`.
  A missing id is `None`.
- `childNamed` is the first `childrenNamed` match.
- Breaking: removed `intAttr`, `intOpt`, `positiveIntOpt`, and `booleanOpt`.
- `Seq[Name]` binds repeated `<name>` elements without `@Modifier.config(XmlCodec.Element, "name")`.
  Derivation registers `Name.codec` before it snapshots type overrides.
- Breaking: `Xml2Html.is`, `get`, and `convert` take `Xml.Element`.
- The writer suppresses a namespace declaration when that prefix is already bound to the same URI.
  It does not invent `xmlns=""` for a name that has no URI.
  An author-written `xmlns=""` is kept and clears the default for descendants.
- `XmlWriterConfig.selfCloseEmpty` (default false) writes every empty element as `<e/>`.
  `selfClose` still names the empty elements that self-close when the flag is off.
- Breaking: `XmlWriterConfig.plus` is removed.
- Breaking: an unannotated primitive codec field, and an `Option` of a primitive, is an attribute named after the field.
  Sequences stay repeated child elements.
  `@Modifier.config(XmlCodec.Element, …)` still forces a child.
  A missing required primitive reports `Missing required attribute`.
- The construction DSL rebinds names with `XmlName.parseDeclared` after xmlns mods.
  `xmlns := uri` is the default namespace.
  `xmlns(prefix) := uri` declares a prefix, and a prefixed attribute picks it up regardless of mod order.
- Structural reads and child replacement are members on `XmlNode` and `XmlNode.Element`, so they need no `given`.
  `Xml`'s extension overrides for those operations delegate to the members.
- `rewrite` keeps one element or replaces it with a node list; `stopAtCode` still defaults to `true`.
- HTML local names in the construction DSL and `HtmlXmlWriterConfig` come from `XmlElement` and `XmlAttribute`.
  The sets passed to the writer are still those same local-name strings.
- `XmlMisc` is the prolog and epilogue slice of `XmlNode`.
  `Comment` and `ProcessingInstruction` live on `XmlNode` and carry `markup`.
- Breaking: the owned tree is `object Xml` (`XmlNode`: element, text, CDATA, comment, processing instruction).
  It is not a package given.
  Import `Xml.given`.
  Identity fields, catalogs, and `import org.podval.xml.dsl.given` use `Xml.Element`.
- The construction DSL is mixed into `Xml` only.
  `ScalaXml`, `ZioBlocksXml`, and `ZioBlocksHtml` are parse/convert/write adapters.
  Reach them with `element.to[TO]`.
- `zio-blocks-schema-xml` is `compileOnly`, same as `zio-blocks-html` and `scala-xml`.
- Breaking: `Html` is `ZioBlocksHtml`.
  Import `ZioBlocksHtml.given`.
  Convert with `element.to[ZioBlocksHtml.Element]`.

## [0.3.0] - 2026-09-20
- Construction DSL on `XmlAst`: tag functions, `:=` / `+=`, `ToXmlMod` flattening, `.when`, `inlineJs` / `externalJs`.
  Inspired by ZIO Blocks HTML.
- `import org.podval.xml.dsl.{*, given}` re-exports Xml-backed tags, keys, and `ToXmlMod` / `Conversion` givens.
- Drop `Html.toHtml`; convert with `element.to[Html.Element]` (`import Html.given`).
- Drop `HtmlXmlWriterConfig.render(Html.Element)` overloads.
  `render` is the inherited generic (`XmlWriterConfig.render[E: XmlAst]`); HTML trees need `import Html.given`.

## [0.2.0] - 2026-09-19
- `XmlWriterConfig.rawText`: HTML raw-text elements keep newlines, skip `encodeXmlSpecials`, and break `</` via
  `XmlEncode.protectHtmlRawText`.
- `HtmlXmlWriterConfig` opts in `script` and `style` (`XmlElement.Script` / `Style`).
- `fromElement` dispatches `rawText` then `preformat` (including the root); `fromNode` always calls `fromElement`.
- Adjacent text in those walks concatenates; CDATA in a `rawText` element is ordinary text.
- XML / `Plain` still encodes `<script>` bodies.

## [0.1.1] - 2026-09-10
- README: TagSoup extra dependency for `parseHtml`; `Selector.plural` / `pluralOrNames`; `Names` has `XmlCodec` only (no
  `Schema` given); `transform` / `gather` default `stopAtCode = true`.
- README: drop leftover Markdown `#` on AsciiDoc headings.

## [0.1.0] - 2026-09-10
- `XmlCodec` record encode/decode shares seq and text helpers.
- `Language.Latin` (`la`).
- `zio-blocks-html`, `scala-xml`, and `tagsoup` are `compileOnly` (not on the published POM); consumers that use `Html`
  / `ScalaXml` add those libraries; `parseHtml` needs TagSoup.
- `XmlCodec.xmlElementSchema` is a given on `XmlCodec`; `import XmlCodec.given` is enough when deriving identity fields.
  Package given `xmlElementSchema` remains.
- `Numbered` has `companion`, `+` / `-` / `next` / `prev`, and `-(that)` distance.
- Parse/decode I/O is `Either[XmlError, _]`; `XmlError` wraps causes.
  `attemptCatalog` / `attemptResources`; `loadCatalog` / `loadResources` still throw.
- README: one artifact, not split into modules.
  `checkReadmeVersion` keeps Maven coordinates equal to `project.version`.
- `XmlCodec.derived[A, K](tagField, tag)` is used for nested `A` without `.instance(TypeId.of[A], …)`.
- `XmlParser.loadCatalog(from, name, codec, wrapperName)`; `loadResources(from, codec, names*)` for one document per
  file.
- `Name`, `Language`, and `Language.Spec` have `Schema` givens.
  Catalog DTOs use `Seq[Name]` (`Name.Data` is private).
- `XmlCodec.IgnoreUnknown` skips leftover attributes/elements/text.
  `XmlCodec.Include` on `Seq[String]` gathers `xi:include/@href`.
  Identity fields (`Xml.Element`) use the Scala field name as the child tag.
- `element.toHtml` (`import Html.toHtml`).
  `HtmlXmlWriterConfig.render` takes `Html.Element` without `Html.given`.
- `By.Numbered(name, min, max, name2number, number2names)` with catalog summon.
- `object Selectors extends Selectors` loads `Selector.xml` / `<Selector>` by default.
- Breaking: `By.Numbered` constructor params are `name2number` / `number2names` (were `fromName` / `toNames`).
- Breaking: `Selector` is data; catalogs are `Selectors` (`forName` / `loadCatalog`).
  Drop library `Selector.xml`.
  `By(name)` / `By.Numbered(name, …)` need `given Selectors`; unknown name fails.
  `By(selector, stores)` does not.
- `Stores.asStores` / `axes` / `storeAliases`; `Alias(names, Path)` uses `structureNames`.
- `Stores.attempt` / `resolveOption`; `resolve` throws `ResolveError` (`NotFound`, `Ambiguous`, `Leftover`, `Cycle`).
- `NumberedStores.findByName` also matches `number2names`; `By.Numbered(..., name2number, number2names)`.
- `NumberedStore.compare` never returns 0 for different parents.
- Breaking: `Selector.title: Option[String]` is `plural: Option[Names]` (`pluralOrNames`); catalog `<plural>` (was
  `title` attribute).
- Selector `lesson`.
- `resolve` may omit a `By` hop when the name uniquely matches a child of one axis; `Path.toUrl` still includes the hop.
  Several matching axes fail.
- Breaking: `By.Numbered(selector, min, max)(create)`; drop `By.numbered`.
  `NumberedStores.length` is abstract (`maxNumber` is derived).
- Breaking: `Path.parent` is the parent store (`init.last`).
  `lastAs[T]` throws `ClassCastException`; `lastOption[T]`.
  `getPaths` defaults `stop` to never.
- `NumberedStore.compare` orders by parent identity, then number.
- `Path.tail` / `init`.
- Breaking: `Numbered.equals` / `hashCode` are overridable; `NumberedStore` includes `oneOf`.
- Breaking: `Alias.to` is `Seq[String]`; `"/"` is illegal; aliases resolve from the resolve root; cycles fail.
  `getPaths` skips aliases.
  `Path.toUrl` encodes segments (`%20`).
- Breaking: `getPaths` omits the starting node and drops the `path` prefix parameter; `Path.toUrl` of a result resolves
  from the node you called.
- `Stores.indexOf` / `next` / `prev` / `distance`; `NumberedStores` caches children, `get(number)`, `indexOf` by parent
  and number.
- Breaking: `Path` is a class (`stores`, English `structureNames` / `toUrl`), not `Seq[Store]`.
- Breaking: drop `Terminal`; `Alias` is a `Store`.
- `By(selector, stores)` and `By.Numbered`.
- Breaking: `Named` is `HasNames` (`HasName` stays the default-name key).
- Breaking: drop `HasName.findByNames` (use `find`).
- Breaking: drop `Names.checkDisjoint`, `Names.isDisjoint`, `Names.isEmpty`, `Language.Spec.languageName`, and Hebrew
  `MAQAF` / `PASEQ` / `SOF_PASUQ`.
- `HasName.bind` / `mapByName` reject duplicate keys and extra metadata keys.
- `Numbered.equals` / `hashCode` require the same non-anonymous class, not just the same number.
- `XmlWriter` tokenizes mixed text instead of allocating AST text nodes; `chunkify` splits on whitespace and glues when
  the next element is `cling` or `unStack`.
  Preformat attributes are space-separated; empty preformat uses `selfClose`.
  Hidden newline is NUL.
  Attribute name and value stay one token.
  HTML `cling` is implied by `unStack`.
- Breaking: `XmlParser` is string + classpath.
  Drop File/URL `parseXml` / `parseHtml` / `parseXmlDocument`, `parseResource(String)`, `parseResourceDocument`, and
  `parseCatalog`.
  Catalogs are `loadCatalog`.
- `XmlDocument` keeps the XML declaration, doctype, and prolog/epilogue comments and PIs.
  `parseXml` still returns the root element; `parseXmlDocument` returns the document.
  `XmlWriter` emits a canonical `<?xml version="1.0" encoding="UTF-8"?>` for documents.
  `XmlDeclaration` / `XmlDoctype` / `XmlMisc` own their markup; `XmlDocument.prefix` / `suffix` join the envelope.
- Breaking: drop `XmlAst` element `qName` / `localName` / `getPrefix` / `getNamespace`.
  Compare with `isNamed` / `isElement`; read components from `getName`.
  Writer/error text uses `getName.qName`.
- `XmlName.is(XmlElement)` is local+prefix (today's `isElement`).
  `XmlName.is(XmlAttribute)` / `sameAs(XmlAttribute)` are Clark identity.
  `matchesAny` / `localNameIn` / `isInclude`.
  Catalog `XmlElement.matches` / `XmlAttribute.matches`.
- `set(XmlAttribute)` uses the expanded name (no stringify through `qName`).
  `get(String)` still matches attribute qName (`id` ≠ `xml:id`).
- Breaking: `XmlName` (was `XmlExpandedName`).
- Breaking: `XmlAst` `getName` / `getAttributes` / `setAttributes` / `withAttributes` take `XmlName` (were
  `getExpandedName` / `getExpandedAttributes` / `setExpandedAttributes` / `withExpandedAttributes`).
  Drop the string-list `getAttributes` / `setAttributes` / `withAttributes`.
  QName pairs are `XmlName.asPairs`.
  `parseDeclared` binds xmlns from expanded attributes.
- Breaking: `XmlAttribute.qName` / `XmlElement.qName` / `XmlAst` element `qName` (were `name` / `getName`);
  `XmlName.qName` (was `qualifiedName`); `parseQName` (was `parseQualified`).
- Breaking: `XmlName(localName, namespace: Option[XmlNamespace])`.
  Prefix and URI are `prefix` / `uri`.
  Prefix without a URI is `XmlNamespace.of`.
- Breaking: `XmlAttribute` and `XmlElement` hold `XmlName` (string auxiliary constructor remains).
  `get(XmlAttribute)` matches with `sameAs`.
  `isElement`/`isA` match local name and prefix (a default-namespace DocBook `a` is still `isA`).
  `xml:id` / `xml:base` / `xmlns*` are the xml/xmlns URIs.
- `XmlName` owns xmlns/xml tests, conversion to/from ZIO Blocks `XmlName`, and writer xmlns fill-in from URIs.
  `withAttribute` matches URI+local.
  Codec encode/decode uses expanded names.
  `isInclude` requires the XInclude namespace or `xi` prefix.
- Breaking: `XmlAttribute` / `XmlElement` constructor field is `name` (was `expanded`).
- `HtmlXmlWriterConfig.break` includes `br` (hard newline after the tag when a right-side break is allowed).
- `Xml2Html.elementName` / `attributeName` / `is` / `get` are the post-`convert` names (`Head` → `tei-head`, `Lang` →
  `tei-lang`).
  `get` prefers the prefixed attribute so HTML `class` from `renameKeepingClass` does not hide the original.
  `convert` rewrites expanded names in place (`setAttributes`).
- `XmlElement` adds `Html`, `P`, `Head`, `Body`, `Title`, `Div`, `Span`, `Ul`, `Ol`, `Li`, `Img`, `Pre`, `Table`, `Tr`,
  `Td`, `Th`, `Dl`, `Dt`, `Dd`, `Blockquote`, `Figure`, `Figcaption`, `Br`, `Em`.
  `localName` is on the catalog object.
  `HtmlTagSoup` strips `Html`/`Body` wrappers by catalog local name.
- `XmlAttribute` adds `Lang`, `XmlLang`, `Src`, `Type`, `Title`, `Alt`, `Target`, `Rel`, `Role`, `Frame`.
  `localName` is on the catalog object.
- Breaking: drop `Xml2Html.renameElement`.
  Stamp-old-name-as-class is `XmlAst` `renameKeepingClass` (plain `rename` does not add a class).
- `XmlAttribute(name, XmlNamespace)` auxiliary constructor; `xml:*` and default `xmlns` use it.
  Prefixed `xmlns` stays `Xmlns(prefix)` (apply: `extends` cannot call apply).
- Breaking: `given Html` and `given ScalaXml` are no longer in `org.podval.xml`.
  `given Xml` stays the default.
  Import `Html.given` / `ScalaXml.given`.
  `Html` / `ScalaXml` objects stay in `org.podval.xml`.
- Breaking: identity codec fields are `XmlTree` (alias of `Xml.Element`).
  Package given `xmlElementSchema` is in scope in `org.podval.xml`; other packages `import org.podval.xml.given`.
  Drop `import XmlCodec.xmlElementSchema`.
- Breaking: drop XInclude expansion (`XmlXInclude`, `xinclude` flags).
  `xi:include` stays in the tree.
  Codec leftover checks no longer ignore `xml:base`.
  Xerces still mishandles nested `xml:base` ([XERCESJ-1102](https://issues.apache.org/jira/browse/XERCESJ-1102)).
- Breaking: drop `XmlNode` and `XmlExtras`.
  Leftover parent content is always an error.
  Identity fields are canonical `XmlTree` (same-AST decode keeps the node; other ASTs convert).
- `XmlAst` node `fold` dispatches element/text/cdata/comment/PI/unknown.
  `converted`/`toNodes` and `XmlWriter.fromNode`/`preformat` use it.
- `XmlWriter.chunkify` walks `Nil` / `node :: tail`.
- Breaking: CSS class token is `CssClass`.
  `object HtmlClass` is only the HTML `class` attribute.
- `XmlBuilder` stacks open elements with a child buffer and builds each element once on `endElement`.
  Adjacent text merges in the buffer.
  `result` requires a document element.
- `XmlAst` is a mixin of core, walk, and HTML `class` helpers (public type unchanged).
  Record codec, field layout, and register load/store live in `XmlCodecRecord`.
- `Xml2Html`, `XmlWriterConfig` name sets, and `transform`/`gather` `stopAtCode` match local names (default `true`; pass
  `false` to walk into `<code>`).
  `xml:lang` / `xml:id` are not rewritten.
- `parseHtml` drops the XHTML namespace; `parseXml` keeps it.
  `parseXml` still keeps undeclared entities (`&nbsp;`).
- Breaking: drop `XmlUtil` and `XmlDecode`.
  Tree/codec helpers are `XmlAst` extensions; `XmlAst.toId`; `Xml2Html.renameElement`.
- Writer always encodes `&` and `<` in text and `&`, `<`, `"` in attributes.
  Ampersands that already start an entity (`&nbsp;`, `&lt;`, `&#x…;`) are left alone.
  Drop `XmlWriterConfig.encodeXmlSpecials`.
  HTML CDATA becomes ordinary text (encoded on write).
- Drop unused `FromUrl`.
- `XmlParser` / `XmlBuilder` are abstract over `XmlAst` (same as `XmlWriter` / `XmlCodec`).
  Catalog helpers still pin ZIO Blocks XML.
- Drop unused `XmlDialect`.
  Write-time dialect lives on `XmlWriterConfig`; document headers live on `XmlDocument` / `XmlDoctype`.
- `XmlNamespace` is a case class (`uri`, optional canonical `prefix`); well-known prefixes (`xml`, `xmlns`, `xi`,
  `xlink`) live on the instances.
  XHTML has no prefix.
- Drop `XmlParserStAX`.
  Parse is SAX only (`XmlParser`); `XmlParserSax` is package-private.
- `XmlAst` can represent comments and processing instructions; HTML drops them.
  `element.to[TO]` copies them when both sides have them.
  `XmlWriter` emits `<!-- -->` and `<?target data?>`.
- Replace `Ast2Ast` with `element.to[TO]` (`converted` on the source `XmlAst`); drop `XmlUtil.xml2html`.

## [0.0.2] - 2026-09-03
- Drop duplicate `day` selector in `Selector.xml`.
- `zio-blocks-html` and `scala-xml` are `compileOnlyApi`; `tagsoup` is `compileOnly` (were `api` / `implementation`).

## [0.0.1] - 2026-09-02
- Initial release, extracted from [site-publisher](https://github.com/dubinsky/site-publisher).
- `XmlCodec`: Schema-derived document binder over any `XmlAst` (unwrapped sequences, leaf-record attributes, `XmlNode`
  identity, leftover `XmlExtras`).
- `XmlParser` loads from URL, file, and classpath; XInclude is off by default; `xinclude = true` expands includes and
  sets `xml:base` relative to the initial document.
- `XmlCodec.decodeCatalog` / `XmlParser.parseCatalog` load a named wrapper and decode each child.
- `parseCatalog` can expand XInclude.
- comments, PIs, and text outside the document element (catalog files with a prologue comment) are ignored.
- `XmlDecode` holds the hand-codec helpers.
- `org.podval.store` and `org.podval.metadata` (from OpenTorah `core`); store walks and `HasName.bind` are synchronous.
