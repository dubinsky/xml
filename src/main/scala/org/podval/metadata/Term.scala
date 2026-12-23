package org.podval.metadata

import org.podval.xml.{XmlCodec, XmlError}
import zio.blocks.schema.Schema
import zio.blocks.typeid.TypeId

/** Catalog term: an `id`, child `<name>` elements, and optional `selector`.
  *
  * Absent `selector` is false. Catalogs may author `selector="yes"`. Decode
  * accepts that spelling; encode writes `selector="true"`. Ids keep dots and
  * spaces (`nav.menu`, `day of the week`). Ends are trimmed. They are not
  * slugified. A term with no `<name>` is an error.
  *
  * `plural`, `few`, `many`, and `two` are attributes of `<name>`, in lexicon
  * case. `one` is the name itself. There is no `one` attribute. `hasName` /
  * `forName` match `n` and text only. A grammatical attribute sits on the
  * first `<name>` of that language spec. A later synonym of the same spec may
  * omit it, and may not set it. Blank text in a present attribute is an error.
  *
  * The first English name of a selector term equals its id. That check is
  * `requireSelectorEnglish` on decode and in the [[TermCatalog]] constructor.
  */
final case class Term(
  id: String,
  override val names: Names,
  /** Axis flag. Not `org.podval.store.Selector`. Lookup is `import org.podval.store.selector` (the extension in `By.scala`). */
  selector: Boolean = false
) extends HasNames derives CanEqual:
  def plural(spec: Language.Spec): Option[String] = names.doFind(spec).plural

  /** Plural form for `n`. A spec with no language throws
    * `IllegalArgumentException` naming the term id
    * (`No language for term <id> (<spec>)`). A missing form throws when
    * `cardinal` is called; it is not checked at load.
    */
  def cardinal(n: Int, spec: Language.Spec): String =
    val category: PluralCategory = spec.language.getOrElse(
      throw IllegalArgumentException(s"No language for term $id ($spec)")
    ).pluralCategory(n)
    names.doFind(spec).form(category).getOrElse:
      throw IllegalArgumentException(s"Missing $category for term $id ($spec)")

  def requireSelectorEnglish(): Unit = if selector then
    val english: Name = names.find(Language.English.toSpec).getOrElse:
      throw IllegalArgumentException(s"Selector $id has no English name")
    require(english.name == id, s"Selector $id: first English name is '${english.name}'")

object Term:
  private final case class Data(
    id: String,
    selector: Option[Boolean] = None,
    names: Seq[Name] = Seq.empty
  ) derives CanEqual

  private object Data:
    given schema: Schema[Data] = Schema.derived

  private def fromData(data: Data): Term =
    val id: String = data.id.trim
    if id.isEmpty then throw XmlError("Blank 'id'")
    if data.names.isEmpty then throw XmlError("No names")
    checkGrammatical(id, data.names)
    val term: Term = Term(id, Names(data.names), data.selector.getOrElse(false))
    term.requireSelectorEnglish()
    term

  private def toData(value: Term): Data = Data(
    id = value.id,
    selector = if value.selector then Some(true) else None,
    names = value.names.names
  )

  given schema: Schema[Term] = Data.schema.transform(fromData, toData)(using TypeId.of[Term])

  val codec: XmlCodec[Term] = XmlCodec.derived

  private def checkGrammatical(id: String, names: Seq[Name]): Unit =
    val _: Set[Language.Spec] = names.foldLeft(Set.empty[Language.Spec]): (seen, name) =>
      if !seen.contains(name.languageSpec) then seen + name.languageSpec else
        val present: Seq[String] = Seq(
          Option.when(name.plural.isDefined)("plural"),
          Option.when(name.few.isDefined)("few"),
          Option.when(name.many.isDefined)("many"),
          Option.when(name.two.isDefined)("two")
        ).flatten
        if present.nonEmpty then throw XmlError(
          s"Term $id: ${present.mkString(", ")} is not on the first name of ${name.languageSpec}"
        )
        seen
