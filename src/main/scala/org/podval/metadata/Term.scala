package org.podval.metadata

import org.podval.xml.XmlCodec
import zio.blocks.schema.Schema
import zio.blocks.typeid.TypeId

/** Catalog term: an `id`, child `<name>` elements, and optional `selector`.
  *
  * Absent `selector` is false. Catalogs may author `selector="yes"`. Decode
  * accepts that spelling; encode writes `selector="true"`. Ids keep dots and
  * spaces (`nav.menu`, `day of the week`). The constructor and `copy` trim
  * the ends. They are not slugified. A term with no `<name>` is an error.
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
final case class Term private (
  id: String,
  override val names: Names,
  /** Axis flag. Not `org.podval.store.Selector`. Lookup is `import org.podval.store.selector` (the extension in `Selector.scala`). */
  selector: Boolean = false
) extends HasNames derives CanEqual:
  require(id.trim.nonEmpty, "Blank 'id'")
  require(id == id.trim, s"Term id is not trimmed: '$id'")
  require(names.names.nonEmpty, "No names")
  Term.checkGrammatical(id, names.names)
  requireSelectorEnglish()

  def copy(
    id: String = this.id,
    names: Names = this.names,
    selector: Boolean = this.selector
  ): Term = Term(id, names, selector)

  def plural(spec: Language.Spec): Option[String] = names.doFind(spec).plural

  /** Plural form for `n`. A spec with no language throws
    * `IllegalArgumentException` naming the term id
    * (`No language for term <id> (<spec>)`). A missing form throws when
    * `cardinal` is called; it is not checked at load.
    */
  def cardinal(n: Int, spec: Language.Spec): String =
    val category: PluralCategory = TermCatalog.requireLanguage(id, spec).pluralCategory(n)
    names.doFind(spec).form(category).getOrElse:
      throw IllegalArgumentException(s"Missing $category for term $id ($spec)")

  def requireSelectorEnglish(): Unit = if selector then
    val english: Name = names.find(Language.English.toSpec).getOrElse:
      throw IllegalArgumentException(s"Selector $id has no English name")
    require(english.name == id, s"Selector $id: first English name is '${english.name}'")

object Term:
  def apply(id: String, names: Names, selector: Boolean = false): Term =
    new Term(id.trim, names, selector)

  private final case class Data(
    id: String,
    selector: Option[Boolean] = None,
    names: Seq[Name] = Seq.empty
  ) derives CanEqual

  private object Data:
    given schema: Schema[Data] = Schema.derived

  private def fromData(data: Data): Term =
    Term(data.id.trim, Names(data.names), data.selector.getOrElse(false))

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
        require(
          present.isEmpty,
          s"Term $id: ${present.mkString(", ")} is not on the first name of ${name.languageSpec}"
        )
        seen
