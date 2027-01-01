package org.podval.metadata

import org.podval.xml.{XmlCodec, XmlError}
import zio.blocks.schema.{Modifier, Schema}
import zio.blocks.typeid.TypeId

/** One catalog name. `<name>` takes `n` or text, not both.
  * Construction, `copy`, and decode trim `name`, `flavour`, and the grammatical
  * attributes `plural`, `few`, `many`, and `two`. A flavour that is blank after
  * trim is absent. `satisfies` trims a lookup flavour the same way, and a blank
  * lookup flavour is absent.
  * An empty `name` is a valid catalog placeholder; whitespace-only `name` trims to
  * empty. Text still requires a non-empty trimmed value.
  * A blank grammatical attribute is an error after trim.
  * `plural`, `few`, `many`, and `two` are attributes of `<name>`.
  */
final case class Name private (
  name: String,
  languageSpec: Language.Spec,
  plural: Option[String] = None,
  few: Option[String] = None,
  many: Option[String] = None,
  two: Option[String] = None
) derives CanEqual:
  require(name == name.trim, s"Name is not trimmed: '$name'")
  languageSpec.flavour.foreach: v =>
    require(v == v.trim && v.nonEmpty, s"Flavour is not trimmed: '$v'")
  plural.foreach(v => require(v == v.trim && v.nonEmpty, "Blank 'plural'"))
  few.foreach(v => require(v == v.trim && v.nonEmpty, "Blank 'few'"))
  many.foreach(v => require(v == v.trim && v.nonEmpty, "Blank 'many'"))
  two.foreach(v => require(v == v.trim && v.nonEmpty, "Blank 'two'"))

  def copy(
    name: String = this.name,
    languageSpec: Language.Spec = this.languageSpec,
    plural: Option[String] = this.plural,
    few: Option[String] = this.few,
    many: Option[String] = this.many,
    two: Option[String] = this.two
  ): Name = Name(name, languageSpec, plural, few, many, two)

  def satisfies(spec: Language.Spec): Boolean =
    def satisfies[T](f: Language.Spec => Option[T])(using CanEqual[T, T]): Boolean = f(spec).isEmpty || (f(languageSpec) == f(spec))
    def flavourOf(value: Language.Spec): Option[String] =
      value.flavour.map(_.trim).filter(_.nonEmpty)
    satisfies(_.language) && satisfies(_.isTransliterated) &&
      (flavourOf(spec).isEmpty || flavourOf(languageSpec) == flavourOf(spec))

  def form(category: PluralCategory): Option[String] = category match
    case PluralCategory.One => Some(name)
    case PluralCategory.Two => two
    case PluralCategory.Few => few
    case PluralCategory.Many => many
    case PluralCategory.Other => plural

object Name:
  def apply(
    name: String,
    languageSpec: Language.Spec,
    plural: Option[String] = None,
    few: Option[String] = None,
    many: Option[String] = None,
    two: Option[String] = None
  ): Name = new Name(
    name.trim,
    languageSpec.copy(flavour = languageSpec.flavour.map(_.trim).filter(_.nonEmpty)),
    plural.map(_.trim),
    few.map(_.trim),
    many.map(_.trim),
    two.map(_.trim)
  )

  /** XML shape of `<name>` (`n` xor text, spec as attributes). Domain `Name`
    * is not this record: a derived `Language.Spec` would nest. */
  private final case class Data(
    n: Option[String] = None,
    @Modifier.config(XmlCodec.Text, "") text: Option[String] = None,
    lang: Option[String] = None,
    transliterated: Option[Boolean] = None,
    flavour: Option[String] = None,
    plural: Option[String] = None,
    few: Option[String] = None,
    many: Option[String] = None,
    two: Option[String] = None
  ) derives CanEqual

  private object Data:
    given schema: Schema[Data] = Schema.derived

  private def fromData(data: Data): Name =
    val fromN: Option[String] = data.n.map(_.trim)
    val fromText: Option[String] = data.text.map(_.trim).filter(_.nonEmpty)
    val name: String = (fromN, fromText) match
      case (Some(n), None) => n
      case (None, Some(text)) => text
      case (None, None) => throw XmlError("Both 'n' attribute and text are absent.")
      case (Some(_), Some(_)) => throw XmlError("Both 'n' attribute and text are present.")
    Name(
      name = name,
      languageSpec = Language.Spec(
        language = data.lang.map(Language.getForDefaultName),
        isTransliterated = data.transliterated,
        flavour = data.flavour
      ),
      plural = grammatical(data.plural, "plural"),
      few = grammatical(data.few, "few"),
      many = grammatical(data.many, "many"),
      two = grammatical(data.two, "two")
    )

  private def grammatical(value: Option[String], what: String): Option[String] =
    value.map: raw =>
      val trimmed: String = raw.trim
      if trimmed.isEmpty then throw XmlError(s"Blank '$what'")
      trimmed

  private def toData(value: Name): Data = Data(
    n = Some(value.name),
    text = None,
    lang = value.languageSpec.language.map(_.name),
    transliterated = value.languageSpec.isTransliterated,
    flavour = value.languageSpec.flavour,
    plural = value.plural,
    few = value.few,
    many = value.many,
    two = value.two
  )

  given schema: Schema[Name] = Data.schema.transform(fromData, toData)(using TypeId.of[Name])

  val codec: XmlCodec[Name] = XmlCodec.derived
