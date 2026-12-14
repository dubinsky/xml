package org.podval.metadata

import org.podval.xml.{Xml, XmlCodec, XmlError}
import zio.blocks.schema.{Modifier, Schema}
import zio.blocks.typeid.TypeId

final case class Name(
  name: String,
  languageSpec: Language.Spec,
  plural: Option[String] = None,
  few: Option[String] = None,
  many: Option[String] = None,
  two: Option[String] = None
) derives CanEqual:
  def satisfies(spec: Language.Spec): Boolean =
    def satisfies[T](f: Language.Spec => Option[T])(using CanEqual[T, T]): Boolean = f(spec).isEmpty || (f(languageSpec) == f(spec))
    satisfies(_.language) && satisfies(_.isTransliterated) && satisfies(_.flavour)

  def form(category: PluralCategory): Option[String] = category match
    case PluralCategory.One => Some(name)
    case PluralCategory.Two => two
    case PluralCategory.Few => few
    case PluralCategory.Many => many
    case PluralCategory.Other => plural

object Name:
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
    val codec: XmlCodec[Data] = XmlCodec.derived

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

  val codec: XmlCodec[Name] = new XmlCodec[Name]:
    override def elementName: String = "name"
    override def isRecordLike: Boolean = true

    override def unsafeDecode(element: Xml.Element): Name =
      fromData(Data.codec.unsafeDecode(element))

    override def encodeNamed(elName: String, value: Name): Xml.Element =
      Data.codec.encodeNamed(elName, toData(value))
