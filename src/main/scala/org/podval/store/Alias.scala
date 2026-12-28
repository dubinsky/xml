package org.podval.store

import org.podval.metadata.{Name, Names}
import org.podval.xml.XmlCodec
import zio.blocks.schema.Schema
import zio.blocks.typeid.TypeId

final case class Alias(override val names: Names, to: Seq[String]) extends Store derives CanEqual:
  require(to.nonEmpty, "Alias target must not be empty (\"/\" is not legal)")

object Alias:
  def apply(names: Names, to: String): Alias =
    val segments: Seq[String] =
      try Stores.splitAndDecodeUrl(to)
      catch case _: IllegalArgumentException => throw ResolveError.BadEncoding(to)
    new Alias(names, segments)

  def apply(names: Names, to: Path): Alias = new Alias(names, to.structureNames)

  private final case class Data(
    n: Option[String] = None,
    names: Seq[Name] = Seq.empty,
    to: String
  ) derives CanEqual

  private object Data:
    given schema: Schema[Data] = Schema.derived

  private def fromData(data: Data): Alias =
    Alias(Names.fromDefaultName(data.n, data.names), data.to)

  private def toData(value: Alias): Data =
    val default: Option[String] = value.names.getDefaultName
    Data(
      n = default,
      names = if default.isDefined then Seq.empty else value.names.names,
      to = "/" + value.to.map(Path.encodeSegment).mkString("/")
    )

  given schema: Schema[Alias] = Data.schema.transform(fromData, toData)(using TypeId.of[Alias])

  val codec: XmlCodec[Alias] = XmlCodec.derived
