package org.podval.xml

final case class XmlDoctype(
  name: String,
  publicId: Option[String] = None,
  systemId: Option[String] = None
) derives CanEqual:
  require(publicId.isEmpty || systemId.isDefined, "XmlDoctype PUBLIC requires a systemId")
  require(XmlSyntax.isName(name), s"XmlDoctype name is not a Name: $name")
  publicId.foreach: id =>
    require(XmlSyntax.isPubid(id), s"XmlDoctype publicId is not a PubidLiteral: $id")
  systemId.foreach: id =>
    require(!XmlSyntax.hasBothQuotes(id), s"XmlDoctype systemId contains both quote characters: $id")

  def markup: String = (publicId, systemId) match
    case (Some(publicId), Some(systemId)) =>
      s"<!DOCTYPE $name PUBLIC ${quote(publicId)} ${quoteSystem(systemId)}>"
    case (None, Some(systemId)) =>
      s"<!DOCTYPE $name SYSTEM ${quoteSystem(systemId)}>"
    case (None, None) =>
      s"<!DOCTYPE $name>"
    case (Some(_), None) =>
      throw new IllegalStateException("XmlDoctype PUBLIC requires a systemId")

  private def quote(value: String): String = s""""$value""""

  /** Prefer `"`; switch to `'` when the system id itself contains `"`. */
  private def quoteSystem(systemId: String): String =
    if systemId.contains('"') then s"'$systemId'" else s""""$systemId""""

