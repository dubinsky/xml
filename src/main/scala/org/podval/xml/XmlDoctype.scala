package org.podval.xml

final case class XmlDoctype(
  name: String,
  publicId: Option[String] = None,
  systemId: Option[String] = None
) derives CanEqual:
  require(publicId.isEmpty || systemId.isDefined, "XmlDoctype PUBLIC requires a systemId")

  def markup: String = (publicId, systemId) match
    case (Some(publicId), Some(systemId)) =>
      s"""<!DOCTYPE $name PUBLIC "$publicId" "$systemId">"""
    case (None, Some(systemId)) =>
      s"""<!DOCTYPE $name SYSTEM "$systemId">"""
    case (None, None) =>
      s"<!DOCTYPE $name>"
    case (Some(_), None) =>
      throw new IllegalStateException("XmlDoctype PUBLIC requires a systemId")
