package org.podval.xml

/** XML declaration. Parse always stores the canonical defaults
  * (`<?xml version="1.0" encoding="UTF-8"?>`, standalone omitted); write emits
  * them as-is. SAX does not report the authored declaration.
  */
final case class XmlDeclaration(
  version: String = "1.0",
  encoding: Option[String] = Some("UTF-8"),
  standalone: Option[Boolean] = None
) derives CanEqual:
  require(version == "1.0" || version == "1.1", s"XmlDeclaration version must be 1.0 or 1.1: $version")
  encoding.foreach: value =>
    require(XmlSyntax.isEncName(value), s"XmlDeclaration encoding is not an EncName: $value")

  def markup: String =
    val encodingAttr: String = encoding.fold("")(value => s""" encoding="$value"""")
    val standaloneAttr: String = standalone.fold(""): value =>
      s""" standalone="${if value then "yes" else "no"}""""
    s"""<?xml version="$version"$encodingAttr$standaloneAttr?>"""
