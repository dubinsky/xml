package org.podval.xml

/** Parse, decode, and write failure.
  *
  * Extends `Exception`, so a Java caller of a throwing API such as
  * `loadCatalog` or `parseXmlOrThrow` must catch `XmlError`.
  * The `Either` path wraps the same failure as `Left`.
  */
final class XmlError(message: String, cause: Throwable) extends Exception(message, cause):
  def this(message: String) = this(message, null)
