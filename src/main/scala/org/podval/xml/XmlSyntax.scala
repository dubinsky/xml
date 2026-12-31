package org.podval.xml

import scala.annotation.tailrec

/** XML 1.0 / Namespaces productions that keep constructed markup well-formed. */
private[xml] object XmlSyntax:
  val DoctypeOpen: String = "<!DOCTYPE"

  def startsWithDoctype(text: String, from: Int): Boolean =
    text.regionMatches(true, from, DoctypeOpen, 0, DoctypeOpen.length)

  def isNcName(value: String): Boolean =
    startsWith(value, isNcNameStart) && restAre(value, isNcNameChar)

  def isName(value: String): Boolean =
    startsWith(value, isNameStart) && restAre(value, isNameChar)

  def isPubid(value: String): Boolean =
    forallCodePoints(value)(isPubidChar)

  def isEncName(value: String): Boolean =
    startsWith(value, isEncNameStart) && restAre(value, isEncNameChar)

  /** XML 1.0 Fifth Edition production [2] `Char`. */
  def isChar(codePoint: Int): Boolean =
    codePoint == 0x9 ||
    codePoint == 0xA ||
    codePoint == 0xD ||
    in(codePoint, 0x20, 0xD7FF) ||
    in(codePoint, 0xE000, 0xFFFD) ||
    in(codePoint, 0x10000, 0x10FFFF)

  def isXmlChars(string: String): Boolean =
    forallCodePoints(string)(isChar)

  /** PITarget is an NCName that is not `xml` in any case. `xml-stylesheet` is allowed. */
  def isPiTarget(string: String): Boolean =
    isNcName(string) && !string.equalsIgnoreCase("xml")

  def hasBothQuotes(value: String): Boolean =
    value.contains('"') && value.contains('\'')

  private def startsWith(value: String, pred: Int => Boolean): Boolean =
    value.nonEmpty && pred(value.codePointAt(0))

  private def restAre(value: String, pred: Int => Boolean): Boolean =
    if value.isEmpty then true
    else forallCodePointsFrom(value, Character.charCount(value.codePointAt(0)), pred)

  private def forallCodePoints(value: String)(pred: Int => Boolean): Boolean =
    forallCodePointsFrom(value, 0, pred)

  @tailrec
  private def forallCodePointsFrom(value: String, index: Int, pred: Int => Boolean): Boolean =
    if index >= value.length then true else
      val cp: Int = value.codePointAt(index)
      pred(cp) && forallCodePointsFrom(value, index + Character.charCount(cp), pred)

  /** Index immediately after `marker` starting at `from`, or `text.length` if absent. */
  def skipThrough(text: String, from: Int, marker: String): Int =
    val found: Int = text.indexOf(marker, from)
    if found < 0 then text.length else found + marker.length

  /** Index of the first unquoted `stopA` (or `stopB`) at or after `from`, or `-1` if absent. */
  def findUnquoted(text: String, from: Int, stopA: Char, stopB: Char = 0): Int =
    @tailrec
    def loop(i: Int, quote: Char): Int =
      if i >= text.length then -1 else
        val c: Char = text.charAt(i)
        if quote != 0 then loop(i + 1, if c == quote then 0 else quote)
        else if c == '"' || c == '\'' then loop(i + 1, c)
        else if c == stopA || (stopB != 0 && c == stopB) then i
        else loop(i + 1, 0)
    loop(from, 0)

  def isNcNameStart(cp: Int): Boolean = cp != ':' && isNameStart(cp)

  def isNcNameChar(cp: Int): Boolean = cp != ':' && isNameChar(cp)

  def isXmlNameStart(cp: Int): Boolean = isNameStart(cp)

  def isXmlNameChar(cp: Int): Boolean = isNameChar(cp)

  /** XML 1.0 Fifth Edition `NameStartChar`. */
  private def isNameStart(cp: Int): Boolean =
    cp == ':' ||
    in(cp, 'A', 'Z') ||
    cp == '_' ||
    in(cp, 'a', 'z') ||
    in(cp, 0xC0, 0xD6) ||
    in(cp, 0xD8, 0xF6) ||
    in(cp, 0xF8, 0x2FF) ||
    in(cp, 0x370, 0x37D) ||
    in(cp, 0x37F, 0x1FFF) ||
    in(cp, 0x200C, 0x200D) ||
    in(cp, 0x2070, 0x218F) ||
    in(cp, 0x2C00, 0x2FEF) ||
    in(cp, 0x3001, 0xD7FF) ||
    in(cp, 0xF900, 0xFDCF) ||
    in(cp, 0xFDF0, 0xFFFD) ||
    in(cp, 0x10000, 0xEFFFF)

  /** XML 1.0 Fifth Edition `NameChar`. */
  private def isNameChar(cp: Int): Boolean =
    isNameStart(cp) ||
    cp == '-' ||
    cp == '.' ||
    in(cp, '0', '9') ||
    cp == 0xB7 ||
    in(cp, 0x0300, 0x036F) ||
    in(cp, 0x203F, 0x2040)

  /** XML 1.0 `PubidChar`. */
  private def isPubidChar(cp: Int): Boolean = cp match
    case 0x20 | 0xD | 0xA => true
    case c if in(c, 'a', 'z') || in(c, 'A', 'Z') || in(c, '0', '9') => true
    case '-' | '\'' | '(' | ')' | '+' | ',' | '.' | '/' | ':' | '=' | '?' | ';' | '!' | '*' | '#' | '@' | '$' | '_' | '%' => true
    case _ => false

  /** XML 1.0 `EncName` start: `[A-Za-z]`. */
  private def isEncNameStart(cp: Int): Boolean =
    in(cp, 'A', 'Z') || in(cp, 'a', 'z')

  /** XML 1.0 `EncName` continuation: `[A-Za-z0-9._-]`. */
  private def isEncNameChar(cp: Int): Boolean =
    isEncNameStart(cp) || in(cp, '0', '9') || cp == '.' || cp == '_' || cp == '-'

  private def in(cp: Int, from: Int, to: Int): Boolean =
    cp >= from && cp <= to
