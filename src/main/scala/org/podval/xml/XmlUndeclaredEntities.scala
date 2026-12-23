package org.podval.xml

import org.xml.sax.SAXParseException
import scala.annotation.tailrec
import scala.collection.mutable

/** Rewrites undeclared `&Name;` references to `&amp;Name;` before JDK SAX sees them.
  *
  * Internal subsets are rejected and external DTDs are not loaded, so the only
  * declared general entities are the five predefined ones. Comments, CDATA,
  * processing instructions, and the doctype stay unchanged: those regions do
  * not expand entity references. Undeclared entity references such as
  * `&nbsp;` stay in the tree as text, including in attribute values.
  */
private[xml] object XmlUndeclaredEntities:
  private val Predefined: Set[String] = Set("amp", "lt", "gt", "quot", "apos")

  final class Rewritten(
    val text: String,
    private val rewriteAt: Array[Int],
    private val original: String
  ):
    /** SAX reports a column in the rewritten text. Map it back to `original`. */
    def relocate(error: SAXParseException): SAXParseException =
      if error.getLineNumber < 1 || error.getColumnNumber < 1 then error
      else if rewriteAt.isEmpty then error
      else
        val rewrittenIndex: Int = indexAt(text, error.getLineNumber, error.getColumnNumber)
        val originalIndex: Int = originalIndexAt(rewrittenIndex)
        val (line: Int, column: Int) = location(original, originalIndex)
        SAXParseException(
          error.getMessage,
          error.getPublicId,
          error.getSystemId,
          line,
          column,
          error
        )

    /** Each rewrite inserts `amp;` after the original `&`, so four rewritten
      * characters share that original index. Unchanged slices keep a constant
      * offset of four per earlier rewrite.
      */
    private def originalIndexAt(rewrittenIndex: Int): Int =
      if rewrittenIndex >= text.length then original.length else
        @tailrec
        def map(i: Int, extra: Int): Int =
          if i >= rewriteAt.length then rewrittenIndex - extra else
            val rewrittenAmp: Int = rewriteAt(i) + extra
            if rewrittenIndex < rewrittenAmp then rewrittenIndex - extra
            else if rewrittenIndex < rewrittenAmp + 5 then rewriteAt(i)
            else map(i + 1, extra + 4)
        map(0, 0)

  def rewrite(original: String): Rewritten =
    var out: java.lang.StringBuilder = null
    val rewriteAt: mutable.ArrayBuffer[Int] = mutable.ArrayBuffer.empty

    def rewriting: Boolean = out != null

    def beginRewrite(at: Int): Unit =
      if !rewriting then
        out = java.lang.StringBuilder(original.length + 16)
        if at > 0 then out.append(original, 0, at)

    def emitSlice(start: Int, end: Int): Unit =
      if rewriting && start < end then out.append(original, start, end)

    def emitAmp(at: Int): Unit =
      beginRewrite(at)
      out.append("&amp;")
      rewriteAt += at

    def copyThrough(rest: String, at: Int, marker: String): (String, Int) =
      val found: Int = rest.indexOf(marker)
      if found < 0 then
        emitSlice(at, original.length)
        ("", original.length)
      else
        val end: Int = at + found + marker.length
        emitSlice(at, end)
        (original.substring(end), end)

    def rewriteReference(rest: String, at: Int): (String, Int) =
      if rest.startsWith("&#") then copyCharacterReference(rest, at) else
        val body: String = rest.drop(1)
        val (name: String, tail: String) = body.span(nameChar)
        if name.nonEmpty && nameStart(name.head) && tail.startsWith(";") then
          val end: Int = at + 1 + name.length + 1
          if Predefined.contains(name) then emitSlice(at, end) else
            emitAmp(at)
            emitSlice(at + 1, end)
          (original.substring(end), end)
        else
          emitSlice(at, at + 1)
          (rest.drop(1), at + 1)

    def copyCharacterReference(rest: String, at: Int): (String, Int) =
      val body: String = rest.drop(2)
      val hex: Boolean = body.startsWith("x") || body.startsWith("X")
      val digits: String = if hex then body.drop(1) else body
      val (number: String, tail: String) = digits.span(char => if hex then isHex(char) else char.isDigit)
      if number.nonEmpty && tail.startsWith(";") then
        val end: Int = at + rest.length - tail.length + 1
        emitSlice(at, end)
        (original.substring(end), end)
      else
        emitSlice(at, at + 1)
        (rest.drop(1), at + 1)

    def copyDoctype(rest: String, at: Int): (String, Int) =
      val end: Int = doctypeEnd(rest, at, None)
      emitSlice(at, end)
      (original.substring(end), end)

    @tailrec
    def doctypeEnd(rest: String, at: Int, quote: Option[Char]): Int =
      if rest.isEmpty then original.length else
        quote match
          case Some(quoted) =>
            if rest.head == quoted then doctypeEnd(rest.drop(1), at + 1, None)
            else
              val (plain: String, tail: String) = rest.span(_ != quoted)
              doctypeEnd(tail, at + plain.length, Some(quoted))
          case None =>
            rest.head match
              case char @ ('"' | '\'') => doctypeEnd(rest.drop(1), at + 1, Some(char))
              case '>' => at + 1
              case _ =>
                val (plain: String, tail: String) = rest.span(c => c != '"' && c != '\'' && c != '>')
                doctypeEnd(tail, at + plain.length, None)

    // Tail recursion: a catalog document has more tags than the stack holds.
    @tailrec
    def scan(rest: String, at: Int, inTag: Boolean, quote: Option[Char]): Unit =
      if rest.isEmpty then ()
      else if inTag then
        quote match
          case Some(quoted) =>
            if rest.head == quoted then
              emitSlice(at, at + 1)
              scan(rest.drop(1), at + 1, inTag = true, None)
            else if rest.startsWith("&") then
              val (next: String, nextAt: Int) = rewriteReference(rest, at)
              scan(next, nextAt, inTag = true, quote)
            else
              val (plain: String, tail: String) = rest.span(c => c != quoted && c != '&')
              emitSlice(at, at + plain.length)
              scan(tail, at + plain.length, inTag = true, quote)
          case None =>
            rest.head match
              case char @ ('"' | '\'') =>
                emitSlice(at, at + 1)
                scan(rest.drop(1), at + 1, inTag = true, Some(char))
              case '>' =>
                emitSlice(at, at + 1)
                scan(rest.drop(1), at + 1, inTag = false, None)
              case _ =>
                val (plain: String, tail: String) =
                  rest.span(c => c != '"' && c != '\'' && c != '>')
                emitSlice(at, at + plain.length)
                scan(tail, at + plain.length, inTag = true, None)
      else if rest.startsWith("<!--") then
        val (next: String, nextAt: Int) = copyThrough(rest, at, "-->")
        scan(next, nextAt, inTag = false, None)
      else if rest.startsWith("<![CDATA[") then
        val (next: String, nextAt: Int) = copyThrough(rest, at, "]]>")
        scan(next, nextAt, inTag = false, None)
      else if rest.startsWith("<?") then
        val (next: String, nextAt: Int) = copyThrough(rest, at, "?>")
        scan(next, nextAt, inTag = false, None)
      else if rest.startsWith("<!DOCTYPE") then
        val (next: String, nextAt: Int) = copyDoctype(rest, at)
        scan(next, nextAt, inTag = false, None)
      else if rest.startsWith("<") then scan(rest, at, inTag = true, None)
      else if rest.startsWith("&") then
        val (next: String, nextAt: Int) = rewriteReference(rest, at)
        scan(next, nextAt, inTag = false, None)
      else
        val (plain: String, tail: String) = rest.span(char => char != '<' && char != '&')
        emitSlice(at, at + plain.length)
        scan(tail, at + plain.length, inTag = false, None)

    scan(original, 0, inTag = false, None)
    if !rewriting then Rewritten(original, Array.empty, original)
    else Rewritten(out.toString, rewriteAt.toArray, original)

  private def nameStart(char: Char): Boolean =
    char == ':' || char == '_' || char.isLetter

  private def nameChar(char: Char): Boolean =
    nameStart(char) || char.isDigit || char == '-' || char == '.' || char == '\u00B7'

  private def isHex(char: Char): Boolean =
    char.isDigit || (char >= 'a' && char <= 'f') || (char >= 'A' && char <= 'F')

  private def indexAt(text: String, line: Int, column: Int): Int =
    val lineStart: Int = startOfLine(text, line)
    (lineStart + column - 1).min(text.length).max(0)

  @tailrec
  private def startOfLine(text: String, line: Int, at: Int = 0, current: Int = 1): Int =
    if current >= line || at >= text.length then at else
      val next: Int = text.indexOf('\n', at)
      if next < 0 then text.length
      else startOfLine(text, line, next + 1, current + 1)

  private def location(text: String, index: Int): (Int, Int) =
    val at: Int = index.min(text.length).max(0)
    val lineStart: Int = text.lastIndexOf('\n', at - 1) + 1
    val line: Int = text.take(at).count(_ == '\n') + 1
    (line, at - lineStart + 1)
