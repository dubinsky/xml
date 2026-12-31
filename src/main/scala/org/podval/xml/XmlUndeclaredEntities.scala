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
  * `&nbsp;` and `&foo:bar;` stay in the tree as text, including in attribute values.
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

    def copyThrough(at: Int, openLen: Int, marker: String): Int =
      val end: Int = XmlSyntax.skipThrough(original, at + openLen, marker)
      emitSlice(at, end)
      end

    def rewriteReference(at: Int): Int =
      if original.startsWith("&#", at) then copyCharacterReference(at) else
        val len: Int = original.length
        val start: Int = at + 1
        val endName: Int =
          if start < len then
            val firstCp: Int = original.codePointAt(start)
            if XmlSyntax.isXmlNameStart(firstCp) then
              scanNameEnd(original, start + Character.charCount(firstCp))
            else start
          else start
        if endName > start && endName < len && original.charAt(endName) == ';' then
          val end: Int = endName + 1
          val name: String = original.substring(start, endName)
          if Predefined.contains(name) then emitSlice(at, end) else
            emitAmp(at)
            emitSlice(start, end)
          end
        else
          emitSlice(at, start)
          start

    def copyCharacterReference(at: Int): Int =
      val len: Int = original.length
      var i: Int = at + 2
      val hex: Boolean = i < len && (original.charAt(i) == 'x' || original.charAt(i) == 'X')
      if hex then i += 1
      val digitsStart: Int = i
      while i < len && (if hex then isHex(original.charAt(i)) else original.charAt(i).isDigit) do
        i += 1
      if i > digitsStart && i < len && original.charAt(i) == ';' then
        val end: Int = i + 1
        emitSlice(at, end)
        end
      else
        emitSlice(at, at + 1)
        at + 1

    def copyDoctype(at: Int): Int =
      val close: Int = XmlSyntax.findUnquoted(original, at + XmlSyntax.DoctypeOpen.length, '>')
      val end: Int = if close < 0 then original.length else close + 1
      emitSlice(at, end)
      end

    // Tail recursion: a catalog document has more tags than the stack holds.
    val length: Int = original.length

    @tailrec
    def scan(at: Int, inTag: Boolean, quote: Char): Unit =
      if at >= length then ()
      else if inTag then
        val c: Char = original.charAt(at)
        if quote != 0 then
          if c == quote then
            emitSlice(at, at + 1)
            scan(at + 1, inTag = true, 0)
          else if c == '&' then
            scan(rewriteReference(at), inTag = true, quote)
          else
            var i: Int = at + 1
            while i < length && original.charAt(i) != quote && original.charAt(i) != '&' do i += 1
            emitSlice(at, i)
            scan(i, inTag = true, quote)
        else c match
          case '"' | '\'' =>
            emitSlice(at, at + 1)
            scan(at + 1, inTag = true, c)
          case '>' =>
            emitSlice(at, at + 1)
            scan(at + 1, inTag = false, 0)
          case _ =>
            var i: Int = at + 1
            while i < length && {
              val ch: Char = original.charAt(i)
              ch != '"' && ch != '\'' && ch != '>'
            } do i += 1
            emitSlice(at, i)
            scan(i, inTag = true, 0)
      else if original.startsWith("<!--", at) then
        scan(copyThrough(at, 4, "-->"), inTag = false, 0)
      else if original.startsWith("<![CDATA[", at) then
        scan(copyThrough(at, 9, "]]>"), inTag = false, 0)
      else if original.startsWith("<?", at) then
        scan(copyThrough(at, 2, "?>"), inTag = false, 0)
      else if XmlSyntax.startsWithDoctype(original, at) then
        scan(copyDoctype(at), inTag = false, 0)
      else
        val c: Char = original.charAt(at)
        if c == '<' then scan(at, inTag = true, 0)
        else if c == '&' then scan(rewriteReference(at), inTag = false, 0)
        else
          var i: Int = at + 1
          while i < length && original.charAt(i) != '<' && original.charAt(i) != '&' do i += 1
          emitSlice(at, i)
          scan(i, inTag = false, 0)

    scan(0, inTag = false, 0)
    if !rewriting then Rewritten(original, Array.empty, original)
    else Rewritten(out.toString, rewriteAt.toArray, original)

  @tailrec
  private def scanNameEnd(text: String, i: Int): Int =
    if i >= text.length then i else
      val cp: Int = text.codePointAt(i)
      if XmlSyntax.isXmlNameChar(cp) then scanNameEnd(text, i + Character.charCount(cp))
      else i

  private def isHex(char: Char): Boolean =
    char.isDigit || (char >= 'a' && char <= 'f') || (char >= 'A' && char <= 'F')

  private def indexAt(text: String, line: Int, column: Int): Int =
    val lineStart: Int = startOfLine(text, line)
    (lineStart + column - 1).min(text.length).max(0)

  /** XML 1.0 §2.11: treat CRLF, standalone CR, and LF each as one line break. */
  @tailrec
  private def startOfLine(text: String, line: Int, at: Int = 0, current: Int = 1): Int =
    if current >= line || at >= text.length then at else
      val c: Char = text.charAt(at)
      if c == '\r' then
        val next: Int = if at + 1 < text.length && text.charAt(at + 1) == '\n' then at + 2 else at + 1
        startOfLine(text, line, next, current + 1)
      else if c == '\n' then startOfLine(text, line, at + 1, current + 1)
      else startOfLine(text, line, at + 1, current)

  private def location(text: String, index: Int): (Int, Int) =
    val at: Int = index.min(text.length).max(0)
    @tailrec
    def loop(i: Int, line: Int, lineStart: Int): (Int, Int) =
      if i >= at then (line, at - lineStart + 1) else
        val c: Char = text.charAt(i)
        if c == '\r' then
          val next: Int = if i + 1 < text.length && text.charAt(i + 1) == '\n' then i + 2 else i + 1
          if next > at then (line, at - lineStart + 1)
          else loop(next, line + 1, next)
        else if c == '\n' then loop(i + 1, line + 1, i + 1)
        else loop(i + 1, line, lineStart)
    loop(0, 1, 0)
