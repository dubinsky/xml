package org.podval.xml

import org.scalatest.funsuite.AnyFunSuite
import org.xml.sax.SAXParseException

final class XmlUndeclaredEntitiesSpec extends AnyFunSuite:
  test("rewrite returns the input when the scan finds no undeclared named entity") {
    val original: String =
      """<?xml version="1.0"?>
        |<!DOCTYPE r SYSTEM "r.dtd">
        |<r title="a&amp;b">
        |  <!-- &nbsp; stays -->
        |  <?pi &nbsp; ?>
        |  <![CDATA[c&nbsp;d]]>
        |  e&amp;f&lt;g&#160;h&#xA0;i&nbsp
        |</r>""".stripMargin
    val rewritten: XmlUndeclaredEntities.Rewritten = XmlUndeclaredEntities.rewrite(original)
    assert(rewritten.text eq original)
  }

  test("rewrite copies unchanged slices around undeclared named entities") {
    val original: String = """<p title="a&nbsp;b">c&nbsp;d&amp;e&#160;f</p>"""
    val rewritten: XmlUndeclaredEntities.Rewritten = XmlUndeclaredEntities.rewrite(original)
    assert(rewritten.text == """<p title="a&amp;nbsp;b">c&amp;nbsp;d&amp;e&#160;f</p>""")
    assert(!(rewritten.text eq original))
  }

  test("relocate leaves a fast-path parse error on the original line and column") {
    val original: String = "<root>\n  <child>\n</root>"
    val rewritten: XmlUndeclaredEntities.Rewritten = XmlUndeclaredEntities.rewrite(original)
    val saxColumn: Int = original.indexOf("</root>") + 3
    val relocated: SAXParseException = rewritten.relocate(
      SAXParseException("mismatch", null, null, 3, saxColumn)
    )
    assert(relocated.getLineNumber == 3)
    assert(relocated.getColumnNumber == saxColumn)
  }

  test("relocate maps a rewritten column back to the original document") {
    val original: String = "<p>a&nbsp;b</q>"
    val rewritten: XmlUndeclaredEntities.Rewritten = XmlUndeclaredEntities.rewrite(original)
    assert(rewritten.text == "<p>a&amp;nbsp;b</q>")
    val rewrittenColumn: Int = rewritten.text.indexOf("</q>") + 3
    val originalColumn: Int = original.indexOf("</q>") + 3
    val relocated: SAXParseException = rewritten.relocate(
      SAXParseException("mismatch", null, null, 1, rewrittenColumn)
    )
    assert(relocated.getLineNumber == 1)
    assert(relocated.getColumnNumber == originalColumn, s"${relocated.getColumnNumber} != $originalColumn")
  }

  test("relocate maps a column inside a rewritten &amp; to the original ampersand") {
    val original: String = "<p>&nbsp;</p>"
    val rewritten: XmlUndeclaredEntities.Rewritten = XmlUndeclaredEntities.rewrite(original)
    val ampColumn: Int = rewritten.text.indexOf("&amp;") + 2
    val relocated: SAXParseException = rewritten.relocate(
      SAXParseException("in entity", null, null, 1, ampColumn)
    )
    assert(relocated.getColumnNumber == original.indexOf("&nbsp;") + 1)
  }

  test("relocate maps a later-line error after a rewrite on an earlier line") {
    val original: String = "<r>\n  <p>a&nbsp;b</p>\n  <q>c</s>\n</r>"
    val rewritten: XmlUndeclaredEntities.Rewritten = XmlUndeclaredEntities.rewrite(original)
    val rewrittenColumn: Int = rewritten.text.linesIterator.drop(2).next().indexOf("</s>") + 3
    val originalColumn: Int = original.linesIterator.drop(2).next().indexOf("</s>") + 3
    val relocated: SAXParseException = rewritten.relocate(
      SAXParseException("mismatch", null, null, 3, rewrittenColumn)
    )
    assert(relocated.getLineNumber == 3)
    assert(relocated.getColumnNumber == originalColumn, s"${relocated.getColumnNumber} != $originalColumn")
  }

  test("relocate handles CRLF and standalone CR line breaks") {
    val crlf: String = "<r>\r\n  <p>a&nbsp;b</p>\r\n  <q>c</s>\r\n</r>"
    val rewrittenCrlf: XmlUndeclaredEntities.Rewritten = XmlUndeclaredEntities.rewrite(crlf)
    val line3Rewritten: String = rewrittenCrlf.text.split("\r\n")(2)
    val line3Original: String = crlf.split("\r\n")(2)
    val relocatedCrlf: SAXParseException = rewrittenCrlf.relocate(
      SAXParseException("mismatch", null, null, 3, line3Rewritten.indexOf("</s>") + 3)
    )
    assert(relocatedCrlf.getLineNumber == 3)
    assert(relocatedCrlf.getColumnNumber == line3Original.indexOf("</s>") + 3)

    val cr: String = "<r>\r<p>a&nbsp;b</p>\r<q>c</s>\r</r>"
    val rewrittenCr: XmlUndeclaredEntities.Rewritten = XmlUndeclaredEntities.rewrite(cr)
    val crLine3Rewritten: String = rewrittenCr.text.split("\r")(2)
    val crLine3Original: String = cr.split("\r")(2)
    val relocatedCr: SAXParseException = rewrittenCr.relocate(
      SAXParseException("mismatch", null, null, 3, crLine3Rewritten.indexOf("</s>") + 3)
    )
    assert(relocatedCr.getLineNumber == 3)
    assert(relocatedCr.getColumnNumber == crLine3Original.indexOf("</s>") + 3)
  }

  test("rewrite handles combining marks in entity names and leaves colon names untouched") {
    val combining: String = "<p>&a\u0301;</p>"
    assert(XmlUndeclaredEntities.rewrite(combining).text == "<p>&amp;a\u0301;</p>")

    val withColon: String = "<p>&a:b;</p>"
    assert(XmlUndeclaredEntities.rewrite(withColon).text eq withColon)
  }

  test("copyThrough does not match closing delimiters overlapping the opener") {
    val shortComment: String = "<r><!-->&nbsp;--></r>"
    assert(XmlUndeclaredEntities.rewrite(shortComment).text eq shortComment)

    val dashComment: String = "<r><!--->&nbsp;--></r>"
    assert(XmlUndeclaredEntities.rewrite(dashComment).text eq dashComment)

    val shortPi: String = "<r><?>&nbsp;?></r>"
    assert(XmlUndeclaredEntities.rewrite(shortPi).text eq shortPi)
  }
