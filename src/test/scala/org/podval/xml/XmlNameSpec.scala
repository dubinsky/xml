package org.podval.xml

import org.scalatest.funsuite.AnyFunSuite

final class XmlNameSpec extends AnyFunSuite:
  test("accepts NCName local names") {
    assert(XmlName("Day").localName == "Day")
    assert(XmlName("_private").localName == "_private")
    assert(XmlName("h1").localName == "h1")
    assert(XmlName("xml-stylesheet").localName == "xml-stylesheet")
    assert(XmlName("a.b").localName == "a.b")
    assert(XmlName("名前").localName == "名前")
    assert(XmlName("e\u0301").localName == "e\u0301")
    assert(XmlName("\uD800\uDC00").localName == "\uD800\uDC00")
  }

  test("accepts an NCName prefix") {
    val name: XmlName = XmlName("p", XmlNamespace.of(Some("tei"), None))
    assert(name.qName == "tei:p")
    assert(XmlName.parse("tei:p").localName == "p")
    assert(XmlName.parse("tei:p").prefix.contains("tei"))
  }

  test("rejects a localName that is not an NCName") {
    assertRejected("XmlName localName is not an NCName")(XmlName(""))
    assertRejected("XmlName localName is not an NCName")(XmlName("1a"))
    assertRejected("XmlName localName is not an NCName")(XmlName("-a"))
    assertRejected("XmlName localName is not an NCName")(XmlName(".a"))
    assertRejected("XmlName localName is not an NCName")(XmlName("a b"))
    assertRejected("XmlName localName is not an NCName")(XmlName("a:b"))
    assertRejected("XmlName localName is not an NCName")(XmlName("a\"b"))
    assertRejected("XmlName localName is not an NCName")(XmlName("a/b"))
    assertRejected("XmlName localName is not an NCName")(XmlName(":a"))
  }

  test("rejects a prefix that is not an NCName") {
    assertRejected("XmlName prefix is not an NCName")(
      XmlName("p", Some(XmlNamespace("http://example.com", Some("1tei"))))
    )
    assertRejected("XmlName prefix is not an NCName")(
      XmlName("p", Some(XmlNamespace("http://example.com", Some("te i"))))
    )
    assertRejected("XmlName prefix is not an NCName")(
      XmlName("p", Some(XmlNamespace("http://example.com", Some("tei:x"))))
    )
  }

  test("parseQName rejects a qualified name whose parts are not NCNames") {
    assertRejected("XmlName localName is not an NCName")(XmlName.parseQName("tei:"))
    assertRejected("XmlName prefix is not an NCName")(XmlName.parseQName("1tei:p"))
    assertRejected("XmlName localName is not an NCName")(XmlName.parseQName(":p"))
  }

  private def assertRejected(fragment: String)(construct: => Any): Unit =
    val rejected: IllegalArgumentException = intercept[IllegalArgumentException](construct)
    assert(rejected.getMessage.contains(fragment), rejected.getMessage)
