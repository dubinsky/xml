package org.podval.xml

import org.scalatest.funsuite.AnyFunSuite

final class XmlDoctypeSpec extends AnyFunSuite:
  test("markup writes a name-only doctype") {
    assert(XmlDoctype("Day").markup == "<!DOCTYPE Day>")
  }

  test("markup writes a SYSTEM doctype") {
    val doctype: XmlDoctype = XmlDoctype(
      name = "html",
      systemId = Some("http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd")
    )
    assert(doctype.markup == """<!DOCTYPE html SYSTEM "http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd">""")
  }

  test("markup writes a PUBLIC doctype with a systemId") {
    val doctype: XmlDoctype = XmlDoctype(
      name = "html",
      publicId = Some("-//W3C//DTD XHTML 1.0 Strict//EN"),
      systemId = Some("http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd")
    )
    assert(doctype.markup ==
      """<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.0 Strict//EN" "http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd">""")
  }

  test("construction rejects PUBLIC without a systemId") {
    val rejected: IllegalArgumentException = intercept[IllegalArgumentException] {
      XmlDoctype(name = "html", publicId = Some("-//W3C//DTD XHTML 1.0 Strict//EN"))
    }
    assert(rejected.getMessage.contains("XmlDoctype PUBLIC requires a systemId"))
  }

  test("accepts a Name doctype name, including a colon") {
    assert(XmlDoctype("TEI").markup == "<!DOCTYPE TEI>")
    assert(XmlDoctype("tei:TEI").markup == "<!DOCTYPE tei:TEI>")
  }

  test("rejects a doctype name that is not a Name") {
    assertRejected("XmlDoctype name is not a Name")(XmlDoctype(""))
    assertRejected("XmlDoctype name is not a Name")(XmlDoctype("1html"))
    assertRejected("XmlDoctype name is not a Name")(XmlDoctype("html page"))
    assertRejected("XmlDoctype name is not a Name")(XmlDoctype("html\""))
  }

  test("accepts a PubidLiteral publicId, including an apostrophe") {
    val doctype: XmlDoctype = XmlDoctype(
      name = "html",
      publicId = Some("-//OASIS//DTD DocBook XML V4.5//EN"),
      systemId = Some("http://www.oasis-open.org/docbook/xml/4.5/docbookx.dtd")
    )
    assert(doctype.markup.contains("""PUBLIC "-//OASIS//DTD DocBook XML V4.5//EN""""))
    val apostrophe: XmlDoctype = XmlDoctype(
      name = "html",
      publicId = Some("-//Example//DTD Bob's Doc//EN"),
      systemId = Some("bob.dtd")
    )
    assert(apostrophe.markup == """<!DOCTYPE html PUBLIC "-//Example//DTD Bob's Doc//EN" "bob.dtd">""")
  }

  test("rejects a publicId that contains a double quote or a non-PubidChar") {
    assertRejected("XmlDoctype publicId is not a PubidLiteral") {
      XmlDoctype(name = "html", publicId = Some("""-//W3C//DTD XHTML "1.0"//EN"""), systemId = Some("xhtml.dtd"))
    }
    assertRejected("XmlDoctype publicId is not a PubidLiteral") {
      XmlDoctype(name = "html", publicId = Some("-//W3C//DTD XHTML <1.0>//EN"), systemId = Some("xhtml.dtd"))
    }
    assertRejected("XmlDoctype publicId is not a PubidLiteral") {
      XmlDoctype(name = "html", publicId = Some("-//W3C//DTD\tXHTML//EN"), systemId = Some("xhtml.dtd"))
    }
  }

  test("markup quotes a systemId with the delimiter it does not contain") {
    val doubleQuoted: XmlDoctype = XmlDoctype(name = "x", systemId = Some("foo'bar.dtd"))
    assert(doubleQuoted.markup == """<!DOCTYPE x SYSTEM "foo'bar.dtd">""")
    val singleQuoted: XmlDoctype = XmlDoctype(name = "x", systemId = Some("foo\"bar.dtd"))
    assert(singleQuoted.markup == """<!DOCTYPE x SYSTEM 'foo"bar.dtd'>""")
    val publicSingleQuoted: XmlDoctype = XmlDoctype(
      name = "html",
      publicId = Some("-//W3C//DTD XHTML 1.0 Strict//EN"),
      systemId = Some("http://example.com/a\"b.dtd")
    )
    assert(publicSingleQuoted.markup ==
      """<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.0 Strict//EN" 'http://example.com/a"b.dtd'>""")
  }

  test("construction rejects a systemId that contains both quote characters") {
    assertRejected("XmlDoctype systemId contains both quote characters") {
      XmlDoctype(name = "x", systemId = Some("foo\"bar'.dtd"))
    }
  }

  test("parse keeps empty doctype public and system identifiers") {
    val system: XmlDocument[Xml.Element] =
      XmlParser.parseXmlDocumentOrThrow("""<!DOCTYPE x SYSTEM ""><x/>""")
    assert(system.doctype.contains(XmlDoctype(name = "x", systemId = Some(""))))
    val systemDump: String = XmlWriterConfig.Plain.render(system)
    assert(systemDump.contains("""<!DOCTYPE x SYSTEM "">"""), systemDump)
    val publicEmpty: XmlDocument[Xml.Element] =
      XmlParser.parseXmlDocumentOrThrow("""<!DOCTYPE x PUBLIC "" "a.dtd"><x/>""")
    assert(publicEmpty.doctype.contains(XmlDoctype(name = "x", publicId = Some(""), systemId = Some("a.dtd"))))
    val publicDump: String = XmlWriterConfig.Plain.render(publicEmpty)
    assert(publicDump.contains("""<!DOCTYPE x PUBLIC "" "a.dtd">"""), publicDump)
    val emptySystem: XmlDocument[Xml.Element] =
      XmlParser.parseXmlDocumentOrThrow("""<!DOCTYPE x PUBLIC "-//A//EN" ""><x/>""")
    assert(emptySystem.doctype.contains(XmlDoctype(name = "x", publicId = Some("-//A//EN"), systemId = Some(""))))
    val emptySystemDump: String = XmlWriterConfig.Plain.render(emptySystem)
    assert(emptySystemDump.contains("""<!DOCTYPE x PUBLIC "-//A//EN" "">"""), emptySystemDump)
  }

  test("parse keeps a systemId that contains a double quote") {
    val doc: XmlDocument[Xml.Element] =
      XmlParser.parseXmlDocumentOrThrow("""<!DOCTYPE x SYSTEM 'foo"bar.dtd'><x/>""")
    assert(doc.doctype.contains(XmlDoctype(name = "x", systemId = Some("foo\"bar.dtd"))))
    assert(doc.doctype.get.markup == """<!DOCTYPE x SYSTEM 'foo"bar.dtd'>""")
  }

  private def assertRejected(fragment: String)(construct: => Any): Unit =
    val rejected: IllegalArgumentException = intercept[IllegalArgumentException](construct)
    assert(rejected.getMessage.contains(fragment), rejected.getMessage)

