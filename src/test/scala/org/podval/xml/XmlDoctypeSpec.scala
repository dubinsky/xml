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
