package org.podval.xml

import org.scalatest.funsuite.AnyFunSuite

final class XmlDeclarationSpec extends AnyFunSuite:
  test("default markup is version 1.0 and UTF-8") {
    assert(XmlDeclaration().markup == """<?xml version="1.0" encoding="UTF-8"?>""")
  }

  test("accepts version 1.0 and 1.1") {
    assert(XmlDeclaration(version = "1.0").markup == """<?xml version="1.0" encoding="UTF-8"?>""")
    assert(XmlDeclaration(version = "1.1", encoding = None).markup == """<?xml version="1.1"?>""")
  }

  test("accepts EncName encodings and omits encoding when absent") {
    assert(XmlDeclaration(encoding = Some("ISO-8859-1")).markup.contains("""encoding="ISO-8859-1""""))
    assert(XmlDeclaration(encoding = Some("utf-8")).markup.contains("""encoding="utf-8""""))
    assert(XmlDeclaration(encoding = None, standalone = Some(true)).markup ==
      """<?xml version="1.0" standalone="yes"?>""")
  }

  test("rejects a version other than 1.0 or 1.1") {
    assertRejected("XmlDeclaration version must be 1.0 or 1.1")(XmlDeclaration(version = "1.2"))
    assertRejected("XmlDeclaration version must be 1.0 or 1.1")(XmlDeclaration(version = "2.0"))
    assertRejected("XmlDeclaration version must be 1.0 or 1.1")(XmlDeclaration(version = ""))
    assertRejected("XmlDeclaration version must be 1.0 or 1.1")(XmlDeclaration(version = "1.0 "))
  }

  test("rejects an encoding that is not an EncName") {
    assertRejected("XmlDeclaration encoding is not an EncName")(XmlDeclaration(encoding = Some("")))
    assertRejected("XmlDeclaration encoding is not an EncName")(XmlDeclaration(encoding = Some("1UTF-8")))
    assertRejected("XmlDeclaration encoding is not an EncName")(XmlDeclaration(encoding = Some("UTF 8")))
    assertRejected("XmlDeclaration encoding is not an EncName")(XmlDeclaration(encoding = Some("UTF\"8")))
    assertRejected("XmlDeclaration encoding is not an EncName")(XmlDeclaration(encoding = Some("UTF'8")))
  }

  private def assertRejected(fragment: String)(construct: => Any): Unit =
    val rejected: IllegalArgumentException = intercept[IllegalArgumentException](construct)
    assert(rejected.getMessage.contains(fragment), rejected.getMessage)
