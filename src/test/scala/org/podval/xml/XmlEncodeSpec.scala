package org.podval.xml

import org.scalatest.funsuite.AnyFunSuite

final class XmlEncodeSpec extends AnyFunSuite:
  test("encodes raw & and <") {
    assert(XmlEncode.encodeXmlSpecials("a & b < c") == "a &amp; b &lt; c")
  }

  test("encodes every ampersand, including entity-shaped text") {
    assert(XmlEncode.encodeXmlSpecials("a&nbsp;b") == "a&amp;nbsp;b")
    assert(XmlEncode.encodeXmlSpecials("a&lt;b") == "a&amp;lt;b")
    assert(XmlEncode.encodeXmlSpecials("&amp;") == "&amp;amp;")
    assert(XmlEncode.encodeXmlSpecials("&#8617;") == "&amp;#8617;")
    assert(XmlEncode.encodeXmlSpecials("&#x21A9;") == "&amp;#x21A9;")
    assert(XmlEncode.encodeXmlSpecials("&#160;") == "&amp;#160;")
  }

  test("encodes a lone ampersand") {
    assert(XmlEncode.encodeXmlSpecials("&") == "&amp;")
    assert(XmlEncode.encodeXmlSpecials("& foo") == "&amp; foo")
    assert(XmlEncode.encodeXmlSpecials("&;") == "&amp;;")
    assert(XmlEncode.encodeXmlSpecials("&amp") == "&amp;amp")
  }

  test("encodeText escapes ]]> and encodeXmlSpecials leaves it") {
    assert(XmlEncode.encodeText("a]]>b") == "a]]&gt;b")
    assert(XmlEncode.encodeText("]]>") == "]]&gt;")
    assert(XmlEncode.encodeText("]]]]>") == "]]]]&gt;")
    assert(XmlEncode.encodeText("a]]]>b") == "a]]]&gt;b")
    assert(XmlEncode.encodeXmlSpecials("a]]>b") == "a]]>b")
  }

  test("quote encodes attribute specials including \"") {
    assert(XmlEncode.quote("a & b < \"c\"") == "\"a &amp; b &lt; &quot;c&quot;\"")
    assert(XmlEncode.quote("a&nbsp;b") == "\"a&amp;nbsp;b\"")
    assert(XmlEncode.quote("a]]>b") == "\"a]]>b\"")
  }

  test("quote escapes newline, tab, and carriage return") {
    assert(XmlEncode.quote("a\nb") == "\"a&#10;b\"")
    assert(XmlEncode.quote("a\tb") == "\"a&#9;b\"")
    assert(XmlEncode.quote("a\rb") == "\"a&#13;b\"")
    assert(XmlEncode.quote("a\n\nb") == "\"a&#10;&#10;b\"")
  }

  test("protectHtmlRawText breaks </ and is idempotent") {
    assert(XmlEncode.protectHtmlRawText("a < b && c") == "a < b && c")
    assert(XmlEncode.protectHtmlRawText("a</script>b") == "a<\\/script>b")
    assert(XmlEncode.protectHtmlRawText("a</SCRIPT>b") == "a<\\/SCRIPT>b")
    assert(XmlEncode.protectHtmlRawText("a<\\/script>b") == "a<\\/script>b")
  }
