package org.podval.xml

object XmlEncode:
  /** Encode `&` and `<` in text and attributes. Every `&` becomes `&amp;`. */
  def encodeXmlSpecials(string: String): String =
    string.replace("&", "&amp;").replace("<", "&lt;")

  /** Character data: [[encodeXmlSpecials]], and `]]>` becomes `]]&gt;`. */
  def encodeText(string: String): String =
    encodeXmlSpecials(string).replace("]]>", "]]&gt;")

  /** HTML raw-text body: no entity encoding; break `</` so the parser does not close the element.
    * `protectHtmlRawText` only breaks `</`. Untrusted text does not belong in
    * raw-text elements, or it must be encoded for the target language first
    * (for example `\u003c` in JavaScript strings).
    */
  def protectHtmlRawText(string: String): String =
    string.replace("</", "<\\/")

  // Note: maybe use single quotes if the value contains double quote?
  def quote(value: String): String = "\"" + encodeXmlSpecials(value)
    .replace("\"", "&quot;")
    .replace("\n", "&#10;")
    .replace("\t", "&#9;")
    .replace("\r", "&#13;") + "\""
