package org.podval.xml

/** Shared character stage for XML and HTML parse.
  *
  * Drops one leading `U+FEFF`, rewrites HTML newlines, and tokenizes the
  * prolog. A `U+FEFF` in the prolog is `U+FEFF is not allowed in the prolog`.
  */
private[xml] object XmlInput:
  val Bom: Char = '\uFEFF'
  val PrologBom: String = "U+FEFF is not allowed in the prolog"
  val InternalSubset: String = "Doctype internal subset is not supported"

  def dropLeadingBom(text: String): String =
    if text.startsWith(Bom.toString) then text.drop(1) else text

  def htmlNewlines(text: String): String =
    text.replace("\r\n", "\n").replace('\r', '\n')

  def prepareXml(text: String): String =
    val dropped: String = dropLeadingBom(text)
    rejectPrologBom(dropped, html = false)
    dropped

  def prepareHtml(text: String): String =
    val dropped: String = htmlNewlines(dropLeadingBom(text))
    rejectPrologBom(dropped, html = true)
    dropped

  def hasXmlInternalSubset(text: String): Boolean =
    scanXml(dropLeadingBom(text))

  def hasHtmlInternalSubset(text: String): Boolean =
    scanHtml(htmlNewlines(dropLeadingBom(text)))

  private def rejectPrologBom(text: String, html: Boolean): Unit =
    if prologHasBom(text, html) then throw XmlError(PrologBom)

  private def prologHasBom(text: String, html: Boolean): Boolean =
    if html then htmlPrologHasBom(text) else xmlPrologHasBom(text)

  private def xmlPrologHasBom(text: String): Boolean =
    def loop(rest: String): Boolean =
      val trimmed: String = rest.dropWhile(isXmlWhitespace)
      if trimmed.startsWith(Bom.toString) then true
      else if trimmed.startsWith("<!--") then
        val end: Int = trimmed.indexOf("-->")
        if end < 0 then trimmed.contains(Bom)
        else trimmed.take(end + 3).contains(Bom) || loop(trimmed.drop(end + 3))
      else if trimmed.startsWith("<?") then
        val end: Int = trimmed.indexOf("?>")
        if end < 0 then trimmed.contains(Bom)
        else trimmed.take(end + 2).contains(Bom) || loop(trimmed.drop(end + 2))
      else if XmlSyntax.startsWithDoctype(trimmed, 0) then
        doctypeHasBom(trimmed, html = false) || {
          val end: Int = XmlSyntax.findUnquoted(trimmed, XmlSyntax.DoctypeOpen.length, '>')
          end >= 0 && loop(trimmed.drop(end + 1))
        }
      else false
    loop(text)

  private def htmlPrologHasBom(text: String): Boolean =
    def loop(rest: String): Boolean =
      val trimmed: String = rest.dropWhile(_ <= ' ')
      if trimmed.startsWith(Bom.toString) then true
      else if trimmed.startsWith("<!--") then
        val end: Int = htmlCommentEnd(trimmed)
        trimmed.take(end).contains(Bom) || loop(trimmed.drop(end))
      else if trimmed.startsWith("<?") then
        val end: Int = htmlPiEnd(trimmed)
        trimmed.take(end).contains(Bom) || loop(trimmed.drop(end))
      else if XmlSyntax.startsWithDoctype(trimmed, 0) then
        doctypeHasBom(trimmed, html = true)
      else if trimmed.startsWith("<!") then
        val close: Int = trimmed.indexOf('>')
        if close < 0 then trimmed.contains(Bom)
        else trimmed.take(close + 1).contains(Bom) || loop(trimmed.drop(close + 1))
      else false
    loop(text)

  private def doctypeHasBom(trimmed: String, html: Boolean): Boolean =
    val end: Int = XmlSyntax.findUnquoted(trimmed, XmlSyntax.DoctypeOpen.length, '>')
    if end < 0 then trimmed.contains(Bom)
    else
      val decl: String = trimmed.take(end + 1)
      if decl.contains(Bom) then true
      else if html then htmlPrologHasBom(trimmed.drop(end + 1))
      else false

  private def scanXml(text: String): Boolean =
    def loop(rest: String): Boolean =
      val trimmed: String = rest.dropWhile(isXmlWhitespace)
      if trimmed.startsWith("<!--") then
        val end: Int = trimmed.indexOf("-->")
        end >= 0 && loop(trimmed.drop(end + 3))
      else if trimmed.startsWith("<?") then
        val end: Int = trimmed.indexOf("?>")
        end >= 0 && loop(trimmed.drop(end + 2))
      else if XmlSyntax.startsWithDoctype(trimmed, 0) then
        val hit: Int = XmlSyntax.findUnquoted(trimmed, XmlSyntax.DoctypeOpen.length, '[', '>')
        hit >= 0 && trimmed.drop(hit).startsWith("[")
      else false
    loop(text)

  private def scanHtml(text: String): Boolean =
    def loop(rest: String): Boolean =
      val trimmed: String = rest.dropWhile(_ <= ' ')
      if trimmed.startsWith("<!--") then loop(trimmed.drop(htmlCommentEnd(trimmed)))
      else if trimmed.startsWith("<?") then loop(trimmed.drop(htmlPiEnd(trimmed)))
      else if XmlSyntax.startsWithDoctype(trimmed, 0) then
        val hit: Int = XmlSyntax.findUnquoted(trimmed, XmlSyntax.DoctypeOpen.length, '[', '>')
        if hit >= 0 && trimmed.drop(hit).startsWith("[") then true
        else
          val end: Int = XmlSyntax.findUnquoted(trimmed, XmlSyntax.DoctypeOpen.length, '>')
          end >= 0 && loop(trimmed.drop(end + 1))
      else if trimmed.startsWith("<!") then
        val close: Int = trimmed.indexOf('>')
        close >= 0 && loop(trimmed.drop(close + 1))
      else false
    loop(text)

  /** jsoup 1.24.1 `CommentStart` closes `<!-->`; `CommentStartDash` closes `<!--->`.
    * `CommentEnd` closes `-->`; `CommentEndBang` also closes `--!>`.
    */
  private def htmlCommentEnd(text: String): Int =
    val afterOpen: String = text.drop(4)
    if afterOpen.startsWith(">") then 5
    else if afterOpen.startsWith("->") then 6
    else
      val dash: Int = text.indexOf("-->", 4)
      val bang: Int = text.indexOf("--!>", 4)
      (dash, bang) match
        case (-1, -1) => text.length
        case (-1, end) => end + 4
        case (end, -1) => end + 3
        case (dashEnd, bangEnd) => if bangEnd < dashEnd then bangEnd + 4 else dashEnd + 3

  /** jsoup 1.24.1 HTML `ProcessingInstructionData` closes at `>` as well as `?>`. */
  private def htmlPiEnd(text: String): Int =
    val close: Int = text.indexOf('>', 2)
    if close < 0 then text.length else close + 1

  private def isXmlWhitespace(c: Char): Boolean =
    c == ' ' || c == '\t' || c == '\n' || c == '\r'
