package org.podval.xml

/** Element operations. The algorithms live here, on the owned tree. */
private[xml] trait XmlElementApi:
  this: XmlNode.Element =>

  /** Element children. */
  def childElements: Seq[XmlNode.Element] = getChildren.flatMap(_.asElement)

  /** Replaces the element name. The new name is resolved with `XmlNs()`.
    * Children keep their URIs. `rename("div")` yields an unprefixed name with no URI.
    */
  def rename(name: String): XmlNode.Element = Xml.withName(this, name)

  def rename(ns: XmlNs, name: String): XmlNode.Element =
    XmlNs.rejectXmlns(name)
    Xml.element(ns.name(name, isAttribute = false), getAttributes, getChildren)

  def renameKeepingClass(name: String): XmlNode.Element =
    addClass(getName.localName).rename(name)

  def renameKeepingClass(ns: XmlNs, name: String): XmlNode.Element =
    addClass(getName.localName).rename(ns, name)

  def isA: Boolean = isElement(XmlElement.A)

  /** rebuilds this element in another [[XmlAst]]. A foreign tree converts first. */
  def to[TO](using XmlAst[TO]): TO = Xml.converted(this)

  def getTextOpt: Option[String] = Option.when(getChildren.nonEmpty)(getText)

  def flatMapElements[A](f: XmlNode.Element => Seq[A]): Seq[A] = childElements.flatMap(f)

  def updateChildren(f: Seq[XmlNode] => Seq[XmlNode]): XmlNode.Element =
    setChildren(f(getChildren))

  /** Replaces every attribute. An `xmlns*` pair is rejected. */
  def setAttributes(attributes: Seq[(XmlName, String)]): XmlNode.Element =
    Xml.withAttributes(this, attributes)

  def setAttributes(ns: XmlNs, attributes: Seq[(String, String)]): XmlNode.Element =
    attributes.foreach((name, _) => XmlNs.rejectXmlns(name))
    setAttributes(attributes.map: (name, value) =>
      getAttributes.map(_._1).find(_.qName == XmlName.parseQName(name).qName)
        .getOrElse(ns.name(name, isAttribute = true)) -> value
    )

  /** Clark identity: local name plus URI, prefix ignored. `get(XmlAttribute.Id)` does not see `xml:id`.
    * See [[XmlName.is(XmlAttribute)]] and [[XmlName.sameAs]].
    */
  def get(attribute: XmlAttribute): Option[String] =
    XmlNs.rejectXmlns(attribute.name)
    getAttributes.collectFirst:
      case (n, v) if n.is(attribute) => v

  /** Exact qualified name. `get("id")` does not see `xml:id`. Clark identity is `get(XmlAttribute)`. */
  def get(attribute: String): Option[String] =
    XmlNs.rejectXmlns(attribute)
    getAttributes.collectFirst:
      case (n, v) if n.qName == attribute => v

  /** Trimmed [[get]]. A missing, empty, or whitespace-only value is `None`.
    * Clark identity: `getNonEmpty(XmlAttribute.Id)` does not see `xml:id`.
    */
  def getNonEmpty(attribute: XmlAttribute): Option[String] =
    get(attribute).map(_.trim).filter(_.nonEmpty)

  /** Trimmed [[get]]. A missing, empty, or whitespace-only value is `None`.
    * Exact qualified name: `getNonEmpty("id")` does not see `xml:id`.
    */
  def getNonEmpty(attribute: String): Option[String] =
    get(attribute).map(_.trim).filter(_.nonEmpty)

  /** Writes the attribute. An `xmlns*` name is rejected. */
  def set(attribute: XmlAttribute, value: String): XmlNode.Element =
    XmlNs.rejectXmlns(attribute.name)
    Xml.withAttribute(this, attribute.name, value)

  /** Writes the attribute. An `xmlns*` name is rejected. */
  def set(attribute: String, value: String): XmlNode.Element =
    XmlNs.rejectXmlns(attribute)
    Xml.withAttribute(this, attribute, value)

  def set(ns: XmlNs, attribute: String, value: String): XmlNode.Element =
    XmlNs.rejectXmlns(attribute)
    val name: XmlName =
      getAttributes.map(_._1).find(_.qName == XmlName.parseQName(attribute).qName)
        .getOrElse(ns.name(attribute, isAttribute = true))
    Xml.withAttribute(this, name, value)

  /** `Some` writes the value. `None` leaves the current value unchanged.
    * Drop the attribute with [[remove]].
    */
  def set(attribute: XmlAttribute, value: Option[String]): XmlNode.Element =
    XmlNs.rejectXmlns(attribute.name)
    value.fold(this)(set(attribute, _))

  /** `Some` writes the value. `None` leaves the current value unchanged.
    * Drop the attribute with [[remove]].
    */
  def set(attribute: String, value: Option[String]): XmlNode.Element =
    XmlNs.rejectXmlns(attribute)
    value.fold(this)(set(attribute, _))

  /** Drops the attribute. An `xmlns*` name is rejected. */
  def remove(attribute: XmlAttribute): XmlNode.Element =
    XmlNs.rejectXmlns(attribute.name)
    Xml.withoutAttribute(this, attribute.name)

  /** Drops the attribute. An `xmlns*` name is rejected. */
  def remove(attribute: String): XmlNode.Element =
    XmlNs.rejectXmlns(attribute)
    Xml.withoutAttribute(this, attribute)

  def remove(ns: XmlNs, attribute: String): XmlNode.Element =
    XmlNs.rejectXmlns(attribute)
    val parsed: XmlName = XmlName.parseQName(attribute)
    getAttributes.map(_._1).find(_.qName == parsed.qName).fold(this)(Xml.withoutAttribute(this, _))

  /** HTML `id` only. Does not see `xml:id`. */
  def getId: Option[String] = get(XmlAttribute.Id)

  def setId(value: String): XmlNode.Element = set(XmlAttribute.Id, value)

  /** `Some` writes `id`. `None` leaves the current `id` unchanged.
    * Drop `id` with `remove(XmlAttribute.Id)`.
    */
  def setId(value: Option[String]): XmlNode.Element = set(XmlAttribute.Id, value)

  def xmlId: Option[String] =
    getNonEmpty(XmlAttribute.Id)
      .orElse(getNonEmpty(XmlAttribute.XmlId))

  def copyXmlId: XmlNode.Element =
    if getNonEmpty(XmlAttribute.Id).isDefined
    then this
    else setId(xmlId)

  def getHref: Option[String] = get(XmlAttribute.Href)

  def setHref(value: String): XmlNode.Element = set(XmlAttribute.Href, value)

  /** `stopAtCode` defaults to true.
    * An element whose local name is `code`, including `tei:code`, is returned unchanged.
    * The function is not applied and its children are not walked.
    * Pass `false` to enter it. The default stays true.
    */
  def transform(
    transformElement: XmlNode.Element => XmlNode.Element,
    stopAtCode: Boolean = true
  ): XmlNode.Element =
    def loop(element: XmlNode.Element): XmlNode.Element =
      if stopAtCode && element.isNamed(XmlElement.Code.localName) then element else
        val result: XmlNode.Element = transformElement(element)
        result.setChildren(result.getChildren.map(xml => xml.asElement.fold(xml)(loop)))
    loop(this)

  /** `stopAtCode` defaults to true.
    * An element whose local name is `code`, including `tei:code`, is returned unchanged.
    * The function is not applied and its children are not walked.
    * Pass `false` to enter it. The default stays true.
    */
  def rewrite(
    f: (XmlNode.Element, Option[XmlNode.Element]) => Xml.Rewrite,
    stopAtCode: Boolean = true
  ): XmlNode.Element =
    def loop(element: XmlNode.Element, parent: Option[XmlNode.Element]): Seq[XmlNode] =
      if stopAtCode && element.isNamed(XmlElement.Code.localName)
      then Seq(element)
      else f(element, parent) match
        case Xml.Rewrite.Keep(result) =>
          Seq(result.setChildren(descend(result.getChildren, Some(result))))
        case Xml.Rewrite.Replace(nodes) =>
          descend(nodes, parent)
        case Xml.Rewrite.Emit(nodes) =>
          nodes
    def descend(nodes: Seq[XmlNode], parent: Option[XmlNode.Element]): Seq[XmlNode] =
      XmlNode.flatMapNodes(nodes): node =>
        node.asElement.fold(Seq(node))(el => loop(el, parent))
    loop(this, None) match
      case Seq(only) if only.asElement.nonEmpty => only.asElement.get
      case _ => throw XmlError("rewrite must leave exactly one element")

  /** Elements for which `predicate` is true. `stopAtCode` matches [[gather]].
    * The default is true, so a `code` element can match and its descendants are not visited.
    */
  def elements(
    predicate: XmlNode.Element => Boolean,
    stopAtCode: Boolean = true
  ): Seq[XmlNode.Element] =
    gather(el => Option.when(predicate(el))(el), stopAtCode)

  /** `stopAtCode` defaults to true.
    * An element whose local name is `code`, including `tei:code`, is still passed to `gatherElement`.
    * Its children are not visited.
    * Pass `false` to descend.
    */
  def gather[A](
    gatherElement: XmlNode.Element => Option[A],
    stopAtCode: Boolean = true
  ): Seq[A] =
    def loop(element: XmlNode.Element): Seq[A] =
      val fromElement: Option[A] = gatherElement(element)
      val fromChildren: Seq[A] =
        if stopAtCode && element.isNamed(XmlElement.Code.localName)
        then Seq.empty
        else element.flatMapElements(loop)
      fromElement.toSeq ++ fromChildren
    loop(this)

  /** Same as [[gather]]: a `code` element, including `tei:code`, is visited and its children are not. */
  def gatherWithContext[A](
    gatherElement: (XmlNode.Element, Option[XmlNode.Element]) => Option[A],
    isContext: XmlNode.Element => Boolean,
    stopAtCode: Boolean = true
  ): Seq[A] =
    def loop(element: XmlNode.Element, context: Option[XmlNode.Element]): Seq[A] =
      val fromElement: Option[A] = gatherElement(element, context)
      val fromChildren: Seq[A] =
        if stopAtCode && element.isNamed(XmlElement.Code.localName) then Seq.empty else
          val contextNew: Option[XmlNode.Element] = if isContext(element) then Some(element) else context
          element.flatMapElements(loop(_, contextNew))
      fromElement.toSeq ++ fromChildren
    loop(this, None)

  def gatherWithParent[A](
    gatherElement: (XmlNode.Element, Option[XmlNode.Element]) => Option[A],
    stopAtCode: Boolean = true
  ): Seq[A] =
    gatherWithContext(gatherElement, _ => true, stopAtCode)

  def convertText(converter: String => Seq[XmlNode]): XmlNode.Element =
    setChildren(XmlNode.flatMapNodes(getChildren)(xml => xml.asText.fold(Seq(xml))(converter)))

  def copyAttribute(from: String, to: String): XmlNode.Element =
    get(from).fold(this)(set(to, _))

  /** First element, starting at this element, whose [[xmlId]] is `id`.
    * Matches a non-empty `id`, otherwise a non-empty `xml:id`.
    * [[getId]] stays the HTML `id` only.
    * Descendants of `code`, including `tei:code`, are skipped, the same as
    * [[gather]] with the default `stopAtCode`. An id on the `code` element
    * itself is still found.
    */
  def getById(id: String): Option[XmlNode.Element] =
    gather(el => Option.when(el.xmlId.contains(id))(el)).headOption

  def isInclude: Boolean =
    getName.isInclude &&
    get(XmlAttribute.Href).exists(_.trim.nonEmpty)

  def childrenNamed(name: String): Seq[XmlNode.Element] = childElements.filter(_.isNamed(name))

  /** First [[childrenNamed]]. */
  def childNamed(name: String): Option[XmlNode.Element] = childrenNamed(name).headOption

  def getClasses: Seq[String] = get(XmlAttribute.CssClass)
    .fold(Seq.empty)(_
      .split("[ \\t\\n\\f\\r]+")
      .toIndexedSeq
      .filter(_.nonEmpty)
    )

  def setClasses(values: Seq[String]): XmlNode.Element = set(XmlAttribute.CssClass, values.mkString(" "))

  def has(cssClass: CssClass): Boolean = hasClass(cssClass.name)

  def isElement(elem: XmlElement, cssClass: CssClass): Boolean =
    isElement(elem) && has(cssClass)

  def hasClass(cssClass: String): Boolean = getClasses.contains(cssClass)

  def add(cssClass: Option[CssClass]): XmlNode.Element = cssClass.fold(this)(add)

  def add(cssClass: CssClass): XmlNode.Element = addClass(cssClass.name)

  def addClass(cssClass: String): XmlNode.Element =
    val list: Seq[String] = getClasses
    if list.contains(cssClass)
    then this
    else setClasses(list.appended(cssClass))

  def remove(cssClass: CssClass): XmlNode.Element = removeClass(cssClass.name)

  def removeClass(cssClass: String): XmlNode.Element =
    val list: Seq[String] = getClasses
    if !list.contains(cssClass)
    then this
    else setClasses(list.filterNot(_ == cssClass))

  def removeClasses(classes: Set[String]): XmlNode.Element =
    val list: Seq[String] = getClasses
    val remaining: Seq[String] = list.filterNot(classes.contains)
    if remaining.length == list.length
    then this
    else setClasses(remaining)

  def getPrefixedClasses(prefix: String): Seq[String] = getClasses
    .filter(_.startsWith(s"$prefix-"))
    .map(_.drop(prefix.length + 1))
