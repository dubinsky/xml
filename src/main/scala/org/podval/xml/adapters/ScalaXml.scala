package org.podval.xml.adapters

import org.podval.xml.{XmlAst, XmlName, XmlNamespace, XmlNs}
import scala.xml.{Atom, Attribute, Comment, Elem, EntityRef, Group, MetaData, NamespaceBinding, NodeSeq, PCData,
  PrefixedAttribute, ProcInstr, Text, TopScope, Unparsed}

// XML AST for Scala XML.
// `import org.podval.xml.adapters.ScalaXml` and `import ScalaXml.given` to convert
// (`element.to[ScalaXml.Element]`).
// `NodeSeq.to` shadows the extension; use `ScalaXml.converted`.
// Decode a Scala XML tree with `ScalaXml.converted` when `NodeSeq.to` would
// shadow `element.to[Xml.Element]`.
object ScalaXml extends XmlAst[Elem]:
  given ScalaXml.type = this

  override type Node = scala.xml.Node

  override def text(text: String): Node = Text(text)

  override def cdata(text: String): Node = PCData(text)

  override def comment(text: String): Option[Node] = Some(Comment(text))

  override def processingInstruction(target: String, data: String): Option[Node] = Some(ProcInstr(target, data))

  override def element(
    name: XmlName,
    attributes: Seq[(XmlName, String)],
    children: Nodes
  ): Element =
    val boundName: XmlName =
      if name.uri.isDefined then name else XmlNs.bindForeign(name, attributes, isAttribute = false)
    val boundAttrs: Seq[(XmlName, String)] = attributes
      .filterNot((attr, _) => attr.isXmlnsDeclaration)
      .map: (attr, value) =>
        val bound: XmlName =
          if attr.uri.isDefined then attr else XmlNs.bindForeign(attr, attributes, isAttribute = true)
        bound -> value
    Elem(
      prefix = boundName.prefix.filter(_.nonEmpty).orNull,
      label = boundName.localName,
      attributes = toMetaData(boundAttrs),
      scope = toScope(boundName, boundAttrs),
      minimizeEmpty = false,
      child = children*
    )

  override def foldNode[A](
    node: Node,
    element: Element => A,
    text: String => A,
    cdata: String => A,
    comment: String => A,
    processingInstruction: (String, String) => A,
    unknown: => A
  ): A = node match
    case elem: Elem => element(elem)
    case value: Text => text(value.data)
    case value: PCData => cdata(value.data)
    case value: Comment => comment(value.commentText)
    case value: ProcInstr => processingInstruction(value.target, value.proctext)
    case value: Unparsed => text(value.data)
    case value: EntityRef => text(value.text)
    case value: Atom[?] => text(value.data.toString)
    case _ => unknown

  override def nameOf(element: Element): XmlName = fromScope(
    element.scope,
    element.prefix,
    element.label,
    isAttribute = false
  )

  // Group.child throws. Flatten Group.nodes, including a nested Group.
  override def childrenOf(element: Element): Nodes = flattenChildren(element.child)

  private def flattenChildren(nodes: Seq[scala.xml.Node]): Seq[scala.xml.Node] =
    nodes.flatMap:
      case group: Group => flattenChildren(group.nodes)
      case node => Seq(node)

  override def attributesOf(element: Element): Seq[(XmlName, String)] = element.attributes.toSeq.map(attribute => (
    fromScope(
      element.scope,
      attribute match
        case prefixed: PrefixedAttribute => prefixed.pre
        case _ => null,
      attribute.key,
      isAttribute = true
    ),
    NodeSeq.fromSeq(attribute.value).text
  ))

  // scala.xml rejects prefix ""; unprefixed names use null.
  private def toMetaData(attributes: Seq[(XmlName, String)]): MetaData = attributes.foldRight(scala.xml.Null: MetaData):
    case ((name, value), next) =>
      Attribute(name.prefix.filter(_.nonEmpty).orNull, name.localName, value, next)

  private def fromScope(
    scope: NamespaceBinding,
    prefix: String,
    local: String,
    isAttribute: Boolean
  ): XmlName =
    val p: Option[String] = Option(prefix).filter(_.nonEmpty)
    val inScope: Option[String] =
      if isAttribute && p.isEmpty then None
      else Option(scope.getURI(p.orNull)).filter(uri => uri != null && uri.nonEmpty)
    val namespace: Option[String] = XmlNamespace.resolve(p, local, isAttribute, inScope)
    XmlName(local, XmlNamespace.of(p, namespace))

  // Bindings come from expanded names. The foreign scope is the declaration.
  private def toScope(
    name: XmlName,
    attributes: Seq[(XmlName, String)]
  ): NamespaceBinding =
    (name +: attributes.map(_._1)).foldLeft(xmlScope)(bind)

  private val xmlScope: NamespaceBinding = NamespaceBinding(
    XmlNamespace.xml.prefix.orNull,
    XmlNamespace.xml.uri,
    TopScope
  )

  private def bind(
    scope: NamespaceBinding,
    name: XmlName
  ): NamespaceBinding = name.uri match
    case None => scope
    case Some(_) if name.isXmlnsDeclaration => scope
    case Some(uri) =>
      val prefix: String = name.prefix.filter(_.nonEmpty).orNull
      if Option(scope.getURI(prefix)).contains(uri)
      then scope
      else NamespaceBinding(prefix, uri, scope)
