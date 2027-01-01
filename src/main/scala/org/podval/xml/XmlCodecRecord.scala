package org.podval.xml

import zio.blocks.schema.*
import zio.blocks.schema.binding.*
import zio.blocks.schema.binding.RegisterOffset.RegisterOffset
import zio.blocks.typeid.TypeId
import scala.collection.mutable
import scala.reflect.ClassTag

/** Record codec, field layout, and register load/store. */
private[xml] trait XmlCodecRecord:
  this: XmlCodecDeriver =>

  protected val recursiveRecordCache: ThreadLocal[java.util.HashMap[TypeId[?], Array[FieldInfo]]] =
    new ThreadLocal[java.util.HashMap[TypeId[?], Array[FieldInfo]]]:
      override def initialValue: java.util.HashMap[TypeId[?], Array[FieldInfo]] = new java.util.HashMap

  private[xml] def clearRecursiveRecordCache(): Unit =
    recursiveRecordCache.remove()

  protected final class RecordCodec[A](
    typeId: TypeId[A],
    modifiers: Seq[Modifier.Reflect],
    fieldInfos: Array[FieldInfo],
    constructor: Constructor[A],
    deconstructor: Deconstructor[A],
    xmlTag: Option[XmlTag[Any]]
  ) extends XmlCodec[A]:
    rejectUnknownConfig(modifiers, typeId.name)
    private val recordName: String =
      nameFor(typeId).getOrElse(configuredElementName(typeId.name, Seq.empty, modifiers))
    XmlCodec.requireCodecName(recordName, typeId.fullName)
    xmlTag.foreach(_.names.foreach(name => XmlCodec.requireCodecName(name, typeId.fullName)))
    private val namespace: Option[(String, String)] = namespaceOf(modifiers)
    namespace.foreach: (_, prefix) =>
      if prefix.nonEmpty then XmlCodec.requireCodecName(prefix, s"${typeId.fullName} namespace prefix")
    private val recordNs: XmlNs = namespace match
      case Some((uri, prefix)) if prefix.nonEmpty => XmlNs(prefixes = Map(prefix -> uri))
      case Some((uri, _)) => XmlNs(defaultUri = Some(uri))
      case None => XmlNs.empty
    private val ignoreUnknown: Boolean = configValue(modifiers, XmlCodec.IgnoreUnknown).isDefined
    // Recursive records cache this array before every slot is filled; look up after derivation.
    private lazy val tagField: Option[FieldInfo] = fieldInfos.find(_.kind == FieldKind.Tag)

    override def registeredType: Option[TypeId[?]] = Some(typeId)
    override def explicitElementName: Option[String] = nameFor(typeId)
    override def elementName: String = xmlTag.flatMap(_.names.headOption).getOrElse(recordName)
    override def caseNames: Seq[String] = xmlTag.fold(Seq.empty)(_.names)
    override def isRecordLike: Boolean = true
    override private[xml] def supportsText: Boolean = false

    override def elementNameOf(value: A): String =
      (xmlTag, tagField) match
        case (Some(tag), Some(info)) =>
          val regs: Registers = Registers(deconstructor.usedRegisters)
          deconstructor.deconstruct(regs, 0, value)
          val name: String = tag.toName(info.typeTag.load(regs, info.offset))
          XmlCodec.requireCodecName(name, typeId.fullName)
          if !tag.names.contains(name) then
            throw XmlError(s"${typeId.fullName}: XmlTag.toName returned '$name', which is not in names")
          name
        case _ => recordName

    override def unsafeDecode(element: Xml.Element): A =
      val hasIncludes: Boolean = fieldInfos.exists(_.kind == FieldKind.Include)
      val includeHrefs: Seq[String] =
        if hasIncludes then gatherIncludeHrefs(element)
        else Seq.empty
      val source: Xml.Element =
        if hasIncludes then withoutIncludes(element)
        else element
      val attrs: mutable.LinkedHashMap[XmlName, String] =
        mutable.LinkedHashMap.from(source.getAttributes)
      val nodes: Seq[XmlNode] = source.getChildren
      val available: mutable.BitSet = mutable.BitSet.empty
      nodes.zipWithIndex.foreach: (node, idx) =>
        if node.asElement.isDefined then available += idx
      val regs: Registers = Registers(constructor.usedRegisters)
      val fieldErrorPrefix: String = recordFieldErrorPrefix(element)
      fieldInfos.foreach: info =>
        try
          info.kind match
            case FieldKind.Transient => storeDefault(regs, info)
            case FieldKind.Tag =>
              val name: XmlName = element.getName
              xmlTag.flatMap(tag => tag.fromName(name.localName).orElse(tag.fromName(name.qName))) match
                case Some(k) => info.typeTag.store(regs, info.offset, k)
                case None => throw XmlError(s"Unknown element: ${name.qName}")
            case FieldKind.Text =>
              val text: String = characterData(element)
              val value: Any =
                if info.optional then
                  if text.isEmpty then None else Some(info.codec.unsafeDecodeText(text))
                else if text.isEmpty then info.defaultValue.getOrElse(throw XmlError("Missing text content"))
                else info.codec.unsafeDecodeText(text)
              info.typeTag.store(regs, info.offset, value)
            case FieldKind.Attribute(_) =>
              // Clark identity when a URI is known (unprefixed, reserved, fallback, or record namespace).
              // Fall back to qName only when a prefixed field has no known URI.
              def takesAttribute(key: XmlName, attrName: String): Boolean =
                val wanted: XmlName = recordNs.name(attrName, isAttribute = true)
                key.sameAs(wanted) || (wanted.uri.isEmpty && attrName.contains(':') && key.matches(attrName))
              val matched: Seq[(XmlName, String)] = attrs.iterator.collect:
                case (key, value) if info.attrNames.exists(takesAttribute(key, _)) => (key, value)
              .toSeq
              matched match
                case Seq((_, raw)) =>
                  val taken: XmlName = matched.head._1
                  attrs.filterInPlace((name, _) => name != taken)
                  val decoded: Any = info.codec.unsafeDecodeText(raw)
                  info.typeTag.store(regs, info.offset, if info.optional then Some(decoded) else decoded)
                case Seq() =>
                  if info.optional then info.typeTag.store(regs, info.offset, None)
                  else info.defaultValue match
                    case Some(dv) => info.typeTag.store(regs, info.offset, dv)
                    case None =>
                      throw XmlError(s"Missing required attribute: ${info.attrNames.mkString("|")}")
                case many =>
                  throw XmlError(s"Attribute matches ${many.map(_._1.qName).mkString(", ")}")
            case FieldKind.Include =>
              storeSeq(regs, info, includeHrefs)
            case FieldKind.Child =>
              val matched: Seq[(Xml.Element, Int)] = nodes.zipWithIndex.flatMap: (node, nodeIdx) =>
                if !available.contains(nodeIdx) then None
                else node.asElement.filter(el => el.getName.matchesAny(info.itemNames)).map(_ -> nodeIdx)
              if info.bindsFieldValue then
                matched.headOption match
                  case Some((el, nodeIdx)) =>
                    available -= nodeIdx
                    info.typeTag.store(regs, info.offset, info.codec.unsafeDecode(el))
                  case None if info.optional => info.typeTag.store(regs, info.offset, None)
                  case None if info.sequence => storeSeq(regs, info, Seq.empty)
                  case None =>
                    throw XmlError(s"Missing required element: ${info.itemNames.mkString("|")}")
              else if info.sequence then
                val decodedItems: Seq[Any] = matched.map: (el, nodeIdx) =>
                  available -= nodeIdx
                  info.codec.unsafeDecode(el)
                storeSeq(regs, info, decodedItems)
              else if info.optional then
                matched.headOption match
                  case Some((el, nodeIdx)) =>
                    available -= nodeIdx
                    info.typeTag.store(regs, info.offset, Some(info.codec.unsafeDecode(el)))
                  case None => info.typeTag.store(regs, info.offset, None)
              else
                matched.headOption match
                  case Some((el, nodeIdx)) =>
                    available -= nodeIdx
                    info.typeTag.store(regs, info.offset, info.codec.unsafeDecode(el))
                  case None =>
                    info.defaultValue match
                      case Some(dv) => info.typeTag.store(regs, info.offset, dv)
                      case None => throw XmlError(s"Missing required element: ${info.itemNames.mkString("|")}")
        catch
          case e: XmlError => throw XmlError(s"$fieldErrorPrefix: ${info.fieldName}: ${e.getMessage}", e)

      if !ignoreUnknown then
        val leftoverAttrs: Seq[String] =
          attrs.keys.iterator.filterNot(_.isXmlnsDeclaration).map(_.qName).toSeq
        if leftoverAttrs.nonEmpty then
          throw XmlError(s"$fieldErrorPrefix: Unparsed attributes: ${leftoverAttrs.mkString(", ")}")
        val leftoverElements: Seq[String] = nodes.zipWithIndex.flatMap: (node, nodeIdx) =>
          if available.contains(nodeIdx) then node.asElement.map(_.getName.qName) else None
        if leftoverElements.nonEmpty then
          throw XmlError(s"$fieldErrorPrefix: Unparsed elements: ${leftoverElements.mkString(", ")}")
        val leftoverText: Boolean = nodes.exists: node =>
          node.asElement.isEmpty &&
            node.asAtom.exists(_.trim.nonEmpty) &&
            !fieldInfos.exists(_.kind == FieldKind.Text)
        if leftoverText then throw XmlError(s"$fieldErrorPrefix: Unparsed character content")
      constructor.construct(regs, 0)

    override def encodeNamed(name: String, value: A): Xml.Element =
      XmlCodec.requireCodecName(name, typeId.fullName)
      val regs: Registers = Registers(deconstructor.usedRegisters)
      deconstructor.deconstruct(regs, 0, value)
      val attributes: mutable.ArrayBuffer[(XmlName, String)] = mutable.ArrayBuffer.empty
      val children: mutable.ArrayBuffer[XmlNode] = mutable.ArrayBuffer.empty
      fieldInfos.foreach: info =>
        if !info.skipEncode then info.kind match
          case FieldKind.Transient => ()
          case FieldKind.Tag => ()
          case FieldKind.Text =>
            encodedText(regs, info).filter(_.nonEmpty).foreach(text => children += Xml.text(text))
          case FieldKind.Attribute(attrName) =>
            encodedText(regs, info).foreach: value =>
              attributes += recordNs.name(attrName, isAttribute = true) -> value
          case FieldKind.Include =>
            loadItems(regs, info).map(_.asInstanceOf[String]).filter(_.nonEmpty).foreach: href =>
              children += Xml.element(
                XmlName("include", Some(XmlNamespace.xinclude)),
                Seq(XmlName.parse("href", isAttribute = true) -> href),
                Seq.empty
              )
          case FieldKind.Child =>
            def appendItem(item: Any): Unit =
              val encoded: Xml.Element =
                if info.codec.caseNames.nonEmpty then info.codec.encode(item)
                else info.codec.encodeNamed(info.itemNames.head, item)
              children += primitiveInRecordContext(info.codec, encoded, namespace)
            if info.bindsFieldValue then
              val value: Any = info.typeTag.load(regs, info.offset)
              def appendField(fieldValue: Any): Unit =
                val encoded: Xml.Element =
                  if info.codec.caseNames.nonEmpty then info.codec.encode(fieldValue)
                  else info.codec.encodeNamed(info.itemNames.head, fieldValue)
                children += primitiveInRecordContext(info.codec, encoded, namespace)
              if info.optional then value match
                case None => ()
                case present => appendField(present)
              else appendField(value)
            else loadItems(regs, info).foreach(appendItem)
      val parsedName: XmlName = XmlName.parseQName(name)
      val expandedName: XmlName = namespace match
        case Some((uri, prefix)) if prefix.nonEmpty && parsedName.prefix.isEmpty =>
          XmlName(parsedName.localName, Some(XmlNamespace(uri, Some(prefix))))
        case Some((uri, _)) if parsedName.prefix.isEmpty =>
          XmlName(parsedName.localName, Some(XmlNamespace(uri, None)))
        case Some((uri, prefix)) =>
          val p: String = parsedName.prefix.get
          if prefix != p then
            throw XmlError(
              s"Cannot encode ${typeId.name} as '$name': prefix '$p' conflicts with configured prefix '$prefix' for $uri"
            )
          parsedName.copy(namespace = XmlNamespace.of(parsedName.prefix, Some(uri)))
        case None =>
          recordNs.name(name, isAttribute = false)
      Xml.element(expandedName, attributes.toSeq, children.toSeq)

  private def primitiveInRecordContext(
    codec: XmlCodec[?],
    encoded: Xml.Element,
    namespace: Option[(String, String)]
  ): Xml.Element =
    if !codec.supportsText then encoded
    else namespace match
      case Some((uri, prefix)) if encoded.getName.prefix.isEmpty =>
        val ns: XmlNamespace =
          if prefix.nonEmpty then XmlNamespace(uri, Some(prefix)) else XmlNamespace(uri, None)
        Xml.element(encoded.getName.copy(namespace = Some(ns)), encoded.getAttributes, encoded.getChildren)
      case _ => encoded

  protected def fieldInfo[F[_, _], A](recordTypeId: TypeId[A], field: Term[F, A, ?], offset: RegisterOffset)(using
    F: HasBinding[F],
    D: HasInstance[F]
  ): FieldInfo =
    rejectUnknownConfig(field.modifiers, field.name)
    val reflect: Reflect[F, ?] = field.value
    val optional: Boolean = reflect.isOption
    val innerReflect: Reflect[F, ?] =
      if optional then reflect.optionInnerType.getOrElse(reflect) else reflect
    val optionalSequenceOverride: Option[XmlCodec[Any]] =
      if optional && innerReflect.asSequenceUnknown.isDefined then
        registeredCodec(reflect.typeId) match
          case Some(codec) => Some(codec)
          case None =>
            throw XmlError(s"${recordTypeId.name}.${field.name}: ${codecTypeName(reflect.typeId)} is not supported")
      else None
    val sequenceOfOption: Boolean =
      !optional && innerReflect.asSequenceUnknown.exists(_.sequence.element.isOption)
    val sequenceOfOptionOverride: Option[XmlCodec[Any]] =
      if sequenceOfOption then
        registeredCodec(reflect.typeId) match
          case Some(codec) =>
            val explicitChildName: Boolean =
              configValue(field.modifiers, XmlCodec.Element).exists(_.nonEmpty) ||
                renameOf(field.modifiers).isDefined
            if !codec.isRecordLike && !explicitChildName then
              throw XmlError(
                s"${recordTypeId.name}.${field.name}: registered codec for ${codecTypeName(reflect.typeId)} must be record-like or the field must name the child"
              )
            Some(codec)
          case None =>
            throw XmlError(s"${recordTypeId.name}.${field.name}: ${codecTypeName(reflect.typeId)} is not supported")
      else None
    val (seqParts, itemReflect) =
      if optionalSequenceOverride.isDefined then (None, reflect)
      else (innerReflect.asSequenceUnknown match
        case Some(unknown) =>
          val seq = unknown.sequence
          val ctor = seq.seqConstructor
          val dector = seq.seqDeconstructor
          val classTag: ClassTag[Any] = seq.elemClassTag.asInstanceOf[ClassTag[Any]]
          val parts = SeqParts(
            fromItems = items =>
              val builder = ctor.newBuilder[Any](items.size)(using classTag)
              items.foreach(item => ctor.add(builder, item))
              ctor.result(builder),
            toItems = value =>
              dector.asInstanceOf[SeqDeconstructor[[X] =>> Any]].deconstruct(value)
          )
          // Keep the sequence constructor so a missing registered field can store the empty collection.
          if sequenceOfOptionOverride.isDefined then (Some(parts), reflect)
          else (Some(parts), seq.element)
        case None =>
          (None, innerReflect)): (Option[SeqParts], Reflect[F, ?])
    val codec: XmlCodec[Any] =
      optionalSequenceOverride.orElse(sequenceOfOptionOverride).getOrElse:
        try D.instance(itemReflect.metadata).force.asInstanceOf[XmlCodec[Any]] catch
          case e: XmlError =>
            throw XmlError(s"${recordTypeId.name}.${field.name}: ${e.getMessage}", e)
    val attributeConfig: Option[String] = configValue(field.modifiers, XmlCodec.Attribute)
    // Empty config is not a qName: rename, else the field name. A non-empty value wins over rename.
    def attributeQName(configured: Option[String]): String =
      val name: String = configured.filter(_.nonEmpty).orElse(renameOf(field.modifiers)).getOrElse(field.name)
      XmlCodec.requireCodecName(name, s"${recordTypeId.name}.${field.name}")
      name
    val transient: Boolean = field.modifiers.exists(_.isInstanceOf[Modifier.transient])
    val skipEncode: Boolean =
      transient || field.modifiers.exists(_.isInstanceOf[Modifier.encodeTransient])
    val sequenceField: Boolean =
      seqParts.isDefined || optionalSequenceOverride.isDefined || sequenceOfOptionOverride.isDefined
    val kind: FieldKind =
      if transient then FieldKind.Transient
      else if attributeConfig.isDefined && sequenceField then
        throw XmlError(
          s"${recordTypeId.name}.${field.name}: Attribute is not supported on ${codecTypeName(reflect.typeId)}"
        )
      else if attributeConfig.isDefined && !codec.supportsText then
        throw XmlError(
          s"${recordTypeId.name}.${field.name}: Attribute is not supported on ${codecTypeName(reflect.typeId)}"
        )
      else if configValue(field.modifiers, XmlCodec.Text).isDefined && (sequenceField || !codec.supportsText) then
        throw XmlError(
          s"${recordTypeId.name}.${field.name}: Text is not supported on ${codecTypeName(reflect.typeId)}"
        )
      else if optionalSequenceOverride.isDefined || sequenceOfOptionOverride.isDefined then FieldKind.Child
      else if tagBinding(recordTypeId).exists(_._1 == field.name) then FieldKind.Tag
      else if configValue(field.modifiers, XmlCodec.Include).isDefined then
        if !isIncludeStringSeq(reflect.typeId) then
          throw XmlError(
            s"${recordTypeId.name}.${field.name}: Include requires Seq[String], List[String], or Vector[String], found ${codecTypeName(reflect.typeId)}"
          )
        FieldKind.Include
      else if attributeConfig.isDefined then FieldKind.Attribute(attributeQName(attributeConfig))
      else if configValue(field.modifiers, XmlCodec.Text).isDefined then FieldKind.Text
      else if configValue(field.modifiers, XmlCodec.Element).isDefined then FieldKind.Child
      // Reflect.Wrapper (identity Xml.Element) does not override asPrimitive. Sequences stay children.
      else if seqParts.isEmpty && itemReflect.asPrimitive.isDefined then FieldKind.Attribute(attributeQName(None))
      else FieldKind.Child
    val itemName: String =
      configValue(field.modifiers, XmlCodec.Element).filter(_.nonEmpty)
        .orElse(renameOf(field.modifiers))
        .getOrElse:
          if codec.caseNames.nonEmpty then field.name
          else if codec.isIdentity then field.name
          else if codec.isRecordLike then codec.elementName
          else field.name
    val aliases: Seq[String] = field.modifiers.collect { case Modifier.alias(name) => name }
    XmlCodec.requireCodecName(itemName, s"${recordTypeId.name}.${field.name}")
    aliases.foreach(name => XmlCodec.requireCodecName(name, s"${recordTypeId.name}.${field.name}"))
    val itemNames: Seq[String] =
      if codec.caseNames.nonEmpty then codec.caseNames else (itemName +: aliases).distinct
    itemNames.foreach(name => XmlCodec.requireCodecName(name, s"${recordTypeId.name}.${field.name}"))
    val attrNames: Seq[String] = kind match
      case FieldKind.Attribute(name) => (name +: aliases).distinct
      case _ => Seq.empty
    FieldInfo(
      fieldName = field.name,
      kind = kind,
      skipEncode = skipEncode,
      optional = optional,
      codec = codec,
      itemNames = itemNames,
      attrNames = attrNames,
      defaultValue = reflect.getDefaultValue,
      offset = offset,
      typeTag = registerKind(reflect),
      seqParts = seqParts,
      bindsFieldValue = optionalSequenceOverride.isDefined || sequenceOfOptionOverride.isDefined
    )

  protected def buildSeq(info: FieldInfo, items: Seq[Any]): Any =
    info.seqParts match
      case Some(parts) => parts.fromItems(items)
      case None => throw XmlError(s"${info.fieldName}: not a sequence")

  protected def deconstructSeq(info: FieldInfo, value: Any): Iterator[Any] =
    info.seqParts match
      case Some(parts) => parts.toItems(value)
      case None => throw XmlError(s"${info.fieldName}: not a sequence")

  protected def storeSeq(regs: Registers, info: FieldInfo, items: Seq[Any]): Unit =
    val seqValue: Any = buildSeq(info, items)
    info.typeTag.store(
      regs,
      info.offset,
      if info.optional then
        if items.isEmpty then None else Some(seqValue)
      else seqValue
    )

  protected def encodedText(regs: Registers, info: FieldInfo): Option[String] =
    val loaded: Any = info.typeTag.load(regs, info.offset)
    if info.optional then loaded.asInstanceOf[Option[Any]].map(info.codec.encodeText)
    else Some(info.codec.encodeText(loaded))

  protected def loadItems(regs: Registers, info: FieldInfo): Iterator[Any] =
    val loaded: Any = info.typeTag.load(regs, info.offset)
    if info.optional then
      loaded.asInstanceOf[Option[Any]] match
        case Some(value) =>
          if info.sequence then deconstructSeq(info, value) else Iterator(value)
        case None => Iterator.empty
    else if info.sequence then deconstructSeq(info, loaded)
    else Iterator(loaded)

  protected def storeDefault(regs: Registers, info: FieldInfo): Unit =
    info.defaultValue match
      case Some(value) => info.typeTag.store(regs, info.offset, value)
      case None if info.optional => info.typeTag.store(regs, info.offset, None)
      case None if info.sequence => storeSeq(regs, info, Seq.empty)
      case None => throw XmlError(s"${info.fieldName}: @Modifier.transient requires a default value")

  protected def codecTypeName(typeId: TypeId[?]): String =
    val shown: String = typeId.toString
    if shown.contains("[") then shown else typeId.fullName

  protected def isIncludeStringSeq(typeId: TypeId[?]): Boolean =
    typeId.isEquivalentTo(TypeId.of[Seq[String]]) ||
      typeId.isEquivalentTo(TypeId.of[List[String]]) ||
      typeId.isEquivalentTo(TypeId.of[Vector[String]])

  protected def rejectAmbiguousBindings(recordName: String, fieldInfos: Array[FieldInfo]): Unit =
    val attributes: Seq[FieldInfo] = fieldInfos.toSeq.filter:
      case info => info.kind match
        case FieldKind.Attribute(_) => true
        case _ => false
    attributes
      .flatMap(info => info.attrNames.map(name => name -> info))
      .groupBy(_._1)
      .foreach: (qName, group) =>
        val fields: Seq[FieldInfo] = group.map(_._2).distinct
        if fields.length > 1 then
          throw XmlError(
            s"$recordName: fields ${fields.map(_.fieldName).mkString(", ")} bind the same attribute $qName"
          )
    val texts: Seq[FieldInfo] = fieldInfos.toSeq.filter(_.kind == FieldKind.Text)
    if texts.length > 1 then
      throw XmlError(s"$recordName: fields ${texts.map(_.fieldName).mkString(", ")} are Text")
    val includes: Seq[FieldInfo] = fieldInfos.toSeq.filter(_.kind == FieldKind.Include)
    if includes.length > 1 then
      throw XmlError(s"$recordName: fields ${includes.map(_.fieldName).mkString(", ")} are Include")
    val children: Seq[FieldInfo] = fieldInfos.toSeq.filter(_.kind == FieldKind.Child)
    children.zipWithIndex.foreach: (earlier, index) =>
      if earlier.sequence && !earlier.bindsFieldValue then
        children.drop(index + 1).foreach: later =>
          overlappingChildNames(earlier.itemNames, later.itemNames).foreach: (leftName, rightName) =>
            val shared: String =
              if leftName == rightName then s"the same child $leftName"
              else s"overlapping children $leftName and $rightName"
            throw XmlError(s"$recordName: fields ${earlier.fieldName}, ${later.fieldName} bind $shared")

  /** One element can match both patterns. `XmlName.matches` is directional:
    * `tei:item` matches `item`, and `item` does not match `tei:item`.
    */
  private def overlappingChildNames(left: Seq[String], right: Seq[String]): Option[(String, String)] =
    left.iterator.flatMap: leftName =>
      right.iterator.collect:
        case rightName if childNamesOverlap(leftName, rightName) => (leftName, rightName)
    .nextOption()

  private def childNamesOverlap(left: String, right: String): Boolean =
    if left == right then true
    else
      val leftLocal: Option[String] = qNameLocal(left)
      val rightLocal: Option[String] = qNameLocal(right)
      (leftLocal, rightLocal) match
        case (None, Some(local)) => local == left
        case (Some(local), None) => local == right
        case _ => false

  private def qNameLocal(name: String): Option[String] =
    val (_, rest) = name.span(_ != ':')
    Option.when(rest.nonEmpty)(rest.drop(1))

  protected def rejectUnknownConfig(modifiers: Seq[Modifier], where: String): Unit =
    val unknown: Seq[String] = modifiers.collect:
      case Modifier.config(key, _) if !XmlCodec.configKeys.contains(key) => key
    if unknown.nonEmpty then throw XmlError(s"Unknown XmlCodec config on $where: ${unknown.mkString(", ")}")

  protected def characterData(element: Xml.Element): String =
    element.getChildren.flatMap(_.asAtom).mkString.trim

  /** `language ident="he"` when an identifier attribute is present; otherwise the element qName. */
  private def recordFieldErrorPrefix(element: Xml.Element): String =
    val qName: String = element.getName.qName
    Seq("id", "xml:id", "n", "ident").collectFirst(Function.unlift: (attr: String) =>
      element.get(attr).filter(_.nonEmpty).map(value => s"""$qName $attr="$value"""")
    ).getOrElse(qName)

  private def gatherIncludeHrefs(element: Xml.Element): Seq[String] =
    element.gather(
      el =>
        if el.isInclude then el.get(XmlAttribute.Href).map(_.trim).filter(_.nonEmpty)
        else None,
      stopAtCode = false
    )

  /** Drop harvested `xi:include` descendants so child codecs do not see them. */
  private def withoutIncludes(element: Xml.Element): Xml.Element =
    element.setChildren(element.getChildren.flatMap: node =>
      node.asElement match
        case Some(child) if child.isInclude => Seq.empty
        case Some(child) => Seq(withoutIncludes(child))
        case None => Seq(node)
    )

  protected def configValue(modifiers: Seq[Modifier], key: String): Option[String] =
    modifiers.collectFirst { case Modifier.config(`key`, value) => value }

  protected def renameOf(modifiers: Seq[Modifier.Term]): Option[String] =
    modifiers.collectFirst { case Modifier.rename(name) => name }

  /** Class name with a trailing `Dto` removed and the first character lower-cased.
    * `ChapterDto` is `chapter`. Two leading capitals stay (`URL` stays `URL`).
    */
  private[xml] def defaultElementName(typeName: String): String =
    val stripped: String =
      if typeName.endsWith("Dto") && typeName.length > 3 then typeName.dropRight(3) else typeName
    if stripped.length >= 2 && stripped.head.isUpper && stripped.tail.head.isUpper then stripped
    else if stripped.nonEmpty && stripped.head.isUpper then s"${stripped.head.toLower}${stripped.tail}"
    else stripped

  protected def configuredElementName(
    defaultName: String,
    termModifiers: Seq[Modifier.Term],
    reflectModifiers: Seq[Modifier.Reflect]
  ): String =
    configValue(termModifiers, XmlCodec.Element).filter(_.nonEmpty)
      .orElse(renameOf(termModifiers))
      .orElse(configValue(reflectModifiers, XmlCodec.Element).filter(_.nonEmpty))
      .getOrElse(defaultElementName(defaultName))

  /** `@Modifier.config(XmlCodec.NamespaceUri, uri)` and optional
    * `@Modifier.config(XmlCodec.NamespacePrefix, prefix)`. An empty prefix is
    * the default namespace.
    */
  protected def namespaceOf(modifiers: Seq[Modifier.Reflect]): Option[(String, String)] =
    configValue(modifiers, XmlCodec.NamespaceUri).map: uri =>
      (uri, configValue(modifiers, XmlCodec.NamespacePrefix).getOrElse(""))

  protected def registerKind[F[_, _], A](reflect: Reflect[F, A]): RegisterKind =
    reflect.asPrimitive match
      case Some(primitive) => primitiveKind(primitive.primitiveType)
      case None => RegisterKind.Object

  private def primitiveKind(primitiveType: PrimitiveType[?]): RegisterKind =
    primitiveType match
      case _: PrimitiveType.Unit.type => RegisterKind.Unit
      case _: PrimitiveType.Boolean => RegisterKind.Boolean
      case _: PrimitiveType.Byte => RegisterKind.Byte
      case _: PrimitiveType.Char => RegisterKind.Char
      case _: PrimitiveType.Short => RegisterKind.Short
      case _: PrimitiveType.Float => RegisterKind.Float
      case _: PrimitiveType.Int => RegisterKind.Int
      case _: PrimitiveType.Double => RegisterKind.Double
      case _: PrimitiveType.Long => RegisterKind.Long
      case _: PrimitiveType.String => RegisterKind.Object
      case _: PrimitiveType.BigInt => RegisterKind.Object
      case _: PrimitiveType.BigDecimal => RegisterKind.Object
      case _: PrimitiveType.DayOfWeek => RegisterKind.Object
      case _: PrimitiveType.Duration => RegisterKind.Object
      case _: PrimitiveType.Instant => RegisterKind.Object
      case _: PrimitiveType.LocalDate => RegisterKind.Object
      case _: PrimitiveType.LocalDateTime => RegisterKind.Object
      case _: PrimitiveType.LocalTime => RegisterKind.Object
      case _: PrimitiveType.Month => RegisterKind.Object
      case _: PrimitiveType.MonthDay => RegisterKind.Object
      case _: PrimitiveType.OffsetDateTime => RegisterKind.Object
      case _: PrimitiveType.OffsetTime => RegisterKind.Object
      case _: PrimitiveType.Period => RegisterKind.Object
      case _: PrimitiveType.Year => RegisterKind.Object
      case _: PrimitiveType.YearMonth => RegisterKind.Object
      case _: PrimitiveType.ZoneId => RegisterKind.Object
      case _: PrimitiveType.ZoneOffset => RegisterKind.Object
      case _: PrimitiveType.ZonedDateTime => RegisterKind.Object
      case _: PrimitiveType.UUID => RegisterKind.Object
      case _: PrimitiveType.Currency => RegisterKind.Object

  protected enum RegisterKind derives CanEqual:
    case Int, Long, Float, Double, Boolean, Byte, Char, Short, Unit, Object

    /** Shared by a pair of cases. The setter below is not shared. */
    def step: RegisterOffset = this match
      case Int | Float => RegisterOffset.incrementFloatsAndInts(0L)
      case Long | Double => RegisterOffset.incrementDoublesAndLongs(0L)
      case Boolean | Byte => RegisterOffset.incrementBooleansAndBytes(0L)
      case Char | Short => RegisterOffset.incrementCharsAndShorts(0L)
      case Unit => 0L
      case Object => RegisterOffset.incrementObjects(0L)

    def store(regs: Registers, offset: RegisterOffset, value: Any): Unit = this match
      case Int => regs.setInt(offset, value.asInstanceOf[scala.Int])
      case Long => regs.setLong(offset, value.asInstanceOf[scala.Long])
      case Float => regs.setFloat(offset, value.asInstanceOf[scala.Float])
      case Double => regs.setDouble(offset, value.asInstanceOf[scala.Double])
      case Boolean => regs.setBoolean(offset, value.asInstanceOf[scala.Boolean])
      case Byte => regs.setByte(offset, value.asInstanceOf[scala.Byte])
      case Char => regs.setChar(offset, value.asInstanceOf[scala.Char])
      case Short => regs.setShort(offset, value.asInstanceOf[scala.Short])
      case Unit => ()
      case Object => regs.setObject(offset, value.asInstanceOf[AnyRef])

    def load(regs: Registers, offset: RegisterOffset): Any = this match
      case Int => regs.getInt(offset)
      case Long => regs.getLong(offset)
      case Float => regs.getFloat(offset)
      case Double => regs.getDouble(offset)
      case Boolean => regs.getBoolean(offset)
      case Byte => regs.getByte(offset)
      case Char => regs.getChar(offset)
      case Short => regs.getShort(offset)
      case Unit => ()
      case Object => regs.getObject(offset)

  protected enum FieldKind derives CanEqual:
    case Attribute(name: String)
    case Text
    case Child
    case Tag
    case Include
    case Transient

  protected final class FieldInfo(
    val fieldName: String,
    val kind: FieldKind,
    val skipEncode: Boolean,
    val optional: Boolean,
    val codec: XmlCodec[Any],
    val itemNames: Seq[String],
    val attrNames: Seq[String],
    val defaultValue: Option[Any],
    val offset: RegisterOffset,
    val typeTag: RegisterKind,
    val seqParts: Option[SeqParts],
    val bindsFieldValue: Boolean = false
  ):
    def sequence: Boolean = seqParts.isDefined

  protected final class SeqParts(
    val fromItems: Seq[Any] => Any,
    val toItems: Any => Iterator[Any]
  )
