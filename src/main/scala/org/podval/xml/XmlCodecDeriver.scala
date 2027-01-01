package org.podval.xml

import org.podval.metadata.Name
import zio.blocks.chunk.Chunk
import zio.blocks.docs.Doc
import zio.blocks.schema.*
import zio.blocks.schema.binding.*
import zio.blocks.schema.binding.RegisterOffset.RegisterOffset
import zio.blocks.schema.derive.{BindingInstance, Deriver, InstanceOverride, InstanceOverrideByType}
import zio.blocks.typeid.{Member, TypeId, TypeRepr}
import scala.reflect.ClassTag

object XmlCodecDeriver extends XmlCodecDeriver(Seq.empty, None, registerName = true):
  def tagged[A, K](tagField: String, tag: XmlTag[K])(using typeId: TypeId[A]): XmlCodecDeriver =
    val target: String = typeId.fullName
    val xmlTag: XmlTag[Any] = tag.erased
    xmlTag.names.foreach(name => XmlCodec.requireCodecName(name, typeId.fullName))
    new XmlCodecDeriver(Seq.empty, None, registerName = true):
      override protected def tagBinding(id: TypeId[?]): Option[(String, XmlTag[Any])] =
        Option.when(id.fullName == target)((tagField, xmlTag))

class XmlCodecDeriver(
  val localCodecs: Seq[(TypeId[?], XmlCodec[?])] = Seq.empty,
  val rootElementName: Option[(String, String)] = None,
  val registerName: Boolean = true
) extends Deriver[XmlCodec], XmlCodecRecord:
  protected def tagBinding(typeId: TypeId[?]): Option[(String, XmlTag[Any])] = None

  override def derivePrimitive[A](
    primitiveType: PrimitiveType[A],
    typeId: TypeId[A],
    binding: Binding.Primitive[A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[A],
    examples: Seq[A]
  ): Lazy[XmlCodec[A]] =
    if !binding.isInstanceOf[Binding[?, ?]] then binding.asInstanceOf[BindingInstance[XmlCodec, ?, A]].instance
    else if isDecodedPrimitive(primitiveType) then Lazy(primitiveCodec(primitiveType))
    else Lazy(throw XmlError(s"${primitiveType.typeId.fullName} is not supported"))

  override def deriveRecord[F[_, _], A](
    fields: IndexedSeq[Term[F, A, ?]],
    typeId: TypeId[A],
    binding: Binding.Record[A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[A],
    examples: Seq[A]
  )(using F: HasBinding[F], D: HasInstance[F]): Lazy[XmlCodec[A]] =
    if !binding.isInstanceOf[Binding[?, ?]] then binding.asInstanceOf[BindingInstance[XmlCodec, ?, A]].instance
    else Lazy:
      val recordBinding: Binding.Record[A] = binding
      val isRecursive: Boolean = fields.exists(field => containsDeferred(field.value))
      val cached: Option[Array[FieldInfo]] =
        if isRecursive then Option(recursiveRecordCache.get.get(typeId)) else None
      val fieldInfos: Array[FieldInfo] = cached match
        case Some(existing) => existing
        case None =>
          val created: Array[FieldInfo] = new Array[FieldInfo](fields.length)
          if isRecursive then recursiveRecordCache.get.put(typeId, created)
          var offset: RegisterOffset = 0L
          fields.zipWithIndex.foreach: (field, idx) =>
            created(idx) = fieldInfo(typeId, field, offset)
            offset = RegisterOffset.add(registerKind(field.value).step, offset)
          created
      if !fieldInfos.contains(null) then rejectAmbiguousBindings(typeId.name, fieldInfos)
      new RecordCodec[A](
        typeId = typeId,
        modifiers = modifiers,
        fieldInfos = fieldInfos,
        constructor = recordBinding.constructor,
        deconstructor = recordBinding.deconstructor,
        xmlTag = tagBinding(typeId).map(_._2)
      )

  override def deriveVariant[F[_, _], A](
    cases: IndexedSeq[Term[F, A, ?]],
    typeId: TypeId[A],
    binding: Binding.Variant[A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[A],
    examples: Seq[A]
  )(using F: HasBinding[F], D: HasInstance[F]): Lazy[XmlCodec[A]] =
    if !binding.isInstanceOf[Binding[?, ?]] then binding.asInstanceOf[BindingInstance[XmlCodec, ?, A]].instance
    else if typeId.isOption then
      val inner: Reflect[F, ?] = optionInner(typeId, cases)
      if inner.asSequenceUnknown.isDefined then
        Lazy(throw XmlError(s"${codecTypeName(typeId)} is not supported"))
      else D.instance(inner.metadata).map: codec =>
        val innerCodec: XmlCodec[Any] = codec.asInstanceOf[XmlCodec[Any]]
        new XmlCodec[Option[Any]]:
          override def elementName: String = innerCodec.elementName
          override def isRecordLike: Boolean = innerCodec.isRecordLike
          override def isIdentity: Boolean = innerCodec.isIdentity
          override def caseNames: Seq[String] = innerCodec.caseNames
          override def isEnumeration: Boolean = innerCodec.isEnumeration
          override private[xml] def supportsText: Boolean = innerCodec.supportsText
          override def unsafeDecode(element: Xml.Element): Option[Any] =
            Some(innerCodec.unsafeDecode(element))
          override def encode(value: Option[Any]): Xml.Element = value match
            case Some(innerValue) => innerCodec.encode(innerValue)
            case None => throw XmlError("Cannot encode None as an element")
          override def encodeNamed(name: String, value: Option[Any]): Xml.Element =
            XmlCodec.requireCodecName(name, codecTypeName(typeId))
            value match
              case Some(innerValue) => innerCodec.encodeNamed(name, innerValue)
              case None => throw XmlError("Cannot encode None as an element")
          override def unsafeDecodeText(text: String): Option[Any] =
            Some(innerCodec.unsafeDecodeText(text))
          override def encodeText(value: Option[Any]): String = value match
            case Some(innerValue) => innerCodec.encodeText(innerValue)
            case None => throw XmlError("Cannot encode None as text")
        .asInstanceOf[XmlCodec[A]]
    else Lazy:
      val caseCodecs: IndexedSeq[(String, XmlCodec[A], Option[A])] = cases.map: caseTerm =>
        val codec: XmlCodec[A] = D.instance(caseTerm.value.metadata).force.asInstanceOf[XmlCodec[A]]
        val name: String = codec.explicitElementName.getOrElse(
          configuredElementName(caseTerm.name, caseTerm.modifiers, caseTerm.value.modifiers)
        )
        XmlCodec.requireCodecName(name, typeId.name)
        val empty: Option[A] = caseTerm.value.asRecord.filter(_.fields.isEmpty).map: record =>
          val ctor: Constructor[?] = F.record(record.recordBinding).constructor
          ctor.construct(Registers(ctor.usedRegisters), 0).asInstanceOf[A]
        (name, codec, empty)
      val enumeration: Boolean = caseCodecs.forall(_._3.isDefined)
      val discriminator: Discriminator[A] = binding.discriminator
      def caseByName(name: XmlName): Option[(String, XmlCodec[A], Option[A])] =
        caseCodecs.find((caseName, _, _) => name.matches(caseName))
      new XmlCodec[A]:
        override def registeredType: Option[TypeId[?]] = Some(typeId)
        override def explicitElementName: Option[String] = nameFor(typeId)
        override def elementName: String =
          explicitElementName.getOrElse(configuredElementName(typeId.name, Seq.empty, modifiers))
        override def isRecordLike: Boolean = true
        override def isEnumeration: Boolean = enumeration
        override private[xml] def supportsText: Boolean = enumeration
        override def caseNames: Seq[String] = caseCodecs.map(_._1)
        override def unsafeDecode(element: Xml.Element): A =
          val name: XmlName = element.getName
          caseByName(name) match
            case Some((_, codec, empty)) =>
              empty.getOrElse(codec.unsafeDecode(element))
            case None if enumeration =>
              unsafeDecodeText(characterData(element))
            case None =>
              throw XmlError(s"Unknown variant case: ${name.qName} (expected ${caseNames.mkString("|")})")
        override def encodeNamed(name: String, value: A): Xml.Element =
          val idx: Int = discriminator.discriminate(value)
          val (caseName, codec, _) = caseCodecs(idx)
          XmlCodec.requireCodecName(name, codecTypeName(typeId))
          if enumeration then Xml.element(name, Seq.empty, Seq(Xml.text(caseName)))
          else codec.encodeNamed(caseName, value)
        override def encode(value: A): Xml.Element =
          val idx: Int = discriminator.discriminate(value)
          val (caseName, codec, _) = caseCodecs(idx)
          if enumeration then Xml.element(caseName)
          else codec.encodeNamed(caseName, value)
        override def unsafeDecodeText(text: String): A =
          if !enumeration then throw XmlError("Variant does not decode from text")
          caseCodecs.find((caseName, _, _) => caseName == text.trim) match
            case Some((_, _, Some(value))) => value
            case _ =>
              throw XmlError(s"Unknown enumeration value: $text (expected ${caseNames.mkString("|")})")
        override def encodeText(value: A): String =
          if !enumeration then throw XmlError("Variant does not encode as text")
          caseCodecs(discriminator.discriminate(value))._1

  override def deriveSequence[F[_, _], C[_], A](
    element: Reflect[F, A],
    typeId: TypeId[C[A]],
    binding: Binding.Seq[C, A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[C[A]],
    examples: Seq[C[A]]
  )(using F: HasBinding[F], D: HasInstance[F]): Lazy[XmlCodec[C[A]]] =
    if !binding.isInstanceOf[Binding[?, ?]] then binding.asInstanceOf[BindingInstance[XmlCodec, ?, C[A]]].instance
    else if element.isOption then
      Lazy(throw XmlError(s"${codecTypeName(typeId)} is not supported"))
    else
      val seqBinding: Binding.Seq[C, A] = binding
      val itemClassTag: ClassTag[A] = element.typeId.classTag.asInstanceOf[ClassTag[A]]
      D.instance(element.metadata).map: codec =>
        val itemCodec: XmlCodec[A] = codec
        new XmlCodec[C[A]]:
          override def elementName: String = typeId.name
          override private[xml] def supportsText: Boolean = false
          override def unsafeDecode(root: Xml.Element): C[A] =
            val children: Seq[Xml.Element] = root.childElements
            val names: Seq[String] =
              if itemCodec.caseNames.nonEmpty then itemCodec.caseNames else Seq(itemCodec.elementName)
            val matched: Seq[Xml.Element] =
              if itemCodec.isRecordLike then children.filter(child => child.getName.matchesAny(names))
              else children
            val builder = seqBinding.constructor.newBuilder[A](matched.size)(using itemClassTag)
            matched.foreach: child =>
              seqBinding.constructor.add(builder, itemCodec.unsafeDecode(child))
            seqBinding.constructor.result(builder)
          override def encodeNamed(name: String, value: C[A]): Xml.Element =
            XmlCodec.requireCodecName(name, codecTypeName(typeId))
            val items: Iterator[A] = seqBinding.deconstructor.deconstruct(value)
            val children: Seq[XmlNode] = items.map: item =>
              if itemCodec.caseNames.nonEmpty then itemCodec.encode(item)
              else itemCodec.encodeNamed(itemCodec.elementName, item)
            .toSeq
            Xml.element(name, Seq.empty, children)
          override def encode(value: C[A]): Xml.Element = encodeNamed(elementName, value)

  override def deriveMap[F[_, _], M[_, _], K, V](
    key: Reflect[F, K],
    value: Reflect[F, V],
    typeId: TypeId[M[K, V]],
    binding: Binding.Map[M, K, V],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[M[K, V]],
    examples: Seq[M[K, V]]
  )(using F: HasBinding[F], D: HasInstance[F]): Lazy[XmlCodec[M[K, V]]] =
    Lazy(throw XmlError(s"${typeId.fullName} is not supported"))

  override def deriveDynamic[F[_, _]](
    binding: Binding.Dynamic,
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[DynamicValue],
    examples: Seq[DynamicValue]
  )(using F: HasBinding[F], D: HasInstance[F]): Lazy[XmlCodec[DynamicValue]] =
    Lazy(throw XmlError(s"${TypeId.of[DynamicValue].fullName} is not supported"))

  override def deriveWrapper[F[_, _], A, B](
    wrapped: Reflect[F, B],
    typeId: TypeId[A],
    binding: Binding.Wrapper[A, B],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[A],
    examples: Seq[A]
  )(using F: HasBinding[F], D: HasInstance[F]): Lazy[XmlCodec[A]] =
    if !binding.isInstanceOf[Binding[?, ?]] then binding.asInstanceOf[BindingInstance[XmlCodec, ?, A]].instance
    else
      val wrapperBinding: Binding.Wrapper[A, B] = binding
      D.instance(wrapped.metadata).map: codec =>
        val inner: XmlCodec[B] = codec
        new XmlCodec[A]:
          override def registeredType: Option[TypeId[?]] = Some(typeId)
          override def explicitElementName: Option[String] = nameFor(typeId).orElse(inner.explicitElementName)
          override def elementName: String =
            nameFor(typeId).getOrElse(configuredElementName(typeId.name, Seq.empty, modifiers))
          override def elementNameOf(value: A): String =
            if inner.caseNames.nonEmpty then inner.elementNameOf(wrapperBinding.unwrap(value))
            else elementName
          override def isRecordLike: Boolean = inner.isRecordLike
          override def isIdentity: Boolean = inner.isIdentity
          override def caseNames: Seq[String] = inner.caseNames
          override def isEnumeration: Boolean = inner.isEnumeration
          override private[xml] def supportsText: Boolean = inner.supportsText
          override def unsafeDecode(element: Xml.Element): A = wrapperBinding.wrap(inner.unsafeDecode(element))
          override def encode(value: A): Xml.Element =
            if inner.isEnumeration then inner.encode(wrapperBinding.unwrap(value))
            else encodeNamed(elementNameOf(value), value)
          override def encodeNamed(name: String, value: A): Xml.Element =
            XmlCodec.requireCodecName(name, codecTypeName(typeId))
            inner.encodeNamed(name, wrapperBinding.unwrap(value))
          override def unsafeDecodeText(text: String): A = wrapperBinding.wrap(inner.unsafeDecodeText(text))
          override def encodeText(value: A): String = inner.encodeText(wrapperBinding.unwrap(value))

  /** `fullName` of the type being derived, paired with the `element` argument. */
  private[xml] def nameFor(typeId: TypeId[?]): Option[String] =
    rootElementName.collect { case (full, name) if full == typeId.fullName => name }

  private[xml] def registeredCodec(typeId: TypeId[?]): Option[XmlCodec[Any]] =
    localCodecs.collectFirst:
      case (id, codec) if sameRegisteredType(id, typeId) => codec.asInstanceOf[XmlCodec[Any]]
    .orElse:
      Option.when(sameRegisteredType(typeId, TypeId.of[XmlNode.Element]))(
        XmlCodec.elementCodec.asInstanceOf[XmlCodec[Any]]
      )
    .orElse:
      Option.when(registerName && sameRegisteredType(typeId, TypeId.of[Name]))(
        Name.codec.asInstanceOf[XmlCodec[Any]]
      )

  /** Schema field ids can store an applied type as `Ref(Seq[String])` rather than `Applied(Seq, String)`.
    * Match on owner, name, and type arguments so two types that print the same simple name stay distinct.
    * `TypeId.normalize` resolves aliases before the key is built.
    */
  private def sameRegisteredType(left: TypeId[?], right: TypeId[?]): Boolean =
    TypeId.structurallyEqual(left, right) || registeredTypeKey(left) == registeredTypeKey(right)

  private def registeredTypeKey(typeId: TypeId[?]): String =
    val normalized: TypeId[?] = TypeId.normalize(typeId)
    val args: List[String] = normalized.typeArgs.map(registeredReprKey)
    val base: String =
      if args.isEmpty then normalized.fullName
      else s"${normalized.fullName}[${args.mkString(",")}]"
    normalized.aliasedTo match
      case Some(target) => s"$base=${registeredReprKey(target)}"
      case None => base

  private def registeredReprKey(repr: TypeRepr): String = repr match
    case TypeRepr.Ref(typeId) => registeredTypeKey(typeId)
    case TypeRepr.Applied(tycon, args) =>
      s"${registeredReprKey(tycon)}[${args.map(registeredReprKey).mkString(",")}]"
    case TypeRepr.ParamRef(param, binderDepth) =>
      s"${param.name}#${param.index}@$binderDepth"
    case TypeRepr.Structural(parents, members) =>
      s"${parents.map(registeredReprKey).mkString(" with ")}{${members.map(registeredMemberKey).mkString(";")}}"
    case union: TypeRepr.Union =>
      union.types.map(registeredReprKey).sorted.mkString(" | ")
    case intersection: TypeRepr.Intersection =>
      intersection.types.map(registeredReprKey).sorted.mkString(" & ")
    case TypeRepr.Tuple(elems) =>
      elems.map(elem => elem.label.fold(registeredReprKey(elem.tpe))(label => s"$label:${registeredReprKey(elem.tpe)}")).mkString("(", ",", ")")
    case TypeRepr.Function(params, result) =>
      s"(${params.map(registeredReprKey).mkString(",")})=>${registeredReprKey(result)}"
    case TypeRepr.ContextFunction(params, result) =>
      s"(${params.map(registeredReprKey).mkString(",")})?=>${registeredReprKey(result)}"
    case TypeRepr.TypeLambda(params, body) =>
      s"[${params.map(param => s"${param.name}#${param.index}").mkString(",")}]=>${registeredReprKey(body)}"
    case TypeRepr.ByName(underlying) => s"=>${registeredReprKey(underlying)}"
    case TypeRepr.Repeated(element) => s"${registeredReprKey(element)}*"
    case TypeRepr.Wildcard(bounds) =>
      val lower: String = bounds.lower.fold("")(bound => s" >: ${registeredReprKey(bound)}")
      val upper: String = bounds.upper.fold("")(bound => s" <: ${registeredReprKey(bound)}")
      s"?$lower$upper"
    case TypeRepr.Singleton(path) => s"${path.asString}.type"
    case TypeRepr.ThisType(owner) => s"${owner.asString}.this.type"
    case TypeRepr.TypeProjection(qualifier, name) => s"${registeredReprKey(qualifier)}#$name"
    case TypeRepr.TypeSelect(qualifier, name) => s"${registeredReprKey(qualifier)}.$name"
    case TypeRepr.Annotated(underlying, _) => registeredReprKey(underlying)
    case TypeRepr.Constant.IntConst(value) => value.toString
    case TypeRepr.Constant.LongConst(value) => s"${value}L"
    case TypeRepr.Constant.FloatConst(value) => s"${value}f"
    case TypeRepr.Constant.DoubleConst(value) => value.toString
    case TypeRepr.Constant.BooleanConst(value) => value.toString
    case TypeRepr.Constant.CharConst(value) => s"'$value'"
    case TypeRepr.Constant.StringConst(value) => s"\"$value\""
    case TypeRepr.Constant.NullConst => "null"
    case TypeRepr.Constant.UnitConst => "()"
    case TypeRepr.Constant.ClassOfConst(tpe) => s"classOf[${registeredReprKey(tpe)}]"
    case TypeRepr.AnyType => "Any"
    case TypeRepr.NothingType => "Nothing"
    case TypeRepr.NullType => "Null"
    case TypeRepr.UnitType => "Unit"
    case TypeRepr.AnyKindType => "AnyKind"

  private def registeredMemberKey(member: Member): String = member match
    case Member.Val(name, tpe, isVar) =>
      val keyword: String = if isVar then "var" else "val"
      s"$keyword $name: ${registeredReprKey(tpe)}"
    case Member.Def(name, typeParams, paramLists, result) =>
      val params: String = typeParams.map(param => s"${param.name}#${param.index}").mkString("[", ",", "]")
      val lists: String = paramLists.map(list => list.map(param => s"${param.name}: ${registeredReprKey(param.tpe)}").mkString("(", ",", ")")).mkString
      s"def $name$params$lists: ${registeredReprKey(result)}"
    case Member.TypeMember(name, typeParams, lower, upper) =>
      val params: String = typeParams.map(param => s"${param.name}#${param.index}").mkString("[", ",", "]")
      val lowerKey: String = lower.fold("")(bound => s" >: ${registeredReprKey(bound)}")
      val upperKey: String = upper.fold("")(bound => s" <: ${registeredReprKey(bound)}")
      s"type $name$params$lowerKey$upperKey"

  private def containsDeferred[F[_, _]](reflect: Reflect[F, ?]): Boolean = reflect match
    case _: Reflect.Deferred[F, ?] => true
    case record: Reflect.Record[F, ?] => record.fields.exists(f => containsDeferred(f.value))
    case seq: Reflect.Sequence[F, ?, ?] => containsDeferred(seq.element)
    case variant: Reflect.Variant[F, ?] => variant.cases.exists(c => containsDeferred(c.value))
    case wrapper: Reflect.Wrapper[F, ?, ?] => containsDeferred(wrapper.wrapped)
    case map: Reflect.Map[F, ?, ?, ?] => containsDeferred(map.key) || containsDeferred(map.value)
    case _ => false

  override def instanceOverrides: IndexedSeq[InstanceOverride] =
    recursiveRecordCache.remove()
    // `Schema[Name]` is inlined unless this override is present before the snapshot.
    val builtin: Seq[InstanceOverride] =
      Seq(InstanceOverrideByType(TypeId.of[XmlNode.Element], Lazy(XmlCodec.elementCodec))) ++
        Option.when(registerName)(InstanceOverrideByType(TypeId.of[Name], Lazy(Name.codec)))
    val passed: Seq[InstanceOverride] = localCodecs.map: (id, codec) =>
      InstanceOverrideByType(id.asInstanceOf[TypeId[Any]], Lazy(codec.asInstanceOf[XmlCodec[Any]]))
    Chunk.from(builtin ++ passed)

  private def optionInner[F[_, _], A](
    typeId: TypeId[A],
    cases: IndexedSeq[Term[F, A, ?]]
  ): Reflect[F, ?] =
    val failed = XmlError(
      s"Option schema for ${typeId.toString} is not None followed by a one-field Some"
    )
    if cases.length == 2 && cases(0).name == "None" && cases(1).name == "Some" then
      (cases(0).value.asRecord, cases(1).value.asRecord) match
        case (Some(noneRecord), Some(someRecord))
            if noneRecord.fields.isEmpty && someRecord.fields.length == 1 =>
          someRecord.fields(0).value
        case _ =>
          throw failed
    else throw failed

  private def isDecodedPrimitive(primitiveType: PrimitiveType[?]): Boolean =
    primitiveType match
      case _: PrimitiveType.Unit.type => true
      case _: PrimitiveType.Boolean => true
      case _: PrimitiveType.Byte => true
      case _: PrimitiveType.Short => true
      case _: PrimitiveType.Int => true
      case _: PrimitiveType.Long => true
      case _: PrimitiveType.Float => true
      case _: PrimitiveType.Double => true
      case _: PrimitiveType.Char => true
      case _: PrimitiveType.String => true
      case _: PrimitiveType.BigInt => true
      case _: PrimitiveType.BigDecimal => true
      case _ => false

  private def primitiveCodec[A](primitiveType: PrimitiveType[A]): XmlCodec[A] =
    primitiveType match
      case _: PrimitiveType.Unit.type => textCodec("unit", _ => (), _ => "")
      case _: PrimitiveType.Boolean =>
        textCodec[Boolean](
          "boolean",
          XmlAst.parseBoolean,
          value => if value then "true" else "false"
        ).asInstanceOf[XmlCodec[A]]
      case _: PrimitiveType.Byte => textCodec("byte", trimmed(_.toByte), _.toString)
      case _: PrimitiveType.Short => textCodec("short", trimmed(_.toShort), _.toString)
      case _: PrimitiveType.Int => textCodec("int", trimmed(_.toInt), _.toString)
      case _: PrimitiveType.Long => textCodec("long", trimmed(_.toLong), _.toString)
      case _: PrimitiveType.Float => textCodec("float", trimmed(_.toFloat), _.toString)
      case _: PrimitiveType.Double => textCodec("double", trimmed(_.toDouble), _.toString)
      case _: PrimitiveType.Char =>
        textCodec[Char](
          "char",
          trimmed { text =>
            if text.length == 1 then text.head
            else throw XmlError(s"Expected a single character: $text")
          },
          _.toString
        ).asInstanceOf[XmlCodec[A]]
      case _: PrimitiveType.String => textCodec("string", identity, identity)
      case _: PrimitiveType.BigInt => textCodec("bigInt", trimmed(BigInt(_)), _.toString)
      case _: PrimitiveType.BigDecimal => textCodec("bigDecimal", trimmed(BigDecimal(_)), _.toString)
      case _ => throw XmlError(s"${primitiveType.typeId.fullName} is not supported")

  private def trimmed[A](parse: String => A): String => A = raw => parse(raw.trim)

  private def textCodec[A](name: String, parse: String => A, format: A => String): XmlCodec[A] =
    new XmlCodec[A]:
      override def elementName: String = name
      override def unsafeDecode(element: Xml.Element): A = unsafeDecodeText(characterData(element))
      override def encodeNamed(elementName: String, value: A): Xml.Element =
        XmlCodec.requireCodecName(elementName, name)
        val text: String = format(value)
        Xml.element(
          elementName,
          Seq.empty,
          if text.isEmpty then Seq.empty else Seq(Xml.text(text))
        )
      override def unsafeDecodeText(text: String): A =
        try parse(text)
        catch
          case e: XmlError => throw e
          case e: NumberFormatException => throw XmlError(s"Invalid $name: $text", e)
          case e: IllegalArgumentException => throw XmlError(s"Invalid $name: $text", e)
      override def encodeText(value: A): String = format(value)
