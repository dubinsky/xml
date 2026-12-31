package org.podval.metadata

import org.podval.checkNoDuplicates
import org.podval.xml.{XmlCodec, XmlError, XmlParser}
import zio.blocks.schema.Schema

/** Sequence of [[Name]]s. `Names(name: String)` builds
  * `Name(name, Language.Spec.empty)`. There is no `apply(Name)`.
  * `Names(id)` is not an English name and throws from
  * `Term.requireSelectorEnglish`.
  * Duplicate names are compared after [[Name]] trims them, so `" English "`
  * and `"English"` are the same name. The error is `Duplicate names: English`.
  * [[find]] and [[hasName]] trim the lookup string the same way.
  */
final case class Names(names: Seq[Name]) extends Language.ToString:
  checkNoDuplicates(names.map(_.name), "names")
  // There may be multiple names for the same language (for an example, see Language),
  // so this check is disabled:
  // Collections.checkNoDuplicates(names.map(_.copy(name = "")), "name parameters")

  def getDefaultName: Option[String] =
    Option.when((names.length == 1) && names.head.languageSpec.isEmpty)(names.head.name)

  /** Name whose trimmed spelling equals `name.trim`. */
  def find(name: String): Option[Name] =
    val trimmed: String = name.trim
    names.find(_.name == trimmed)

  def hasName(name: String): Boolean = find(name).isDefined

  def find(spec: Language.Spec): Option[Name] = names.find(_.satisfies(spec))

  def doFind(spec: Language.Spec): Name = find(spec)
    .orElse(find(spec.dropFlavour))
    .orElse(find(spec.dropFlavour.dropIsTransliterated))
    .orElse(find(spec.dropFlavour.dropIsTransliterated.dropLanguage))
    .getOrElse:
      val present: String =
        if names.isEmpty
        then "(none)"
        else names.map(name => s"${name.name} [${name.languageSpec}]").mkString(", ")
      throw IllegalArgumentException(s"No name for $spec; present: $present")

  def name: String = doFind(Language.Spec.empty).name

  override def toLanguageString(using spec: Language.Spec): String = doFind(spec).name

object Names:
  /** Default-spec name. There is no `apply(Name)`. */
  def apply(name: String): Names = Names(Seq(Name(name, Language.Spec.empty)))

  /** Parent `n` as the default name, plus child `<name>` elements (Alias). */
  def fromDefaultName(n: Option[String], names: Seq[Name]): Names =
    val merged: Seq[Name] = mergeDefaultName(n, names)
    if merged.isEmpty then throw XmlError("No names and no default name")
    Names(merged)

  private def mergeDefaultName(n: Option[String], names: Seq[Name]): Seq[Name] =
    val defaultName: Option[Name] = n.map(_.trim).filter(_.nonEmpty).map(Name(_, Language.Spec.empty))
    if names.isEmpty then defaultName.toSeq else
      defaultName.fold(names)(defaultName =>
        if names.exists(_.name == defaultName.name) then names else names :+ defaultName
      )

  given schema: Schema[Names] = Schema.derived

  val codec: XmlCodec[Names] = XmlCodec.derived

  def combine(one: Names, other: Names, combiner: (Language.Spec, String, String) => String): Names =
    val specs: Seq[Language.Spec] = (one.names ++ other.names).map(_.languageSpec).distinct
    new Names(specs.map(spec => Name(combiner(spec, one.doFind(spec).name, other.doFind(spec).name), spec)))

  /** Catalog of `<names>` children bound to `valuesSeq` with
    * `HasName.mapByName` (each `<names>` must uniquely match a key's `.name`;
    * every key must match). Default file is this loader's class name
    * (`object Language` → `Language.xml` / `<Language>`). Pass
    * `resourceNameOverride` for a different file. `toNames` is lazy so a
    * catalog can mention values of the same loader.
    * `HasNames.ByLoader` is the per-value hook (`Language.English.names`).
    */
  abstract class Loader[Key <: HasName](resourceNameOverride: Option[String] = None) extends HasValues[Key]:
    /** Catalog of `Names` for `valuesSeq`. Override to load names from a richer document. */
    protected def loadNames: Seq[Names] = resourceNameOverride
      .fold(XmlParser.loadCatalog(this, Names.codec))(XmlParser.loadCatalog(this, _, Names.codec))

    // This is lazy to allow correct initialization:
    // Language metadata file references Language instances by name :)
    final lazy val toNames: Map[Key, Names] = HasName.mapByName(
      keys = valuesSeq,
      metadatas = loadNames,
      hasName = (metadata: Names, name: String) => metadata.hasName(name)
    )
