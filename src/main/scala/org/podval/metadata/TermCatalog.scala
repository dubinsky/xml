package org.podval.metadata

/** Lookup of [[Term]]s by id.
  *
  * This library has no `Terms.xml`. A consumer `object Terms` uses
  * `loadCatalog(this, Term.codec)` (`Terms.xml` / `<Terms>`).
  * Duplicate ids fail. Two selector terms with the same `n` fail.
  * `merge` is that check. `getById` and `By(selectorId)` use the id.
  * `By("книга")` throws. `forName` returns `Option[Term]` and only sees
  * selector terms (`книга` finds `book`), so a message may reuse an axis
  * translation.
  *
  * `word`, `heading`, `pluralWord`, `pluralHeading`, and `cardinal` return
  * strings. `heading` and `pluralHeading` use `Language.sentenceCase` (first
  * character only, for languages that have case; Hebrew and Yiddish are
  * unchanged; the rest of the string is not lowercased). `cardinal` uses
  * `Language.pluralCategory`. A missing form throws when `cardinal` is
  * called. It is not checked at load. A spec with no language throws
  * `IllegalArgumentException` naming the term id
  * (`No language for term <id> (<spec>)`), from `heading`, `pluralHeading`,
  * and `Term.cardinal`.
  * `org.podval.store` adds `TermCatalog.selector(id)`, which requires a
  * selector term and returns `Selector(id, names)`.
  *
  * A nested package does not see a parent-package given; keep the given on
  * the object and `export` it (`export` of `given` from a package is not
  * allowed).
  */
final case class TermCatalog(terms: Seq[Term]):
  locally:
    val duplicates: Set[String] = terms.groupBy(_.id).filter((_, grouped) => grouped.length > 1).keySet
    require(duplicates.isEmpty, s"Duplicate term ids: ${duplicates.toSeq.sorted.mkString(", ")}")

  terms.foreach(_.requireSelectorEnglish())

  private val bySelectorName: Map[String, Term] =
    val pairs: Seq[(String, Term)] = terms.filter(_.selector).flatMap: term =>
      term.names.names.map(name => name.name -> term)
    val clashes: Seq[String] = pairs.groupBy(_._1).toSeq.flatMap: (n, hits) =>
      val ids: Seq[String] = hits.map(_._2.id).distinct
      if ids.length > 1 then Some(s"Duplicate selector name '$n': ${ids.mkString(", ")}")
      else None
    require(clashes.isEmpty, clashes.mkString("; "))
    pairs.toMap

  private val byId: Map[String, Term] = terms.map(term => term.id -> term).toMap

  def merge(extra: Seq[Term]): TermCatalog = TermCatalog(terms ++ extra)

  def getById(id: String): Term =
    val found: Option[Term] = byId.get(id)
    require(found.isDefined, s"Unknown term: $id")
    found.get

  /** Axes only. The id matches only when it is also an `n`. */
  def forName(name: String): Option[Term] = bySelectorName.get(name)

  def word(id: String)(using Language.Spec): String = getById(id).toLanguageString

  /** [[word]] with `Language.sentenceCase`. */
  def heading(id: String)(using spec: Language.Spec): String =
    spec.language.getOrElse(throw IllegalArgumentException(s"No language for term $id ($spec)"))
      .sentenceCase(word(id))

  def pluralWord(id: String)(using spec: Language.Spec): String =
    val term: Term = getById(id)
    term.plural(spec).getOrElse:
      throw IllegalArgumentException(s"No plural for term ${term.id} ($spec)")

  def pluralHeading(id: String)(using spec: Language.Spec): String =
    spec.language.getOrElse(throw IllegalArgumentException(s"No language for term $id ($spec)"))
      .sentenceCase(pluralWord(id))

  def cardinal(id: String, n: Int)(using spec: Language.Spec): String =
    getById(id).cardinal(n, spec)
