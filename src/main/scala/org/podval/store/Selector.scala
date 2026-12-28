package org.podval.store

import org.podval.metadata.{HasNames, Names, Term, TermCatalog}

/** Store axis: an id plus names. */
final case class Selector(
  id: String,
  override val names: Names
) extends HasNames derives CanEqual

object Selector:
  /** `Selector(id, Names(id))`. Not an English catalog name. */
  def apply(id: String): Selector = new Selector(id, Names(id))

extension (catalog: TermCatalog)
  def selector(id: String): Selector =
    val term: Term = catalog.getById(id)
    require(term.selector, s"Not a selector: $id")
    Selector(term.id, term.names)
