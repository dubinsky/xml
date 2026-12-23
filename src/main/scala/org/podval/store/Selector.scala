package org.podval.store

import org.podval.metadata.{HasNames, Names}

/** Store axis: an id plus names. */
final case class Selector(
  id: String,
  override val names: Names
) extends HasNames derives CanEqual

object Selector:
  /** `Selector(id, Names(id))`. Not an English catalog name. */
  def apply(id: String): Selector = new Selector(id, Names(id))
