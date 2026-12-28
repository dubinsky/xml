package org.podval

private[podval] def checkNoDuplicates[K](keys: Seq[K], what: String): Unit =
  val duplicates: Set[K] = keys.groupBy(identity).filter((_, ts) => ts.length > 1).keySet
  require(duplicates.isEmpty, s"Duplicate $what: ${duplicates.toSeq.map(_.toString).sorted.mkString(", ")}")
