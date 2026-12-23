package org.podval.store

import java.net.URLDecoder
import java.nio.charset.StandardCharsets

trait Stores[+T <: Store] extends Store:
  // Rebuild the name index when `stores` changes: a node may grow before freeze,
  // and `stores` may allocate a fresh Seq per read.
  def stores: Seq[T]

  /** Widens `stores` to `Store` so a `By[?]` does not need a cast. */
  final def asStores: Seq[Store] = stores

  final def axes: Seq[By[Store]] = asStores.collect { case by: By[?] => by.asInstanceOf[By[Store]] }

  final def storeAliases: Seq[Alias] = asStores.collect { case alias: Alias => alias }

  def findByName(name: String): Option[T] = nameIndex.get(name).asInstanceOf[Option[T]]

  // `T` is covariant, so the cache is stored as `Store`.
  // One volatile snapshot so a concurrent `findByName` sees a matching stores/index pair.
  @volatile private var nameIndexSnapshot: (Seq[Store], Map[String, Store]) =
    (Seq.empty, Map.empty)

  private def nameIndex: Map[String, Store] =
    val current: Seq[T] = stores
    val (indexedStores, indexedNames) = nameIndexSnapshot
    if !Stores.sameStores(indexedStores, current) then
      val rebuilt: (Seq[Store], Map[String, Store]) = (current.map(store => store: Store), Stores.nameIndex(current))
      nameIndexSnapshot = rebuilt
      rebuilt._2
    else indexedNames

  def indexOf(store: Store): Int = stores.indexWhere(_ eq store)

  final def next(store: Store): Option[T] =
    val i: Int = indexOf(store)
    Option.when(i >= 0 && i + 1 < stores.length)(stores(i + 1))

  final def prev(store: Store): Option[T] =
    val i: Int = indexOf(store)
    Option.when(i > 0)(stores(i - 1))

  final def distance(from: Store, to: Store): Int =
    val fromI: Int = indexOf(from)
    val toI: Int = indexOf(to)
    require(fromI >= 0, s"Did not find $from in $this")
    require(toI >= 0, s"Did not find $to in $this")
    toI - fromI

  /*
  Successful `resolve` returns a non-empty `Path`. `attempt` is the same
  without throwing; `resolveOption` is `attempt.toOption`.
  `Path.toUrl` is the English-name URL (selector hops included); resolving it
  again yields a path with the same `structureNames`. A hop may be omitted
  when the name uniquely matches a child of one `By` at this node. Aliases
  resolve from this node (the resolve root).
 */
  /** Resolve `path` from this node. Throws [[ResolveError]].
    * A hop may be omitted when the name uniquely matches a child of one `By`.
    */
  final def resolve(path: String): Path = attempt(path).fold(err => throw err, identity)

  final def resolve(path: Seq[String]): Path = attempt(path).fold(err => throw err, identity)

  final def resolveOption(path: String): Option[Path] = attempt(path).toOption

  final def resolveOption(path: Seq[String]): Option[Path] = attempt(path).toOption

  final def attempt(path: String): Either[ResolveError, Path] = decodeUrl(path).flatMap(attempt)

  private def decodeUrl(path: String): Either[ResolveError, Seq[String]] =
    try Right(Stores.splitAndDecodeUrl(path))
    catch case _: IllegalArgumentException => Left(ResolveError.BadEncoding(path))

  final def attempt(path: Seq[String]): Either[ResolveError, Path] =
    if path.isEmpty then Right(Path(Seq(this)))
    else walk(path, Vector.empty, this, Set.empty).map(Path(_))

  private def walk(
    path: Seq[String],
    acc: Vector[Store],
    root: Stores[?],
    expanding: Set[Alias]
  ): Either[ResolveError, Vector[Store]] = path match
    case Seq() => Right(acc)
    case head +: tail =>
      findByName(head) match
        case Some(next) => continue(next, tail, acc, root, expanding)
        case None =>
          val hits: Seq[(By[?], Store)] = throughBy(head)
          hits match
            case Seq() => Left(ResolveError.NotFound(head, this))
            case Seq((by, child)) => continue(child, tail, acc :+ by, root, expanding)
            case many => Left(ResolveError.Ambiguous(head, this, many.map(_._1)))

  private def throughBy(name: String): Seq[(By[Store], Store)] =
    axes.flatMap(by => by.findByName(name).map(child => (by, child)))

  private def continue(
    next: Store,
    tail: Seq[String],
    acc: Vector[Store],
    root: Stores[?],
    expanding: Set[Alias]
  ): Either[ResolveError, Vector[Store]] = next match
    case alias: Alias =>
      if expanding.contains(alias) then Left(ResolveError.Cycle(alias)) else
        root.walk(alias.to, Vector.empty, root, expanding + alias).flatMap: toPath =>
          toPath.last match
            case branch: Stores[?] if tail.nonEmpty =>
              branch.walk(tail, acc ++ toPath, root, expanding + alias)
            case leaf =>
              if tail.isEmpty then Right(acc ++ toPath) else Left(ResolveError.Leftover(tail, leaf))
    case branch: Stores[?] => branch.walk(tail, acc :+ branch, root, expanding)
    case leaf =>
      if tail.isEmpty then Right(acc :+ leaf) else Left(ResolveError.Leftover(tail, leaf))

object Stores:
  trait With[+T <: Store](override val stores: Seq[T]) extends Stores[T]

  private def sameStores(cached: Seq[Store], current: Seq[Store]): Boolean =
    cached.length == current.length && cached.corresponds(current)(_ eq _)

  private def nameIndex(stores: Seq[Store]): Map[String, Store] =
    val pairs: Seq[(String, Store)] =
      stores.flatMap(store => store.names.names.map(name => name.name -> store))
    val duplicates: Set[String] =
      pairs.map(_._1).groupBy(identity).filter((_, hits) => hits.length > 1).keySet
    require(duplicates.isEmpty, s"Duplicate names: $duplicates")
    pairs.toMap

  private def splitUrl(urlRaw: String): Seq[String] =
    val url: String = if urlRaw.isEmpty then "/" else urlRaw
    url.stripPrefix("/").split("/").toIndexedSeq.filterNot(_.isBlank)

  private[store] def splitAndDecodeUrl(url: String): Seq[String] =
    splitUrl(url).map(segment => URLDecoder.decode(segment.replace("+", "%2B"), StandardCharsets.UTF_8))
