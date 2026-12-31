package org.podval.store

import org.podval.metadata.{Language, Name, Names}

import java.util.concurrent.atomic.AtomicInteger

trait NumberedStores[+T <: NumberedStore] extends Stores[T]:
  private[store] val parentId: Int = NumberedStores.nextParentId.getAndIncrement()

  def minNumber: Int = 1
  def length: Int
  def maxNumber: Int = minNumber + length - 1

  final def contains(number: Int): Boolean = minNumber <= number && number <= maxNumber

  /** Digit parse for `findByName`; extra names live in `number2names`.
    * The empty string is not a number.
    */
  def name2number(name: String): Option[Int] = NumberedStores.parseNumber(name)

  /** Names of child `number` (`toUrl` uses English). Digit names keep URLs
    * numeric. Extra names in `number2names` still round-trip.
    * The default adds a Hebrew name only when `1 <= number < 10000`.
    * `0` and numbers outside that range keep the digit name only.
    */
  def number2names(number: Int): Names = NumberedStores.namesForNumber(number)

  final override lazy val stores: Seq[T] = minNumber.to(maxNumber).map(createNumberedStore)

  protected def createNumberedStore(number: Int): T

  final def get(number: Int): T =
    require(contains(number), s"Unknown number $number in $this")
    stores(number - minNumber)

  final override def findByName(name: String): Option[T] =
    val trimmed: String = name.trim
    name2number(trimmed).filter(contains).map(get).orElse(super.findByName(trimmed))

  final override def indexOf(store: Store): Int = store match
    case numbered: NumberedStore if (numbered.oneOf eq this) && contains(numbered.number) =>
      numbered.number - minNumber
    case _ => -1

object NumberedStores:
  private val nextParentId: AtomicInteger = AtomicInteger()

  /** Canonical decimal or Hebrew numeral. The empty string is not a number,
    * even though [[org.podval.metadata.Language.Hebrew.numberFromString]]
    * reads `""` as `0`.
    */
  def parseNumber(name: String): Option[Int] =
    if name.isEmpty then None
    else name.toIntOption.filter(_.toString == name).orElse(Language.Hebrew.numberFromString(name))

  /** Digit name, plus the Hebrew name when `1 <= number < 10000`.
    * [[org.podval.metadata.Language.Hebrew.numberToString]] writes `0` as the
    * empty string: `0` has no Hebrew letters. An empty string is not a store
    * name, so `namesForNumber(0)` is the digit name only. Other numbers
    * outside `1..9999` keep the digit name only, and this does not throw.
    */
  def namesForNumber(number: Int): Names =
    val digit: Name = Name(number.toString, Language.Spec.empty)
    if 1 <= number && number < 10000 then
      new Names(Seq(
        digit,
        Name(Language.Hebrew.numberToString(number), Language.Hebrew.toSpec)
      ))
    else new Names(Seq(digit))
