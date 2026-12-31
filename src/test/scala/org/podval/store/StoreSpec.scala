package org.podval.store

import org.podval.metadata.{Language, Name, Names, Term, TermCatalog}
import org.podval.store.selector
import org.scalatest.funsuite.AnyFunSuite

private def axis(id: String): Term =
  Term(id, Names(Seq(Name(id, Language.English.toSpec))), selector = true)

given TermCatalog = TermCatalog(Seq(
  axis("book"),
  axis("part"),
  axis("verse"),
  axis("chapter")
))

final class StoreSpec extends AnyFunSuite:
  private final class Leaf(n: String) extends Store:
    override def names: Names = Names(n)

  private final class Num(
    override val number: Int,
    override val oneOf: NumberedStores[NumberedStore]
  ) extends NumberedStore

  private object Root extends Stores[?]:
    override def names: Names = Names("Root")

    val genesis: Store = Leaf("Genesis")
    val psalms: Store = Leaf("Psalms")
    val samuel: Store = Leaf("I Samuel")
    val books: By[Store] = By("book", Seq(genesis, psalms, samuel))
    val chumash: Stores[?] = new Stores.With(Seq(By("book", Seq(genesis)))):
      override def names: Names = Names("Chumash")
    val parts: By[Store] = By("part", Seq(chumash))

    val verses: By.Numbered[Num] = By.Numbered("verse", 1, 3)(Num(_, _))
    val chapters: By.Numbered[Num] = By.Numbered("chapter", 1, 3)(Num(_, _))
    val otherVerses: By.Numbered[Num] = By.Numbered("verse", 1, 3)(Num(_, _))

    override def stores: Seq[Store] = Seq(
      books,
      parts,
      Alias(chumash.names, Path(Seq(parts, chumash))),
      Alias(psalms.names, Path(Seq(books, psalms))),
      verses,
      chapters
    )

  private def roundTrip(url: String): Unit =
    val path: Path = Root.resolve(url)
    assert(Root.resolve(path.toUrl).structureNames == path.structureNames, path.toUrl)

  test("resolve empty is the root") {
    assert(Root.resolve("/").last.names.hasName("Root"))
    assert(Root.resolve("").last.names.hasName("Root"))
  }

  test("findByName looks up every child name") {
    assert(Root.books.findByName("Genesis").contains(Root.genesis))
    assert(Root.books.findByName(" Genesis ").contains(Root.genesis))
    assert(Root.books.findByName("Psalms").contains(Root.psalms))
    assert(Root.books.findByName("Missing").isEmpty)
    val named: Store = new Store:
      override def names: Names = Names(Seq(
        Name("Genesis", Language.English.toSpec),
        Name("בראשית", Language.Hebrew.toSpec)
      ))
    val books: Stores[Store] = new Stores.With(Seq(named)):
      override def names: Names = Names("NamedBooks")
    assert(books.findByName("Genesis").contains(named))
    assert(books.findByName("בראשית").contains(named))
  }

  test("findByName rejects duplicate names on one node") {
    val first: Store = Leaf("Genesis")
    val second: Store = new Store:
      override def names: Names = Names(Seq(
        Name("Genesis", Language.Hebrew.toSpec),
        Name("Other", Language.English.toSpec)
      ))
    val books: Stores[Store] = new Stores.With(Seq(first, second)):
      override def names: Names = Names("DupBooks")
    val error: IllegalArgumentException = intercept[IllegalArgumentException] {
      books.findByName("Other")
    }
    assert(error.getMessage.contains("Duplicate names"))
    assert(error.getMessage.contains("Genesis"))
  }

  test("findByName rebuilds when stores grows") {
    final class Growing extends Stores[Store]:
      override def names: Names = Names("Growing")
      private var kids: Seq[Store] = Seq(Leaf("A"))
      // Fresh Seq per read, matching PageNode.stores before freeze.
      override def stores: Seq[Store] = kids.map(identity)
      def add(store: Store): Unit = kids = kids :+ store

    val growing: Growing = Growing()
    assert(growing.findByName("A").isDefined)
    assert(growing.findByName("B").isEmpty)
    growing.add(Leaf("B"))
    assert(growing.findByName("A").isDefined)
    assert(growing.findByName("B").isDefined)
    growing.add(Leaf("A"))
    intercept[IllegalArgumentException] { growing.findByName("B") }
  }

  test("By unknown selector fails; Selector instance does not need a catalog") {
    assert(summon[TermCatalog].getById("book").id == "book")
    intercept[IllegalArgumentException] { By("item", Seq(Root.genesis)) }
    val by: By[Store] = By(Selector("item"), Seq(Root.genesis))
    assert(by.names.hasName("item"))
    assert(by.findByName("Genesis").contains(Root.genesis))
  }

  test("resolve selector hops") {
    assert(Root.resolve("/book/Genesis").last eq Root.genesis)
    assert(Root.resolve("/book/%20Genesis%20").last eq Root.genesis)
    assert(Root.resolve("/book/Psalms").last eq Root.psalms)
    assert(Root.resolve("/part/Chumash").last eq Root.chumash)
    assert(Root.resolve("/part/Chumash/book/Genesis").last eq Root.genesis)
  }

  test("nested alias resolve keeps the canonical path") {
    val genesis: Store = Leaf("Genesis")
    val books: By[Store] = By("book", Seq(genesis))
    val chumash: Stores[Store] = new Stores.With[Store](Seq(
      books,
      Alias(Names("G"), Seq("part", "Chumash", "book", "Genesis"))
    )):
      override def names: Names = Names("Chumash")
    val parts: By[Store] = By("part", Seq(chumash))
    object Root extends Stores[Store]:
      override def names: Names = Names("Root")
      override def stores: Seq[Store] = Seq(parts)
    val canonical: Path = Root.resolve("/part/Chumash/book/Genesis")
    val viaAlias: Path = Root.resolve("/part/Chumash/G")
    assert(viaAlias.structureNames == canonical.structureNames)
    assert(viaAlias.toUrl == "/part/Chumash/book/Genesis")
    assert(Root.resolve(viaAlias.toUrl).structureNames == canonical.structureNames)
    val chumashAlias: Stores[Store] = new Stores.With[Store](Seq(
      books,
      Alias(Names("C"), Seq("part", "Chumash"))
    )):
      override def names: Names = Names("Chumash")
    val partsWithAlias: By[Store] = By("part", Seq(chumashAlias))
    object TailRoot extends Stores[Store]:
      override def names: Names = Names("Root")
      override def stores: Seq[Store] = Seq(partsWithAlias)
    val viaTail: Path = TailRoot.resolve("/part/Chumash/C/book/Genesis")
    assert(viaTail.structureNames == Seq("part", "Chumash", "book", "Genesis"))
  }

  test("alias expands to the canonical path") {
    val viaAlias: Path = Root.resolve("/Chumash")
    val canonical: Path = Root.resolve("/part/Chumash")
    assert(viaAlias.structureNames == canonical.structureNames)
    assert(viaAlias.toUrl == "/part/Chumash")
    assert(Root.resolve("/Psalms").toUrl == "/book/Psalms")
    assert(Root.resolve("/Chumash/book/Genesis").last eq Root.genesis)
  }

  test("asStores axes storeAliases") {
    assert(Root.asStores.length == 6)
    assert(Root.axes.length == 4)
    assert(Root.storeAliases.length == 2)
    assert(Root.books.asStores.corresponds(Root.books.stores)(_ eq _))
    intercept[IllegalArgumentException] { Alias(Names("x"), Path.empty) }
    assert(Alias(Names("x"), Path(Seq(Root.books, Root.genesis))).to == Seq("book", "Genesis"))
  }

  test("numbered stores resolve decimal and Hebrew") {
    assert(Root.resolve("/verse/2").lastAs[Num].number == 2)
    assert(Root.resolve("/verse/ב").lastAs[Num].number == 2)
    assert(Root.resolve("/verse/ב").toUrl == "/verse/2")
  }

  test("default numbered names for 0 are digit-only") {
    // Hebrew.numberToString(0) is the empty string: 0 has no Hebrew letters.
    // namesForNumber does not add that empty string as a store name.
    assert(Language.Hebrew.numberToString(0) == "")
    assert(Language.Hebrew.numberFromString("").contains(0))
    assert(NumberedStores.namesForNumber(0).names.map(_.name) == Seq("0"))
    object Zero extends Stores[?]:
      override def names: Names = Names("Zero")
      val verses: By.Numbered[Num] = By.Numbered("verse", 0, 0)(Num(_, _))
      override def stores: Seq[Store] = Seq(verses)
    assert(Zero.verses.findByName("0").exists(_.number == 0))
    assert(Zero.verses.findByName("").isEmpty)
    assert(NumberedStores.parseNumber("").isEmpty)
    assert(Zero.verses.get(0).names.names.map(_.name) == Seq("0"))
    assert(Zero.resolve("/verse/0").toUrl == "/verse/0")
    assert(Zero.resolve("/verse/0").lastAs[Num].number == 0)
  }

  test("default numbered names above 9999 are digit-only and do not throw") {
    assert(NumberedStores.namesForNumber(9999).names.map(_.name).contains("9999"))
    assert(NumberedStores.namesForNumber(9999).names.length == 2)
    assert(NumberedStores.namesForNumber(10000).names.map(_.name) == Seq("10000"))
    assert(NumberedStores.namesForNumber(-1).names.map(_.name) == Seq("-1"))
    object Big extends Stores[?]:
      override def names: Names = Names("Big")
      val verses: By.Numbered[Num] = By.Numbered("verse", 10000, 10000)(Num(_, _))
      override def stores: Seq[Store] = Seq(verses)
    assert(Big.verses.findByName("10000").exists(_.number == 10000))
    assert(Big.verses.get(10000).names.names.map(_.name) == Seq("10000"))
    assert(Big.resolve("/verse/10000").toUrl == "/verse/10000")
    assert(Big.resolve("/verse/10000").lastAs[Num].number == 10000)
  }

  test("parseNumber accepts canonical decimal and Hebrew, not leading zeros") {
    assert(NumberedStores.parseNumber("1").contains(1))
    assert(NumberedStores.parseNumber("0").contains(0))
    assert(NumberedStores.parseNumber("").isEmpty)
    assert(NumberedStores.parseNumber("2").contains(2))
    assert(NumberedStores.parseNumber("ב").contains(2))
    assert(NumberedStores.parseNumber("01").isEmpty)
    assert(NumberedStores.parseNumber("00").isEmpty)
    assert(NumberedStores.parseNumber("+1").isEmpty)
    assert(NumberedStores.parseNumber("+2").isEmpty)
    intercept[IllegalArgumentException] { Root.resolve("/verse/01") }
    intercept[IllegalArgumentException] { Root.resolve("/verse/+2") }
    assert(Root.resolve("/verse/2").lastAs[Num].number == 2)
    assert(Root.resolve("/verse/ב").lastAs[Num].number == 2)
  }

  test("By.Numbered name overload takes name2number / number2names") {
    val days: By.Numbered[Num] = By.Numbered(
      "verse",
      1,
      2,
      name2number = name => if name == "one" then Some(1) else NumberedStores.parseNumber(name),
      number2names = n => Names(if n == 1 then "one" else n.toString)
    )(Num(_, _))
    assert(days.findByName("one").exists(_.number == 1))
    assert(days.get(1).names.hasName("one"))
  }

  test("numbered stores are cached") {
    val two: Num = Root.verses.get(2)
    assert(Root.verses.stores(1) eq two)
    assert(Root.resolve("/verse/2").last eq two)
    assert(Root.resolve("/verse/ב").last eq two)
    assert(Root.verses.findByName("2").get eq two)
  }

  test("NumberedStore equality includes parent") {
    val two: Num = Root.verses.get(2)
    assert(two.equals(Num(2, Root.verses)))
    assert(!two.equals(Root.otherVerses.get(2)))
    assert(two.hashCode == Num(2, Root.verses).hashCode)
    assert(two.compare(Num(2, Root.verses)) == 0)
    assert(two.compare(Root.verses.get(1)) > 0)
    assert(two.compare(Root.otherVerses.get(2)) != 0)
    assert(Num(Int.MinValue, Root.verses).compare(Num(Int.MaxValue, Root.verses)) < 0)
    assert(Num(Int.MaxValue, Root.verses).compare(Num(Int.MinValue, Root.verses)) > 0)
  }

  test("indexOf next prev distance") {
    assert(Root.books.indexOf(Root.genesis) == 0)
    assert(Root.books.next(Root.genesis).get eq Root.psalms)
    assert(Root.books.prev(Root.psalms).get eq Root.genesis)
    assert(Root.books.prev(Root.genesis).isEmpty)
    assert(Root.books.next(Root.psalms).get eq Root.samuel)
    assert(Root.books.next(Root.samuel).isEmpty)
    assert(Root.books.distance(Root.genesis, Root.psalms) == 1)
    assert(Root.books.indexOf(Root.verses.get(1)) == -1)
    intercept[IllegalArgumentException] { Root.books.distance(Root.genesis, Root.verses.get(1)) }

    val two: Num = Root.verses.get(2)
    assert(Root.verses.indexOf(two) == 1)
    assert(Root.verses.prev(two).get eq Root.verses.get(1))
    assert(Root.verses.next(two).get eq Root.verses.get(3))
    assert(Root.verses.prev(Root.verses.get(1)).isEmpty)
    assert(Root.verses.next(Root.verses.get(3)).isEmpty)
    assert(Root.verses.distance(Root.verses.get(1), Root.verses.get(3)) == 2)
    val dup: Num = Num(2, Root.verses)
    assert(Root.verses.indexOf(dup) == 1)
    assert(Root.verses.next(dup).get eq Root.verses.get(3))
    intercept[IllegalArgumentException] { Root.verses.get(0) }
    intercept[IllegalArgumentException] { Root.verses.get(4) }

    val fromOther: Num = Root.otherVerses.get(2)
    assert(two.compare(fromOther) != 0)
    assert(two.compare(fromOther) == -fromOther.compare(two))
  }

  test("reconstructed English URL resolves to the same structureNames") {
    roundTrip("/book/Genesis")
    roundTrip("/part/Chumash/book/Genesis")
    roundTrip("/Chumash")
    roundTrip("/Psalms")
    roundTrip("/verse/3")
    roundTrip("/verse/ג")
  }

  test("getPaths omits the starting node and toUrl resolves") {
    val paths: Seq[Path] = Root.getPaths(include = _.isInstanceOf[Leaf])
    val names: Seq[Seq[String]] = paths.map(_.structureNames)
    assert(names.contains(Seq("book", "Genesis")))
    assert(names.contains(Seq("book", "Psalms")))
    assert(names.contains(Seq("book", "I Samuel")))
    assert(names.contains(Seq("part", "Chumash", "book", "Genesis")))
    paths.foreach(path =>
      assert(Root.resolve(path.toUrl).structureNames == path.structureNames, path.toUrl)
    )
  }

  test("getPaths skips aliases") {
    val urls: Seq[String] = Root.getPaths(include = _ => true).map(_.toUrl)
    assert(!urls.contains("/Chumash"))
    assert(!urls.contains("/Psalms"))
    assert(urls.contains("/part/Chumash"))
    assert(urls.contains("/book/Psalms"))
  }

  test("toUrl encodes segments") {
    assert(Root.resolve("/book/I Samuel").toUrl == "/book/I%20Samuel")
    assert(Root.resolve("/book/I%20Samuel").last eq Root.samuel)
    assert(Path.encodeSegment("day of the week") == "day%20of%20the%20week")
  }

  test("literal plus in a path segment stays plus") {
    assert(Stores.splitAndDecodeUrl("/a+b") == Seq("a+b"))
    assert(Stores.splitAndDecodeUrl("/a%2Bb") == Seq("a+b"))
    assert(Stores.splitAndDecodeUrl("/a%20b") == Seq("a b"))
    assert(Stores.splitAndDecodeUrl("/" + Path.encodeSegment("a+b")) == Seq("a+b"))
    assert(Path.encodeSegment("a+b") == "a%2Bb")
    object PlusRoot extends Stores[?]:
      override def names: Names = Names("PlusRoot")
      val leaf: Store = Leaf("a+b")
      override def stores: Seq[Store] = Seq(leaf)
    assert(PlusRoot.resolve("/a+b").last eq PlusRoot.leaf)
    assert(PlusRoot.resolve("/a%2Bb").last eq PlusRoot.leaf)
    assert(PlusRoot.resolve(PlusRoot.resolve("/a+b").toUrl).last eq PlusRoot.leaf)
  }

  test("alias target / is illegal and cycles fail") {
    intercept[IllegalArgumentException] { Alias(Names("x"), "/") }
    intercept[IllegalArgumentException] { Alias(Names("x"), "") }
    object Cycle extends Stores[?]:
      override def names: Names = Names("Cycle")
      override def stores: Seq[Store] = Seq(Alias(Names("loop"), "/loop"))
    intercept[IllegalArgumentException] { Cycle.resolve("/loop") }
  }

  test("Path parent init tail lastAs") {
    val path: Path = Root.resolve("/part/Chumash/book/Genesis")
    assert(path.init.toUrl == "/part/Chumash/book")
    assert(path.parent eq path.init.last)
    assert(path.tail.toUrl == "/Chumash/book/Genesis")
    assert(path.lastAs[Leaf] eq Root.genesis)
    assert(path.lastOption[Leaf].get eq Root.genesis)
    assert(path.lastOption[Num].isEmpty)
    intercept[NoSuchElementException] { Root.resolve("/book").parent }
    intercept[ClassCastException] { path.lastAs[Num] }
    intercept[UnsupportedOperationException] { Path.empty.tail }
    intercept[UnsupportedOperationException] { Path.empty.init }
  }

  test("missing name and leftover segments fail") {
    intercept[IllegalArgumentException] { Root.resolve("/book/Missing") }
    intercept[IllegalArgumentException] { Root.resolve("/book/Genesis/extra") }
  }

  test("optional By hop when the name is unique") {
    assert(Root.resolve("/Genesis").last eq Root.genesis)
    assert(Root.resolve("/Genesis").toUrl == "/book/Genesis")
    assert(Root.resolve("/I%20Samuel").last eq Root.samuel)
    assert(Root.resolve("/Chumash/Genesis").last eq Root.genesis)
    assert(Root.resolve("/Chumash/Genesis").toUrl == "/part/Chumash/book/Genesis")
  }

  test("optional By hop is ambiguous across axes") {
    intercept[IllegalArgumentException] { Root.resolve("/1") }
    intercept[IllegalArgumentException] { Root.resolve("/2") }
    assert(Root.resolve("/verse/2").last eq Root.verses.get(2))
    assert(Root.resolve("/chapter/2").last eq Root.chapters.get(2))
  }

  test("attempt and resolveOption") {
    assert(Root.resolveOption("/book/Genesis").map(_.last).contains(Root.genesis))
    assert(Root.resolveOption("/book/Missing").isEmpty)
    assert(Root.attempt("/book/Genesis").exists(_.last eq Root.genesis))
    assert(Root.attempt("/book/Missing") match
      case Left(ResolveError.NotFound("Missing", _)) => true
      case other => fail(other.toString)
    )
    Root.attempt("/2") match
      case Left(err: ResolveError.Ambiguous) =>
        assert(err.name == "2")
        assert(err.axes.length == 2)
      case other => fail(other.toString)
    Root.attempt("/book/Genesis/extra") match
      case Left(ResolveError.Leftover(Seq("extra"), leaf)) => assert(leaf eq Root.genesis)
      case other => fail(other.toString)
    object Cycle extends Stores[?]:
      override def names: Names = Names("Cycle")
      override def stores: Seq[Store] = Seq(Alias(Names("loop"), "/loop"))
    assert(Cycle.attempt("/loop") match
      case Left(_: ResolveError.Cycle) => true
      case other => fail(other.toString)
    )
    assert(Root.attempt("/%") match
      case Left(ResolveError.BadEncoding("/%")) => true
      case other => fail(other.toString)
    )
    assert(Root.attempt("%2") match
      case Left(ResolveError.BadEncoding("%2")) => true
      case other => fail(other.toString)
    )
    assert(Root.attempt("%ZZ") match
      case Left(ResolveError.BadEncoding("%ZZ")) => true
      case other => fail(other.toString)
    )
    assert(Root.resolveOption("/%").isEmpty)
    assert(Root.attempt("/I%20Samuel").exists(_.last eq Root.samuel))
  }

  test("number2names extra names round-trip toUrl") {
    object NamedNumbers extends Stores[?]:
      override def names: Names = Names("NamedNumbers")
      val nums: By.Numbered[Num] = By.Numbered(
        summon[TermCatalog].selector("verse"),
        1,
        3,
        number2names = n => Names(s"n$n")
      )(Num(_, _))
      override def stores: Seq[Store] = Seq(nums)

    val viaDigit: Path = NamedNumbers.resolve("/verse/2")
    assert(viaDigit.lastAs[Num].number == 2)
    assert(viaDigit.toUrl == "/verse/n2")
    assert(NamedNumbers.resolve(viaDigit.toUrl).structureNames == viaDigit.structureNames)
    assert(NamedNumbers.resolve("/verse/n2").last eq NamedNumbers.nums.get(2))
    assert(NamedNumbers.resolve("/verse/ב").last eq NamedNumbers.nums.get(2))
    assert(NamedNumbers.resolve("/verse/ב").toUrl == "/verse/n2")
  }

  test("NumberedStores.findByName checks name2number before indexing all children") {
    var namedCalls: Int = 0
    val nums: By.Numbered[Num] = By.Numbered(
      summon[TermCatalog].selector("verse"),
      1,
      3,
      number2names = n => {
        namedCalls += 1
        Names(s"n$n")
      }
    )(Num(_, _))
    assert(nums.findByName("2").exists(_.number == 2))
    assert(namedCalls == 0)
    assert(nums.findByName(" 2 ").exists(_.number == 2))
    assert(namedCalls == 0)
    assert(nums.findByName("n2").exists(_.number == 2))
    assert(namedCalls == 3)
    assert(nums.findByName(" n2 ").exists(_.number == 2))
  }

  test("Alias wraps bad percent-encoding as ResolveError.BadEncoding and By.Numbered rejects invalid ranges") {
    intercept[ResolveError.BadEncoding](Alias(Names("bad"), "/%ZZ"))
    intercept[IllegalArgumentException](By.Numbered("verse", 3, 2)(Num(_, _)))
    intercept[IllegalArgumentException](By.Numbered("verse", Int.MinValue, Int.MaxValue)(Num(_, _)))
  }
