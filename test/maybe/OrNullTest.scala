package halotukozak.commons

class OrNullTest extends munit.FunSuite:
  private val numbers = List(3, 1, 4, 1, 5)
  private val empty = List.empty[Int]

  private def assertNull(value: Any)(using munit.Location): Unit = assert(value == null, value)

  test("headOrNull and lastOrNull") {
    assertEquals(numbers.headOrNull, 3)
    assertEquals(numbers.lastOrNull, 5)
    assertNull(empty.headOrNull)
    assertNull(empty.lastOrNull)
  }

  test("findOrNull, findLastOrNull and collectFirstOrNull") {
    assertEquals(numbers.findOrNull(_ > 3), 4)
    assertEquals(numbers.findLastOrNull(_ < 4), 1)
    assertEquals(numbers.collectFirstOrNull { case n if n > 3 => n * 10 }, 40)
    assertNull(numbers.findOrNull(_ > 9))
    assertNull(numbers.findLastOrNull(_ > 9))
    assertNull(numbers.collectFirstOrNull { case n if n > 9 => n })
  }

  test("maxOrNull, minOrNull, maxByOrNull and minByOrNull") {
    assertEquals(numbers.maxOrNull, 5)
    assertEquals(numbers.minOrNull, 1)
    assertEquals(numbers.maxByOrNull(-_), 1)
    assertEquals(numbers.minByOrNull(-_), 5)
    assertNull(empty.maxOrNull)
    assertNull(empty.minOrNull)
    assertNull(empty.maxByOrNull(-_))
    assertNull(empty.minByOrNull(-_))
  }

  test("reduceOrNull, reduceLeftOrNull and reduceRightOrNull") {
    val words = List("a", "b", "c")
    assertEquals(words.reduceOrNull(_ + _), "abc")
    assertEquals(words.reduceLeftOrNull((acc, s) => s"($acc$s)"), "((ab)c)")
    assertEquals(words.reduceRightOrNull((s, acc) => s"($s$acc)"), "(a(bc))")
    assertNull(empty.reduceOrNull(_ + _))
    assertNull(empty.reduceLeftOrNull(_ + _))
    assertNull(empty.reduceRightOrNull(_ + _))
  }

  test("getOrNull on a sequence takes an index") {
    assertEquals(numbers.getOrNull(2), 4)
    assertNull(numbers.getOrNull(-1))
    assertNull(numbers.getOrNull(5))
  }

  test("getOrNull on a map takes a key") {
    val map = Map(1 -> "one")
    assertEquals(map.getOrNull(1), "one")
    assertNull(map.getOrNull(2))
  }

  test("the methods of IterableOnce work on an iterator") {
    assertEquals(Iterator(1, 2, 3).findOrNull(_ > 1), 2)
    assertEquals(Iterator(1, 2, 3).maxOrNull, 3)
  }

  test("the result goes on with ?> and ?:") {
    assertEquals((numbers.findOrNull(_ > 3) ?> (_ * 2)) ?: 0, 8)
  }

  test("singleOrNull is the only element, and null for none or several") {
    assertEquals(List(7).singleOrNull, 7)
    assertNull(empty.singleOrNull)
    assertNull(numbers.singleOrNull)
    assertEquals(Iterator(7).singleOrNull, 7)
  }

  test("singleOrNull with a predicate looks only at the matching elements") {
    assertEquals(numbers.singleOrNull(_ > 4), 5)
    assertNull(numbers.singleOrNull(_ == 1))
    assertNull(numbers.singleOrNull(_ > 9))
  }

  test("nextOrNull takes the next element of an iterator") {
    val iterator = Iterator(1)
    assertEquals(iterator.nextOrNull, 1)
    assertNull(iterator.nextOrNull)
  }

  test("ties go to the first element, as in the stdlib") {
    val words = List("bb", "aa", "c", "d")
    assertEquals(words.maxByOrNull(_.length), "bb")
    assertEquals(words.minByOrNull(_.length), "c")
  }

  test("maxByOrNull calls the function once per element, and findOrNull stops at the first match") {
    var calls = 0
    numbers.maxByOrNull { n => calls += 1; n }
    assertEquals(calls, numbers.size)
    calls = 0
    numbers.findOrNull { n => calls += 1; n == 1 }
    assertEquals(calls, 2)
  }

  // `IeeeOrdering` propagates `NaN` in `min` and `max`, though its `lteq` and `gteq` are false for it
  test("maxOrNull and minOrNull follow the ordering's own max and min") {
    given Ordering[Double] = Ordering.Double.IeeeOrdering
    for values <- List(List(Double.NaN, 1.0), List(1.0, Double.NaN)) do {
      assert(values.maxOrNull.nn.isNaN, values)
      assert(values.minOrNull.nn.isNaN, values)
    }
  }
