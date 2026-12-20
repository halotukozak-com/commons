//> using target.platform jvm, native
package halotukozak.commons

import halotukozak.commons.atomic.*

class AtomicArrayTest extends munit.FunSuite:
  private def kind[A](array: AtomicArray[A]): String = array match
    case _: AtomicIntArray => "int"
    case _: AtomicLongArray => "long"
    case _: AtomicRefArray[A] => "ref"

  private def length[A](array: AtomicArray[A]): Int = array.length

  test("the factory picks the implementation from the static type of the array") {
    assertEquals(kind(AtomicArray(Array(1, 2))), "int")
    assertEquals(kind(AtomicArray(Array(1L, 2L))), "long")
    assertEquals(kind(AtomicArray(Array("a", "b"))), "ref")
    assertEquals(kind(AtomicArray(Array[Any](1, 2))), "ref")
    assertEquals(kind(AtomicArray(Array(true, false))), "ref")
  }

  test("a sized numeric array starts at zero") {
    val ints: AtomicIntArray = AtomicIntArray(3)
    val longs: AtomicLongArray = AtomicLongArray(3)
    assertEquals((ints.length, ints.get(0), ints.get(2)), (3, 0, 0))
    assertEquals((longs.length, longs.get(0), longs.get(2)), (3, 0L, 0L))
  }

  test("the array is copied, not shared") {
    val source = Array(1, 2, 3)
    val atomic = AtomicArray(source)
    source(0) = 100
    atomic.set(1, 200)
    assertEquals((atomic.get(0), atomic.get(1)), (1, 200))
    assertEquals(source.toList, List(100, 2, 3))
  }

  test("AtomicIntArray: every method on the specialized type") {
    val a: AtomicIntArray = AtomicArray(Array(10, 20, 30))
    assertEquals(a.length, 3)
    a.set(0, 11)
    assertEquals(a.getAndSet(1, 21), 20)
    assert(a.compareAndSet(2, 30, 31))
    assert(!a.compareAndSet(2, 30, 32))
    assertEquals((a.get(0), a.get(1), a.get(2)), (11, 21, 31))
    assertEquals(
      (a.incrementAndGet(0), a.getAndIncrement(0), a.decrementAndGet(0), a.getAndDecrement(0)),
      (12, 12, 12, 12),
    )
    assertEquals(a.get(0), 11)
    a.add(1, 4)
    a.add(1, -1)
    assertEquals(a.get(1), 24)
  }

  test("AtomicLongArray: every method on the specialized type") {
    val big = 5_000_000_000L
    val a: AtomicLongArray = AtomicArray(Array(big, big + 1))
    assertEquals(a.length, 2)
    a.set(0, big + 10)
    assertEquals(a.getAndSet(1, big + 11), big + 1)
    assert(a.compareAndSet(1, big + 11, big + 12))
    assert(!a.compareAndSet(1, big + 11, big + 13))
    assertEquals(
      (a.incrementAndGet(0), a.getAndIncrement(0), a.decrementAndGet(0), a.getAndDecrement(0)),
      (big + 11, big + 11, big + 11, big + 11),
    )
    a.add(1, 8L)
    assertEquals((a.get(0), a.get(1)), (big + 10, big + 20))
  }

  test("AtomicRefArray: every method on the specialized type") {
    val first = "a"
    val a: AtomicRefArray[String] = AtomicArray(Array(first, "b"))
    assertEquals(a.length, 2)
    a.set(0, "c")
    assertEquals(a.getAndSet(1, "d"), "b")
    assert(!a.compareAndSet(0, first, "e"))
    assert(a.compareAndSet(0, a.get(0), "e"))
    assertEquals((a.get(0), a.get(1)), ("e", "d"))
  }

  test("the generic view reaches every implementation") {
    val ints: AtomicArray[Int] = AtomicArray(Array(1, 2))
    val longs: AtomicArray[Long] = AtomicArray(Array(1L, 2L))
    val refs: AtomicArray[String] = AtomicArray(Array("a", "b"))
    assertEquals((length(ints), length(longs), length(refs)), (2, 2, 2))
    ints.set(0, 10)
    longs.set(0, 10L)
    refs.set(0, "z")
    assertEquals((ints.get(0), longs.get(0), refs.get(0)), (10, 10L, "z"))
    assertEquals((ints.getAndSet(1, 20), longs.getAndSet(1, 20L), refs.getAndSet(1, "y")), (2, 2L, "b"))
    assert(ints.compareAndSet(1, 20, 21) && longs.compareAndSet(1, 20L, 21L) && refs.compareAndSet(1, refs.get(1), "x"))
    assertEquals((ints.get(1), longs.get(1), refs.get(1)), (21, 21L, "x"))
  }

  test("transform methods act on one element and return what their names say") {
    val a = AtomicArray(Array(1, 2, 3))
    a.transform(0)(_ + 10)
    assertEquals(a.getAndTransform(1)(_ * 5), 2)
    assertEquals(a.transformAndGet(2)(_ - 1), 2)
    assertEquals(a.transformAndExtract(0)(c => (c.toString, c + 1)), "11")
    assertEquals((a.get(0), a.get(1), a.get(2)), (12, 10, 2))

    val refs = AtomicArray(Array("a", "b"))
    refs.transform(1)(_ + "!")
    assertEquals(refs.get(1), "b!")
    val none: String | Null = refs.transformAndExtract[String | Null](0)(c => (null, c + "?"))
    assertEquals((none, refs.get(0)), (null, "a?"))
  }

  test("an index out of bounds throws and changes nothing") {
    val a = AtomicArray(Array(1, 2))
    intercept[IndexOutOfBoundsException](a.get(2))
    intercept[IndexOutOfBoundsException](a.set(-1, 0))
    intercept[IndexOutOfBoundsException](a.transform(5)(_ + 1))
    assertEquals((a.get(0), a.get(1)), (1, 2))
  }

  test("an empty array is fine") {
    val a = AtomicArray(Array.empty[Int])
    assertEquals(a.length, 0)
    intercept[IndexOutOfBoundsException](a.get(0))
  }

  test("an element may be null when the type allows it") {
    val a = AtomicArray(Array[String | Null]("a", null))
    assertEquals(a.get(1), null)
    assert(a.compareAndSet(1, null, "b"))
    assertEquals(a.getAndSet(0, null), "a")
    assertEquals((a.get(0), a.get(1)), (null, "b"))
  }
