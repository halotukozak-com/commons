package halotukozak.commons

import halotukozak.commons.atomic.*

class AtomicApiTest extends munit.FunSuite:
  private def kind[A](atomic: Atomic[A]): String = atomic match
    case _: AtomicInt => "int"
    case _: AtomicLong => "long"
    case _: AtomicBoolean => "boolean"
    case _: AtomicRef[A] => "ref"

  private def generic[T](value: T): Atomic[T] = Atomic(value)

  test("unapply extracts the value of every implementation") {
    assertEquals(AtomicInt(1) match { case AtomicInt(v) => v }, 1)
    assertEquals(AtomicLong(2L) match { case AtomicLong(v) => v }, 2L)
    assertEquals(AtomicBoolean(true) match { case AtomicBoolean(v) => v }, true)
    assertEquals(AtomicRef("a") match { case AtomicRef(v) => v }, "a")
  }

  test("a type pattern on Atomic[A] tells the implementations apart") {
    assertEquals(kind(Atomic(1)), "int")
    assertEquals(kind(Atomic(1L)), "long")
    assertEquals(kind(Atomic(true)), "boolean")
    assertEquals(kind(Atomic("a")), "ref")
    assertEquals(kind(AtomicRef(1)), "ref")
    assertEquals(kind(AtomicRef[Any](1)), "ref")
  }

  test("Atomic[Any] and generic code get a reference that accepts any value") {
    val any = Atomic[Any](1)
    assertEquals(kind(any), "ref")
    any.set("x")
    assertEquals(any.get, "x")

    val viaGeneric = generic[Any](1)
    assertEquals(kind(viaGeneric), "ref")
    viaGeneric.value = "y"
    assertEquals(viaGeneric.get, "y")

    val nullable = generic[String | Null](null)
    assert(nullable.compareAndSet(null, "z"))
    assertEquals(nullable.get, "z")
  }

  test("AtomicInt: every method on the specialized type") {
    val a: AtomicInt = Atomic(1000)
    a.value = 2000
    assertEquals(a.getAndSet(3000), 2000)
    assert(a.compareAndSet(3000, 4000))
    assert(!a.compareAndSet(3000, 5000))
    a.transform(_ + 1)
    assertEquals(a.getAndTransform(_ * 2), 4001)
    assertEquals(a.transformAndGet(_ - 1), 8001)
    assertEquals(a.transformAndExtract(c => (c.toString, c + 1)), "8001")
    assertEquals(a.get, 8002)
  }

  test("AtomicLong: every method on the specialized type") {
    val big = 5_000_000_000L
    val a: AtomicLong = Atomic(big)
    a.value = big + 1
    assertEquals(a.getAndSet(big + 2), big + 1)
    assert(a.compareAndSet(big + 2, big + 3))
    assert(!a.compareAndSet(big + 2, big + 4))
    a.transform(_ + 1)
    assertEquals(a.getAndTransform(_ * 2), big + 4)
    assertEquals(a.transformAndGet(_ - 1), 2 * (big + 4) - 1)
    assertEquals(a.transformAndExtract(c => (c.toString, c + 1)), (2 * (big + 4) - 1).toString)
    assertEquals(a.get, 2 * (big + 4))
  }

  test("AtomicBoolean: every method on the specialized type") {
    val a: AtomicBoolean = Atomic(false)
    a.value = true
    assertEquals(a.getAndSet(false), true)
    assert(a.compareAndSet(false, true))
    assert(!a.compareAndSet(false, false))
    a.transform(!_)
    assertEquals(a.get, false)
    assertEquals(a.getAndTransform(!_), false)
    assertEquals(a.transformAndGet(!_), false)
    assertEquals(a.transformAndExtract(c => (c.toString, !c)), "false")
    assertEquals(a.get, true)
  }

  test("AtomicRef: every method on the specialized type") {
    val first = "a"
    val a: AtomicRef[String] = AtomicRef(first)
    a.value = "b"
    assertEquals(a.getAndSet("c"), "b")
    assert(!a.compareAndSet(first, "d"))
    assert(a.compareAndSet(a.get, "d"))
    a.transform(_ + "!")
    assertEquals(a.getAndTransform(_ + "?"), "d!")
    assertEquals(a.transformAndGet(_ + "."), "d!?.")
    assertEquals(a.transformAndExtract(c => (c.length, c + "#")), 4)
    assertEquals(a.get, "d!?.#")
  }

  test("transformAndExtract returns any result type") {
    val a = Atomic(List(1, 2, 3))
    val size: Int = a.transformAndExtract(l => (l.size, l.tail))
    val empty: Boolean = a.transformAndExtract(l => (l.isEmpty, l))
    val nothing: String | Null = a.transformAndExtract[String | Null](l => (null, l))
    val unit: Unit = a.transformAndExtract(l => ((), l.tail))
    assertEquals((size, empty, nothing, unit, a.get), (3, false, null, (), List(3)))
  }

  test("an exception in the function leaves the value alone") {
    val a = Atomic(1)
    intercept[IllegalStateException](a.transform(_ => throw IllegalStateException("boom")))
    assertEquals(a.get, 1)
    val r = Atomic("a")
    intercept[IllegalStateException](r.transformAndExtract[Int](_ => throw IllegalStateException("boom")))
    assertEquals(r.get, "a")
  }

  test("the function may touch another atomic") {
    val a = Atomic(1)
    val b = Atomic(10)
    a.transform { x =>
      b += x
      x + 1
    }
    assertEquals((a.get, b.get), (2, 11))
  }

  test("numeric operations wrap around instead of failing") {
    val max = Atomic(Int.MaxValue)
    max += 1
    assertEquals(max.get, Int.MinValue)
    val zero = Atomic(0)
    zero -= Int.MinValue
    assertEquals(zero.get, Int.MinValue)
    val longMax = Atomic(Long.MaxValue)
    longMax += 1
    assertEquals(longMax.get, Long.MinValue)
    val longZero = Atomic(0L)
    longZero -= Long.MinValue
    assertEquals(longZero.get, Long.MinValue)
  }

  test("transform finishes on values that are boxed when stored") {
    val double = Atomic(1.5)
    double.transform(_ + 1)
    assertEquals(double.get, 2.5)
    val char = Atomic('a')
    assertEquals(char.transformAndGet(c => (c + 1).toChar), 'b')
    val any = Atomic[Any](1000)
    assertEquals(any.getAndTransform(_ => 2000), 1000)
    val array = AtomicArray(Array(1.5, 2.5))
    array.transform(1)(_ * 2)
    assertEquals(array.get(1), 5.0)
  }
