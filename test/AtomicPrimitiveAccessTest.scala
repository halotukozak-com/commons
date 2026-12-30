package halotukozak.commons

import halotukozak.commons.atomic.*

class AtomicPrimitiveAccessTest extends munit.FunSuite:
  private def exercise[A](atomic: Atomic[A], first: A, second: A): Unit =
    atomic.set(second)
    assertEquals(atomic.value, second)
    assertEquals(atomic.getAndSet(first), second)
    assertEquals(atomic.get, first)

  test("set and getAndSet work through the generic Atomic for every implementation") {
    exercise[Int](Atomic(1), 1, 2)
    exercise[Long](Atomic(1L), 1L, 2L)
    exercise[Boolean](Atomic(true), true, false)
    exercise[String](Atomic("a"), "a", "b")
  }

  test("value reads and writes on the specialized implementations") {
    val int = AtomicInt(1)
    int.value = 2
    assertEquals(int.value, 2)
    val long = AtomicLong(1L)
    long.set(2L)
    assertEquals(long.value, 2L)
    val boolean = AtomicBoolean(false)
    boolean.set(true)
    assert(boolean.value)
    val ref = AtomicRef("a")
    assertEquals(ref.value, "a")
  }
