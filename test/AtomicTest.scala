package halotukozak.commons

import halotukozak.commons.atomic.*

class AtomicTest extends munit.FunSuite:
  test("the factory picks the implementation from the static type") {
    val int: AtomicInt = Atomic(1)
    val long: AtomicLong = Atomic(1L)
    val boolean: AtomicBoolean = Atomic(true)
    val any: AtomicRef[String] = Atomic("a")
    val widened: AtomicRef[Any] = Atomic[Any](1)
    assertEquals((int.get, long.get, boolean.get, any.get, widened.get), (1, 1L, true, "a", 1: Any))
  }

  test("get, set, getAndSet and compareAndSet") {
    val a = Atomic("a")
    a.value = "b"
    assertEquals(a.getAndSet("c"), "b")
    assert(!a.compareAndSet("b", "d"))
    assert(a.compareAndSet(a.get, "d"))
    assertEquals(a.get, "d")
  }

  test("transform methods return what their names say") {
    val a = Atomic(List(1))
    a.transform(2 :: _)
    assertEquals(a.get, List(2, 1))
    assertEquals(a.getAndTransform(3 :: _), List(2, 1))
    assertEquals(a.transformAndGet(_.tail), List(2, 1))
    assertEquals(a.transformAndExtract(list => (list.head, list.tail)), 2)
    assertEquals(a.get, List(1))
  }

  test("primitives are compared by value through the generic type") {
    def add(a: Atomic[Int], n: Int): Int = a.transformAndGet(_ + n)
    def add2(a: Atomic[Long], n: Long): Long = a.transformAndGet(_ + n)
    assertEquals(add(Atomic(1000), 1), 1001)
    assertEquals(add2(Atomic(1000L), 1L), 1001L)
  }

  test("transform retries when the value changes while the function runs") {
    val a = Atomic(0)
    var runs = 0
    a.transform { current =>
      runs += 1
      if runs == 1 then a += 10
      current + 1
    }
    assertEquals((a.get, runs), (11, 2))
  }

  test("numeric operations") {
    val i = Atomic(5)
    i += 3
    i -= 1
    assertEquals((i.incrementAndGet(), i.getAndIncrement(), i.decrementAndGet(), i.getAndDecrement()), (8, 8, 8, 8))
    assertEquals(i.get, 7)

    val l = Atomic(5L)
    l += 3
    l -= 1
    assertEquals((l.incrementAndGet(), l.getAndIncrement(), l.decrementAndGet(), l.getAndDecrement()), (8L, 8L, 8L, 8L))
    assertEquals(l.get, 7L)
  }

  test("a nullable reference holds null and is compared with null") {
    val a: AtomicRef[String | Null] = Atomic[String | Null](null)
    assertEquals(a.get, null)
    assert(a.compareAndSet(null, "x"))
    assertEquals(a.getAndSet(null), "x")
    assertEquals(a.transformAndGet(_ => null), null)
  }

  test("Null alone and Nothing-free nullable primitives go to AtomicAny") {
    val n = Atomic(null)
    assertEquals(n.get, null)
    val boxed: AtomicRef[Int | Null] = Atomic[Int | Null](null)
    assert(boxed.compareAndSet(null, 7))
    assertEquals(boxed.transformAndGet(_.nn + 1), 8)
  }

  test("a primitive widened to Any or AnyVal is boxed and compared by reference") {
    val any: AtomicRef[Any] = Atomic[Any](1)
    val one = any.get
    assert(any.compareAndSet(one, 2))
    assert(!any.compareAndSet(Integer.valueOf(1000), 3))
    val big = Atomic[Any](1000)
    val held = big.get
    assert(big.compareAndSet(held, 1))
    val anyVal = Atomic[AnyVal](true)
    assertEquals(anyVal.getAndSet(1L), true)
  }

  test("java.lang boxes are references, not primitives") {
    val boxed: AtomicRef[java.lang.Integer] = Atomic(java.lang.Integer.valueOf(5))
    assertEquals(boxed.transformAndGet(i => java.lang.Integer.valueOf(i.intValue + 1)).intValue, 6)
  }

  test("AnyRef values: arrays, options, functions and the Atomic itself") {
    val arr = Array(1, 2)
    val a = Atomic(arr)
    assert(a.get eq arr)
    val opt = Atomic(Option.empty[Int])
    opt.value = Some(1)
    assertEquals(opt.get, Some(1))
    val nested = Atomic(Atomic(1))
    nested.get += 1
    assertEquals(nested.get.get, 2)
    val f = Atomic((i: Int) => i + 1)
    assertEquals(f.get(1), 2)
  }

  test("an Atomic of Unit and of a union type") {
    val u = Atomic(())
    u.value = ()
    assertEquals(u.get, ())
    val union = Atomic[Int | String](1)
    union.value = "a"
    assertEquals(union.get, "a")
  }

  test("the generic view sees the same state as the specialized one") {
    val i = Atomic(1)
    val view: Atomic[Int] = i
    view.value = 5
    assertEquals(i.get, 5)
    i += 1
    assertEquals(view.get, 6)
    val b: Atomic[Boolean] = Atomic(false)
    assert(b.compareAndSet(false, true))
    assert(b.get)
  }
