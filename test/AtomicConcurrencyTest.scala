//> using target.platform jvm
package halotukozak.commons

import halotukozak.commons.atomic.*

class AtomicConcurrencyTest extends munit.FunSuite:
  private val threads = 8

  private def parallel(body: => Unit): Unit =
    val failures = java.util.concurrent.ConcurrentLinkedQueue[Throwable]()
    val all = List.fill(threads)(
      Thread(() =>
        try body
        catch case e: Throwable => failures.add(e): Unit,
      ),
    )
    all.foreach(_.start())
    all.foreach(_.join())
    failures.forEach(e => throw e)

  test("+= is not lost under contention") {
    val int = Atomic(0)
    val long = Atomic(0L)
    parallel {
      for _ <- 1 to 10_000 do
        int += 1
        long += 2L
    }
    assertEquals(int.get, threads * 10_000)
    assertEquals(long.get, threads * 20_000L)
  }

  test("increments and decrements balance out") {
    val a = Atomic(0)
    parallel {
      for _ <- 1 to 10_000 do
        a.incrementAndGet(): Unit
        a.getAndDecrement(): Unit
    }
    assertEquals(a.get, 0)
  }

  test("transform keeps every update") {
    val a = Atomic(List.empty[Int])
    parallel {
      for i <- 1 to 1_000 do a.transform(i :: _)
    }
    assertEquals(a.get.size, threads * 1_000)
  }

  test("transformAndExtract hands every value out exactly once") {
    val counter = Atomic(0)
    val seen = Atomic(Set.empty[Int])
    parallel {
      for _ <- 1 to 1_000 do
        val value = counter.transformAndExtract(c => (c, c + 1))
        seen.transform(_ + value)
    }
    assertEquals(seen.get.size, threads * 1_000)
    assertEquals(counter.get, threads * 1_000)
  }

  test("compareAndSet lets exactly one thread win") {
    val flag = Atomic(false)
    val winners = Atomic(0)
    parallel {
      if flag.compareAndSet(false, true) then winners += 1
    }
    assertEquals(winners.get, 1)
  }

  test("add on every index of an array is not lost under contention") {
    val ints = AtomicIntArray(4)
    val longs = AtomicLongArray(4)
    parallel {
      for i <- 0 until 10_000 do
        ints.add(i % 4, 1)
        longs.add(i % 4, 2L)
    }
    assertEquals((0 until 4).map(i => ints.get(i)).toList, List.fill(4)(threads * 2_500))
    assertEquals((0 until 4).map(i => longs.get(i)).toList, List.fill(4)(threads * 5_000L))
  }

  test("transform on an array element keeps every update") {
    val a = AtomicArray(Array(List.empty[Int], List.empty[Int]))
    parallel {
      for i <- 1 to 1_000 do a.transform(i % 2)(i :: _)
    }
    assertEquals((a.get(0).size, a.get(1).size), (threads * 500, threads * 500))
  }
