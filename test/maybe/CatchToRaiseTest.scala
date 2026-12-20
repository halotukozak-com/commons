package halotukozak.commons

import halotukozak.commons.raise.*
import java.io.{FileNotFoundException, IOException}

class CatchToRaiseTest extends munit.FunSuite:
  test("a result passes through and transform does not run") {
    val result = either[String, Int]:
      catchToRaise[IOException](_ => fail("transform must not run"))(1)
    assertEquals(result, Right(1))
  }

  test("a matching exception, subclasses included, is raised as transform's result") {
    val result = either[String, Int]:
      catchToRaise[IOException](_.getClass.getSimpleName.nn)(throw FileNotFoundException("x"))
    assertEquals(result, Left("FileNotFoundException"))
  }

  test("an exception of another type propagates") {
    intercept[IllegalStateException] {
      either[String, Int]:
        catchToRaise[IOException](_ => "io")(throw IllegalStateException("boom"))
    }
  }

  test("InterruptedException is caught when it is the named type") {
    val result = either[String, Int]:
      catchToRaise[InterruptedException](_ => "cancelled")(throw InterruptedException())
    assertEquals(result, Left("cancelled"))
  }

  test("a fatal error propagates even when the named type covers it") {
    // `intercept` lets fatal errors through, so the propagation is observed by hand
    val propagated =
      try
        either[String, Int](catchToRaise[Throwable](_ => "caught")(throw OutOfMemoryError())): Unit
        false
      catch case _: OutOfMemoryError => true
    assert(propagated)
  }

  test("a raise aimed at an enclosing scope passes through") {
    val result = either[String, Int]:
      catchToRaise[Throwable](_ => "caught")(raise("mine"))
    assertEquals(result, Left("mine"))
  }
