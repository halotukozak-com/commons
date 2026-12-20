package halotukozak.commons

import halotukozak.commons.raise.*

class RecoverToNullTest extends munit.FunSuite:
  test("a result passes through") {
    assertEquals(recoverToNull[String](1), 1: Maybe[Int])
  }

  test("a raised error becomes null") {
    assertEquals(recoverToNull[String](raise("x"): Int), null: Maybe[Int])
  }

  test("a thrown exception is not caught") {
    intercept[IllegalStateException](recoverToNull[String](throw IllegalStateException("boom")))
  }

  test("a raise aimed at an enclosing scope passes through") {
    val result = either[Int, String]:
      val raised = recoverToNull[String](raise("inner"): Int)
      val value = recoverToNull[String](1)
      s"$raised $value"
    assertEquals(result, Right("null 1"))
  }
