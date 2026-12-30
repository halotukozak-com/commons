package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

class UtilsTest extends munit.FunSuite:

  test("assumeTheSame accepts only equal types"):
    assumeTheSame[List[Int], List[Int]]
    assert(compileErrors("assumeTheSame[Int, Any]").contains("scala.Int is not the same type as scala.Any"))

  test("assumeSubtype accepts only subtypes"):
    assumeSubtype[Int, Any]
    assert(compileErrors("assumeSubtype[Any, Int]").contains("scala.Any is not a subtype of scala.Int"))

  test("assumeIs accepts only values conforming to the type"):
    assumeIs[Int](1)
    assumeIs[Any]("a")
    assumeIs[Array[Int]^](Array(1))
    assert(compileErrors("assumeIs[String](1)").contains("Value is not of type scala.Predef.String. Got: scala.Int"))

  test("assumeExists accepts only types with a given"):
    assumeExists[Ordering[Int]]
    assert(
      compileErrors("assumeExists[Ordering[Thread]]").contains(
        "No given instance of scala.math.Ordering[java.lang.Thread]",
      ),
    )
