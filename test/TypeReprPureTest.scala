package halotukozak.commons

/** The same in a file without capture checking. */
class TypeReprPureTest extends munit.FunSuite:
  private def check(actual: String, expected: String)(using munit.Location): Unit = assertEquals(actual, expected)

  test("direct use"):
    check(TypeRepr[Array[Int]], "scala.Array[scala.Int]")
    check(TypeRepr[Array[String | Null]], "scala.Array[scala.Predef.String | scala.Null]")
    check(TypeRepr[Int => Int], "scala.Function1[scala.Int, scala.Int]")
    check(TypeRepr[Int ?=> Int], "scala.ContextFunction1[scala.Int, scala.Int]")

  test("implicit search"):
    check(summon[TypeRepr[Int => Int]], "scala.Function1[scala.Int, scala.Int]")
    check(summon[TypeRepr[List]], "[A >: scala.Nothing <: scala.Any] =>> scala.collection.immutable.List[A]")
