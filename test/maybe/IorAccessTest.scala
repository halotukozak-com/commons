package halotukozak.commons
package raise

class IorAccessTest extends munit.FunSuite:
  private val ior: Unlift[[A] =>> Ior[String, A]] { type Error = String } = Ior.ior[String]

  test("reading the missing side of an Ior throws"):
    intercept[NoSuchElementException](ior.value(Ior.Left("e")))
    intercept[NoSuchElementException](ior.error(Ior.Right(1)))
