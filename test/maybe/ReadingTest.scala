package halotukozak.commons
package raise

import java.util.NoSuchElementException

// A container that carries a context and so cannot be built from a bare value or error: it has no `fromValue` or
// `fromError`, and its value is last among its type parameters, as `Unlift` asks.
enum Reading[+C, +E, +V]:
  case Good(ctx: C, value: V)
  case Bad(ctx: C, errors: ::[E])

given [C, E] => Unlift[[V] =>> Reading[C, E, V]]:
  type Error = ::[E]
  def hasError[A](elem: Reading[C, E, A]): Boolean = elem.isInstanceOf[Reading.Bad[?, ?, ?]]
  def hasValue[A](elem: Reading[C, E, A]): Boolean = elem.isInstanceOf[Reading.Good[?, ?, ?]]
  def value[A](elem: Reading[C, E, A]): A = elem match
    case Reading.Good(_, value) => value
    case _ => throw NoSuchElementException("value on Bad")
  def error[A](elem: Reading[C, E, A]): ::[E] = elem match
    case Reading.Bad(_, errors) => errors
    case _ => throw NoSuchElementException("error on Good")

class ReadingTest extends munit.FunSuite:
  private def good(v: Int): Reading[Unit, String, Int] = Reading.Good((), v)
  private def bad(e: String): Reading[Unit, String, Int] = Reading.Bad((), ::(e, Nil))

  test("!! gives the value of a container that has no fromValue and fromError") {
    assertEquals(either[::[String], Int](good(1).!!), Right(1))
  }

  test("!! raises the errors of a failed one") {
    assertEquals(either[::[String], Int](bad("x").!!), Left(::("x", Nil)))
  }

  test("bindAll unwraps every element") {
    assertEquals(either[::[String], List[Int]](List(good(1), good(2)).bindAll), Right(List(1, 2)))
    assertEquals(either[::[String], List[Int]](List(good(1), bad("x")).bindAll), Left(::("x", Nil)))
  }

  test("the conversions are available") {
    import Branch.*
    assertEquals(good(1).toOption, Some(1))
    assertEquals(bad("x").toOption, None)
    assertEquals(bad("x").toEither("e"), Left("e"))
  }
