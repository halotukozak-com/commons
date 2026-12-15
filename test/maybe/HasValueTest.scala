package halotukozak.commons
package raise

import java.util.NoSuchElementException

// A container with a context that fails and may still hold a value, with its value last, as `Unlift` asks.
enum Outcome[+C, +E, +V]:
  case Ok(ctx: C, value: V)
  case Bad(ctx: C, errors: ::[E], recovered: Option[V])

given [C, E] => Unlift[[V] =>> Outcome[C, E, V]]:
  type Error = ::[E]
  def hasError[A](elem: Outcome[C, E, A]): Boolean = elem.isInstanceOf[Outcome.Bad[?, ?, ?]]
  def value[A](elem: Outcome[C, E, A]): A = elem match
    case Outcome.Ok(_, value) => value
    case Outcome.Bad(_, _, Some(value)) => value
    case _ => throw NoSuchElementException("value on Bad without a value")
  def error[A](elem: Outcome[C, E, A]): ::[E] = elem match
    case Outcome.Bad(_, errors, _) => errors
    case _ => throw NoSuchElementException("error on Ok")
  def hasValue[A](elem: Outcome[C, E, A]): Boolean = elem match
    case Outcome.Bad(_, _, recovered) => recovered.isDefined
    case _ => true

class HasValueTest extends munit.FunSuite:
  private val partial = summon[Unlift[[V] =>> Outcome[Unit, String, V]]]
  private val ior = summon[Unlift[[A] =>> Ior[String, A]]]

  test("a container that fails and recovers a value still reads like any other container") {
    val ok: Outcome[Unit, String, Int] = Outcome.Ok((), 1)
    val bad: Outcome[Unit, String, Int] = Outcome.Bad((), ::("x", Nil), None)
    assertEquals(either[::[String], Int](ok.!!), Right(1))
    assertEquals(either[::[String], Int](bad.!!), Left(::("x", Nil)))
  }

  test("hasValue is true for a failed container that carries a value, and its value is that value") {
    val withValue = Outcome.Bad((), ::("x", Nil), Some(1))
    val without = Outcome.Bad((), ::("x", Nil), None)
    assertEquals(partial.hasValue(withValue), true)
    assertEquals(partial.value(withValue), 1)
    assertEquals(partial.hasValue(without), false)
    assertEquals(partial.hasValue(Outcome.Ok((), 1)), true)
  }

  test("a container with two states has a value unless it failed") {
    assertEquals(summon[Unlift[Option]].hasValue(None), false)
    assertEquals(summon[Unlift[Option]].hasValue(Some(1)), true)
    assertEquals(summon[Unlift[[R] =>> Either[String, R]]].hasValue(Left("x")), false)
  }

  test("an Ior has an error unless it is Right, and has a value unless it is Left") {
    assertEquals(ior.hasError(Ior.Right(1)), false)
    assertEquals(ior.hasError(Ior.Left("x")), true)
    assertEquals(ior.hasError(Ior.Both("x", 1)), true)
    assertEquals(ior.hasValue(Ior.Both("x", 1)), true)
    assertEquals(ior.hasValue(Ior.Left("x")), false)
    assertEquals(ior.value(Ior.Both("x", 1)), 1)
    assertEquals(ior.error(Ior.Both("x", 1)), "x")
  }

  test("toOption and toMaybe give the value when there is one, toEither follows the failure") {
    val both: Ior[String, Int] = Ior.Both("x", 1)
    val left: Ior[String, Int] = Ior.Left("x")
    assertEquals(ior.toOption(both), Some(1))
    assertEquals(ior.toMaybe(both), 1)
    assertEquals(ior.toOption(left), None)
    assertEquals(ior.toEither(both)("e"), Left("e"))
  }

  test("!! on a Both raises its error and drops the value") {
    val both: Ior[String, Int] = Ior.Both("x", 1)
    val right: Ior[String, Int] = Ior.Right(1)
    assertEquals(either[String, Int](both.!!), Left("x"))
    assertEquals(either[String, Int](right.!!), Right(1))
  }
