package halotukozak.commons
package raise

import java.util.NoSuchElementException

// A container with a context that fails and may still hold a value, with its value last, as `Unwrap` asks.
enum Outcome[+C, +E, +V]:
  case Ok(ctx: C, value: V)
  case Bad(ctx: C, errors: ::[E], recovered: Option[V])

given [C, E] => Unwrap[[V] =>> Outcome[C, E, V]]:
  type Error = ::[E]
  def isFailed[A](elem: Outcome[C, E, A]): Boolean = elem.isInstanceOf[Outcome.Bad[?, ?, ?]]
  def unwrap[A](elem: Outcome[C, E, A]): A = elem match
    case Outcome.Ok(_, value) => value
    case _ => throw NoSuchElementException("unwrap on Bad")
  def error[A](elem: Outcome[C, E, A]): ::[E] = elem match
    case Outcome.Bad(_, errors, _) => errors
    case _ => throw NoSuchElementException("error on Ok")
  override def recovered[A](elem: Outcome[C, E, A]): Maybe[A] = elem match
    case Outcome.Bad(_, _, Some(value)) => value
    case _ => null

class RecoveredTest extends munit.FunSuite:
  private val partial = summon[Unwrap[[V] =>> Outcome[Unit, String, V]]]
  private val ior = summon[Unwrap[[A] =>> Ior[String, A]]]

  test("a container that fails and recovers a value still reads like any Unwrap") {
    val ok: Outcome[Unit, String, Int] = Outcome.Ok((), 1)
    val bad: Outcome[Unit, String, Int] = Outcome.Bad((), ::("x", Nil), None)
    assertEquals(either[::[String], Int](ok.!!), Right(1))
    assertEquals(either[::[String], Int](bad.!!), Left(::("x", Nil)))
  }

  test("recovered is the value of a failed container, if it has one") {
    assertEquals(partial.recovered(Outcome.Bad((), ::("x", Nil), Some(1))), 1)
    assertEquals(partial.recovered(Outcome.Bad((), ::("x", Nil), None)), null)
    assertEquals(partial.recovered(Outcome.Ok((), 1)), null)
  }

  test("a container that never recovers a value has none") {
    assertEquals(summon[Unwrap[Option]].recovered(None), null)
    assertEquals(summon[Unwrap[[R] =>> Either[String, R]]].recovered(Left("x")), null)
  }

  test("an Ior is failed unless it is Right, and recovers the value of Both") {
    assertEquals(ior.isFailed(Ior.Right(1)), false)
    assertEquals(ior.isFailed(Ior.Left("x")), true)
    assertEquals(ior.isFailed(Ior.Both("x", 1)), true)
    assertEquals(ior.recovered(Ior.Both("x", 1)), 1)
    assertEquals(ior.recovered(Ior.Left("x")), null)
    assertEquals(ior.error(Ior.Both("x", 1)), "x")
  }

  test("!! on a Both raises its error and drops the value") {
    val both: Ior[String, Int] = Ior.Both("x", 1)
    val right: Ior[String, Int] = Ior.Right(1)
    assertEquals(either[String, Int](both.!!), Left("x"))
    assertEquals(either[String, Int](right.!!), Right(1))
  }
