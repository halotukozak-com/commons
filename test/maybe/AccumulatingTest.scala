package halotukozak.commons
package raise

class AccumulatingTest extends munit.FunSuite:
  private def ok(v: Int): Outcome[Unit, String, Int] = Outcome.Ok((), v)
  private def recovered(v: Int, e: String): Outcome[Unit, String, Int] = Outcome.Bad((), ::(e, Nil), Some(v))
  private def failed(e: String): Outcome[Unit, String, Int] = Outcome.Bad((), ::(e, Nil), None)

  private def sum(a: Outcome[Unit, String, Int], b: Outcome[Unit, String, Int])(using Raise[::[String]]): Int =
    a.!! + b.!!

  test("accumulating goes on with a recovered value and keeps its error") {
    assertEquals(accumulating[::[String], Int](sum(recovered(1, "a"), ok(2))), Ior.Both(::("a", Nil), 3))
  }

  test("accumulating of clean results adds no errors") {
    assertEquals(accumulating[::[String], Int](sum(ok(1), ok(2))), Ior.Right(3))
  }

  test("a failure without a value stops the block, with the errors noted so far first") {
    assertEquals(
      accumulating[::[String], Int](sum(recovered(1, "a"), failed("b"))),
      Ior.Left(::("a", List("b"))),
    )
  }

  test("abortOnErrors stops the block with the errors noted so far, before the next step runs") {
    var reached = false
    val result = accumulating[::[String], Int]:
      val first = recovered(1, "a").!!
      summon[Accumulating[::[String]]].abortOnErrors()
      reached = true
      first
    assertEquals(result, Ior.Left(::("a", Nil)))
    assert(!reached)
  }

  test("abortOnErrors goes on when nothing was noted") {
    val result = accumulating[::[String], Int]:
      val first = ok(1).!!
      summon[Accumulating[::[String]]].abortOnErrors()
      first + 1
    assertEquals(result, Ior.Right(2))
  }

  test("hasErrors tells whether an error was noted so far") {
    val result = accumulating[::[String], (Boolean, Boolean)]:
      val before = summon[Accumulating[::[String]]].hasErrors
      val _ = recovered(1, "a").!!
      (before, summon[Accumulating[::[String]]].hasErrors)
    assertEquals(result, Ior.Both(::("a", Nil), (false, true)))
  }

  test("the same code raises the first error in an either, dropping the recovered value") {
    assertEquals(either[::[String], Int](sum(recovered(1, "a"), ok(2))), Left(::("a", Nil)))
  }

  test("an Ior is a stage of the pipeline too") {
    val first: Ior[::[String], Int] = Ior.Both(::("lex", Nil), 10)
    val second: Ior[::[String], Int] = Ior.Left(::("parse", Nil))
    assertEquals(accumulating[::[String], Int](first.!! + second.!!), Ior.Left(::("lex", List("parse"))))
  }

  test("withError maps the errors of a recovered value into the enclosing accumulating scope") {
    val result = accumulating[::[Int], Int]:
      withError[::[String], ::[Int], Int](es => ::(es.head.length, Nil))(recovered(7, "abc").!!)
    assertEquals(result, Ior.Both(::(3, Nil), 7))
  }

  test("a scope over Unit only remembers that something was noted") {
    val result = accumulating[Unit, Int]:
      summon[Accumulating[Unit]].recover((), 1) + summon[Accumulating[Unit]].recover((), 2)
    assertEquals(result, Ior.Both((), 3))
  }

  test("Combine concatenates lists, vectors and sets, and a set drops the duplicates") {
    assertEquals(summon[Combine[List[Int]]](List(1, 2), List(2, 3)), List(1, 2, 2, 3))
    assertEquals(summon[Combine[Vector[Int]]](Vector(1), Vector(2)), Vector(1, 2))
    assertEquals(summon[Combine[Set[Int]]](Set(1, 2), Set(2, 3)), Set(1, 2, 3))
  }

  test("a non-empty list stays non-empty") {
    val combined: ::[Int] = summon[Combine[::[Int]]](::(1, Nil), ::(2, Nil))
    assertEquals(combined, ::(1, List(2)))
  }

  test("accumulating collects the errors of a collection type") {
    val result = accumulating[Vector[String], Int]:
      withError[::[String], Vector[String], Int](es => es.toVector)(recovered(1, "a").!! + recovered(2, "b").!!)
    assertEquals(result, Ior.Both(Vector("a", "b"), 3))
  }
