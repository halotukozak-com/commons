package halotukozak.commons

import halotukozak.commons.Branch.given

import scala.util.Try
import halotukozak.commons.raise.*

// 1:1 port of Arrow's `NullableSpec` (arrow-core, commonTest/arrow/core/raise/NullableSpec.kt).
//
// Mapping of Arrow names to this library:
//   nullable { }        -> nullable { }            (exists)
//   bind()              -> !!                      (exists; Option and Either go through Branch)
//   ensure(predicate)   -> assume(predicate)       (exists)
//   ensureNotNull(x)    -> x.!!                    (exists; returns the value, as Scala has no smart-cast contracts)
//   ignoreErrors { }    -> ignoreErrors { }        (exists)
//   recover(block, f)   -> recover(block)(f)       (exists)
//   raise(e)            -> raise(e)                (exists)
//
// Arrow uses kotest property testing (checkAll); munit has no equivalent in this project's deps,
// so every property is expressed as a fixed sample table instead.
/** Looks like a container, but has no `Branch` instance. */
private final case class UnwrappableBox[A](value: A)

class MaybeTest extends munit.FunSuite:

  // Throws, but is typed `A` rather than `Nothing`: a `throw` in a by-name argument trips a compiler bug
  // (Scala 3.9.0/3.10.1, -Yexplicit-nulls) that makes later nullable references in the class body count as
  // non-null, so e.g. `null: Int | Null` is cast and unboxed to `0`.
  private def throwing[A](e: Throwable = IllegalStateException("This should not be executed")): A = throw e

  private val booleans = List(true, false)
  private val ints = List(Int.MinValue, -1, 0, 1, 42, Int.MaxValue)
  private val maybeInts: List[Maybe[Int]] = null :: ints
  private val lists: List[List[Maybe[Int]]] = List(Nil, List(1), List(1, null), List(null), List(1, 2, 3))

  test("ensureNullInNullableComputation") {
    for
      predicate <- booleans
      i <- ints
    do
      val result = nullable {
        halotukozak.commons.raise.assume(predicate) // qualified: munit.FunSuite.assume would win otherwise
        i
      }
      assertEquals(result, if predicate then i else null)
  }

  test("ensureNotNullInNullableComputation") {
    def square(i: Int): Int = i * i
    for i <- maybeInts do
      val result = nullable {
        square(i.!!) // Scala has no contracts: the non-null value is the result of !!
      }
      assertEquals(result, if i == null then null else square(i))
  }

  test("shortCircuitNull") {
    val result = nullable {
      val number: Int = "s".length
      (if number > 1 then number.toString else null).!!
      throw IllegalStateException("This should not be executed")
    }
    assert(result == null)
  }

  test("ensureNotNullShortCircuit") {
    val result = nullable {
      val number: Int = "s".length
      (if number > 1 then number else null).!!
      throw IllegalStateException("This should not be executed")
    }
    assert(result == null)
  }

  test("simpleCase") {
    val result = nullable {
      Some("s".length).!!
    }
    assertEquals(result, 1)
  }

  test("multipleTypes") {
    val result = nullable {
      val number = "s".length
      val string = Option(number.toString).!!
      string
    }
    assertEquals(result, "1")
  }

  test("bindingOptionInNullable") {
    val result = nullable {
      val number = Some("s".length)
      val string = number.map(_.toString).!!
      string
    }
    assertEquals(result, "1")
  }

  test("bindingEitherInNullable") {
    val result = nullable {
      val number: Either[String, Int] = Right("s".length)
      val string = number.map(_.toString).!!
      string
    }
    assertEquals(result, "1")
  }

  test("bindingEitherInNullableIgnoreErrors") {
    val result = nullable {
      val number: Either[Boolean, Int] = Right("s".length)
      val string = ignoreErrors(number.map(_.toString).!!)
      string
    }
    assertEquals(result, "1")
  }

  test("raisingInIgnoreErrorsReturnsNone") {
    // Arrow: Arb.any() - an arbitrary value of any type
    val values: List[Any] = List(1, "s", true, 3.14, (), Nil, Some(1), new Object)
    for a <- values do
      val result = nullable {
        ignoreErrors(raise(a))
      }
      assert(result == null)
  }

  test("ignoreErrorsAcceptsCallableReferences") {
    // Arrow: `Raise<Any?>::foo` and a `Raise<String>.() -> Unit` value
    def foo(using Raise[Any]): Int = raise(42)
    val bar: Raise[String] ?=> Unit = raise("s")

    assertEquals(nullable(ignoreErrors(foo)), null)
    assertEquals(nullable(ignoreErrors(bar)), null)
  }

  test("shortCircuitOption") {
    val result = nullable {
      val number = Some("s".length)
      number.filter(_ > 1).map(_.toString).!!
      throw IllegalStateException("This should not be executed")
    }
    assert(result == null)
  }

  test("whenExpression") {
    val result = nullable {
      val number = Option("s".length).!!
      val string = (number match
        case 1 => number.toString
        case _ => null
      ).!!
      string
    }
    assertEquals(result, "1")
  }

  test("ifExpression") {
    val result = nullable {
      val number = Option("s".length).!!
      val string = (if number == 1 then number.toString else null).!!
      string
    }
    assertEquals(result, "1")
  }

  test("ifExpressionShortCircuit") {
    val result = nullable {
      val number = Option("s".length).!!
      val string = (if number != 1 then number.toString else null).!!
      string
    }
    assert(result == null)
  }

  test("eitherOfNothingAndSomethingCanBeBound") {
    val result = nullable {
      val either: Either[Nothing, Int] = Right(4)
      either.!! + 3
    }
    assertEquals(result, 7)
  }

  test("recoverWorksAsExpected") {
    val result = nullable {
      val one: Int = recover((null: Maybe[Int]).!!)(_ => 1)
      val two = Option(2).!!
      one + two
    }
    assertEquals(result, 3)
  }

  // --- the same scenarios for `either` (Arrow's EitherTest / EffectSpec flavour) ---

  test("either: success") {
    assertEquals(either[String, Int](1), Right(1))
  }

  test("either: raise short-circuits with Left") {
    val result = either[String, Int] {
      raise("boom")
      throw IllegalStateException("This should not be executed")
    }
    assertEquals(result, Left("boom"))
  }

  test("either: binding Right and Left") {
    assertEquals(either[String, Int](Right[String, Int](1).!! + 1), Right(2))
    assertEquals(either[String, Int](Left[String, Int]("e").!!), Left("e"))
  }

  // --- elvis operator ---

  test("elvis: null falls back") {
    val value: Maybe[String] = null
    assertEquals(value ?: "fallback", "fallback")
  }

  test("elvis: present value wins and fallback is not evaluated") {
    val value: Maybe[String] = "present"
    assertEquals(value ?: throwing(), "present")
  }

  test("elvis: nullable fallback stays nullable") {
    def absent: Maybe[String] = null // a def, so flow typing does not narrow it to Null
    def result: Maybe[String] = absent ?: absent
    assert(result == null)
  }

  // --- option (Arrow's OptionSpec) ---

  test("option: ensure") {
    for
      predicate <- booleans
      i <- ints
    do
      val result = option {
        halotukozak.commons.raise.assume(predicate) // qualified: munit.FunSuite.assume would win otherwise
        i
      }
      assertEquals(result, if predicate then Some(i) else None)
  }

  test("option: ensureNotNullInOptionComputation") {
    def square(i: Int): Int = i * i
    for i <- maybeInts do
      val result = option(square(i.!!))
      assertEquals(result, i.toOption.map(square))
  }

  test("option: shortCircuit") {
    val result = option {
      (null: Maybe[Int]).!!
      throw IllegalStateException("This should not be executed")
    }
    assertEquals(result, None)
  }

  test("option: raisingInIgnoreErrorsReturnsNone") {
    val values: List[Any] = List(1, "s", true, (), Nil)
    for a <- values do assertEquals(option(ignoreErrors(raise(a))), None)
  }

  test("option: recoverWorksAsExpected") {
    val result = option {
      val one: Int = recover(None.!!)(_ => 1)
      val two = Some(2).!!
      one + two
    }
    assertEquals(result, Some(3))
  }

  // --- ensure with an error ---

  test("ensure: raises the given error only when the predicate fails") {
    for predicate <- booleans do
      val result = either[String, Int] {
        ensure(predicate)("failed")
        1
      }
      assertEquals(result, if predicate then Right(1) else Left("failed"))
  }

  test("ensure: error is lazy") {
    val result = either[String, Int] {
      ensure(true)(throwing[String]())
      1
    }
    assertEquals(result, Right(1))
  }

  // --- withError ---

  test("withError: maps the raised error") {
    val result = either[Int, Int] {
      withError[String, Int, Int](_.length) {
        raise("four")
      }
    }
    assertEquals(result, Left(4))
  }

  test("withError: success passes through") {
    val result = either[Int, Int] {
      withError[String, Int, Int](_.length)(1)
    }
    assertEquals(result, Right(1))
  }

  // --- fold / catchRaise ---

  test("fold: success") {
    val result = fold[String, Int, String](1)(_ => "thrown")(e => s"raised $e")(i => s"ok $i")
    assertEquals(result, "ok 1")
  }

  test("fold: raise") {
    val result = fold[String, Int, String](raise("boom"))(_ => "thrown")(e => s"raised $e")(i => s"ok $i")
    assertEquals(result, "raised boom")
  }

  test("fold: exception") {
    val result =
      fold[String, Int, String](throwing(RuntimeException("boom")))(t => s"thrown ${t.getMessage}")(e => s"raised $e")(
        i => s"ok $i",
      )
    assertEquals(result, "thrown boom")
  }

  test("fold: exceptions thrown by the handlers are not caught") {
    intercept[IllegalStateException] {
      fold[String, Int, Int](1)(_ => 0)(_ => 0)(_ => throw IllegalStateException("handler"))
    }
  }

  test("fold: a raise of an outer scope passes through") {
    val result = either[String, Int] {
      fold[Int, Int, Int](raise("outer": String)(using summon[Raise[String]]): Int)(_ => 0)(_ => 0)(identity)
    }
    assertEquals(result, Left("outer"))
  }

  test("catchRaise") {
    assertEquals(catchRaise[String, Int](1)(_ => -1)(_ => -2), 1)
    assertEquals(catchRaise[String, Int](raise("x"))(_ => -1)(_ => -2), -2)
    assertEquals(catchRaise[String, Int](throwing(RuntimeException("x")))(_ => -1)(_ => -2), -1)
  }

  // --- nested scopes are independent ---

  test("nested scopes: inner raise does not cancel the outer scope") {
    val result = either[String, Int] {
      val inner = either[Int, Int](raise(1))
      assertEquals(inner, Left(1))
      2
    }
    assertEquals(result, Right(2))
  }

  // --- bindAll (Arrow's SingletonSpec *BindAll) ---

  test("bindAll: List[Maybe]") {
    for list <- lists do
      val expected = if list.contains(null) then null else list.flatMap(Option(_))
      assertEquals(nullable(list.bindAll), expected)
  }

  test("bindAll: List[Option]") {
    for list <- lists do
      val options = list.map(_.toOption)
      val expected = if options.contains(None) then null else options.flatten
      assertEquals(nullable(options.bindAll), expected)
  }

  test("bindAll: List[Either]") {
    val ok: List[Either[String, Int]] = List(Right(1), Right(2))
    val bad: List[Either[String, Int]] = List(Right(1), Left("a"), Left("b"))
    assertEquals(either[String, List[Int]](ok.bindAll), Right(List(1, 2)))
    assertEquals(either[String, List[Int]](bad.bindAll), Left("a"))
  }

  test("bindAll: Set") {
    val ok: Set[Option[Int]] = Set(Some(1), Some(2))
    val bad: Set[Option[Int]] = Set(Some(1), None)
    assertEquals(nullable(ok.bindAll), Set(1, 2))
    assertEquals(nullable(bad.bindAll), null)
  }

  test("bindAll: Iterator") {
    assertEquals(nullable(Iterator[Maybe[Int]](1, 2).bindAll.toList), List(1, 2))
    assertEquals(nullable(Iterator[Maybe[Int]](1, null).bindAll.toList), null)
    assertEquals(nullable(Iterator(Some(1), Some(2)).bindAll.toList), List(1, 2))
    assertEquals(nullable(Iterator(Some(1), None).bindAll.toList), null)
    assertEquals(either[String, List[Int]](Iterator[Either[String, Int]](Right(1), Left("e")).bindAll.toList), Left("e"))
    assertEquals(either[Throwable, List[Int]](Iterator(Try(1), Try(2)).bindAll.toList), Right(List(1, 2)))
  }

  test("bindAll: Iterator is checked strictly, not as it is consumed") {
    // raises already inside the scope, although the result is never consumed
    assertEquals(nullable { Iterator[Maybe[Int]](1, null).bindAll; "reached" }, null)
  }

  test("bindAll: Map") {
    val ok: Map[Int, Option[Int]] = Map(1 -> Some(1), 2 -> Some(2))
    val bad: Map[Int, Option[Int]] = Map(1 -> Some(1), 2 -> None)
    assertEquals(nullable(ok.bindAll), Map(1 -> 1, 2 -> 2))
    assertEquals(nullable(bad.bindAll), null)
    val eithers: Map[Int, Either[String, Int]] = Map(1 -> Right(1), 2 -> Left("e"))
    assertEquals(either[String, Map[Int, Int]](eithers.bindAll), Left("e"))
  }

  // --- takeIf / takeUnless ---

  test("takeIf / takeUnless") {
    for i <- ints do
      assertEquals(i.takeIf(_ > 0), if i > 0 then i else null)
      assertEquals(i.takeUnless(_ > 0), if i > 0 then null else i)
  }

  // --- safe call ?> ---

  test("?>: maps a present value") {
    def present: Maybe[String] = "abc"
    assertEquals(present ?> (_.length), 3)
  }

  test("?>: null stays null and the function is not called") {
    def absent: Maybe[String] = null
    assert((absent ?> (_ => throw IllegalStateException("This should not be executed"))) == null)
  }

  test("?> combined with ?: needs parentheses or dot syntax") {
    // `?>` and `?:` share the precedence of `?`, but one is left- and the other right-associative,
    // so `value ?> f ?: fallback` does not compile
    def present: Maybe[String] = "abc"
    def absent: Maybe[String] = null
    assertEquals((present ?> (_.length)) ?: 0, 3)
    assertEquals(absent.?>(_.length) ?: 0, 0)
  }

  // `!!` on a type that neither has a `Branch` nor includes `Null` would do nothing: `Int` is a subtype of
  // `Int | Null`, so a catch-all instance for `A | Null` matches anything unless it checks for `Null` itself.

  test("!! compiles for what it can unwrap") {
    assert(compiletime.testing.typeChecks("""option { (null: Maybe[String]).!! }"""))
    assert(compiletime.testing.typeChecks("""option { Option("a").!! }"""))
    assert(compiletime.testing.typeChecks("""either[String, Int] { (Right(1): Either[String, Int]).!! }"""))
    assert(compiletime.testing.typeChecks("""option { scala.util.Try(1).!! }"""))
  }

  test("!! does not compile for a primitive") {
    assert(!compiletime.testing.typeChecks("""option { 5.!! }"""))
  }

  test("!! does not compile for a reference type that does not include Null") {
    assert(!compiletime.testing.typeChecks("""option { "a".!! }"""))
    assert(!compiletime.testing.typeChecks("""option { List(1).!! }"""))
  }

  test("!! does not compile for a container without a Branch instance") {
    assert(!compiletime.testing.typeChecks("""option { scala.concurrent.Future.successful(1).!! }"""))
    assert(!compiletime.testing.typeChecks("""option { UnwrappableBox(1).!! }"""))
  }

  test("bindAll does not compile for elements that cannot be unwrapped") {
    assert(!compiletime.testing.typeChecks("""option { List(1, 2).bindAll }"""))
    assert(!compiletime.testing.typeChecks("""option { List(UnwrappableBox(1)).bindAll }"""))
  }

  test("bindAll on lazy collections checks every element inside the scope") {
    assertEquals(option(LazyList(Some(1), None).bindAll), None)
    assertEquals(option(List(Some(1), None).view.bindAll), None)
    assertEquals(option(LazyList(Some(1), Some(2)).bindAll).map(_.toList), Some(List(1, 2)))
  }
