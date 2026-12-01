package halotukozak.commons

import halotukozak.commons.Branch.syntax.*

import scala.util.{Failure, Success, Try}

class BranchTest extends munit.FunSuite:

  // Throws, but is typed `A` rather than `Nothing`: a `throw` in a by-name argument trips a compiler bug
  // (Scala 3.9.0/3.10.1, -Yexplicit-nulls) that makes later nullable references in the class body count as
  // non-null, so e.g. `null: Int | Null` is cast and unboxed to `0`.
  private def throwing[A](e: Throwable = IllegalStateException("This should not be executed")): A = throw e

  private def absent: Maybe[Int] = null
  private def present: Maybe[Int] = 1
  private def none: Option[Int] = None
  private def some: Option[Int] = Some(1)
  private def left: Either[String, Int] = Left("e")
  private def right: Either[String, Int] = Right(1)

  // --- the instances ---

  test("Option: isFailed / isWrapped / unwrap / error") {
    val ext = summon[Branch[Option]]
    assert(ext.isFailed(none))
    assert(!ext.isWrapped(none))
    assert(ext.isWrapped(some))
    assertEquals(ext.unwrap(some), 1)
    assert(ext.error(none) == null)
  }

  test("Either: isFailed / isWrapped / unwrap / error") {
    val ext = summon[Branch[[R] =>> Either[String, R]]]
    assert(ext.isFailed(left))
    assert(ext.isWrapped(right))
    assertEquals(ext.unwrap(right), 1)
    assertEquals(ext.error(left), "e")
  }

  test("Maybe: isFailed / isWrapped / unwrap / error") {
    val ext = summon[Branch[Maybe]]
    assert(ext.isFailed(absent))
    assert(ext.isWrapped(present))
    assertEquals(ext.unwrap(present), 1)
    assert(ext.error(absent) == null)
  }

  test("Try: isFailed / isWrapped / unwrap / error") {
    val ext = summon[Branch[Try]]
    val boom = RuntimeException("boom")
    assert(ext.isFailed(Failure(boom)))
    assert(ext.isWrapped(Success(1)))
    assertEquals(ext.unwrap(Success(1)), 1)
    assertEquals(ext.error(Failure(boom)), boom)
  }

  // --- the derived conversions ---

  test("toOption") {
    assertEquals(absent.toOption, None)
    assertEquals(present.toOption, Some(1))
    assertEquals(summon[Branch[[R] =>> Either[String, R]]].toOption(left), None)
  }

  test("toMaybe") {
    assert(none.toMaybe == null)
    assertEquals(some.toMaybe, 1)
    assert(left.toMaybe == null)
    assertEquals(right.toMaybe, 1)
  }

  test("toEither") {
    assertEquals(absent.toEither("e"), Left("e"))
    assertEquals(present.toEither("e"), Right(1))
    assertEquals(none.toEither("e"), Left("e"))
    assertEquals(some.toEither("e"), Right(1))
  }

  test("toEither: the left value is lazy") {
    assertEquals(present.toEither(throwing()), Right(1))
  }

  // --- the contract: fail / wrap / isFailed / error / unwrap ---

  private def contract[F[_]: Branch as branch, A](e: branch.Error, x: F[A]): Unit =
    val failed = branch.fail[A](e)
    assert(failed.isFailed)
    assertEquals(failed.error, e)
    if x.isFailed then assertEquals(branch.fail[A](x.error), x)
    else assertEquals(x.toEither(()), Right(x.unwrap))

  test("contract: Option") {
    contract[Option, Int](null, None)
    contract[Option, Int](null, Some(1))
  }

  test("contract: Maybe") {
    contract[Maybe, Int](null, absent)
    contract[Maybe, Int](null, present)
  }

  test("contract: Either") {
    contract[[R] =>> Either[String, R], Int]("e", left)
    contract[[R] =>> Either[String, R], Int]("e", right)
  }

  test("contract: Try") {
    val boom = IllegalStateException("boom")
    contract[Try, Int](boom, Failure(boom))
    contract[Try, Int](boom, Success(1))
  }

  test("wrap wraps the value in the non-empty variant, statically typed") {
    val option: Some[Int] = summon[Branch[Option]].wrap(1)
    val either: Right[String, Int] = summon[Branch[[R] =>> Either[String, R]]].wrap(1)
    val attempt: Success[Int] = summon[Branch[Try]].wrap(1)
    assertEquals(option, Some(1))
    assertEquals(either, Right(1))
    assertEquals(attempt, Success(1))
    assertEquals(summon[Branch[Maybe]].wrap(1), 1)
  }

  test("wrap: Maybe cannot tell a wrapped null from an empty one") {
    assert(summon[Branch[Maybe]].isFailed(summon[Branch[Maybe]].wrap[Maybe[Int]](null)))
  }

  test("fail: the empty variant, statically typed; Option and Maybe ignore the error") {
    val option: None.type = summon[Branch[Option]].fail[Int](null)
    val maybe: Null = summon[Branch[Maybe]].fail[Int](null)
    val either: Left[String, Int] = summon[Branch[[R] =>> Either[String, R]]].fail[Int]("e")
    val attempt: Failure[Int] = summon[Branch[Try]].fail[Int](IllegalStateException("x"))
    assertEquals(option, None)
    assertEquals(maybe, null)
    assertEquals(either, Left("e"))
    assert(attempt.isFailure)
  }

  test("SingletonBranch: Option and Maybe have a unique empty value") {
    assertEquals(summon[SingletonBranch[Option]].empty[Int], None)
    assertEquals(summon[SingletonBranch[Maybe]].empty[Int], null)
  }

  test("SingletonBranch: Either and Try have no such instance") {
    assert(!compiletime.testing.typeChecks("summon[SingletonBranch[[R] =>> Either[String, R]]]"))
    assert(!compiletime.testing.typeChecks("summon[SingletonBranch[Try]]"))
  }

  // `syntax` guards a Maybe like `!!` does: every type is a subtype of `A | Null`, so a catch-all would accept them all.

  test("syntax: compiles for what has a Branch instance, or a Maybe") {
    assert(compiletime.testing.typeChecks("""some.isFailed"""))
    assert(compiletime.testing.typeChecks("""right.toOption"""))
    assert(compiletime.testing.typeChecks("""absent.isFailed"""))
    assert(compiletime.testing.typeChecks("""present.toEither("e")"""))
  }

  test("syntax: does not compile for a type that is neither") {
    assert(!compiletime.testing.typeChecks("""5.isFailed"""))
    assert(!compiletime.testing.typeChecks(""""a".unwrap"""))
    assert(!compiletime.testing.typeChecks("""List(1).isWrapped"""))
    assert(!compiletime.testing.typeChecks("""List(1).toOption"""))
  }
