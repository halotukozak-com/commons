package halotukozak.commons

class MaybeTest extends munit.FunSuite:

  // Throws, but is typed `A` rather than `Nothing`: a `throw` in a by-name argument trips a compiler bug
  // (Scala 3.9.0/3.10.1, -Yexplicit-nulls) that makes later nullable references in the class body count as
  // non-null, so e.g. `null: Int | Null` is cast and unboxed to `0`.
  private def throwing[A](e: Throwable = IllegalStateException("This should not be executed")): A = throw e

  private val ints = List(Int.MinValue, -1, 0, 1, 42, Int.MaxValue)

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
