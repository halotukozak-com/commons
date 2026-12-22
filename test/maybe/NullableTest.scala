package halotukozak.commons

import java.net.URI
import java.util.UUID

class NullableTest extends munit.FunSuite:

  test("filterNotNull drops the nulls and keeps the order") {
    val items: List[String | Null] = List("a", null, "b", null)
    val result: List[String] = items.filterNotNull
    assertEquals(result, List("a", "b"))
  }

  test("filterNotNull keeps the kind of the collection") {
    val vector: Vector[Int | Null] = Vector(1, null, 3)
    val set: Set[String | Null] = Set("a", null)
    val vectorResult: Vector[Int] = vector.filterNotNull
    val setResult: Set[String] = set.filterNotNull
    assertEquals(vectorResult, Vector(1, 3))
    assertEquals(setResult, Set("a"))
  }

  test("filterNotNull works on a generic element type") {
    def go[T](items: List[T | Null]): List[T] = items.filterNotNull
    assertEquals(go(List(1, null, 2)), List(1, 2))
  }

  test("filterNotNull of nothing but nulls is empty") {
    val items: List[String | Null] = List(null, null)
    assertEquals(items.filterNotNull, Nil)
  }

  test("mapNotNull skips the null elements and the null results") {
    val items: List[String | Null] = List("a", null, "bb", "ccc")
    val result: List[String] = items.mapNotNull(s => if s.length > 1 then s else null)
    assertEquals(result, List("bb", "ccc"))
  }

  test("mapNotNull can change the element type") {
    val items: Vector[String | Null] = Vector("a", null, "bb")
    val result: Vector[Int] = items.mapNotNull(_.length)
    assertEquals(result, Vector(1, 2))
  }

  test("mapNotNull calls the function once per element that is not null") {
    var calls = 0
    val items: List[String | Null] = List("a", null, "b")
    items.mapNotNull { s => calls += 1; s }
    assertEquals(calls, 2)
  }

  test("mapNotNull works on a collection whose elements cannot be null") {
    val result: List[Int] = List("a", "bb").mapNotNull(s => if s.length > 1 then s.length else null)
    assertEquals(result, List(2))
  }

  test("filterNotNull and mapNotNull drop nulls that the element type does not mention") {
    val any: List[Any] = List(1, null, "a")
    val kept: List[Any] = any.filterNotNull
    assertEquals(kept, List[Any](1, "a"))

    val fromJava = java.util.Arrays.asList("a", null).nn
    val strings: List[String] = List.tabulate(fromJava.size)(fromJava.get(_)).filterNotNull
    assertEquals(strings, List("a"))
  }

  test("a collection whose elements cannot be null has no filterNotNull") {
    assert(compileErrors("List(1, 2).filterNotNull").nonEmpty)
    assert(compileErrors("""List("a").filterNotNull""").nonEmpty)
  }

  test("filterNotNull takes Java elements without a type annotation") {
    val parts: List[String] = "a,b".split(",").nn.toList.filterNotNull
    assertEquals(parts, List("a", "b"))
  }

  test("?: and ?> are refused on a value that cannot be null") {
    assert(compileErrors("""val s: String = "a"; s ?: "b"""").nonEmpty)
    assert(compileErrors("""val s: String = "a"; s ?> (_.length)""").nonEmpty)
  }

  test("?: and ?> still work on a value that can be null") {
    val absent: String | Null = null
    val present: String | Null = "abc"
    assertEquals(absent ?: "b", "b")
    assertEquals(present ?> (_.length), 3)
  }

  // Java results are flexible types (`String?`), which conform both to `String | Null` and to `String`. Nothing here is
  // annotated on purpose: with `A` left to inference, it is inferred as the flexible type itself.

  private def unset = "halotukozak.commons.unset"

  test("?: takes a Java result without a type annotation") {
    val result: String = System.getProperty(unset) ?: "fallback"
    assertEquals(result, "fallback")
    assertEquals(System.getProperty(unset) ?: System.getProperty(unset) ?: "last", "last")
  }

  test("?> takes a Java result, and a function returning one") {
    val result: URI = (System.getProperty(unset) ?> (URI.create(_))) ?: URI.create("fallback")
    assertEquals(result, URI.create("fallback"))
    val trimmed: Maybe[String] = (" a ": Maybe[String]) ?> (_.trim) ?> (_.takeIf(_.nonEmpty))
    assertEquals(trimmed, "a")
  }

  test("?: takes the Maybe of a Java result") {
    val result: UUID = catchToNull[Exception](UUID.fromString("not a uuid")) ?: new UUID(0, 0)
    assertEquals(result, new UUID(0, 0))
  }

  test("?: and ?> are refused on a value narrowed to non-null") {
    assert(compileErrors("""def f(v: Maybe[String]) = if v != null then v ?: "b"""").nonEmpty)
    assert(compileErrors("""def f(v: Maybe[String]) = if v != null then v ?> (_.length)""").nonEmpty)
  }

  test("?> lets the function select a member of a Java result") {
    assertEquals(System.getProperty("java.version") ?> (_.isEmpty), false)
    assertEquals(System.getProperty(unset) ?> (_.trim), null)
  }

  test("takeIf lets the predicate select a member of a Java result") {
    assert(System.getProperty("java.version").takeIf(_.nonEmpty) != null)
  }
