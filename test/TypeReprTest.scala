package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

object TypeReprFixtures:
  class Inner
  opaque type Id = Long
  type Ints = List[Int]
  class Box[T]:
    type Member
  class note extends scala.annotation.StaticAnnotation

class TypeReprTest extends munit.FunSuite:
  import TypeReprFixtures.*

  inline def viaInline[T]: String = TypeRepr[T]
  def viaContext[T](using repr: TypeRepr[T]): String = repr

  test("is fully qualified"):
    assertEquals[String, String](TypeRepr[Inner], "halotukozak.commons.TypeReprFixtures.Inner")
    assertEquals[String, String](
      TypeRepr[Map[Int, Option[Inner]]],
      "scala.collection.immutable.Map[scala.Int, scala.Option[halotukozak.commons.TypeReprFixtures.Inner]]",
    )

  test("keeps aliases and opaque types"):
    assertEquals[String, String](TypeRepr[Ints], "halotukozak.commons.TypeReprFixtures.Ints")
    assertEquals[String, String](TypeRepr[Id], "halotukozak.commons.TypeReprFixtures.Id")

  test("prints unions and literal types"):
    assertEquals[String, String](TypeRepr[Int | Null], "scala.Int | scala.Null")
    assertEquals[String, String](TypeRepr[42], "42")

  test("expands aliases found by implicit search"):
    assertEquals(viaContext[Ints], "scala.collection.immutable.List[scala.Int]")
    assertEquals[String, String](summon[TypeRepr[Int]], "scala.Int")

  test("accepts higher-kinded types"):
    assertEquals[String, String](TypeRepr[List], "scala.List")

  test("resolves type parameters of inline methods and context parameters"):
    assertEquals(viaInline[Int], "scala.Int")
    assertEquals(viaContext[Int], "scala.Int")

  test("rejects an unknown type parameter"):
    val errors = compileErrors("def generic[A]: String = TypeRepr[A]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects a nested unknown type parameter"):
    val errors = compileErrors("def generic[A]: String = TypeRepr[List[Option[A]]]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects a type parameter behind a local alias"):
    val errors = compileErrors("def generic[A]: String = { type X = List[A]; TypeRepr[X] }")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects a type parameter in a prefix"):
    val errors = compileErrors("def generic[A]: String = TypeRepr[Box[A]#Member]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects a type parameter in a lambda bound"):
    val errors = compileErrors("def generic[A]: String = TypeRepr[[X <: A] =>> List[X]]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects a type parameter in a match type"):
    val errors = compileErrors("def generic[A]: String = TypeRepr[A match { case Int => String; case _ => Boolean }]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("accepts locally bound parameters and concrete prefixes"):
    assert(TypeRepr[[X] =>> List[X]].contains("=>>"))
    assert(TypeRepr[Box[Int]#Member].endsWith(".Member"))

  test("removes annotations from bounds and refinements"):
    assert(!TypeRepr[List[? <: Int @note]].contains("@"))
    assert(!TypeRepr[Box[Int] { type Member = Int @note }].contains("@"))
