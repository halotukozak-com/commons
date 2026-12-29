package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

object TypeReprFixtures:
  class Inner
  class File
  class Box[T]:
    type Member
  class note extends scala.annotation.StaticAnnotation
  object Singleton
  object Nested:
    object Deeper:
      class Deepest
  enum Color:
    case Red
    case Rgb(r: Int)
  opaque type Id = Long
  opaque type Sub <: String = String
  type Ints = List[Int]
  type Pair[A] = (A, A)
  type Elem[X] = X match
    case List[a] => a

class TypeReprTest extends munit.FunSuite:
  import TypeReprFixtures.*

  private val fixtures = "halotukozak.commons.TypeReprFixtures"
  private val list = "scala.collection.immutable.List"
  private val string = "scala.Predef.String"

  private def check(actual: String, expected: String)(using munit.Location): Unit = assertEquals(actual, expected)

  inline def viaInline[T]: String = TypeRepr[T]
  inline def viaNestedInline[T]: String = viaInline[List[T]]
  def viaContext[T](using repr: TypeRepr[T]): String = repr

  test("standard types"):
    check(TypeRepr[Int], "scala.Int")
    check(TypeRepr[Unit], "scala.Unit")
    check(TypeRepr[String], string)
    check(TypeRepr[Any], "scala.Any")
    check(TypeRepr[AnyVal], "scala.AnyVal")
    check(TypeRepr[Nothing], "scala.Nothing")
    check(TypeRepr[Null], "scala.Null")

  test("Java types"):
    check(TypeRepr[java.lang.Integer], "java.lang.Integer")
    check(TypeRepr[java.util.Map.Entry[String, Integer]], s"java.util.Map.Entry[$string, java.lang.Integer]")

  test("generic types"):
    check(TypeRepr[List[Int]], s"$list[scala.Int]")
    check(TypeRepr[Either[Int, String]], s"scala.util.Either[scala.Int, $string]")
    check(
      TypeRepr[Map[String, List[Option[Int]]]],
      s"scala.collection.immutable.Map[$string, $list[scala.Option[scala.Int]]]",
    )

  test("arrays"):
    check(TypeRepr[Array[Int]], "scala.Array[scala.Int]")
    check(TypeRepr[Array[String | Null]], s"scala.Array[$string | scala.Null]")
    check(TypeRepr[IArray[Byte]], "scala.IArray$package.IArray[scala.Byte]")

  test("user-defined types"):
    check(TypeRepr[Inner], s"$fixtures.Inner")
    check(TypeRepr[Nested.Deeper.Deepest], s"$fixtures.Nested.Deeper.Deepest")
    check(TypeRepr[Color], s"$fixtures.Color")
    check(TypeRepr[Color.Rgb], s"$fixtures.Color.Rgb")

  test("singleton types"):
    check(TypeRepr[Color.Red.type], s"$fixtures.Color.Red")
    check(TypeRepr[Singleton.type], s"$fixtures.Singleton")

  test("local and path-dependent types"):
    val box = new Box[Int]
    class Local
    check(TypeRepr[Local], "Local")
    check(TypeRepr[box.type], "box")
    check(TypeRepr[box.Member], "box.Member")
    check(TypeRepr[Box[Int]#Member], s"$fixtures.Box[scala.Int].Member")

  test("aliases and opaque types are kept"):
    check(TypeRepr[Ints], s"$fixtures.Ints")
    check(TypeRepr[Pair[Int]], s"$fixtures.Pair[scala.Int]")
    check(TypeRepr[Id], s"$fixtures.Id")
    check(TypeRepr[Sub], s"$fixtures.Sub")

  test("higher-kinded types"):
    check(TypeRepr[List], "scala.List")
    check(TypeRepr[Map], "scala.Predef.Map")
    check(TypeRepr[Pair], s"$fixtures.Pair")
    check(
      TypeRepr[[X] =>> Map[String, X]],
      s"[X >: scala.Nothing <: scala.Any] =>> scala.collection.immutable.Map[$string, X]",
    )

  test("literal types"):
    check(TypeRepr[42], "42")
    check(TypeRepr[-1], "-1")
    check(TypeRepr[42L], "42L")
    check(TypeRepr[1.5], "1.5")
    check(TypeRepr['c'], "'c'")
    check(TypeRepr["a"], "\"a\"")
    check(TypeRepr[true], "true")

  // `(A | B) & C` is left out: the compiler's printer drops the parentheses
  test("unions and intersections"):
    check(TypeRepr[Int | String], s"scala.Int | $string")
    check(TypeRepr[Int | Null], "scala.Int | scala.Null")
    check(TypeRepr[Serializable & Product], "scala.Serializable & scala.Product")
    check(TypeRepr[List[Int | String]], s"$list[scala.Int | $string]")

  test("function types"):
    check(TypeRepr[Int => String], s"scala.ImpureFunction1[scala.Int, $string]")
    check(TypeRepr[Int -> String], s"scala.Function1[scala.Int, $string]")
    check(TypeRepr[Int ?-> String], s"scala.ContextFunction1[scala.Int, $string]")
    check(TypeRepr[(Int, String) -> Boolean], s"scala.Function2[scala.Int, $string, scala.Boolean]")
    check(TypeRepr[() -> Unit], "scala.Function0[scala.Unit]")

  test("tuples"):
    check(TypeRepr[(Int, String)], s"scala.Tuple2[scala.Int, $string]")
    check(TypeRepr[EmptyTuple], "scala.Tuple$package.EmptyTuple")
    check(TypeRepr[Int *: EmptyTuple], "scala.*:[scala.Int, scala.Tuple$package.EmptyTuple]")
    check(
      TypeRepr[(a: Int, b: String)],
      s"""scala.NamedTuple.NamedTuple[scala.Tuple2["a", "b"], scala.Tuple2[scala.Int, $string]]""",
    )

  test("wildcards"):
    check(TypeRepr[List[?]], s"$list[_ >: scala.Nothing <: scala.Any]")
    check(TypeRepr[List[? <: Number]], s"$list[_ >: scala.Nothing <: java.lang.Number]")

  test("refinements"):
    check(TypeRepr[AnyRef { val v: Int }], "scala.AnyRef {\n  val v: scala.Int\n}")
    check(TypeRepr[AnyRef { def g: Int }], "scala.AnyRef {\n  def g: scala.Int\n}")
    check(TypeRepr[AnyRef { def f(x: Int): String }], s"scala.AnyRef {\n  def f(x: scala.Int): $string\n}")

  test("match types are reduced"):
    check(TypeRepr[Elem[List[Int]]], "scala.Int")

  test("captures and annotations are left out"):
    check(TypeRepr[File^], s"$fixtures.File")
    check(TypeRepr[File^{}], s"$fixtures.File")
    check(TypeRepr[List[File^]], s"$list[$fixtures.File]")
    check(TypeRepr[() -> File^], s"scala.Function0[$fixtures.File]")
    check(TypeRepr[Array[Byte]^{}], "scala.Array[scala.Byte]")
    check(TypeRepr[Int @note], "scala.Int")
    check(TypeRepr[List[Int @note]], s"$list[scala.Int]")
    check(TypeRepr[List[? <: Int @note]], s"$list[_ >: scala.Nothing <: scala.Int]")
    assert(!TypeRepr[Box[Int] { type Member = Int @note }].contains("@"))

  test("is a String"):
    check("type: " + TypeRepr[Int], "type: scala.Int")
    assertEquals(TypeRepr[Int].length, 9)

  test("inline methods resolve their type parameters"):
    check(viaInline[Int], "scala.Int")
    check(viaNestedInline[Int], s"$list[scala.Int]")

  test("implicit search expands aliases"):
    check(summon[TypeRepr[Int]], "scala.Int")
    check(summon[TypeRepr[Array[Int]]], "scala.Array[scala.Int]")
    check(viaContext[Ints], s"$list[scala.Int]")

  test("rejects an unknown method type parameter"):
    val errors = compileErrors("def generic[A]: String = TypeRepr[A]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("a context parameter has to be summoned"):
    val errors = compileErrors("def generic[A: TypeRepr]: String = TypeRepr[A]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects an unknown class type parameter"):
    val errors = compileErrors("class Generic[A] { val name: String = TypeRepr[A] }")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects an unknown type constructor"):
    val errors = compileErrors("def generic[G[_]]: String = TypeRepr[G[Int]]")
    assert(errors.contains("type parameter G is not known here"), errors)

  test("rejects an unknown type parameter in a type argument"):
    val errors = compileErrors("def generic[A]: String = TypeRepr[List[Option[A]]]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects an unknown type parameter in a union, a tuple or a function"):
    val union = compileErrors("def generic[A]: String = TypeRepr[Int | A]")
    val tuple = compileErrors("def generic[A]: String = TypeRepr[(Int, A)]")
    val function = compileErrors("def generic[A]: String = TypeRepr[A -> Int]")
    assert(union.contains("type parameter A is not known here"), union)
    assert(tuple.contains("type parameter A is not known here"), tuple)
    assert(function.contains("type parameter A is not known here"), function)

  test("rejects an unknown type parameter in a refinement"):
    val value = compileErrors("def generic[A]: String = TypeRepr[AnyRef { val v: A }]")
    val method = compileErrors("def generic[A]: String = TypeRepr[AnyRef { def f(x: A): Int }]")
    assert(value.contains("type parameter A is not known here"), value)
    assert(method.contains("type parameter A is not known here"), method)

  test("rejects an unknown type parameter behind a local alias"):
    val errors = compileErrors("def generic[A]: String = { type X = List[A]; TypeRepr[X] }")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects an unknown type parameter in a prefix"):
    val errors = compileErrors("def generic[A]: String = TypeRepr[Box[A]#Member]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects an unknown type parameter in a lambda bound"):
    val errors = compileErrors("def generic[A]: String = TypeRepr[[X <: A] =>> List[X]]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("rejects an unknown type parameter in a match type"):
    val errors = compileErrors("def generic[A]: String = TypeRepr[A match { case Int => String; case _ => Boolean }]")
    assert(errors.contains("type parameter A is not known here"), errors)

  test("is a literal usable in compiletime.error"):
    inline def fail[T](): Unit = compiletime.error("no instance for " + TypeRepr[T])
    check(TypeRepr[Ints], s"$fixtures.Ints")
    val errors = compileErrors("fail[Inner]()")
    assert(errors.contains(s"no instance for $fixtures.Inner"), errors)
