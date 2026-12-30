package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

//todo: check all forms
// (1, 2, 3).mapAs[Int]([t <: Int] => (x: t) => List(x))
// (1, 2, 3).mapAs([t <: Int] => (x: t) => List(x))
// (1, 2, 3).mapAs([t <: Int] => x => List(x))
// (1, 2, 3).mapAs([t <: Int] => List(_))
// (1, 2, 3).mapAs([t <: Int] => List.apply)

class MapAsTest extends munit.FunSuite:

  test("mapOnly on empty tuple") {
    val result = EmptyTuple.mapAs[Int]([t <: Int] => (x: t) => Tuple1(x))
    assumeIs[EmptyTuple](result)
    assertEquals(result, EmptyTuple)
  }

  test("mapOnly transforms all elements of homogeneous tuple") {
    val result = (1, 2, 3).mapAs([t <: Int] => (x: t) => List(x))
    assumeIs[(List[Int], List[Int], List[Int])](result)
    assertEquals(result, (List(1), List(2), List(3)))
  }

  test("mapOnly with Option wrapper") {
    val result = ("a", "b").mapAs([t <: String] => (x: t) => Option(x))
    assumeIs[(Option[String], Option[String])](result)
    assertEquals(result, (Some("a"), Some("b")))
  }

  test("mapOnly with single element tuple") {
    val result = Tuple1(42).mapAs([t <: Int] => (x: t) => Some(x))
    assumeIs[Tuple1[Some[Int]]](result)
    assertEquals(result, Tuple1(Some(42)))
  }

  test("mapOnly with identity-like wrapper") {
    type Id[X <: Int] = X
    val result = (1, 2, 3).mapAs([t <: Int] => (x: t) => x: Id[t])
    assumeIs[(Id[Int], Id[Int], Id[Int])](result)
    assertEquals(result, (1, 2, 3))
  }

  test("mapOnly with Set wrapper") {
    val result = (1, 2, 3).mapAs([t <: Int] => (x: t) => Set(x))
    assumeIs[(Set[Int], Set[Int], Set[Int])](result)
    assertEquals(result, (Set(1), Set(2), Set(3)))
  }

  test("mapOnly preserves element order") {
    val result = (10, 20, 30, 40).mapAs([t <: Int] => (x: t) => List(x))
    assumeIs[(List[Int], List[Int], List[Int], List[Int])](result)
    assertEquals(result, (List(10), List(20), List(30), List(40)))
  }

  test("mapOnly with subtype constraint") {
    sealed trait Animal
    case class Dog(name: String) extends Animal
    case class Cat(name: String) extends Animal

    val result = (Dog("Rex"), Cat("Whiskers")).mapAs([t <: Animal] => (x: t) => Option(x))
    assumeIs[(Option[Animal], Option[Animal])](result)
    assertEquals(result, (Some(Dog("Rex")), Some(Cat("Whiskers"))))
  }

  test("mapOnly for tail") {
    val result = (10, 20, 30, 40).tail.mapAs([t <: Int] => (x: t) => List(x))
    assumeIs[(List[Int], List[Int], List[Int])](result)
    assertEquals(result, (List(20), List(30), List(40)))
  }

  test("mapOnly for drop") {
    val result = (1, 2, 3, 4, 5).drop(2).mapAs([t <: Int] => (x: t) => Option(x))
    assumeIs[(Option[Int], Option[Int], Option[Int])](result)
    assertEquals(result, (Some(3), Some(4), Some(5)))
  }

  test("mapOnly for take") {
    val result = (1, 2, 3, 4, 5).take(3).mapAs([t <: Int] => (x: t) => List(x))
    assumeIs[(List[Int], List[Int], List[Int])](result)
    assertEquals(result, (List(1), List(2), List(3)))
  }

  test("mapOnly for init") {
    val result = (1, 2, 3).init.mapAs([t <: Int] => (x: t) => Option(x))
    assumeIs[(Option[Int], Option[Int])](result)
    assertEquals(result, (Some(1), Some(2)))
  }

  test("mapOnly for reverse") {
    val result = (1, 2, 3).reverse.mapAs([t <: Int] => (x: t) => List(x))
    assumeIs[(List[Int], List[Int], List[Int])](result)
    assertEquals(result, (List(3), List(2), List(1)))
  }

  test("mapOnly for concat") {
    val result = ((1, 2) ++ (3, 4)).mapAs([t <: Int] => (x: t) => Option(x))
    assumeIs[(Option[Int], Option[Int], Option[Int], Option[Int])](result)
    assertEquals(result, (Some(1), Some(2), Some(3), Some(4)))
  }

  test("mapOnly for splitAt first half") {
    val (first, _) = (1, 2, 3, 4).splitAt(2)
    val result = first.mapAs([t <: Int] => (x: t) => List(x))
    assumeIs[(List[Int], List[Int])](result)
    assertEquals(result, (List(1), List(2)))
  }

  test("mapOnly for chained tail") {
    val result = (1, 2, 3, 4, 5).tail.tail.mapAs([t <: Int] => (x: t) => Option(x))
    assumeIs[(Option[Int], Option[Int], Option[Int])](result)
    assertEquals(result, (Some(3), Some(4), Some(5)))
  }

  test("mapOnly for tail to single element") {
    val result = (1, 2).tail.mapAs([t <: Int] => (x: t) => List(x))
    assumeIs[Tuple1[List[Int]]](result)
    assertEquals(result, Tuple1(List(2)))
  }

  test("mapOnly for drop then take") {
    val result = (1, 2, 3, 4, 5).drop(1).take(2).mapAs([t <: Int] => (x: t) => Option(x))
    assumeIs[(Option[Int], Option[Int])](result)
    assertEquals(result, (Some(2), Some(3)))
  }
