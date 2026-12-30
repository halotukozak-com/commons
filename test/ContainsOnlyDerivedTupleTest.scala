package halotukozak
package commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import halotukozak.commons.containsOnly.given

class ContainsOnlyDerivedTupleTest extends munit.FunSuite:
  private def check[Tup <: Tuple](using Tup containsOnly Int): Unit = ()

  test("tuple operations keep the evidence of their operands"):
    def derived[T <: Tuple](using T containsOnly Int): Unit =
      check[Tuple.Tail[T]]
      check[Tuple.Init[T]]
      check[Tuple.Reverse[T]]
      check[Tuple.Concat[T, T]]
      assumeExists[Tuple.Zip[T, T] containsOnly (Int, Int)]
    derived[(Int, Int)]

  test("mapped tuples are covered by the mapping's result"):
    def mapped[T <: Tuple]: Unit =
      assumeExists[Tuple.Map[T, [_] =>> Int] containsOnly Int]
      assumeExists[Tuple.Map[T, List] containsOnly List[Any]]
    mapped[(Int, String)]
