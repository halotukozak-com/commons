package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

class MaybeArrayTest extends munit.FunSuite:

  private def orEmpty(pending: Maybe[Array[Byte]]): Array[Byte] = pending ?: new Array[Byte](0)
  private def sizeOf(pending: Maybe[Array[Byte]]): Maybe[Int] = pending ?> (_.length)

  test("?: and ?> accept a Maybe[Array[Byte]] under capture checking") {
    assertEquals(orEmpty(null).length, 0)
    assertEquals(orEmpty(Array[Byte](1, 2)).toList, List[Byte](1, 2))
    assertEquals(sizeOf(null), null)
    assertEquals(sizeOf(Array[Byte](1, 2, 3)), 3)
  }

