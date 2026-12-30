package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

class MetaContainsOnlyTest extends munit.FunSuite:

  trait Meta

  class A1 extends annotation.RefiningAnnotation
  class A2 extends annotation.RefiningAnnotation

  test("(Meta @A1) *: EmptyTuple containsOnly Meta") {
    assumeExists[((Meta @A1) *: EmptyTuple) containsOnly Meta]
  }

  test("(Meta @A1, Meta @A2) containsOnly Meta") {
    assumeExists[((Meta @A1) *: (Meta @A2) *: EmptyTuple) containsOnly Meta]
  }

  test("given: evidence summons for (Meta @A1, Meta @A2)") {
    assumeExists[((Meta @A1) *: (Meta @A2) *: EmptyTuple) containsOnly Meta]
  }
