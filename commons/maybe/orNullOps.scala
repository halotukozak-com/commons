package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking
import scala.math.Ordered.orderingToOrdered

import scala.collection.{IterableOps, SeqOps}

// The stdlib methods that return an `Option`, returning `A | Null` instead, under the same names with `OrNull` in place
// of `Option`. On a collection that holds `null`s, a `null` element and no element look the same.

extension [A](iterator: Iterator[A]) {

  /** Like `nextOption`. */
  def nextOrNull: Maybe[A] = if iterator.hasNext then iterator.next() else null
}

extension [A](items: IterableOnce[A]) {

  /** The only element, or `null` if there is none or more than one. */
  def singleOrNull: Maybe[A] = {
    val iterator = items.iterator
    if !iterator.hasNext then null
    else {
      val first = iterator.next()
      if iterator.hasNext then null else first
    }
  }

  /** The only element satisfying `p`, or `null` if there is none or more than one. */
  inline def singleOrNull(inline p: A => Boolean): Maybe[A] = items.iterator.filter(p).singleOrNull

  /** Like `find`. */
  inline def findOrNull(inline p: A => Boolean): Maybe[A] = items.iterator.filter(p).nextOrNull

  /** Like `collectFirst`. */
  inline def collectFirstOrNull[B](pf: PartialFunction[A, B]): Maybe[B] = items.iterator.collect(pf).nextOrNull

  // Unlike the stdlib ones, the three `reduce`s do not widen to a `B >: A`: where `A | Null` is expected, `B` would be
  // inferred as `A | Null`, and `op` would get nullable arguments.

  /** Like `reduceOption`. */
  inline def reduceOrNull(inline op: (A, A) => A): Maybe[A] = {
    val iterator = items.iterator
    if !iterator.hasNext then null
    else {
      var result = iterator.next()
      while iterator.hasNext do result = op(result, iterator.next())
      result
    }
  }

  /** Like `reduceLeftOption`. */
  inline def reduceLeftOrNull(inline op: (A, A) => A): Maybe[A] = items.reduceOrNull(op)

  /** Like `reduceRightOption`. */
  inline def reduceRightOrNull(inline op: (A, A) => A): Maybe[A] =
    items.iterator.toVector.reverseIterator.reduceOrNull((right, left) => op(left, right))

  /** Like `maxOption`. */
  def maxOrNull[B >: A: Ordering]: Maybe[A] =
    items.reduceOrNull((best, next) => if best >= next then best else next)

  /** Like `minOption`. */
  def minOrNull[B >: A: Ordering]: Maybe[A] =
    items.reduceOrNull((best, next) => if best <= next then best else next)

  /** Like `maxByOption`. */
  inline def maxByOrNull[B: Ordering as ordering](inline f: A => B): Maybe[A] = {
    val iterator = items.iterator
    if !iterator.hasNext then null
    else {
      var best = iterator.next()
      var bestKey = f(best)
      while iterator.hasNext do {
        val next = iterator.next()
        val key = f(next)
        if ordering.gt(key, bestKey) then {
          best = next
          bestKey = key
        }
      }
      best
    }
  }

  /** Like `minByOption`. */
  inline def minByOrNull[B: Ordering as ordering](inline f: A => B): Maybe[A] =
    items.maxByOrNull(f)(using ordering.reverse)
}

extension [A, CC[_], C](items: SeqOps[A, CC, C]) {

  /** Like `findLast`. */
  inline def findLastOrNull(inline p: A => Boolean): Maybe[A] = items.reverseIterator.filter(p).nextOrNull

  /** The element at `index`, or `null` if there is none: like `lift(index)`. */
  def getOrNull(index: Int): Maybe[A] = if items.isDefinedAt(index) then items(index) else null
}

extension [A, CC[_], C](items: IterableOps[A, CC, C]) {

  /** Like `headOption`. */
  def headOrNull: Maybe[A] = items.iterator.nextOrNull

  /** Like `lastOption`. */
  def lastOrNull: Maybe[A] = if items.isEmpty then null else items.last
}

extension [K, V](map: collection.Map[K, V]) {

  /** Like `get`. */
  def getOrNull(key: K): Maybe[V] = map.getOrElse[Maybe[V]](key, null)
}
