package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.collection.{IterableOps, SeqOps}
import scala.math.Ordering.Implicits.infixOrderingOps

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
  def maxOrNull[B >: A: Ordering as ordering]: Maybe[A] = {
    import ordering.max
    items.reduceOrNull(max(_, _))
  }

  /** Like `minOption`. */
  def minOrNull[B >: A: Ordering as ordering]: Maybe[A] = {
    import ordering.min
    items.reduceOrNull(min(_, _))
  }

  /** Like `maxByOption`. */
  inline def maxByOrNull[B: Ordering](inline f: A => B): Maybe[A] = {
    val iterator = items.iterator
    if !iterator.hasNext then null
    else {
      var best = iterator.next()
      var bestKey = f(best)
      while iterator.hasNext do {
        val next = iterator.next()
        val key = f(next)
        if key > bestKey then {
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

  /** Like `indexOf`, with `null` instead of `-1`. */
  def indexOfOrNull[B >: A](element: B): Maybe[Int] = nonNegativeOrNull(items.indexOf(element))

  /** Like `lastIndexOf`, with `null` instead of `-1`. */
  def lastIndexOfOrNull[B >: A](element: B): Maybe[Int] = nonNegativeOrNull(items.lastIndexOf(element))

  /** Like `indexWhere`, with `null` instead of `-1`. */
  inline def indexWhereOrNull(inline p: A => Boolean): Maybe[Int] = nonNegativeOrNull(items.indexWhere(p))

  /** Like `lastIndexWhere`, with `null` instead of `-1`. */
  inline def lastIndexWhereOrNull(inline p: A => Boolean): Maybe[Int] = nonNegativeOrNull(items.lastIndexWhere(p))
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

inline private def nonNegativeOrNull(index: Int): Maybe[Int] = if index < 0 then null else index

// Arrays and strings are not collections, so they need their own.

extension [A](array: Array[A]) {

  /** Like `headOption`. */
  def headOrNull: Maybe[A] = array.iterator.nextOrNull

  /** Like `lastOption`. */
  def lastOrNull: Maybe[A] = array.reverseIterator.nextOrNull

  /** Like `find`. */
  inline def findOrNull(inline p: A => Boolean): Maybe[A] = array.iterator.filter(p).nextOrNull

  /** Like `findLast`. */
  inline def findLastOrNull(inline p: A => Boolean): Maybe[A] = array.reverseIterator.filter(p).nextOrNull

  /** Like `collectFirst`. */
  inline def collectFirstOrNull[B](pf: PartialFunction[A, B]): Maybe[B] = array.iterator.collect(pf).nextOrNull

  /** The element at `index`, or `null` if there is none. */
  def getOrNull(index: Int): Maybe[A] = if array.isDefinedAt(index) then array(index) else null

  /** Like `indexOf`, with `null` instead of `-1`. */
  def indexOfOrNull(element: A): Maybe[Int] = nonNegativeOrNull(array.indexOf(element))

  /** Like `lastIndexOf`, with `null` instead of `-1`. */
  def lastIndexOfOrNull(element: A): Maybe[Int] = nonNegativeOrNull(array.lastIndexOf(element))

  /** Like `indexWhere`, with `null` instead of `-1`. */
  inline def indexWhereOrNull(inline p: A => Boolean): Maybe[Int] = nonNegativeOrNull(array.indexWhere(p))

  /** Like `lastIndexWhere`, with `null` instead of `-1`. */
  inline def lastIndexWhereOrNull(inline p: A => Boolean): Maybe[Int] = nonNegativeOrNull(array.lastIndexWhere(p))
}

extension (string: String) {

  /** Like `headOption`. */
  def headOrNull: Maybe[Char] = string.iterator.nextOrNull

  /** Like `lastOption`. */
  def lastOrNull: Maybe[Char] = string.reverseIterator.nextOrNull

  /** Like `find`. */
  inline def findOrNull(inline p: Char => Boolean): Maybe[Char] = string.iterator.filter(p).nextOrNull

  /** The character at `index`, or `null` if there is none. */
  def getOrNull(index: Int): Maybe[Char] = if string.isDefinedAt(index) then string.charAt(index) else null

  /** Like `indexOf`, with `null` instead of `-1`. */
  def indexOfOrNull(char: Char): Maybe[Int] = nonNegativeOrNull(string.indexOf(char.toInt))

  /** Like `indexOf`, with `null` instead of `-1`. */
  def indexOfOrNull(substring: String): Maybe[Int] = nonNegativeOrNull(string.indexOf(substring))

  /** Like `lastIndexOf`, with `null` instead of `-1`. */
  def lastIndexOfOrNull(char: Char): Maybe[Int] = nonNegativeOrNull(string.lastIndexOf(char.toInt))

  /** Like `lastIndexOf`, with `null` instead of `-1`. */
  def lastIndexOfOrNull(substring: String): Maybe[Int] = nonNegativeOrNull(string.lastIndexOf(substring))

  /** Like `indexWhere`, with `null` instead of `-1`. */
  inline def indexWhereOrNull(inline p: Char => Boolean): Maybe[Int] = nonNegativeOrNull(string.indexWhere(p))

  /** Like `lastIndexWhere`, with `null` instead of `-1`. */
  inline def lastIndexWhereOrNull(inline p: Char => Boolean): Maybe[Int] = nonNegativeOrNull(string.lastIndexWhere(p))

  // The stdlib parsers are not reimplemented here, so these go through the `Option` they return.

  /** Like `toBooleanOption`. */
  def toBooleanOrNull: Maybe[Boolean] = string.toBooleanOption.orNull[Maybe[Boolean]]

  /** Like `toByteOption`. */
  def toByteOrNull: Maybe[Byte] = string.toByteOption.orNull[Maybe[Byte]]

  /** Like `toShortOption`. */
  def toShortOrNull: Maybe[Short] = string.toShortOption.orNull[Maybe[Short]]

  /** Like `toIntOption`. */
  def toIntOrNull: Maybe[Int] = string.toIntOption.orNull[Maybe[Int]]

  /** Like `toLongOption`. */
  def toLongOrNull: Maybe[Long] = string.toLongOption.orNull[Maybe[Long]]

  /** Like `toFloatOption`. */
  def toFloatOrNull: Maybe[Float] = string.toFloatOption.orNull[Maybe[Float]]

  /** Like `toDoubleOption`. */
  def toDoubleOrNull: Maybe[Double] = string.toDoubleOption.orNull[Maybe[Double]]
}

extension (companion: PartialFunction.type) {

  /** Like `condOpt`. */
  inline def condOrNull[A, B](value: A)(pf: PartialFunction[A, B]): Maybe[B] =
    Iterator.single(value).collect(pf).nextOrNull
}
