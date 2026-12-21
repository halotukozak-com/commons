package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.collection.{IterableOnceOps, IterableOps, SeqOps}

// The stdlib methods that return an `Option`, returning `A | Null` instead, under the same names with `OrNull` in place
// of `Option`. On a collection that holds `null`s, a `null` element and no element look the same.

extension [A](items: IterableOnce[A]) {

  /** The only element, or `null` if there is none or more than one. */
  inline def singleOrNull: Maybe[A] = {
    val iterator = items.iterator
    if !iterator.hasNext then null
    else {
      val first = iterator.next()
      if iterator.hasNext then null else first
    }
  }

  /** The only element satisfying `p`, or `null` if there is none or more than one. */
  inline def singleOrNull(inline p: A => Boolean): Maybe[A] = {
    val iterator = items.iterator.filter(p)
    if !iterator.hasNext then null
    else {
      val first = iterator.next()
      if iterator.hasNext then null else first
    }
  }
}

extension [A, CC[_], C](items: IterableOnceOps[A, CC, C]) {

  /** Like `find`. */
  inline def findOrNull(inline p: A => Boolean): Maybe[A] = items.find(p).getOrElse[Maybe[A]](null)

  /** Like `collectFirst`. */
  inline def collectFirstOrNull[B](pf: PartialFunction[A, B]): Maybe[B] =
    items.collectFirst(pf).getOrElse[Maybe[B]](null)

  /** Like `maxOption`. */
  inline def maxOrNull[B >: A](using Ordering[B]): Maybe[A] = items.maxOption[B].getOrElse[Maybe[A]](null)

  /** Like `minOption`. */
  inline def minOrNull[B >: A](using Ordering[B]): Maybe[A] = items.minOption[B].getOrElse[Maybe[A]](null)

  /** Like `maxByOption`. */
  inline def maxByOrNull[B](inline f: A => B)(using Ordering[B]): Maybe[A] =
    items.maxByOption(f).getOrElse[Maybe[A]](null)

  /** Like `minByOption`. */
  inline def minByOrNull[B](inline f: A => B)(using Ordering[B]): Maybe[A] =
    items.minByOption(f).getOrElse[Maybe[A]](null)

  // Unlike the stdlib ones, the three below do not widen to a `B >: A`: where `A | Null` is expected, `B` would be
  // inferred as `A | Null`, and `op` would get nullable arguments.

  /** Like `reduceOption`. */
  inline def reduceOrNull(inline op: (A, A) => A): Maybe[A] = items.reduceOption[A](op).getOrElse[Maybe[A]](null)

  /** Like `reduceLeftOption`. */
  inline def reduceLeftOrNull(inline op: (A, A) => A): Maybe[A] =
    items.reduceLeftOption[A](op).getOrElse[Maybe[A]](null)

  /** Like `reduceRightOption`. */
  inline def reduceRightOrNull(inline op: (A, A) => A): Maybe[A] =
    items.reduceRightOption[A](op).getOrElse[Maybe[A]](null)
}

extension [A, CC[_], C](items: IterableOps[A, CC, C]) {

  /** Like `headOption`. */
  inline def headOrNull: Maybe[A] = items.headOption.getOrElse[Maybe[A]](null)

  /** Like `lastOption`. */
  inline def lastOrNull: Maybe[A] = items.lastOption.getOrElse[Maybe[A]](null)
}

extension [A, CC[_], C](items: SeqOps[A, CC, C]) {

  /** Like `findLast`. */
  inline def findLastOrNull(inline p: A => Boolean): Maybe[A] = items.findLast(p).getOrElse[Maybe[A]](null)

  /** The element at `index`, or `null` if there is none: like `lift(index)`. */
  inline def getOrNull(index: Int): Maybe[A] = if items.isDefinedAt(index) then items(index) else null
}

extension [K, V](map: collection.Map[K, V]) {

  /** Like `get`. */
  inline def getOrNull(key: K): Maybe[V] = map.get(key).getOrElse[Maybe[V]](null)
}
