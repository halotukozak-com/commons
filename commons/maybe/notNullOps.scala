package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.collection.IterableOps
import scala.util.NotGiven

// Both are strict, and both are refused on a collection that cannot hold a `null`. That is what the `NotGiven` is for:
// `List[Int]` also matches `IterableOps[A | Null, ...]`, with `A = Int`, but it is already an `IterableOps[Int, ...]`,
// which `List[Int | Null]` is not.

extension [A, CC[_], C](items: IterableOps[A | Null, CC, C])(using NotGiven[items.type <:< IterableOps[A, CC, C]]) {

  /** The elements that are not `null`. */
  inline def filterNotNull: CC[A] =
    items.iterableFactory.from(items.iterator.filter(_ != null).map(_.nn))

  /** `f` applied to the elements that are not `null`, without the results that are `null`. */
  inline def mapNotNull[B](inline f: A => Maybe[B]): CC[B] = {
    val builder = items.iterableFactory.newBuilder[B]
    items.foreach { element =>
      if element != null then {
        val result = f(element.nn)
        if result != null then builder += result.nn
      }
    }
    builder.result()
  }
}
