package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.collection.IterableOps

// Both are strict. `filterNotNull` is refused on elements that cannot be `null`, which is what `Null <:< E` asks, as for
// `?:` and `?>`. `mapNotNull` works on any collection: what matters there is what `f` returns.

extension [A, CC[_], C, E <: Maybe[A]](items: IterableOps[E, CC, C])(using Null <:< E) {

  /** The elements that are not `null`. */
  def filterNotNull: CC[A] =
    items.iterableFactory.from(items.iterator.filter(_ != null).map(_.asInstanceOf[A]))
}

extension [A, CC[_], C](items: IterableOps[A | Null, CC, C]) {

  /** `f` applied to the elements that are not `null`, without the results that are `null`. */
  inline def mapNotNull[B](inline f: A => Maybe[B]): CC[B] = {
    val builder = items.iterableFactory.newBuilder[B]
    items.foreach: element =>
      if element != null then {
        val result = f(element.nn)
        if result != null then builder += result.nn
      }
    builder.result()
  }
}
