package halotukozak.commons
package raise

import scala.collection.IterableOps

// bindAll: unwrap every element, raising on the first failed one. One extension per shape of collection; which kind
// of element it holds is decided by the `Branch.Of` found for it, the same as for `!!`.
//
// Every one of them is strict: the elements are checked inside the scope, however lazy the collection is. A lazy `map`
// would move the raise to wherever the result is consumed, past the end of the scope, as an uncaught `Break`.

extension [X, CC[_], C](items: IterableOps[X, CC, C])
  /** Returns the values of all `items`, or raises on the first failed one. */
  inline def bindAll[V, E](using Branch.Of[X, V, E], Raise[E]): CC[V] =
    items.iterableFactory.from(items.iterator.map(_.!!).toVector)

extension [K, X](map: Map[K, X])
  /** Returns the map of the values, or raises on the first failed one. */
  inline def bindAll[V, E](using Branch.Of[X, V, E], Raise[E]): Map[K, V] =
    map.iterator.map((key, value) => key -> value.!!).toMap

// `Iterator`s are not `IterableOps`.

extension [X](items: Iterator[X])
  /** Like the collection `bindAll`: every element is checked right away, and the result iterates the checked values. */
  inline def bindAll[V, E](using Branch.Of[X, V, E], Raise[E]): Iterator[V] = items.map(_.!!).toVector.iterator
