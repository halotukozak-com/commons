package halotukozak.commons
package raise

import scala.collection.IterableOps

// bindAll: unwrap every element, raising on the first empty one. One extension per shape of collection; which kind
// of element it holds is decided by the `Unwrap` found for it, the same as for `!!`.

extension [X, CC[_], C](items: IterableOps[X, CC, C])
  /** Returns the values of all `items`, or raises on the first empty one. */
  inline def bindAll[V, E](using Unwrap[X, V, E], Raise[E]): CC[V] = items.map(_.!!)

extension [K, X](map: Map[K, X])
  /** Returns the map of the values, or raises on the first empty one. */
  inline def bindAll[V, E](using Unwrap[X, V, E], Raise[E]): Map[K, V] = map.map((key, value) => key -> value.!!)

// `Iterator`s are not `IterableOps`. Their `map` is lazy, which would move the raise to wherever the result is consumed,
// so this one is strict: every element is checked inside the scope, and the result iterates the checked values.

extension [X](items: Iterator[X])
  /** Like the collection `bindAll`, but strict: every element is checked right away, not as the result is consumed. */
  inline def bindAll[V, E](using Unwrap[X, V, E], Raise[E]): Iterator[V] = items.map(_.!!).toVector.iterator
