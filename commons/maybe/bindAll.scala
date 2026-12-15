package halotukozak.commons
package raise

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.collection.IterableOps

// bindAll: unwrap every element, raising on the first failed one. One extension per shape of collection; which kind
// of element it holds is decided by the instances found for it, the same as for `!!`.
//
// Every one of them is strict: the elements are checked inside the scope, however lazy the collection is. A lazy `map`
// would move the raise to wherever the result is consumed, past the end of the scope, as an uncaught `Break`.

extension [V, F[_]: Unlift as unlift, CC[_], C](items: IterableOps[F[V], CC, C])
  /** Returns the values of all `items`, or raises on the first failed one. */
  def bindAll(using Raise[unlift.Error]): CC[V] =
    items.iterableFactory.from(items.iterator.map(_.!!).toVector)

extension [V, F[_]: Unlift as unlift, K](map: Map[K, F[V]])
  /** Returns the map of the values, or raises on the first failed one. */
  def bindAll(using Raise[unlift.Error]): Map[K, V] =
    map.iterator.map((key, value) => (key, value.!!)).toMap

extension [V, F[_]: Unlift as unlift](items: Iterator[F[V]])
  /** Like the collection `bindAll`: every element is checked right away, and the result iterates the checked values. */
  def bindAll(using Raise[unlift.Error]): Iterator[V] = items.map(_.!!).toVector.iterator
