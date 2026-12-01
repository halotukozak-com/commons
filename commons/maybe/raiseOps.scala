package halotukozak.commons
package raise

inline def raise()(using scope: SingletonRaise[Nothing]): Nothing = scope.raise()
inline def raise[L](inline value: L)(using scope: Raise[L]): Nothing = scope.raise(value)

/** Raises unless `predicate` holds. */
inline def assume(inline predicate: Boolean)(using SingletonRaise[Nothing]): Unit =
  if !predicate then raise()

/** Raises `error` unless `predicate` holds. `error` is evaluated only if it is needed. */
inline def ensure[E: Raise](inline predicate: Boolean)(inline error: E): Unit =
  if !predicate then raise(error)

extension [X](x: X)
  /**
   * Returns the value, or raises what `x` holds instead: `null` for a [[Maybe]] or `Option`, the left of an `Either`,
   * the exception of a `Failure`.
   */
  inline def !![V, E](using unwrap: Branch.Of[X, V, E], raise: Raise[E]): V =
    if unwrap.isFailed(x) then raise.raise(unwrap.error(x)) else unwrap.unwrap(x)
