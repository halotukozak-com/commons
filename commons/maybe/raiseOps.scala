package halotukozak.commons
package raise

import language.experimental.captureChecking
import language.experimental.separationChecking

inline def raise()(using scope: SingletonRaise[Nothing]): Nothing = scope.raise()
inline def raise[L: Raise as scope](inline value: L): Nothing = scope.raise(value)

/** Raises unless `predicate` holds. */
inline def assume(inline predicate: Boolean)(using SingletonRaise[Nothing]): Unit =
  if !predicate then raise()

/** Raises `error` unless `predicate` holds. `error` is evaluated only if it is needed. */
inline def ensure[E: Raise](inline predicate: Boolean)(inline error: E): Unit =
  if !predicate then raise(error)

extension [F[_], V](x: F[V])
  inline def !!(using branch: Branch[F], raise: Raise[branch.Error]): V =
    if branch.isFailed(x) then raise.raise(branch.error(x)) else branch.unwrap(x)

extension [X](x: X)
  inline def !![V](using X <:< (V | Null), Null <:< X)(using raise: Raise[Null]): V =
    if x == null then raise.raise(null) else x.asInstanceOf[V]
