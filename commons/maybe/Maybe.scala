package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

/** A value that may be absent: `A` or `null`. */
type Maybe[+A] = A | Null

extension [A](value: Maybe[A]) {

  /**
   * Elvis operator: `value ?: fallback` is `value` if it is not `null`, otherwise `fallback`.
   *
   * `fallback` is evaluated lazily. When `fallback` is not itself nullable, the result is not nullable either.
   */
  inline def ?:(inline fallback: A): A = if value == null then fallback else value
  inline def ?>[B](inline op: A => Maybe[B]): Maybe[B] = if value == null then null else op(value)
}

extension [A](self: A) {

  /** `self` if `predicate` holds, `null` otherwise. */
  inline def takeIf(inline predicate: A => Boolean): Maybe[A] =
    if predicate(self) then self else null

  /** `self` unless `predicate` holds, `null` otherwise. */
  inline def takeUnless(inline predicate: A => Boolean): Maybe[A] =
    if predicate(self) then null else self
}
