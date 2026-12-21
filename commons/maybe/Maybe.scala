package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.util.NotGiven

/** A value that may be absent: `A` or `null`. */
type Maybe[+A] = A | Null

// `?:` and `?>` are refused on a value that cannot be `null`: `String` also matches `Maybe[A]`, with `A = String`, but
// it is already an `A`, which a `String | Null` is not.
extension [A](value: Maybe[A])(using NotGiven[value.type <:< A]) {

  /**
   * Elvis operator: `value ?: fallback` is `value` if it is not `null`, otherwise `fallback`.
   *
   * `fallback` is evaluated lazily. When `fallback` is not itself nullable, the result is not nullable either.
   */
  inline def ?:[B >: A](inline fallback: B): B = if value == null then fallback else value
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
