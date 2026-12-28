package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

/** A value that may be absent: `A` or `null`. */
type Maybe[+A] = A | Null

// `?:` and `?>` are refused on a value that cannot be `null`, which is what `Null <:< V` asks. It has to ask that, rather
// than whether `V` is already an `A`: a flexible type from Java is both.
//
// The body reads `value` directly instead of copying it into a local `val`: under capture checking that copy gets a
// capture set of its own, which a `Maybe[Array[Byte]]` (an array is stateful) cannot flow into. An argument that is not
// a plain reference still gets a binding of the compiler's, so a method call returning such a value is refused: see
// halotukozak-com/commons#154.
extension [A, V <: Maybe[A]](value: V)(using Null <:< V) {

  /**
   * Elvis operator: `value ?: fallback` is `value` if it is not `null`, otherwise `fallback`.
   *
   * `fallback` is evaluated lazily. When `fallback` is not itself nullable, the result is not nullable either.
   */
  inline def ?:[B >: A](inline fallback: B): B =
    if value == null then fallback else value.asInstanceOf[A]

  inline def ?>[B](inline op: A => Maybe[B]): Maybe[B] =
    // the cast drops the flexibility of a Java type: without it, selecting a member of `op`'s parameter fails to compile
    if value == null then null else op(value.asInstanceOf[A])
}

extension [A](self: A) {

  /** `self` if `predicate` holds, `null` otherwise. */
  inline def takeIf(inline predicate: A => Boolean): Maybe[A] =
    if predicate(self) then self else null

  /** `self` unless `predicate` holds, `null` otherwise. */
  inline def takeUnless(inline predicate: A => Boolean): Maybe[A] =
    if predicate(self) then null else self
}
