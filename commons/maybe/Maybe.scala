package halotukozak.commons

/** A value that may be absent: `A` or `null`. */
type Maybe[+A] = A | Null

// For a right-associative extension operator the extension receiver is still the LEFT operand:
// `value ?: fallback` binds `value` to the receiver and `fallback` to the parameter.
extension [A](value: Maybe[A]) {

  /**
   * Elvis operator: `value ?: fallback` is `value` if it is not `null`, otherwise `fallback`.
   *
   * `fallback` is evaluated lazily. When `fallback` is not itself nullable, the result is not nullable either.
   */
  inline def ?:(inline fallback: A): A = value match
    case null => fallback
    case present => present

  inline def ?>[B](inline op: A => B): Maybe[B] = value match
    case null => null
    case present => op(present)
}

extension [A](self: A) {

  /** `self` if `predicate` holds, `null` otherwise. */
  inline def takeIf(inline predicate: A => Boolean): Maybe[A] =
    if predicate(self) then self else null

  /** `self` unless `predicate` holds, `null` otherwise. */
  inline def takeUnless(inline predicate: A => Boolean): Maybe[A] =
    if predicate(self) then null else self
}
