package halotukozak.commons

/**
 * How to take a value of type `X` apart: whether it is empty, the value of type `V` it holds, and the error of type
 * `E` it holds instead. What `!!` and `bindAll` search for.
 *
 * It is asked about the element type rather than about a container, so that it is answered by implicit search, which
 * tries the next candidate when one does not fit. Overload resolution does not, and would claim `String` (as
 * `Comparable[String]`) or `Some[Int]` (as `Some`) for a container extension and then fail.
 *
 * Every type is a [[Maybe]], so the instance for `A | Null` is the one of last resort. Anything with an
 * [[Branch]] instance, found in its companion or in `Branch`'s, comes first.
 */
trait Unwrap[-X, V, E] {
  def isFailed(x: X): Boolean
  def unwrap(x: X): V
  def error(x: X): E
}

private[commons] trait LowPriorityUnwrap {
  given [A] => Unwrap[Maybe[A], A, Null]:
    def isFailed(x: Maybe[A]): Boolean = x == null
    def unwrap(x: Maybe[A]): A = x.asInstanceOf[A]
    def error(x: Maybe[A]): Null = null
}

object Unwrap extends LowPriorityUnwrap {
  given [F[_], A, E] => (ext: Branch[F] { type Error = E }) => Unwrap[F[A], A, E]:
    def isFailed(x: F[A]): Boolean = ext.isFailed(x)
    def unwrap(x: F[A]): A = ext.unwrap(x)
    def error(x: F[A]): E = ext.error(x)
}
