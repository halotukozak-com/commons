package halotukozak.commons
package raise

import scala.language.experimental.{captureChecking, separationChecking}
import scala.util.boundary

opaque type RecoverToNull[E] = Null

/** The second step of [[recoverToNull]]: fixes the error type `E`, leaves the result type to be inferred. */
object RecoverToNull {

  extension [E](c: RecoverToNull[E]) {

    /** Runs `block`, returning `null` if it raises. A thrown exception is not caught. */
    inline def apply[A](inline block: Raise[E] ?=> A): Maybe[A] =
      boundary[Maybe[A]]:
        block(using BoundaryRaise[E, Maybe[A]](_ => null))
  }
}

/** `recoverToNull[ReadFailure](Json.read[T](s))` is the decoded value, or `null` if reading raises. */
inline def recoverToNull[E]: RecoverToNull[E] = null
