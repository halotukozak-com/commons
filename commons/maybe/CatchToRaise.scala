package halotukozak.commons
package raise

import scala.language.experimental.{captureChecking, separationChecking}
import scala.util.boundary
import scala.util.control.NonFatal

opaque type CatchToRaise[T <: Throwable] = Null

/** The second step of [[catchToRaise]]: fixes the exception type `T`, leaves the other types to be inferred. */
object CatchToRaise {

  extension [T <: Throwable](c: CatchToRaise[T]) {

    /**
     * Runs `block`; if it throws a `T`, raises what `transform` makes of it. Any other throwable propagates, and so do
     * fatal errors. `InterruptedException` is caught when it is a `T`; restoring the interrupt flag is the caller's job.
     *
     * A raise aimed at an enclosing scope is not a thrown exception: it passes through.
     */
    inline def apply[E, A](inline transform: T => E)(inline block: => A)(using outer: Raise[E]): A =
      try block
      catch
        // `boundary.Break` is not a `ControlThrowable`, so `NonFatal` would swallow an outer scope's raise
        case break: boundary.Break[?] => throw break
        case thrown: T if NonFatal(thrown) => outer.raise(transform(thrown))
        case thrown: (T & InterruptedException) => outer.raise(transform(thrown))
  }
}

/** `catchToRaise[IOException](_ => AppError.Unavailable)(send())` is `send()`'s result, or raises for an `IOException`. */
inline def catchToRaise[T <: Throwable]: CatchToRaise[T] = null
