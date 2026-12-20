package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking
import scala.util.boundary
import scala.util.control.NonFatal

opaque type CatchToNull[T <: Throwable] = Null

object CatchToNull:

  /** The second step of [[catchToNull]]: fixes the exception type `T`, leaves the result type to be inferred. */
  extension [T <: Throwable](c: CatchToNull[T]) {

    /**
     * Runs `block`, returning `null` if it throws a non-fatal exception that is a `T`. Any other throwable propagates.
     *
     * A raise aimed at an enclosing scope is not a thrown exception: it passes through.
     */
    inline def apply[A](inline block: => A): Maybe[A] =
      try block
      catch
        // `boundary.Break` is not a `ControlThrowable`, so `NonFatal` would swallow an outer scope's raise
        case break: boundary.Break[?] => throw break
        case NonFatal(_: T) => null
  }

/** `catchToNull[IOException](read())` is `read()`'s result, or `null` if it throws an `IOException`. */
inline def catchToNull[T <: Throwable]: CatchToNull[T] = null
