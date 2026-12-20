package halotukozak.commons
package raise

import scala.language.experimental.{captureChecking, separationChecking}
import scala.util.boundary
import scala.util.control.NonFatal

/** Runs `block`, returning `null` if it raises. */
inline def maybe[A](inline block: SingletonRaise[Any] ?=> A): Maybe[A] =
  boundary[Maybe[A]]:
    block(using BoundarySingletonRaise[Maybe[A]](null))

/** Runs `block`, returning `None` if it raises. */
inline def option[A](inline block: SingletonRaise[Any] ?=> A): Option[A] =
  boundary[Option[A]]:
    Some(block(using BoundarySingletonRaise[Option[A]](None)))

/** Runs `block`, returning `Left` with the raised error, or `Right` with its result. */
inline def either[L, R](inline block: Raise[L] ?=> R): Either[L, R] =
  boundary[Either[L, R]]:
    Right(block(using BoundaryRaise[L, Either[L, R]](Left(_))))

opaque type Recover[E] = Null

/** The second step of [[recover]]: fixes the error type `E`, leaves the result type to be inferred. */
object Recover {

  /** How [[recover]] carries a raised error out of its block; a `block` cannot produce one itself. */
  private[raise] final class Raised[E](val error: E)

  extension [E](c: Recover[E]) {

    /** Runs `block`; if it raises, the error is handed to `handler` and its result is used instead. */
    inline def apply[A](inline block: Raise[E] ?=> A)(inline handler: E => A): A =
      boundary[A | Raised[E]](block(using BoundaryRaise[E, A | Raised[E]](new Raised(_)))) match
        case raised: Raised[E] => handler(raised.error)
        // not `case value: A`: that does not compile when `A` is `Nothing`, and it would reject a `null` result
        case value => value.asInstanceOf[A]
  }
}

/** `recover[ReadFailure](Json.read[T](s))(_ => null)` is the decoded value, or what the handler makes of the failure. */
inline def recover[E]: Recover[E] = null

opaque type WithError[E1] = Null

/** The second step of [[withError]]: fixes the raised error type `E1`; the target error type is inferred. */
object WithError {

  extension [E1](c: WithError[E1]) {

    /** Runs `block`, mapping every error it raises with `transform` into the enclosing scope's error type. */
    inline def apply[E2, A](
      inline transform: E1 => E2,
    )(
      inline block: Raise[E1] ?=> A,
    )(using
      outer: Raise[E2],
    ): A =
      block(using MappedRaise(outer, transform))
  }
}

/** `withError[WriteFailure](_ => CoachError.Internal)(Json.write(in))` raises `CoachError.Internal` for a write failure. */
inline def withError[E1]: WithError[E1] = null

/**
 * Runs `block` and handles all three outcomes: a thrown (non-fatal) exception, a raised error, or a result.
 *
 * A raise aimed at an enclosing scope is not a thrown exception: it passes through to that scope.
 */
inline def fold[E, A, B](
  inline block: Raise[E] ?=> A,
)(
  inline onThrow: Throwable => B,
)(
  inline onRaise: E => B,
)(
  inline onSuccess: A => B,
): B =
  val outcome =
    try Right(either[E, A](block))
    catch
      // `boundary.Break` is not a `ControlThrowable`, so `NonFatal` would swallow an outer scope's raise
      case break: boundary.Break[?] => throw break
      case NonFatal(throwable) => Left(throwable)
  outcome match
    case Left(throwable) => onThrow(throwable)
    case Right(Left(error)) => onRaise(error)
    case Right(Right(value)) => onSuccess(value)
