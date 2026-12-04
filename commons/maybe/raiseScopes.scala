package halotukozak.commons
package raise

import language.experimental.captureChecking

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

/** Runs `block`; if it raises, the error is handed to `handler` and its result is used instead. */
inline def recover[E, A](inline block: Raise[E] ?=> A)(inline handler: E => A): A =
  either[E, A](block) match
    case Right(value) => value
    case Left(error) => handler(error)

/** Runs `block`, mapping every error it raises with `transform` into the enclosing scope's error type. */
inline def withError[E1, E2, A](
  inline transform: E1 => E2,
)(
  inline block: Raise[E1] ?=> A,
)(using
  outer: Raise[E2],
): A =
  either[E1, A](block) match
    case Right(value) => value
    case Left(error) => outer.raise(transform(error))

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
