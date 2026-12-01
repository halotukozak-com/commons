package halotukozak.commons

import java.util.NoSuchElementException
import scala.util.{Failure, Success, Try}

/**
 * A container that either holds a single value or is empty and says why: `Option`, `Maybe`, `Try`, or a right-biased
 * `Either`. Anything with an instance can be viewed as an `Either[Error, A]`.
 *
 * An instance keeps these rules:
 *   1. `fail(e).isEmpty`
 *   2. `fail(e).error == e`
 *   3. if `x.isEmpty` then `fail(x.error) == x`
 *   4. if `!x.isEmpty` then `x.toEither(_) == Right(x.unwrap)`
 *
 * It does not claim the laws of a functor or a monad.
 */
trait Branch[F[_]] {

  /**
   * What an empty `F` holds instead of a value: `Null` for `Option` and `Maybe`, `L` for `Either[L, _]`,
   * `Throwable` for `Try`.
   */
  type Error

  /** The empty variant of `F[T]`: what [[fail]] builds. */
  type Left[T] <: F[T]

  /** The non-empty variant of `F[T]`: what [[apply]] builds. */
  type Right[T] <: F[T]

  /** Wraps `a`. The result is never empty, unless `F` is [[Maybe]] and `a` is itself `null`. */
  def apply[T](a: T): Right[T]

  /** The empty `F[T]` that holds `e`: `fail(e).error == e`. */
  def fail[T](e: Error): Left[T]

  extension [A](elem: F[A]) {

    /** The value. Only valid when `elem` is not empty. */
    def unwrap: A
    def isEmpty: Boolean

    /** What `elem` holds instead of a value. Only valid when `elem` is empty. */
    def error: Error

    final def isDefined: Boolean = !elem.isEmpty

    final def toOption: Option[A] = if elem.isEmpty then None else Some(elem.unwrap)
    final def toMaybe: Maybe[A] = if elem.isEmpty then null else elem.unwrap
    final def toEither[L](left: => L): Either[L, A] = if elem.isEmpty then Left(left) else Right(elem.unwrap)
  }

}

/**
 * An [[Branch]] whose empty variant says nothing: `Option` and `Maybe`. The empty value is unique, so `fail`
 * ignores its argument.
 */
trait SingletonBranch[F[_]] extends Branch[F] {
  type Error = Null

  /** The empty `F[T]`. */
  def empty[T]: Left[T]

  final def fail[T](e: Null): Left[T] = empty
}

object Branch:

  given SingletonBranch[Option]:
    type Left[T] = None.type
    type Right[T] = Some[T]
    def apply[T](a: T): Some[T] = Some(a)
    def empty[T]: None.type = None

    extension [A](elem: Option[A]) {
      def unwrap: A = elem.get
      def isEmpty: Boolean = elem.isEmpty
      def error: Null = null
    }

  given [L] => Branch[[R] =>> Either[L, R]]:
    type Error = L
    type Left[T] = util.Left[L, T]
    type Right[T] = util.Right[L, T]
    def apply[T](a: T): util.Right[L, T] = util.Right(a)
    def fail[T](e: L): util.Left[L, T] = util.Left(e)

    extension [R](elem: Either[L, R]) {
      def unwrap: R = elem.getOrElse(throw NoSuchElementException("unwrap on Left"))
      def isEmpty: Boolean = elem.isLeft
      def error: L = elem.swap.getOrElse(throw NoSuchElementException("error on Right"))
    }

  given SingletonBranch[Maybe]:
    type Left[T] = Null
    type Right[T] = T
    def apply[T](a: T): T = a
    def empty[T]: Null = null

    extension [A](elem: Maybe[A]) {
      def unwrap: A = elem.asInstanceOf[A]
      def isEmpty: Boolean = elem == null
      def error: Null = null
    }

  given Branch[Try]:
    type Error = Throwable
    type Left[T] = Failure[T]
    type Right[T] = Success[T]
    def apply[T](a: T): Success[T] = Success(a)
    def fail[T](e: Throwable): Failure[T] = Failure(e)

    extension [A](elem: Try[A]) {
      def unwrap: A = elem.get
      def isEmpty: Boolean = elem.isFailure
      def error: Throwable = elem.failed.get
    }
