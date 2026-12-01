package halotukozak.commons

import java.util.NoSuchElementException
import scala.annotation.unchecked.uncheckedVariance
import scala.util.{Failure, Success, Try}

/**
 * A container that either holds a single value or has failed and says why: `Option`, `Maybe`, `Try`, or a right-biased
 * `Either`. Anything with an instance can be viewed as an `Either[Error, A]`.
 *
 * An instance keeps these rules:
 *   1. `fail(e).isFailed`
 *   2. `fail(e).error == e`
 *   3. if `x.isFailed` then `fail(x.error) == x`
 *   4. if `x.isWrapped` then `x.toEither(_) == Right(x.unwrap)`
 *
 * It does not claim the laws of a functor or a monad.
 */
trait Branch[-F[_]] {

  /**
   * What a failed `F` holds instead of a value: `Null` for `Option` and `Maybe`, `L` for `Either[L, _]`,
   * `Throwable` for `Try`.
   */
  type Error

  /** The failed variant of `F[T]`: what [[fail]] builds. */
  type Failed[T] <: F[T] @uncheckedVariance

  /** The wrapped variant of `F[T]`: what [[wrap]] builds. */
  type Wrapped[T] <: F[T] @uncheckedVariance

  /** Wraps `a`. The result is never failed, unless `F` is [[Maybe]] and `a` is itself `null`. */
  def wrap[T](a: T): Wrapped[T]

  /** The failed `F[T]` that holds `e`: `fail(e).error == e`. */
  def fail[T](e: Error): Failed[T]

  /** The value. Only valid when `elem` is not failed. */
  def unwrap[A](elem: F[A]): A

  def isFailed[A](elem: F[A]): Boolean

  /** What `elem` holds instead of a value. Only valid when `elem` has failed. */
  def error[A](elem: F[A]): Error

  def isWrapped[A](elem: F[A]): Boolean = !isFailed(elem)

  def toOption[A](elem: F[A]): Option[A] = if isFailed(elem) then None else Some(unwrap(elem))
  def toMaybe[A](elem: F[A]): Maybe[A] = if isFailed(elem) then null else unwrap(elem)
  def toEither[A, L](elem: F[A])(left: => L): Either[L, A] = if isFailed(elem) then Left(left) else Right(unwrap(elem))

}

/**
 * A [[Branch]] whose failed variant says nothing: `Option` and `Maybe`. The failed value is unique, so `fail`
 * ignores its argument.
 */
trait SingletonBranch[F[_]] extends Branch[F] {
  type Error = Null

  /** The failed `F[T]`. */
  def empty[T]: Failed[T]

  final def fail[T](e: Null): Failed[T] = empty
}

object Branch:

  /**
   * Postfix syntax for anything that has a [[Branch]] instance, and for a [[Maybe]]. It is a given of its own, so that
   * `import halotukozak.commons.Branch.given` brings it in along with the instances.
   *
   * A [[Maybe]] is guarded the same way as `!!` is: the receiver must include `Null`, so that `5.isFailed` or
   * `"a".unwrap` do not compile. Every type is a subtype of `A | Null`, so a catch-all extension would accept them.
   * That is also why the instance for Maybe does not carry the syntax itself: as its members it would reach every type.
   */
  trait Syntax {

    extension [F[_], A](elem: F[A])(using branch: Branch[F]) {
      def unwrap: A = branch.unwrap(elem)
      def isFailed: Boolean = branch.isFailed(elem)
      def error: branch.Error = branch.error(elem)
      def isWrapped: Boolean = branch.isWrapped(elem)
      def toOption: Option[A] = branch.toOption(elem)
      def toMaybe: Maybe[A] = branch.toMaybe(elem)
      def toEither[L](left: => L): Either[L, A] = branch.toEither(elem)(left)
    }

    extension [X](elem: X)(using Null <:< X) {
      inline def unwrap[V](using X <:< (V | Null)): V = elem.asInstanceOf[V]
      inline def isFailed: Boolean = elem == null
      inline def error: Null = null
      inline def isWrapped: Boolean = elem != null
      inline def toOption[V](using X <:< (V | Null)): Option[V] =
        if elem == null then None else Some(elem.asInstanceOf[V])
      inline def toMaybe[V](using X <:< (V | Null)): Maybe[V] = elem.asInstanceOf[Maybe[V]]
      inline def toEither[V, L](left: => L)(using X <:< (V | Null)): Either[L, V] =
        if elem == null then Left(left) else Right(elem.asInstanceOf[V])
    }
  }

  given syntax: Syntax = new Syntax {}

  given SingletonBranch[Option]:
    type Failed[T] = None.type
    type Wrapped[T] = Some[T]
    def wrap[T](a: T): Some[T] = Some(a)
    def empty[T]: None.type = None

    def unwrap[A](elem: Option[A]): A = elem.get
    def isFailed[A](elem: Option[A]): Boolean = elem.isEmpty
    def error[A](elem: Option[A]): Null = null

  given [L] => Branch[[R] =>> Either[L, R]]:
    type Error = L
    type Failed[T] = Left[L, T]
    type Wrapped[T] = Right[L, T]
    def wrap[T](a: T): Right[L, T] = Right(a)
    def fail[T](e: L): Left[L, T] = Left(e)

    def unwrap[R](elem: Either[L, R]): R = elem.getOrElse(throw NoSuchElementException("unwrap on Left"))
    def isFailed[R](elem: Either[L, R]): Boolean = elem.isLeft
    def error[R](elem: Either[L, R]): L = elem.swap.getOrElse(throw NoSuchElementException("error on Right"))

  given SingletonBranch[Maybe]:
    type Failed[T] = Null
    type Wrapped[T] = T
    def wrap[T](a: T): T = a
    def empty[T]: Null = null

    def unwrap[A](elem: Maybe[A]): A = elem.asInstanceOf[A]
    def isFailed[A](elem: Maybe[A]): Boolean = elem == null
    def error[A](elem: Maybe[A]): Null = null

  given Branch[Try]:
    type Error = Throwable
    type Failed[T] = Failure[T]
    type Wrapped[T] = Success[T]
    def wrap[T](a: T): Success[T] = Success(a)
    def fail[T](e: Throwable): Failure[T] = Failure(e)

    def unwrap[A](elem: Try[A]): A = elem.get
    def isFailed[A](elem: Try[A]): Boolean = elem.isFailure
    def error[A](elem: Try[A]): Throwable = elem.failed.get
