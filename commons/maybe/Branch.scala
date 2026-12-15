package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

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
trait Branch[-F[_]] extends Unwrap[F], Wrap[F]

/**
 * The reading half of [[Branch]]: what is needed to look inside a container that either holds a value or has failed.
 * `!!`, `bindAll` and the conversions use only this, so a type that cannot be built from a bare value or error (one
 * that also carries a context, say) can still have an instance.
 */
trait Unwrap[-F[_]] {

  /**
   * What a failed `F` holds instead of a value: `Null` for `Option` and `Maybe`, `L` for `Either[L, _]`,
   * `Throwable` for `Try`.
   */
  type Error

  /** The value. Only valid when `elem` has one: see [[hasValue]]. */
  def unwrap[A](elem: F[A]): A

  /** Whether `elem` has failed, that is, whether it holds an [[error]]. */
  def isFailed[A](elem: F[A]): Boolean

  /** What `elem` holds about its failure. Only valid when `elem` has failed. */
  def error[A](elem: F[A]): Error

  /**
   * Whether `elem` holds a value. It does unless it has failed, except for a container that can fail and still carry
   * a value (`Ior.Both`): there both `unwrap` and `error` are valid, and a scope that accumulates errors goes on with
   * the value.
   */
  def hasValue[A](elem: F[A]): Boolean = !isFailed(elem)

  def isWrapped[A](elem: F[A]): Boolean = !isFailed(elem)

  def toOption[A](elem: F[A]): Option[A] = if hasValue(elem) then Some(unwrap(elem)) else None
  def toMaybe[A](elem: F[A]): Maybe[A] = if hasValue(elem) then unwrap(elem) else null
  def toEither[A, L](elem: F[A])(left: => L): Either[L, A] = if isFailed(elem) then Left(left) else Right(unwrap(elem))

}

/** The building half of [[Branch]]: making an `F` from a bare value or a bare error. */
trait Wrap[-F[_]] {

  /** What a failed `F` holds instead of a value; the same type as [[Unwrap.Error]]. */
  type Error

  /** The failed variant of `F[T]`: what [[fail]] builds. */
  type Failed[T] <: F[T] @uncheckedVariance

  /** The wrapped variant of `F[T]`: what [[wrap]] builds. */
  type Wrapped[T] <: F[T] @uncheckedVariance

  /** Wraps `a`. The result is never failed, unless `F` is [[Maybe]] and `a` is itself `null`. */
  def wrap[T](a: T): Wrapped[T]

  /** The failed `F[T]` that holds `e`: `fail(e).error == e`. */
  def fail[T](e: Error): Failed[T]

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

object Unwrap:

  extension [F[_], A](elem: F[A])(using unwrap: Unwrap[F]) {
    def unwrap: A = unwrap.unwrap(elem)
    def isFailed: Boolean = unwrap.isFailed(elem)
    def error: unwrap.Error = unwrap.error(elem)
    def isWrapped: Boolean = unwrap.isWrapped(elem)
    def toOption: Option[A] = unwrap.toOption(elem)
    def toMaybe: Maybe[A] = unwrap.toMaybe(elem)
    def toEither[L](left: => L): Either[L, A] = unwrap.toEither(elem)(left)
  }

  given optionBranch: SingletonBranch[Option]:
    type Failed[T] = None.type
    type Wrapped[T] = Some[T]
    def wrap[T](a: T): Some[T] = Some(a)
    def empty[T]: None.type = None

    def unwrap[A](elem: Option[A]): A = elem.get
    def isFailed[A](elem: Option[A]): Boolean = elem.isEmpty
    def error[A](elem: Option[A]): Null = null

  given eitherBranch: [L] => Branch[[R] =>> Either[L, R]]:
    type Error = L
    type Failed[T] = Left[L, T]
    type Wrapped[T] = Right[L, T]
    def wrap[T](a: T): Right[L, T] = Right(a)
    def fail[T](e: L): Left[L, T] = Left(e)

    def unwrap[R](elem: Either[L, R]): R = elem.getOrElse(throw NoSuchElementException("unwrap on Left"))
    def isFailed[R](elem: Either[L, R]): Boolean = elem.isLeft
    def error[R](elem: Either[L, R]): L = elem.swap.getOrElse(throw NoSuchElementException("error on Right"))

  given maybeBranch: SingletonBranch[Maybe]:
    type Failed[T] = Null
    type Wrapped[T] = T
    def wrap[T](a: T): T = a
    def empty[T]: Null = null

    def unwrap[A](elem: Maybe[A]): A = elem.asInstanceOf[A]
    def isFailed[A](elem: Maybe[A]): Boolean = elem == null
    def error[A](elem: Maybe[A]): Null = null

  given tryBranch: Branch[Try]:
    type Error = Throwable
    type Failed[T] = Failure[T]
    type Wrapped[T] = Success[T]
    def wrap[T](a: T): Success[T] = Success(a)
    def fail[T](e: Throwable): Failure[T] = Failure(e)

    def unwrap[A](elem: Try[A]): A = elem.get
    def isFailed[A](elem: Try[A]): Boolean = elem.isFailure
    def error[A](elem: Try[A]): Throwable = elem.failed.get

object Branch:
  export Unwrap.{*, given}
