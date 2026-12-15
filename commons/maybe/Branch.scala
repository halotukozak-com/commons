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
 *   1. `fromError(e).hasError`
 *   2. `fromError(e).error == e`
 *   3. if `x.hasError` then `fromError(x.error) == x`
 *   4. if `x.hasValue` then `x.toEither(_) == Right(x.value)`
 *
 * It does not claim the laws of a functor or a monad.
 */
trait Branch[-F[_]] extends Unlift[F], Lift[F]

/**
 * The reading half of [[Branch]]: what is needed to look inside a container that either holds a value, holds an error,
 * or (as `Ior.Both` does) holds both. `!!`, `bindAll` and the conversions use only this, so a type that cannot be built
 * from a bare value or error (one that also carries a context, say) can still have an instance.
 */
trait Unlift[-F[_]] {

  /**
   * What a failed `F` holds instead of a value: `Null` for `Option` and `Maybe`, `L` for `Either[L, _]`,
   * `Throwable` for `Try`.
   */
  type Error

  /** Whether `elem` holds a value. `Ior.Both` holds one even though it also holds an error. */
  def hasValue[A](elem: F[A]): Boolean

  /** Whether `elem` holds an [[error]]. */
  def hasError[A](elem: F[A]): Boolean

  /**
   * The value. Valid only after [[hasValue]]: it throws a `NoSuchElementException` otherwise, so reach it through `!!`,
   * `toOption`, `toMaybe` or `toEither` unless you have just checked.
   */
  def value[A](elem: F[A]): A

  /** What `elem` holds about its failure. Valid only after [[hasError]]: it throws a `NoSuchElementException` otherwise. */
  def error[A](elem: F[A]): Error

  def toOption[A](elem: F[A]): Option[A] = if hasValue(elem) then Some(value(elem)) else None
  def toMaybe[A](elem: F[A]): Maybe[A] = if hasValue(elem) then value(elem) else null
  def toEither[A, L](elem: F[A])(left: => L): Either[L, A] = if hasError(elem) then Left(left) else Right(value(elem))

}

/** The building half of [[Branch]]: making an `F` from a bare value or a bare error. */
trait Lift[-F[_]] {

  /** What a failed `F` holds instead of a value; the same type as [[Unlift.Error]]. */
  type Error

  /** The failed variant of `F[T]`: what [[fromError]] builds. */
  type Failed[T] <: F[T] @uncheckedVariance

  /** The variant of `F[T]` that holds a value: what [[fromValue]] builds. */
  type Valued[T] <: F[T] @uncheckedVariance

  /**
   * Builds the variant that holds `a`. The result is never failed, unless `F` is [[Maybe]] and `a` is itself
   * `null`.
   */
  def fromValue[T](a: T): Valued[T]

  /** The failed `F[T]` that holds `e`: `fromError(e).error == e`. */
  def fromError[T](e: Error): Failed[T]

}

/**
 * A [[Branch]] whose failed variant says nothing: `Option` and `Maybe`. The failed value is unique, so `fromError`
 * ignores its argument.
 */
trait SingletonBranch[F[_]] extends Branch[F] {
  type Error = Null

  /** The failed `F[T]`. */
  def empty[T]: Failed[T]

  final def fromError[T](e: Null): Failed[T] = empty
}

object Branch:

  extension [F[_]: Unlift as unlift, A](elem: F[A]) {
    def hasValue: Boolean = unlift.hasValue(elem)
    def hasError: Boolean = unlift.hasError(elem)
    def value: A = unlift.value(elem)
    def error: unlift.Error = unlift.error(elem)
    def toOption: Option[A] = unlift.toOption(elem)
    def toMaybe: Maybe[A] = unlift.toMaybe(elem)
    def toEither[L](left: => L): Either[L, A] = unlift.toEither(elem)(left)
  }

  given optionBranch: SingletonBranch[Option]:
    type Failed[T] = None.type
    type Valued[T] = Some[T]
    def fromValue[T](a: T): Some[T] = Some(a)
    def empty[T]: None.type = None

    def value[A](elem: Option[A]): A = elem.get
    def hasValue[A](elem: Option[A]): Boolean = elem.isDefined
    def hasError[A](elem: Option[A]): Boolean = elem.isEmpty
    def error[A](elem: Option[A]): Null = null

  given eitherBranch: [L] => Branch[[R] =>> Either[L, R]]:
    type Error = L
    type Failed[T] = Left[L, T]
    type Valued[T] = Right[L, T]
    def fromValue[T](a: T): Right[L, T] = Right(a)
    def fromError[T](e: L): Left[L, T] = Left(e)

    def value[R](elem: Either[L, R]): R = elem.getOrElse(throw NoSuchElementException("value on Left"))
    def hasValue[R](elem: Either[L, R]): Boolean = elem.isRight
    def hasError[R](elem: Either[L, R]): Boolean = elem.isLeft
    def error[R](elem: Either[L, R]): L = elem.swap.getOrElse(throw NoSuchElementException("error on Right"))

  given maybeBranch: SingletonBranch[Maybe]:
    type Failed[T] = Null
    type Valued[T] = T
    def fromValue[T](a: T): T = a
    def empty[T]: Null = null

    def value[A](elem: Maybe[A]): A = elem.asInstanceOf[A]
    def hasValue[A](elem: Maybe[A]): Boolean = elem != null
    def hasError[A](elem: Maybe[A]): Boolean = elem == null
    def error[A](elem: Maybe[A]): Null = null

  given tryBranch: Branch[Try]:
    type Error = Throwable
    type Failed[T] = Failure[T]
    type Valued[T] = Success[T]
    def fromValue[T](a: T): Success[T] = Success(a)
    def fromError[T](e: Throwable): Failure[T] = Failure(e)

    def value[A](elem: Try[A]): A = elem.get
    def hasValue[A](elem: Try[A]): Boolean = elem.isSuccess
    def hasError[A](elem: Try[A]): Boolean = elem.isFailure
    def error[A](elem: Try[A]): Throwable = elem.failed.get

// The instances live in `object Branch`; the other companions export them so that each trait finds them.
object Unlift:
  export Branch.given

object Lift:
  export Branch.given
