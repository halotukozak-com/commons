package halotukozak.commons

import java.util.NoSuchElementException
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
trait Branch[F[_]] {

  /**
   * What a failed `F` holds instead of a value: `Null` for `Option` and `Maybe`, `L` for `Either[L, _]`,
   * `Throwable` for `Try`.
   */
  type Error

  /** The failed variant of `F[T]`: what [[fail]] builds. */
  type Failed[T] <: F[T]

  /** The wrapped variant of `F[T]`: what [[wrap]] builds. */
  type Wrapped[T] <: F[T]

  /** Wraps `a`. The result is never failed, unless `F` is [[Maybe]] and `a` is itself `null`. */
  def wrap[T](a: T): Wrapped[T]

  /** The failed `F[T]` that holds `e`: `fail(e).error == e`. */
  def fail[T](e: Error): Failed[T]

  extension [A](elem: F[A]) {

    /** The value. Only valid when `elem` is not failed. */
    def unwrap: A
    def isFailed: Boolean

    /** What `elem` holds instead of a value. Only valid when `elem` has failed. */
    def error: Error

    final def isWrapped: Boolean = !elem.isFailed

    final def toOption: Option[A] = if elem.isFailed then None else Some(elem.unwrap)
    final def toMaybe: Maybe[A] = if elem.isFailed then null else elem.unwrap
    final def toEither[L](left: => L): Either[L, A] = if elem.isFailed then Left(left) else Right(elem.unwrap)
  }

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

  /** A `Branch[F]` with its `Error` as a type parameter, so that it can be inferred. */
  type Aux[F[_], E] = Branch[F] { type Error = E }

  /** Covariant in `X`, so that, with the contravariance of [[Of]], the search fixes `X` instead of widening it. */
  private[commons] sealed trait Exactly[+X]

  /**
   * An `X` seen as a branch: whether it has failed, the value `V` it holds, and the error `E` it holds instead. What
   * `!!` and `bindAll` search for.
   *
   * It is asked about the element type rather than about a container `F`, so that it is answered by implicit search,
   * which tries the next candidate when one does not fit. Overload resolution does not, and would claim `String` (as
   * `Comparable[String]`) or `Some[Int]` (as `Some`) for a container extension and then fail.
   *
   * Anything with a [[Branch]] instance comes first. Then any type that includes `Null` is read as a [[Maybe]].
   */
  sealed trait Of[-X, +V, +E] {
    def isFailed(x: X): Boolean
    def unwrap(x: X): V
    def error(x: X): E
  }

  /** The one instance for every [[Maybe]]: it does not depend on the types, so inlining shares it instead of allocating. */
  private[commons] object MaybeOf extends Of[Any | Null, Any, Null], Exactly[Any | Null] {
    def isFailed(x: Any | Null): Boolean = x == null
    def unwrap(x: Any | Null): Any = x
    def error(x: Any | Null): Null = null
  }

  private[commons] def maybeOf[X, A]: Of[X, A, Null] & Exactly[X] = MaybeOf.asInstanceOf[Of[X, A, Null] & Exactly[X]]

  private[commons] trait LowPriorityOf {

    /**
     * Fails to compile for an `X` that does not include `Null`. It is checked in the body, where `X` is the requested
     * type: in the signature it could be widened to include `Null`, and `5.!!` would silently succeed.
     */
    inline given maybeOfGiven: [X, A] => (X <:< Maybe[A]) => Of[X, A, Null] & Exactly[X] =
      scala.compiletime.summonFrom {
        case _: (Null <:< X) => maybeOf[X, A]
        case _ =>
          scala.compiletime.error("No Branch.Of for this type: it has no Branch instance and does not include Null")
      }
  }

  object Of extends LowPriorityOf {
    given branchOf: [F[_], A, E] => (b: Aux[F, E]) => Of[F[A], A, E]:
      def isFailed(x: F[A]): Boolean = b.isFailed(x)
      def unwrap(x: F[A]): A = b.unwrap(x)
      def error(x: F[A]): E = b.error(x)
  }

  given SingletonBranch[Option]:
    type Failed[T] = None.type
    type Wrapped[T] = Some[T]
    def wrap[T](a: T): Some[T] = Some(a)
    def empty[T]: None.type = None

    extension [A](elem: Option[A]) {
      def unwrap: A = elem.get
      def isFailed: Boolean = elem.isEmpty
      def error: Null = null
    }

  given [L] => Branch[[R] =>> Either[L, R]]:
    type Error = L
    type Failed[T] = Left[L, T]
    type Wrapped[T] = Right[L, T]
    def wrap[T](a: T): Right[L, T] = Right(a)
    def fail[T](e: L): Left[L, T] = Left(e)

    extension [R](elem: Either[L, R]) {
      def unwrap: R = elem.getOrElse(throw NoSuchElementException("unwrap on Left"))
      def isFailed: Boolean = elem.isLeft
      def error: L = elem.swap.getOrElse(throw NoSuchElementException("error on Right"))
    }

  given SingletonBranch[Maybe]:
    type Failed[T] = Null
    type Wrapped[T] = T
    def wrap[T](a: T): T = a
    def empty[T]: Null = null

    extension [A](elem: Maybe[A]) {
      def unwrap: A = elem.asInstanceOf[A]
      def isFailed: Boolean = elem == null
      def error: Null = null
    }

  given Branch[Try]:
    type Error = Throwable
    type Failed[T] = Failure[T]
    type Wrapped[T] = Success[T]
    def wrap[T](a: T): Success[T] = Success(a)
    def fail[T](e: Throwable): Failure[T] = Failure(e)

    extension [A](elem: Try[A]) {
      def unwrap: A = elem.get
      def isFailed: Boolean = elem.isFailure
      def error: Throwable = elem.failed.get
    }
