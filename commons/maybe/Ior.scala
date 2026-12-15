package halotukozak.commons
package raise

import language.experimental.captureChecking
import language.experimental.separationChecking

import java.util.NoSuchElementException

/** Errors, a value, or both: `Both` is a value that was produced in spite of the errors met on the way. */
enum Ior[+E, +A]:
  case Left(error: E)
  case Right(value: A)
  case Both(error: E, value: A)

/** A [[Unwrap]] that can also say which value a failed container recovered, if any. */
trait Partial[-F[_]] extends Unwrap[F]:
  /**
   * The value `elem` holds in spite of having failed, or `null` if it has none; only meaningful when `elem` has failed.
   * As for [[Unwrap.toMaybe]], a value that is itself `null` cannot be told from none.
   */
  def recovered[A](elem: F[A]): Maybe[A]

object Ior:
  given ior: [E] => Partial[[A] =>> Ior[E, A]]:
    type Error = E
    def isFailed[A](elem: Ior[E, A]): Boolean = !elem.isInstanceOf[Ior.Right[?, ?]]
    def unwrap[A](elem: Ior[E, A]): A = elem match
      case Ior.Right(value) => value
      case _ => throw NoSuchElementException("unwrap on a failed Ior")
    def error[A](elem: Ior[E, A]): E = elem match
      case Ior.Left(error) => error
      case Ior.Both(error, _) => error
      case _ => throw NoSuchElementException("error on Right")
    def recovered[A](elem: Ior[E, A]): Maybe[A] = elem match
      case Ior.Both(_, value) => value
      case _ => null
