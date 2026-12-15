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

object Ior:
  given ior: [E] => Unwrap[[A] =>> Ior[E, A]]:
    type Error = E
    def isFailed[A](elem: Ior[E, A]): Boolean = !elem.isInstanceOf[Ior.Right[?, ?]]
    def unwrap[A](elem: Ior[E, A]): A = elem match
      case Ior.Right(value) => value
      case Ior.Both(_, value) => value
      case _ => throw NoSuchElementException("unwrap on Left")
    def error[A](elem: Ior[E, A]): E = elem match
      case Ior.Left(error) => error
      case Ior.Both(error, _) => error
      case _ => throw NoSuchElementException("error on Right")
    override def hasValue[A](elem: Ior[E, A]): Boolean = !elem.isInstanceOf[Ior.Left[?, ?]]
