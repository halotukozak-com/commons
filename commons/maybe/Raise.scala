package halotukozak.commons
package raise

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.annotation.publicInBinary
import scala.util.boundary
import scala.util.boundary.Label

/** A capability to short-circuit the enclosing computation with an error of type `E`. */
trait Raise[-E] extends caps.Control:
  def raise(e: E): Nothing

  /**
   * What `!!` does with an error of a container that still holds a `value`: here it raises and drops the value. A
   * scope that accumulates errors notes the error and returns the value instead.
   */
  private[commons] def raiseWithValue[A](e: E, value: A): A = raise(e)

  // What the inline `!!` calls. The annotation can't be on `raiseWithValue`: every override would need it too
  @publicInBinary private[commons] final def unliftWithValue[A](e: E, value: A): A = raiseWithValue(e, value)

/** A [[Raise]] that carries no information: the computation is merely cancelled. Accepts any error, discarding it. */
trait SingletonRaise[-E] extends Raise[E]:
  final def raise(e: E): Nothing = raise()

  def raise(): Nothing

private[raise] final class BoundaryRaise[E, R](wrap: E -> R)(using Label[R]) extends Raise[E]:
  def raise(e: E): Nothing = boundary.break(wrap(e))

private[raise] final class BoundarySingletonRaise[R](result: R)(using Label[R]) extends SingletonRaise[Any]:
  def raise(): Nothing = boundary.break(result)

private[raise] final class MappedRaise[E1, E2](outer: Raise[E2], transform: E1 -> E2) extends Raise[E1]:
  def raise(e: E1): Nothing = outer.raise(transform(e))
  override private[commons] def raiseWithValue[A](e: E1, value: A): A =
    outer.raiseWithValue(transform(e), value)
