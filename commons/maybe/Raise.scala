package halotukozak.commons
package raise

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.util.boundary
import scala.util.boundary.Label

/** A capability to short-circuit the enclosing computation with an error of type `E`. */
trait Raise[-E] extends caps.Control:
  def raise(e: E): Nothing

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
