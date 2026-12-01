package halotukozak.commons
package raise

import scala.util.boundary
import scala.util.boundary.Label

/** A capability to short-circuit the enclosing computation with an error of type `E`. */
trait Raise[-E] extends (E => Nothing)

/** A [[Raise]] that carries no information: the computation is merely cancelled. Accepts any error, discarding it. */
trait SingletonRaise[-E] extends Raise[E], (() => Nothing):
  override final def apply(e: E): Nothing = apply()

  override def apply(): Nothing

private[raise] final class BoundaryRaise[E, R](wrap: E => R)(using Label[R]) extends Raise[E]:
  override def apply(e: E): Nothing = boundary.break(wrap(e))

private[raise] final class BoundarySingletonRaise[R](result: R)(using Label[R]) extends SingletonRaise[Any]:
  override def apply(): Nothing = boundary.break(result)

private[raise] final class MappedRaise[E1, E2](outer: Raise[E2], transform: E1 => E2) extends Raise[E1]:
  override def apply(e: E1): Nothing = outer(transform(e))
