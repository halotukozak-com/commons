package halotukozak.commons
package raise

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.collection.IterableOps
import scala.collection.mutable.ArrayBuffer
import scala.util.boundary
import scala.util.boundary.Label

/** How two errors become one. */
trait Combine[E] extends ((E, E) -> E)

object Combine:
  /** A non-empty list stays non-empty, so it is not covered by the instance for collections. */
  given nonEmptyList: [A] => Combine[::[A]] = (first, second) => ::(first.head, first.tail ::: second)

  /** Concatenation, for `List`, `Vector`, `Set` and the like: a `Set` drops the duplicates. */
  given iterable: [A, CC[X] <: IterableOps[X, CC, CC[X]]] => Combine[CC[A]] = _ concat _

private[raise] final class AccumulatingRaise[E: Combine as combine, A](using Label[Ior[E, A]]) extends Raise[E]:
  private val noted = ArrayBuffer.empty[E]

  def notes: Option[E] = noted.reduceLeftOption(combine)

  def raise(e: E): Nothing = boundary.break(Ior.Left(noted.foldRight(e)(combine)))

  override def recover[B](e: E, value: B): B =
    noted += e
    value

/**
 * Runs `block`, in which `!!` on a container that failed but still holds a value notes the error and goes on with the
 * value. Returns `Right` if nothing was noted, `Both` if errors were noted along the way, and `Left` if the block
 * raised, with the errors noted so far first. A container without a value raises, as in any other scope.
 *
 * The result is an [[Ior]], which has an [[Unlift]] instance, so `toOption`, `toEither` and `!!` work on it.
 *
 * Like every [[Raise]], the scope is not thread-safe: call `!!` on the thread that opened it.
 */
def accumulating[E: Combine, A](block: Raise[E] ?=> A): Ior[E, A] =
  boundary[Ior[E, A]]:
    val scope = AccumulatingRaise[E, A]
    val value = block(using scope)
    scope.notes.fold(Ior.Right(value))(Ior.Both(_, value))
