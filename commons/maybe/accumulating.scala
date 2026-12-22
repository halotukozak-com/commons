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
  /** For a scope that only remembers that something failed, e.g. when each error is handled where it happens. */
  given unit: Combine[Unit] = (_, _) => ()

  /** A non-empty list stays non-empty, so it is not covered by the instance for collections. */
  given nonEmptyList: [A] => Combine[::[A]] = (first, second) => ::(first.head, first.tail ::: second)

  /** Concatenation, for `List`, `Vector`, `Set` and the like: a `Set` drops the duplicates. */
  given iterable: [A, CC[X] <: IterableOps[X, CC, CC[X]]] => Combine[CC[A]] = _ concat _

/**
 * The scope of [[accumulating]]: a [[Raise]] that also knows the errors it has recovered from so far, so that a block
 * can stop before a step that only makes sense when everything before it went well.
 */
trait Accumulating[E] extends Raise[E]:
  /** Whether an error has been recovered from since the scope opened. */
  def hasErrors: Boolean

  /** Stops the block with the errors recovered from so far, if there are any. Raises nothing new. */
  def abortOnErrors(): Unit

  /**
   * What `!!` does with a failed container that still holds a value: the scope of [[accumulating]] records `e` and gives
   * `value`. Public, unlike on [[Raise]], so that a scope wrapping that one, e.g. to report each error at once, can
   * override it and pass the call on. Without an override it raises, as in any [[Raise]].
   */
  override def raiseWithValue[A](e: E, value: A): A = super.raiseWithValue(e, value)

private[raise] final class AccumulatingRaise[E: Combine as combine, A](using Label[Ior[E, A]]) extends Accumulating[E]:
  private val noted = ArrayBuffer.empty[E]

  def notes: Option[E] = noted.reduceLeftOption(combine)

  def hasErrors: Boolean = noted.nonEmpty

  def abortOnErrors(): Unit = notes.foreach(errors => boundary.break(Ior.Left(errors)))

  def raise(e: E): Nothing = boundary.break(Ior.Left(noted.foldRight(e)(combine)))

  override def raiseWithValue[B](e: E, value: B): B =
    noted += e
    value

/**
 * Runs `block`, in which `!!` on a container that failed but still holds a value notes the error and goes on with the
 * value. Returns `Right` if nothing was noted, `Both` if errors were noted along the way, and `Left` if the block
 * raised, with the errors noted so far first. A container without a value raises, as in any other scope.
 *
 * The block can also stop early: `abortOnErrors()` ends it with `Left` if any error has been noted, and `hasErrors`
 * says whether one has.
 *
 * The result is an [[Ior]], which has an [[Unlift]] instance, so `toOption`, `toEither` and `!!` work on it.
 *
 * Like every [[Raise]], the scope is not thread-safe: call `!!` on the thread that opened it.
 */
def accumulating[E: Combine, A](block: Accumulating[E] ?=> A): Ior[E, A] =
  boundary[Ior[E, A]]:
    val scope = AccumulatingRaise[E, A]
    val value = block(using scope)
    scope.notes.fold(Ior.Right(value))(Ior.Both(_, value))
