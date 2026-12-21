//> using target.platform js
package halotukozak.commons.atomic

import scala.language.experimental.{captureChecking, separationChecking}
import scala.caps.unsafe.untrackedCaptures

// Scala.js has no java.util.concurrent.atomic arrays. A JavaScript program runs on one thread, so plain arrays are
// atomic as they stand; these classes only reproduce the methods the opaque types call.
//
// `cells` is `@untrackedCaptures` and the classes are `Pure`: each class owns its array and never hands it out, so the
// array is not a capability the checker has to follow, and the opaque types over these classes stay free of `^`.

private[atomic] final class JIntArray(size: Int) extends caps.Pure {
  @untrackedCaptures
  private val cells: Array[Int]^ = new Array[Int](size)

  def this(values: Array[Int]^{}) = {
    this(values.length)
    values.copyToArray(cells): Unit
  }

  def length: Int = cells.length
  def get(index: Int): Int = cells(checked(index))
  def set(index: Int, value: Int): Unit = cells(checked(index)) = value
  def getAndSet(index: Int, value: Int): Int = getAndAdd(index, value - get(index))
  def compareAndSet(index: Int, expect: Int, update: Int): Boolean =
    if get(index) == expect then {
      cells(index) = update
      true
    } else false
  def getAndAdd(index: Int, delta: Int): Int = {
    val old = get(index)
    cells(index) = (old + delta).toInt
    old
  }
  def incrementAndGet(index: Int): Int = getAndAdd(index, 1) + 1
  def decrementAndGet(index: Int): Int = getAndAdd(index, -1) - 1
  def getAndIncrement(index: Int): Int = getAndAdd(index, 1)
  def getAndDecrement(index: Int): Int = getAndAdd(index, -1)

  private def checked(index: Int): Int =
    if index < 0 || index >= cells.length then
      throw new IndexOutOfBoundsException(s"index $index, length ${cells.length}")
    else index
}

private[atomic] final class JLongArray(size: Int) extends caps.Pure {
  @untrackedCaptures
  private val cells: Array[Long]^ = new Array[Long](size)

  def this(values: Array[Long]^{}) = {
    this(values.length)
    values.copyToArray(cells): Unit
  }

  def length: Int = cells.length
  def get(index: Int): Long = cells(checked(index))
  def set(index: Int, value: Long): Unit = cells(checked(index)) = value
  def getAndSet(index: Int, value: Long): Long = getAndAdd(index, value - get(index))
  def compareAndSet(index: Int, expect: Long, update: Long): Boolean =
    if get(index) == expect then {
      cells(index) = update
      true
    } else false
  def getAndAdd(index: Int, delta: Long): Long = {
    val old = get(index)
    cells(index) = (old + delta).toLong
    old
  }
  def incrementAndGet(index: Int): Long = getAndAdd(index, 1) + 1
  def decrementAndGet(index: Int): Long = getAndAdd(index, -1) - 1
  def getAndIncrement(index: Int): Long = getAndAdd(index, 1)
  def getAndDecrement(index: Int): Long = getAndAdd(index, -1)

  private def checked(index: Int): Int =
    if index < 0 || index >= cells.length then
      throw new IndexOutOfBoundsException(s"index $index, length ${cells.length}")
    else index
}

private[atomic] final class JRefArray[E](size: Int) extends caps.Pure {
  @untrackedCaptures
  private val cells: Array[AnyRef | Null]^ = new Array[AnyRef | Null](size)

  def this(values: Array[(Object & E) | Null]^{}) = {
    this(values.length)
    values.copyToArray(cells): Unit
  }

  def length: Int = cells.length
  def get(index: Int): E = cells(checked(index)).asInstanceOf[E]
  def set(index: Int, value: E): Unit = cells(checked(index)) = value.asInstanceOf[AnyRef]
  def getAndSet(index: Int, value: E): E = {
    val old = get(index)
    set(index, value)
    old
  }
  def compareAndSet(index: Int, expect: E, update: E): Boolean =
    if cells(checked(index)) eq expect.asInstanceOf[AnyRef | Null] then {
      cells(index) = update.asInstanceOf[AnyRef]
      true
    } else false

  private def checked(index: Int): Int =
    if index < 0 || index >= cells.length then
      throw new IndexOutOfBoundsException(s"index $index, length ${cells.length}")
    else index
}
