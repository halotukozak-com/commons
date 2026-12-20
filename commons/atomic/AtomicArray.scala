//> using target.platform jvm, native
package halotukozak.commons.atomic

// Capture checking is off in this file: the factories hand an `Array` to the companions of the specialized types, which
// are not capture-checked either, and the checker rejects that (`values.rd` cannot flow into capture set `{}`).

/**
 * A fixed-size array whose elements are updated atomically. `AtomicArray(array)` picks the implementation from the
 * static type of `array`: [[AtomicIntArray]], [[AtomicLongArray]], or [[AtomicRefArray]] for everything else. All of
 * them are the Java atomic arrays at runtime, and copy the array they are given.
 *
 * There is deliberately no `apply(index)` or `update(index, value)`: `array(i) += 1` would be rewritten by the compiler
 * to a read followed by a write, which is not atomic. Use `get`, `set`, and the `transform` methods.
 */
opaque type AtomicArray[A] = AnyRef

object AtomicArray extends AtomicArrayTransform {
  transparent inline def apply[A](values: Array[A]): AtomicArray[A] = inline compiletime.erasedValue[A] match
    case _: Int => AtomicIntArray(values.asInstanceOf[Array[Int]])
    case _: Long => AtomicLongArray(values.asInstanceOf[Array[Long]])
    case _ => AtomicRefArray(values)

  extension [A](self: AtomicArray[A]) {
    def length: Int = self match
      case self: AtomicIntArray => AtomicIntArray.length(self)
      case self: AtomicLongArray => AtomicLongArray.length(self)
      case self: AtomicRefArray[A] => AtomicRefArray.length(self)

    def get(index: Int): A = self match
      case self: AtomicIntArray => AtomicIntArray.get(self)(index).asInstanceOf[A]
      case self: AtomicLongArray => AtomicLongArray.get(self)(index).asInstanceOf[A]
      case self: AtomicRefArray[A] => AtomicRefArray.get(self)(index)

    def set(index: Int, value: A): Unit = self match
      case self: AtomicIntArray => AtomicIntArray.set(self)(index, value.asInstanceOf[Int])
      case self: AtomicLongArray => AtomicLongArray.set(self)(index, value.asInstanceOf[Long])
      case self: AtomicRefArray[A] => AtomicRefArray.set(self)(index, value)

    def getAndSet(index: Int, value: A): A = self match
      case self: AtomicIntArray => AtomicIntArray.getAndSet(self)(index, value.asInstanceOf[Int]).asInstanceOf[A]
      case self: AtomicLongArray => AtomicLongArray.getAndSet(self)(index, value.asInstanceOf[Long]).asInstanceOf[A]
      case self: AtomicRefArray[A] => AtomicRefArray.getAndSet(self)(index, value)

    /** Stores `update` at `index` if the current element is `expect`, and says whether it did. */
    def compareAndSet(index: Int, expect: A, update: A): Boolean = self match
      case self: AtomicIntArray =>
        AtomicIntArray.compareAndSet(self)(index, expect.asInstanceOf[Int], update.asInstanceOf[Int])
      case self: AtomicLongArray =>
        AtomicLongArray.compareAndSet(self)(index, expect.asInstanceOf[Long], update.asInstanceOf[Long])
      case self: AtomicRefArray[A] => AtomicRefArray.compareAndSet(self)(index, expect, update)
  }
}
