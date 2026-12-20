//> using target.platform jvm, native
package halotukozak.commons.atomic

import java.util.concurrent.atomic.AtomicLongArray as JLongArray
import scala.reflect.Typeable

opaque type AtomicLongArray <: AtomicArray[Long] = JLongArray & AtomicArray[Long]

object AtomicLongArray {
  def apply(length: Int): AtomicLongArray = new JLongArray(length).asInstanceOf[AtomicLongArray]
  def apply(values: Array[Long]): AtomicLongArray = new JLongArray(values).asInstanceOf[AtomicLongArray]

  given Typeable[AtomicLongArray] = summon[Typeable[JLongArray]].asInstanceOf[Typeable[AtomicLongArray]]

  extension (self: AtomicLongArray) {
    def length: Int = self.length
    def get(index: Int): Long = self.get(index)
    def set(index: Int, value: Long): Unit = self.set(index, value)
    def getAndSet(index: Int, value: Long): Long = self.getAndSet(index, value)
    def compareAndSet(index: Int, expect: Long, update: Long): Boolean = self.compareAndSet(index, expect, update)
    def incrementAndGet(index: Int): Long = self.incrementAndGet(index)
    def decrementAndGet(index: Int): Long = self.decrementAndGet(index)
    def getAndIncrement(index: Int): Long = self.getAndIncrement(index)
    def getAndDecrement(index: Int): Long = self.getAndDecrement(index)
    def add(index: Int, delta: Long): Unit = self.getAndAdd(index, delta): Unit
  }
}
