//> using target.platform jvm, native
package halotukozak.commons.atomic

import java.util.concurrent.atomic.AtomicIntegerArray as JIntArray
import scala.reflect.Typeable

opaque type AtomicIntArray <: AtomicArray[Int] = JIntArray & AtomicArray[Int]

object AtomicIntArray {
  def apply(length: Int): AtomicIntArray = new JIntArray(length).asInstanceOf[AtomicIntArray]
  def apply(values: Array[Int]): AtomicIntArray = new JIntArray(values).asInstanceOf[AtomicIntArray]

  given Typeable[AtomicIntArray] = summon[Typeable[JIntArray]].asInstanceOf[Typeable[AtomicIntArray]]

  extension (self: AtomicIntArray) {
    def length: Int = self.length
    def get(index: Int): Int = self.get(index)
    def set(index: Int, value: Int): Unit = self.set(index, value)
    def getAndSet(index: Int, value: Int): Int = self.getAndSet(index, value)
    def compareAndSet(index: Int, expect: Int, update: Int): Boolean = self.compareAndSet(index, expect, update)
    def incrementAndGet(index: Int): Int = self.incrementAndGet(index)
    def decrementAndGet(index: Int): Int = self.decrementAndGet(index)
    def getAndIncrement(index: Int): Int = self.getAndIncrement(index)
    def getAndDecrement(index: Int): Int = self.getAndDecrement(index)
    def add(index: Int, delta: Int): Unit = self.getAndAdd(index, delta): Unit
  }
}
