//> using target.platform jvm, native
package halotukozak.commons.atomic

import java.util.concurrent.atomic.AtomicReferenceArray as JRefArray
import scala.reflect.Typeable

opaque type AtomicRefArray[A] <: AtomicArray[A] = JRefArray[A] & AtomicArray[A]

object AtomicRefArray {
  // Copies element by element: `values` may be a primitive array (`Array[Boolean]` is a `boolean[]`), which cannot be
  // cast to the `Object[]` the Java constructor takes.
  def apply[A](values: Array[A]): AtomicRefArray[A] = {
    val array = new JRefArray[A](values.length)
    var index = 0
    while index < values.length do
      array.set(index, values(index))
      index += 1
    array.asInstanceOf[AtomicRefArray[A]]
  }

  given [T] => Typeable[AtomicRefArray[T]] = summon[Typeable[JRefArray[?]]].asInstanceOf[Typeable[AtomicRefArray[T]]]

  extension [A](self: AtomicRefArray[A]) {
    def length: Int = self.length
    def get(index: Int): A = self.get(index)
    def set(index: Int, value: A): Unit = self.set(index, value)
    def getAndSet(index: Int, value: A): A = self.getAndSet(index, value)
    def compareAndSet(index: Int, expect: A, update: A): Boolean = self.compareAndSet(index, expect, update)
  }
}
