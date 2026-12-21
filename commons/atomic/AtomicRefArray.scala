package halotukozak.commons.atomic

import scala.language.experimental.{captureChecking, separationChecking}

import scala.reflect.{TypeTest, Typeable}
import scala.runtime.ScalaRunTime

opaque type AtomicRefArray[A] <: AtomicArray[A] = JRefArray[A] & AtomicArray[A]

object AtomicRefArray {
  // `values` may be a primitive array (`Array[Boolean]` is a `boolean[]`), which cannot be cast to the `Object[]` the
  // constructor takes, so `toObjectArray` boxes it first.
  def apply[A](values: Array[A]): AtomicRefArray[A] =
    new JRefArray[A](ScalaRunTime.toObjectArray(values).asInstanceOf[Array[(Object & A) | Null]])
      .asInstanceOf[AtomicRefArray[A]]

  given [T] => TypeTest[AtomicArray[T], AtomicRefArray[T]] =
    summon[Typeable[JRefArray[?]]].asInstanceOf[TypeTest[AtomicArray[T], AtomicRefArray[T]]]

  extension [A](self: AtomicRefArray[A]) {
    def length: Int = self.length
    def get(index: Int): A = self.get(index)
    def set(index: Int, value: A): Unit = self.set(index, value)
    def getAndSet(index: Int, value: A): A = self.getAndSet(index, value)
    def compareAndSet(index: Int, expect: A, update: A): Boolean = self.compareAndSet(index, expect, update)
  }
}
