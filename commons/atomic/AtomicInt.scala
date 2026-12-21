package halotukozak.commons.atomic

import scala.language.experimental.{captureChecking, separationChecking}

import java.util.concurrent.atomic.AtomicInteger as JInt
import scala.reflect.Typeable

opaque type AtomicInt <: Atomic[Int] = JInt & Atomic[Int]

object AtomicInt {
  def apply(value: Int): AtomicInt = new JInt(value).asInstanceOf[AtomicInt]
  def unapply(atom: AtomicInt): Option[Int] = Some(atom.asInstanceOf[JInt].get)

  given Typeable[AtomicInt] = summon[Typeable[JInt]].asInstanceOf[Typeable[AtomicInt]]

  extension (self: AtomicInt) {
    def get: Int = self.get
    def set(value: Int): Unit = self.set(value)
    def getAndSet(value: Int): Int = self.getAndSet(value)
    def compareAndSet(expect: Int, update: Int): Boolean = self.compareAndSet(expect, update)
    def value: Int = self.get
    def value_=(newValue: Int): Unit = self.set(newValue)
    def incrementAndGet(): Int = self.incrementAndGet()
    def decrementAndGet(): Int = self.decrementAndGet()
    def getAndIncrement(): Int = self.getAndIncrement()
    def getAndDecrement(): Int = self.getAndDecrement()
    def +=(delta: Int): Unit = self.getAndAdd(delta): Unit
    def -=(delta: Int): Unit = self.getAndAdd(-delta): Unit
  }
}
