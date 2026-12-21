package halotukozak.commons.atomic

import scala.language.experimental.{captureChecking, separationChecking}

import scala.reflect.Typeable

import java.util.concurrent.atomic.AtomicLong as JLong

opaque type AtomicLong <: Atomic[Long] = JLong & Atomic[Long]

object AtomicLong {
  def apply(value: Long): AtomicLong = new JLong(value).asInstanceOf[AtomicLong]

  def unapply(atom: AtomicLong): Option[Long] = Some(atom.asInstanceOf[JLong].get)

  given Typeable[AtomicLong] = summon[Typeable[JLong]].asInstanceOf[Typeable[AtomicLong]]

  extension (self: AtomicLong) {
    def get: Long = self.get
    def set(value: Long): Unit = self.set(value)
    def getAndSet(value: Long): Long = self.getAndSet(value)
    def compareAndSet(expect: Long, update: Long): Boolean = self.compareAndSet(expect, update)
    def value: Long = self.get
    def value_=(newValue: Long): Unit = self.set(newValue)
    def incrementAndGet(): Long = self.incrementAndGet()
    def decrementAndGet(): Long = self.decrementAndGet()
    def getAndIncrement(): Long = self.getAndIncrement()
    def getAndDecrement(): Long = self.getAndDecrement()
    def +=(delta: Long): Unit = self.getAndAdd(delta): Unit
    def -=(delta: Long): Unit = self.getAndAdd(-delta): Unit
  }
}
