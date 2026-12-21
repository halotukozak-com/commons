package halotukozak.commons.atomic

import scala.language.experimental.{captureChecking, separationChecking}

import scala.reflect.Typeable

import java.util.concurrent.atomic.AtomicBoolean as JBoolean

opaque type AtomicBoolean <: Atomic[Boolean] = JBoolean & Atomic[Boolean]

object AtomicBoolean {
  def apply(value: Boolean): AtomicBoolean = new JBoolean(value).asInstanceOf[AtomicBoolean]

  def unapply(atom: AtomicBoolean): Option[Boolean] = Some(atom.asInstanceOf[JBoolean].get)

  given Typeable[AtomicBoolean] = summon[Typeable[JBoolean]].asInstanceOf[Typeable[AtomicBoolean]]
  extension (self: AtomicBoolean) {
    def get: Boolean = self.get
    def set(value: Boolean): Unit = self.set(value)
    def getAndSet(value: Boolean): Boolean = self.getAndSet(value)
    def compareAndSet(expect: Boolean, update: Boolean): Boolean = self.compareAndSet(expect, update)
    def value: Boolean = self.get
    def value_=(newValue: Boolean): Unit = self.set(newValue)
  }
}
