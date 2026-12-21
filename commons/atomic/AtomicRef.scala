package halotukozak.commons.atomic

import scala.language.experimental.{captureChecking, separationChecking}

import java.util.concurrent.atomic.AtomicReference as JRef
import scala.reflect.{TypeTest, Typeable}

opaque type AtomicRef[A] <: Atomic[A] = JRef[A] & Atomic[A]

object AtomicRef {
  def apply[T](value: T): AtomicRef[T] = new JRef(value).asInstanceOf[AtomicRef[T]]

  def unapply[T](atom: AtomicRef[T]): Option[T] = Some(atom.asInstanceOf[JRef[T]].get)

  given [T] => TypeTest[Atomic[T], AtomicRef[T]] =
    summon[Typeable[JRef[?]]].asInstanceOf[TypeTest[Atomic[T], AtomicRef[T]]]

  extension [A](self: AtomicRef[A]) {
    def get: A = self.get
    def set(value: A): Unit = self.set(value)
    def getAndSet(value: A): A = self.getAndSet(value)
    def compareAndSet(expect: A, update: A): Boolean = self.compareAndSet(expect, update)
    def value: A = self.get
    def value_=(newValue: A): Unit = self.set(newValue)
  }
}
