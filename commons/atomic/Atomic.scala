package halotukozak.commons.atomic

import scala.language.experimental.{captureChecking, separationChecking}

/**
 * A thread-safe mutable variable. `Atomic(value)` picks the implementation from the static type of `value`: [[AtomicInt]],
 * [[AtomicLong]], [[AtomicBoolean]], or [[AtomicRef]] for everything else. All of them are the Java atomics at runtime.
 *
 * `compareAndSet`, and so every `transform`, compares `Int`, `Long` and `Boolean` by value only in the specialized
 * implementations. [[AtomicRef]] compares by reference, so pass it the instance that `get` returned.
 *
 * The function given to a `transform` method may run more than once under contention, so it should be free of side
 * effects.
 */
opaque type Atomic[A] = AnyRef

object Atomic extends AtomicTransform {

  transparent inline def apply[T](value: T): Atomic[T] = inline compiletime.erasedValue[T] match
    case _: Int => AtomicInt(value.asInstanceOf[Int])
    case _: Long => AtomicLong(value.asInstanceOf[Long])
    case _: Boolean => AtomicBoolean(value.asInstanceOf[Boolean])
    case _ => AtomicRef(value)

  extension [A](self: Atomic[A]) {
    def get: A = self match
      case self: AtomicInt => AtomicInt.get(self).asInstanceOf[A]
      case self: AtomicLong => AtomicLong.get(self).asInstanceOf[A]
      case self: AtomicBoolean => AtomicBoolean.get(self).asInstanceOf[A]
      case self: AtomicRef[A] => AtomicRef.get(self)

    def set(value: A): Unit = self match
      case self: AtomicInt => AtomicInt.set(self)(value.asInstanceOf[Int])
      case self: AtomicLong => AtomicLong.set(self)(value.asInstanceOf[Long])
      case self: AtomicBoolean => AtomicBoolean.set(self)(value.asInstanceOf[Boolean])
      case self: AtomicRef[A] => AtomicRef.set(self)(value)

    def getAndSet(value: A): A = self match
      case self: AtomicInt => AtomicInt.getAndSet(self)(value.asInstanceOf[Int]).asInstanceOf[A]
      case self: AtomicLong => AtomicLong.getAndSet(self)(value.asInstanceOf[Long]).asInstanceOf[A]
      case self: AtomicBoolean => AtomicBoolean.getAndSet(self)(value.asInstanceOf[Boolean]).asInstanceOf[A]
      case self: AtomicRef[A] => AtomicRef.getAndSet(self)(value)

    /** Stores `update` if the current value is `expect`, and says whether it did. */
    def compareAndSet(expect: A, update: A): Boolean = self match
      case self: AtomicInt => AtomicInt.compareAndSet(self)(expect.asInstanceOf[Int], update.asInstanceOf[Int])
      case self: AtomicLong => AtomicLong.compareAndSet(self)(expect.asInstanceOf[Long], update.asInstanceOf[Long])
      case self: AtomicBoolean =>
        AtomicBoolean.compareAndSet(self)(expect.asInstanceOf[Boolean], update.asInstanceOf[Boolean])
      case self: AtomicRef[A] => AtomicRef.compareAndSet(self)(expect, update)

    def value: A = get

    def value_=(newValue: A): Unit = set(newValue)
  }

}
