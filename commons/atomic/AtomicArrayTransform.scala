package halotukozak.commons.atomic

import scala.language.experimental.{captureChecking, separationChecking}

// Not part of `object AtomicArray` for the same reason as `AtomicTransform`: the inliner sees through the opaque type
// inside the file that defines it, which breaks calls on the opaque subtypes from other files.
transparent private[atomic] trait AtomicArrayTransform {
  extension [A](self: AtomicArray[A]) {
    inline def transform(index: Int)(inline f: A => A): Unit =
      transformAndExtract(index)(current => ((), f(current)))

    /** Applies `f` to the element and returns the element from before. */
    inline def getAndTransform(index: Int)(inline f: A => A): A =
      transformAndExtract(index)(current => (current, f(current)))

    /** Applies `f` to the element and returns the new element. */
    inline def transformAndGet(index: Int)(inline f: A => A): A = transformAndExtract(index) { current =>
      val next = f(current)
      (next, next)
    }

    /** Atomically computes a result and a new element from the current one, stores it and returns the result. */
    // Not inline, for the reason given on `AtomicTransform.transformAndExtract`.
    def transformAndExtract[B](index: Int)(f: A => (B, A)): B = {
      var result: B = null.asInstanceOf[B]
      while {
        val current = AtomicArray.get(self)(index)
        val next = f(current)
        result = next._1
        !AtomicArray.compareAndSet(self)(index, current, next._2)
      } do ()
      result
    }
  }
}
