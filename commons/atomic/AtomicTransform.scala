package halotukozak.commons.atomic

import scala.language.experimental.{captureChecking, separationChecking}

// Not part of `object Atomic` on purpose: inside the file that defines the opaque `Atomic`, the inliner sees through it,
// and a call on an `AtomicRef` (an opaque subtype from another file) then fails with `Required: $proxy1.Atomic[...]`.
transparent private[atomic] trait AtomicTransform {
  extension [A](self: Atomic[A]) {
    inline def transform(inline f: A => A): Unit =
      transformAndExtract(current => ((), f(current)))

    /** Applies `f` and returns the value from before. */
    inline def getAndTransform(inline f: A => A): A = transformAndExtract(current => (current, f(current)))

    /** Applies `f` and returns the new value. */
    inline def transformAndGet(inline f: A => A): A = transformAndExtract: current =>
      val next = f(current)
      (next, next)

    /** Atomically computes a result and a new value from the current one, stores the value and returns the result. */
    // `current` is an `Any`, read and compared through `erased`, on purpose: typed as `A = Double` the value would be
    // unboxed here and boxed anew by the compare-and-set, and a reference compare never matches a fresh box.
    inline def transformAndExtract[B](inline f: A => (B, A)): B = {
      val erased = self.asInstanceOf[Atomic[Any]]
      var result: B = null.asInstanceOf[B]
      while {
        val current = Atomic.get(erased)
        val next = f(current.asInstanceOf[A])
        result = next._1
        !Atomic.compareAndSet(erased)(current, next._2)
      } do ()
      result
    }
  }
}
