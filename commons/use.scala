package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking
import scala.util.Using
import scala.util.Using.Releasable

// `R <: AnyRef` is for inference only: without it capture checking gives `R` a capture set of its own, `R^` adds a second
// one, and even `reader.use(_.readLine())` does not type check
extension [R <: AnyRef: Releasable](resource: R^) {

  /**
   * Runs `f` on the resource and releases it afterwards, like `Using.resource`.
   *
   * With capture checking, the result cannot hold on to the value `f` was given. This is not a guarantee that nothing
   * leaks: a reference the caller kept can still be used after release, and a Java method that returns a view of its
   * argument (`reader.lines()`, `new LineNumberReader(reader)`) is not tracked. A capability created inside `f` cannot
   * be returned either: create it before `use`.
   */
  inline def use[A](inline f: R^ => A): A = useResource[R, A](resource)(f)
}

// not inline on purpose: capture checking does not catch leaks in an inlined `f(resource)`
def useResource[R <: AnyRef: Releasable as releasable, A](resource: R^)(f: R^ => A): A =
  // `Using.resource` does not accept a tracked resource, so it gets the release step instead: same exception handling
  Using.resource(())(_ => f(resource))(using _ => releasable.release(resource))
