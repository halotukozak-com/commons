# commons

halotukozak's small collection of Scala 3 macro and metaprogramming utilities: tuple operations
backed by type-level constraints, typeclass-derivation factories that make `FromExpr`/`ToExpr`
derivation work recursively for generic types, and a macro that rewrites deeply recursive `def`s
into stack-safe trampolines.

Cross-built for the JVM, Scala.js, and Scala Native. Published to Maven Central under `com.halotukozak`.

## Installation

scala-cli:

```scala
//> using dep com.halotukozak::commons::0.5.0
```

sbt:

```scala
libraryDependencies += "com.halotukozak" %% "commons" % "0.5.0"
```

## What's inside

### Tuple utilities

- `Tuple.to[T, C]` / `toArrayOf[T]` — convert a tuple into any standard collection (via `Factory`)
  or a plain `Array`, guarded by a `containsOnly` constraint.
- `Tuple.mapAs[T]` — map over a tuple's elements with a function polymorphic in a shared upper bound `T`.
- `Tuple.foreach`, `Tuple.indices`, `Tuple.hasDuplicates` — small ergonomic additions on top of `scala.Tuple`.
- `realCons` — cons an element onto a tuple while preserving its precise singleton type.
- `containsOnly[Tup, T]` — a type-level constraint proving every element of `Tup` conforms to `T`,
  with derivation rules for `Tuple.Map`, covariant functors, `Tail`, `Reverse`, `Concat`, and `Zip`,
  plus implicit conversions from `Head`/`Last`.

### Expr derivation

- `FromExprFactory` / `ToExprFactory` — `derives` on any product or sum type recursively derives
  `FromExpr[T]` / `ToExpr[T]` for each field/case, so generic types no longer need a hand-written
  `given` for their type parameters.
- Built-in instances for `Array`, `Seq`, `List`, `Set`, `Map`, `Option`, `Some`,
  `Either`/`Left`/`Right`, and `Tuple1` through `Tuple22`.
- `QuotedFactoryGivens` bridges any derived factory back into the standard `FromExpr`/`ToExpr`
  so it's picked up automatically wherever those are expected.
- `Expr.ofRefinedTuple` — build an `Expr[Tuple]` from a `List[Expr[?]]` while keeping each
  element's refined type.

```scala
import scala.quoted.*

case class Point(x: Int, y: Int) derives ToExprFactory, FromExprFactory
```

### Deep recursion

- `deepRecursive[T](body: T): T` — rewrites a self-recursive `def` into a trampolined loop at
  compile time, so it runs in constant stack space instead of overflowing on deep input.
- `deepRecursiveMemoized[T](body: T): T` — same rewrite, plus a per-invocation memo table keyed
  on the method's arguments, so overlapping recursive subcalls (e.g. naive Fibonacci) are computed
  only once.

```scala
def deepSum(n: Int): Int = deepRecursive:
  if n == 0 then 0
  else 1 + deepSum(n - 1)

deepSum(1_000_000) // does not stack overflow

def deepFib(n: Int): Int = deepRecursiveMemoized:
  if n < 2 then n
  else deepFib(n - 1) + deepFib(n - 2)
```

The macro must be used directly in the body of a named `def` (not inside a lambda), and it looks
for the recursive call in tail position: the final expression of the body/block, a branch of an
`if`/`match`, or a plain (non-lazy, non-`var`) `val` bound before the final expression. A call
nested under a `try`/`while`/closure, or reached through an unsafe receiver, is rejected at
compile time rather than silently miscompiled.

Recursion is also recognized when threaded through a `.map` call on the recursed-over element —
out of the box for `List`, `Vector`, `Set`, `Option`, and `Either`, and extendable to other
containers via a `given TailRecTraversable[F]`.

```scala
enum Tree:
  case Leaf(n: Int)
  case Node(children: List[Tree])

def deepSumTree(t: Tree): Int = deepRecursive:
  t match
    case Tree.Leaf(n) => n
    case Tree.Node(children) => children.map(deepSumTree).sum

case class Wrapped(n: Int, inner: Option[Wrapped])

def deepSumOption(w: Wrapped): Int = deepRecursive:
  w.n + w.inner.map(deepSumOption).getOrElse(0)
```

### Maybe, Raise, Branch

- `Maybe[A]` — an alias for `A | Null` (under `-Yexplicit-nulls`), with the Elvis operator `?:`, `?>` (map),
  and `takeIf` / `takeUnless`.
- `Raise[E]` and the scopes `maybe`, `option`, `either`, `recover`, `withError` and `fold`,
  built on `scala.util.boundary`, plus `ensure` / `assume` guards. `recover` and `withError` take the error type first and
  infer the rest, like `catchToNull`: `recover[ReadFailure](Json.read[T](s))(_ => null)` and
  `withError[WriteFailure](_ => AppError.Internal)(Json.write(x))`.
  `recoverToNull[ReadFailure](Json.read[T](s))` is the value, or `null` if the block raises.
  `catchToRaise[IOException](_ => AppError.Unavailable)(send())` turns a thrown exception into a raised error.
- `!!` unwraps a `Maybe`, `Option`, `Either` or `Try` inside a scope, raising the failed case;
  `bindAll` does the same for a whole collection, map or iterator.
- `Unlift[F]` — the typeclass behind `!!` and `bindAll`: a container that holds a value, an error, or both, and the
  conversions to `Option`, `Maybe` and `Either`. Give your own container an instance to get them for it; a type that
  cannot be built from a bare value or error (one that also carries a context, say) needs nothing more. `Lift[F]` is
  the building half (`fromValue`, `fromError`), and `Branch[F]` has both. `SingletonBranch[F]` is the case where the failed value
  says nothing (`Option`, `Maybe`) and is therefore unique. The instances live in `object Branch`.
- `Ior` — errors, a value, or both (`Left`, `Right`, `Both`). `hasValue` and `hasError` are independent: `Ior.Both` has
  both.
- `accumulating { ... }` — a scope in which `!!` on a container that failed but still holds a value notes the error and
  goes on with the value, instead of raising. It returns an `Ior`: `Right`, `Both` (errors were noted) or `Left` (the
  block raised); `Combine[E]` says how two errors become one (`::[A]` is built in).
  Inside the block, `Accumulating[E]` adds `hasErrors` and `abortOnErrors()`, which ends the block early with `Left` when
  an error was noted, e.g. before a step that depends on the ones before it. `raiseWithValue(e, value)` notes `e` and
  gives `value`, for a scope of your own that wraps this one.
- `maybeToExprFactory` / `maybeFromExprFactory` are opt-in `Expr` instances for `Maybe`: import them where
  you derive.

```scala
import halotukozak.commons.*
import halotukozak.commons.raise.*

val port: Int = either[String, Int] {
  val raw = sys.env.get("PORT").toRight("PORT is not set").!!
  raw.toIntOption.toRight("PORT is not a number").!!
}.getOrElse(8080)
```

### Scoped resources

`resource.use(f)` works like `scala.util.Using.resource`, with any `Releasable`. With capture checking, the result of
`f` cannot hold on to the value `f` was given, so returning it, or a closure over it, does not compile. A reference the
caller kept can still be used after release, and Java methods returning a view of their argument (`reader.lines()`) are
not tracked. A capability created inside `f` cannot be returned either.

```scala
import halotukozak.commons.use

val first: String | Null = java.io.BufferedReader(java.io.FileReader("notes.txt")).use(_.readLine())
```

### Atomic

`halotukozak.commons.atomic.Atomic(value)` is a thread-safe variable in the style of Monix. The static type of the type
argument picks `AtomicInt`, `AtomicLong`, `AtomicBoolean` or `AtomicRef[A]`, all of them `Atomic[A]` and all opaque
types over the Java atomics, so there is no wrapper object. Every one has `get`, `set`, `getAndSet`, `compareAndSet`,
`value` / `value_=` (so `a.value = 3` works), and the inline `transform`, `getAndTransform`, `transformAndGet` and
`transformAndExtract`, which take a function that may run more than once under contention. The numeric ones add `+=`,
`-=`, `incrementAndGet`, `decrementAndGet`, `getAndIncrement` and `getAndDecrement`. `AtomicRef` compares by reference.
`Atomic[Any](1)` is an `AtomicRef[Any]`, not an `AtomicInt`.

```scala
import halotukozak.commons.atomic.*

val hits = Atomic(0)
hits += 1

val queue = Atomic(List("a", "b"))
val head = queue.transformAndExtract(items => (items.headOption, items.drop(1)))
```

`AtomicArray(array)` does the same for the elements of an array: `Array[Int]` gives `AtomicIntArray`, `Array[Long]`
gives `AtomicLongArray`, anything else `AtomicRefArray[A]`. The array is copied. Every operation takes an index (`get(i)`,
`set(i, v)`, `compareAndSet(i, expect, update)`, `transform(i)(f)`, and `add(i, delta)` for the numeric ones).
There is no `array(i)` or `array(i) = v`, because `array(i) += 1` would compile to a read followed by a write, which is
not atomic. `AtomicIntArray(n)` and `AtomicLongArray(n)` make an array of `n` zeros.
On Scala.js, which has no atomic array classes and runs on one thread, they are backed by plain arrays.

```scala
val counts = AtomicArray(Array(0, 0, 0))
counts.add(1, 5)
counts.transform(2)(_ + 1)
```

## License

Apache License 2.0. See [LICENSE](LICENSE) and [NOTICE](NOTICE).
