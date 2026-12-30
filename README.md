# commons

Small Scala 3 utilities: typed errors without wrappers, `null` instead of `Option`, stack-safe recursion, atomics,
tuple operations and `FromExpr` / `ToExpr` derivation.

JVM, Scala.js and Scala Native. Scala 3.9+.

```scala
//> using dep com.halotukozak::commons::0.7.0       // scala-cli
libraryDependencies += "com.halotukozak" %% "commons" % "0.7.0" // sbt
```

The snippets below assume `-Yexplicit-nulls` and these imports:

```scala
import halotukozak.commons.*
import halotukozak.commons.raise.{raise, *} // naming `raise` avoids a clash with the package
import halotukozak.commons.atomic.*
```

## Nulls

`Maybe[A]` is `A | Null`.

```scala
val name: Maybe[String] = sys.env.get("NAME").orNull

name ?: "anonymous"         // fallback if null
name ?> (_.trim)            // map if not null
"42".takeIf(_.nonEmpty)     // "42"
"42".takeUnless(_.nonEmpty) // null
```

Collections and strings get `...OrNull` versions of the `...Option` methods:

```scala
val xs = List(3, 1, 2)

xs.headOrNull            // 3
xs.findOrNull(_ > 5)     // null
xs.maxOrNull             // 3
xs.getOrNull(10)         // null
"12a".toIntOrNull        // null
Map("a" -> 1).getOrNull("b") // null

List("1", "x", "2").mapNotNull(_.toIntOrNull)                   // List(1, 2)
List[Maybe[Int]](1, null, 2).filterNotNull                      // List(1, 2)
catchToNull[NumberFormatException](Integer.parseInt("x"))       // null
```

## Raise

`!!` unwraps a `Maybe`, `Option`, `Either`, `Try` or `Ior`, and leaves the scope if there is no value.

```scala
val port: Either[String, Int] = either {
  val raw = sys.env.get("PORT").toRight("PORT is not set").!!
  ensure(raw.nonEmpty)("PORT is empty")
  raw.toIntOrNull ?: raise("PORT is not a number")
}

val sum: Option[Int] = option(Some(1).!! + Some(2).!!)   // Some(3)
val missing: Option[Int] = None
val none: Maybe[Int] = maybe(Some(1).!! + missing.!!)    // null

val all: Option[List[Int]] = option(List(Some(1), Some(2)).bindAll) // Some(List(1, 2))
```

Handle or translate errors. You name the error type, the rest is inferred:

```scala
enum DbError:
  case NotFound

def find(id: Int)(using Raise[DbError]): String =
  if id == 1 then "Ada" else raise(DbError.NotFound)

recover[DbError](find(2))(_ => "nobody")          // "nobody"
recoverToNull[DbError](find(2))                   // null

either[String, String]:
  withError[DbError](_.toString)(find(2))         // Left("NotFound")

either[String, Int]:
  catchToRaise[NumberFormatException](_.toString)(Integer.parseInt("x")) // Left(...)

fold[DbError, String, String](find(2))(
  thrown => s"threw $thrown",
)(
  raised => s"raised $raised",
)(
  value => s"got $value",
)
```

### Accumulating errors

`Ior` is an error (`Left`), a value (`Right`) or both. In `accumulating`, `!!` on a `Both` notes the error and goes on.

```scala
def check(n: Int): Ior[List[String], Int] =
  if n > 0 then Ior.Right(n) else Ior.Both(List(s"$n is not positive"), 0)

accumulating[List[String], Int](check(1).!! + check(-1).!! + check(-2).!!)
// Ior.Both(List("-1 is not positive", "-2 is not positive"), 1)

accumulating[List[String], Int]:
  val n = check(-1).!!
  summon[Accumulating[List[String]]].abortOnErrors() // Ior.Left, the next line does not run
  100 / n
```

`Combine[E]` says how two errors merge. It exists for collections and `::[A]`.

### Your own container

Give it an `Unlift` instance (or `Branch`, if it can also be built from a value or an error) to get `!!` and `bindAll`.

```scala
enum Result[+A]:
  case Ok(a: A)
  case Err(message: String)

given Unlift[Result]:
  type Error = String
  def hasValue[A](r: Result[A]): Boolean = r.isInstanceOf[Result.Ok[?]]
  def hasError[A](r: Result[A]): Boolean = r.isInstanceOf[Result.Err[?]]
  def value[A](r: Result[A]): A = (r: @unchecked) match
    case Result.Ok(a) => a
  def error[A](r: Result[A]): String = (r: @unchecked) match
    case Result.Err(m) => m

val failed: Result[Int] = Result.Err("boom")
either[String, Int](Result.Ok(1).!! + failed.!!)             // Left("boom")
```

## Deep recursion

`deepRecursive` rewrites a recursive `def` into a trampoline at compile time.

```scala
def deepSum(n: Int): Int = deepRecursive:
  if n == 0 then 0
  else 1 + deepSum(n - 1)

deepSum(1_000_000) // no StackOverflowError
```

Recursion through `.map` works for `List`, `Vector`, `Set`, `Option` and `Either`
(add others with a `given TailRecTraversable[F]`):

```scala
enum Tree:
  case Leaf(n: Int)
  case Node(children: List[Tree])

def total(t: Tree): Int = deepRecursive:
  t match
    case Tree.Leaf(n) => n
    case Tree.Node(children) => children.map(total).sum
```

It must be the body of a named `def`. A recursive call inside `try`, `while` or a closure is a compile error.

## Atomic

`Atomic(value)` picks `AtomicInt`, `AtomicLong`, `AtomicBoolean` or `AtomicRef[A]` by type. They are opaque types over
the Java atomics, so there is no wrapper object.

```scala
val hits = Atomic(0)
hits += 1
hits.incrementAndGet() // 2

val queue = Atomic(List("a", "b"))
queue.transform(_ :+ "c")
queue.transformAndExtract(q => (q.head, q.tail)) // "a"
```

The function passed to `transform` may run more than once under contention.

```scala
val counts = AtomicArray(Array(0, 0, 0))
counts.add(1, 5)
counts.transform(2)(_ + 1)
counts.get(1)            // 5

AtomicLongArray(8)       // 8 zeros
```

There is no `counts(i) += 1`, because it would not be atomic. On Scala.js the arrays are plain ones.

## Tuples

```scala
val t = (1, 2, 3)

t.to(List)                                        // List(1, 2, 3)
t.to(Array)                                       // Array(1, 2, 3)
t.mapAs[Int]([x <: Int] => (n: x) => Option(n))   // (Some(1), Some(2), Some(3))
t.foreach([x] => (n: x) => println(n))
t.indices                                         // (0, 1, 2)
(1, "a").hasDuplicates                            // false, known at compile time
realCons(0, t)                                    // typed as 0.type *: t.type
```

`to` and `mapAs` require the evidence `containsOnly`, which you can ask for too:

```scala
def wrap[T <: Tuple](t: T)(using T containsOnly Int) = t.mapAs[Int]([x <: Int] => (n: x) => List(n))

wrap((1, 2, 3))   // (List(1), List(2), List(3))
wrap((1, "a"))    // does not compile
```

## Expr derivation

`derives` gives `ToExpr` / `FromExpr` for case classes and enums, generic ones included:

```scala
import scala.quoted.*

case class Point(x: Int, y: Int) derives ToExprFactory, FromExprFactory
case class Box[A](value: A) derives ToExprFactory, FromExprFactory
```

In a macro, import the bridge to the standard `ToExpr` / `FromExpr`:

```scala
import scala.quoted.QuotedFactoryGivens.given

def moveImpl(point: Expr[Box[Point]])(using Quotes): Expr[Point] =
  val Point(x, y) = point.valueOrAbort.value
  Expr(Point(x + 1, y))
```

For `Maybe` fields, also import `halotukozak.commons.{maybeToExprFactory, maybeFromExprFactory}`.

`Expr.ofRefinedTuple` builds a tuple `Expr` that keeps each element's type:

```scala
Expr.ofRefinedTuple(List(Expr(1), Expr("a"))) // Expr[Tuple], typed as (1, "a")
```

### Type names

`TypeRepr[T]` is the name of `T` as the compiler prints it: fully qualified, with aliases and opaque types kept as
written, and annotations (captures included) left out, except inside type lambdas and match types. `T` can be
higher-kinded. An unknown type parameter is a compile error.

```scala
val name: String = TypeRepr[List[Int]] // "scala.collection.immutable.List[scala.Int]"
```

The result is a literal, so it works in `compiletime.error`.

```scala
inline def missing[T]: Unit = compiletime.error("No instance for " + TypeRepr[T])
```

`TypeRepr[T]` is also a type: a `String` to pass along as a context parameter. A generic method gets the name with
`summon`, and sees `T` with its aliases expanded.

```scala
def codecName[T: TypeRepr]: String = summon[TypeRepr[T]]
```

## License

Apache License 2.0. See [LICENSE](LICENSE) and [NOTICE](NOTICE).
