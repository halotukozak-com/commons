# Capture checking

Capture checking is switched on per file, with

```scala
import language.experimental.captureChecking
```

right after the `package` clause, in sources and tests alike. Separation checking is switched on the same way, with
`import language.experimental.separationChecking` next to it (Scala 3.9.0 needs both; 3.10 implies capture checking). scalafmt runs with the `scala3Future` dialect, which parses the capture checking syntax
(`T^`, `A -> B`, a pure by-name `-> A`). There is no global `-language:experimental.captureChecking`
flag: a file that cannot be checked yet stays out, with a comment at its top saying why, and is listed below.

Checked with Scala 3.9.0. Every file not listed here has capture checking and separation checking on.

`Raise` is a capability (`extends caps.Control`, like `boundary.Label`). A closure that uses a raise is typed with
that raise in its capture set, so it cannot leave the scope (`option`, `either`, ...) that provides the raise. Capture
checking runs after the typer, so munit's `compileErrors` cannot see this; `test/maybe/RaiseCaptureTest.scala`
compiles snippets with the whole compiler instead.

Standard match types such as `Tuple.Head` do not reduce on a tuple type under capture checking either, so a
capture-checked caller should prefer patterns (`val h *: t = tup`) to them.

## Files without capture checking

### Tests

| File                                            | Reason                                                              |
|-------------------------------------------------|---------------------------------------------------------------------|
| `test/ContainsOnlyTest.scala`                   | [`containsOnly.Loop` does not reduce](#containsonlyloop-does-not-reduce) |
| `test/tuple/MapAsTest.scala`                    | [`containsOnly.Loop` does not reduce](#containsonlyloop-does-not-reduce) |
| `test/tuple/MetaContainsOnlyTest.scala`         | [`containsOnly.Loop` does not reduce](#containsonlyloop-does-not-reduce) |
| `test/tuple/ToArrayOfTest.scala`                | [`containsOnly.Loop` does not reduce](#containsonlyloop-does-not-reduce) |
| `test/tuple/ToTest.scala`                       | [`containsOnly.Loop` does not reduce](#containsonlyloop-does-not-reduce) |
| `test/mirrorDerivation/fromExpr/Fixtures.scala` | [Compiler never finishes](#compiler-never-finishes)                  |

## Files with capture checking but without separation checking

| File                                            | Reason                                                  |
|-------------------------------------------------|---------------------------------------------------------|
| `commons/ToExprFactory.scala`                   | [`Array` as a type argument](#array-as-a-type-argument) |
| `test/mirrorDerivation/toExpr/Fixtures.scala`   | [`Array` as a type argument](#array-as-a-type-argument) |
| `test/maybe/RaiseCaptureTest.scala`             | [Array literal to a Java API](#array-literal-to-a-java-api) |

## Reasons

### `containsOnly.Loop` does not reduce

Under capture checking a tuple type is inferred with a capture-set variable, for example `(Int, Int, Int)^'s1`.
The `containsOnly.Loop` match type cannot reduce on that selector, so the `Loop[Tup, T] =:= true` evidence behind
`Tup containsOnly T` is not found:

```
Found:    containsOnly.Loop[(Int, Int, Int)^'s1, Int] =:= containsOnly.Loop[(Int, Int, Int)^'s1, Int]
Required: containsOnly.Loop[(Int, Int, Int), Int] =:= (true : Boolean)
Note: a match type could not be fully reduced:
  trying to reduce  containsOnly.Loop[(Int, Int, Int)^'s1, Int]
  failed since selector (Int, Int, Int)^'s1
  does not match  case Int *: tail => containsOnly.Loop[tail, Int]
  and cannot be shown to be disjoint from it either.
```

This is a compiler limitation, and it affects any capture-checked caller of `containsOnly`, not only these tests.
A dependency-free reproduction fails on 3.9.0 and 3.10.1. On `3.11.0-RC1-bin-20261202-f4a7917-NIGHTLY` tuples of
primitives reduce, but tuples of class types (`(Fruit, Fruit) containsOnly Fruit`) still fail the same way.

### Compiler never finishes

With capture checking on, compiling this file does not terminate (stopped after 4 minutes; the whole test module
compiles in about a minute without it). A thread dump shows the compiler recursing in the capture checker's setup
phase, `cc.Setup.toCapturing` → `mapFollowingAliases` → `mapArgs`, on the large types the `derives FromExprFactory`
derivations produce. It also does not finish on `3.11.0-RC1-bin-20261202-f4a7917-NIGHTLY`.

### `Array` as a type argument

With separation checking on, `new ToExpr[Array[T]]: ...` in `arrayToExprFactory` fails with
`Reference any.rd is not included in the allowed capture set 's1 of the enclosing anonymous class Object with
scala.quoted.ToExpr[Array[T]^{any.rd}]`. `Array[T]` is mutable, so it gets a read-only capability, and the class that
has it as a type argument of its parent may not capture it. Using `toList` instead of `toSeq` does not help. The same
happens in the test fixture with `case class WithArray(a: Array[Int]) derives ToExprFactory`.

### Array literal to a Java API

`RaiseCaptureTest` passes `Array("-classpath", ...)` to `Driver.process`. The literal has the type
`Array[String]^{any.rd}`, and the parameter wants `Array[String]^{}`.
