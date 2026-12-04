# Capture checking

Capture checking is switched on per file, with

```scala
import language.experimental.captureChecking
```

right after the `package` clause, in sources and tests alike. There is no global `-language:experimental.captureChecking`
flag: a file that cannot be checked yet stays out, with a comment at its top saying why, and is listed below.

Checked with Scala 3.9.0. Every file not listed here has capture checking on.

## Files without capture checking

### Sources

| File                            | Reason                                                                     |
|---------------------------------|----------------------------------------------------------------------------|
| `commons/FromExprFactory.scala` | [Pure `scala.quoted` traits](#pure-scalaquoted-traits)                      |
| `commons/ToExprFactory.scala`   | [Pure `scala.quoted` traits](#pure-scalaquoted-traits)                      |

### Tests

| File                                            | Reason                                                              |
|-------------------------------------------------|---------------------------------------------------------------------|
| `test/ContainsOnlyTest.scala`                   | [`containsOnly.Loop` does not reduce](#containsonlyloop-does-not-reduce) |
| `test/tuple/MapAsTest.scala`                    | [`containsOnly.Loop` does not reduce](#containsonlyloop-does-not-reduce) |
| `test/tuple/MetaContainsOnlyTest.scala`         | [`containsOnly.Loop` does not reduce](#containsonlyloop-does-not-reduce) |
| `test/tuple/ToArrayOfTest.scala`                | [`containsOnly.Loop` does not reduce](#containsonlyloop-does-not-reduce) |
| `test/tuple/ToTest.scala`                       | [`containsOnly.Loop` does not reduce](#containsonlyloop-does-not-reduce) |
| `test/maybe/BranchTest.scala`                   | [`Raise` scopes capture a `boundary.Label`](#raise-scopes-capture-a-boundarylabel) |
| `test/maybe/MaybeTest.scala`                    | [`Raise` scopes capture a `boundary.Label`](#raise-scopes-capture-a-boundarylabel) |
| `test/mirrorDerivation/fromExpr/Fixtures.scala` | [Compiler never finishes](#compiler-never-finishes)                  |

## Reasons

### Pure `scala.quoted` traits

The anonymous `FromExpr` / `ToExpr` instances built inside `FromExprFactory` and `ToExprFactory` close over the
enclosing factory (`this`). The compiler treats `scala.quoted.FromExpr` and `ToExpr` as pure traits, so a value
capturing `this` cannot be typed as one:

```
Found:    scala.quoted.FromExpr[T]^{this}
Required: scala.quoted.FromExpr[T]
Note that capability `this` cannot flow into capture set {}.
```

Fixing it means not capturing the factory in the returned instance, or a `scala.quoted` that is not pure.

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

### `Raise` scopes capture a `boundary.Label`

`option`, `either`, `maybe`, `recover` and the other raise scopes pass the block a `BoundaryRaise` /
`BoundarySingletonRaise` that holds the scope's `boundary.Label`. `Raise` is not declared as a capability, so a raise
capturing the label cannot be passed where a pure `Raise` is expected:

```
Found:    BoundarySingletonRaise[Option[Int]]{val x$2: (local : boundary.Label[Option[Int]])}^{local}
Required: BoundarySingletonRaise[Option[Int]]
Note that capability `local` cannot flow into capture set {}.
```

Capture-checked callers of the raise scopes hit this too. Making `Raise` a capability (`extends caps.SharedCapability`
or similar) would be the way forward, and changes the public API.

### Compiler never finishes

With capture checking on, compiling this file does not terminate (stopped after 4 minutes; the whole test module
compiles in about a minute without it). A thread dump shows the compiler recursing in the capture checker's setup
phase, `cc.Setup.toCapturing` → `mapFollowingAliases` → `mapArgs`, on the large types the `derives FromExprFactory`
derivations produce. It also does not finish on the 3.11 nightly above.
