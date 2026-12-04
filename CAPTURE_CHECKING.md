# Capture checking

Capture checking is switched on per file, with

```scala
import language.experimental.captureChecking
```

right after the `package` clause, in sources and tests alike. scalafmt runs with the `scala3Future` dialect, which parses the capture checking syntax
(`T^`, `A -> B`, a pure by-name `-> A`). There is no global `-language:experimental.captureChecking`
flag: a file that cannot be checked yet stays out, with a comment at its top saying why, and is listed below.

Checked with Scala 3.9.0. Every file not listed here has capture checking on.

`Raise` is a capability (`extends caps.Control`, like `boundary.Label`). A closure that uses a raise is typed with
that raise in its capture set, so it cannot leave the scope (`option`, `either`, ...) that provides the raise. Capture
checking runs after the typer, so munit's `compileErrors` cannot see this; `test/maybe/RaiseCaptureTest.scala`
compiles snippets with the whole compiler instead.

For a concrete tuple, `Tup containsOnly T` is found by induction (`allConformTo`: `EmptyTuple`, then `H *: Tail` with
`H <: T`), not through the `containsOnly.Loop` match type: under capture checking an inferred tuple type carries a
capture-set variable, `(Int, Int)^'s1`, and a match type does not reduce on it, while the inductive givens still
unify. Standard match types
such as `Tuple.Head` have the same problem, so a capture-checked caller should prefer patterns (`val h *: t = tup`) to
them.

## Files without capture checking

### Tests

| File                                            | Reason                                                              |
|-------------------------------------------------|---------------------------------------------------------------------|
| `test/mirrorDerivation/fromExpr/Fixtures.scala` | [Compiler never finishes](#compiler-never-finishes)                  |

## Reasons

### Compiler never finishes

With capture checking on, compiling this file does not terminate (stopped after 4 minutes; the whole test module
compiles in about a minute without it). A thread dump shows the compiler recursing in the capture checker's setup
phase, `cc.Setup.toCapturing` → `mapFollowingAliases` → `mapArgs`, on the large types the `derives FromExprFactory`
derivations produce. It also does not finish on `3.11.0-RC1-bin-20261202-f4a7917-NIGHTLY`.
