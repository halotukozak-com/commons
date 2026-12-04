package halotukozak.commons

import language.experimental.captureChecking

type Of[T] = [Tup <: Tuple] =>> Tup containsOnly T

infix sealed trait containsOnly[-Tup <: Tuple, +T]

object containsOnly extends containsOnlyLowPriority:

  type Loop[Tup <: Tuple, T] <: Boolean = Tup match
    case EmptyTuple => true
    case T *: tail => Loop[tail, T]
    case _ => false

  private val reusable = new containsOnly[Tuple, Nothing] {}

  def refl[Tup <: Tuple, T]: Tup containsOnly T = reusable

  given [Tup <: Tuple, T] => (Tup allConformTo T) => (Tup containsOnly T) = refl

  /** A constant map `[_] =>> C` makes every element `C`. Unifies even for abstract `Es`. */
  given [Es <: Tuple, C] => (Tuple.Map[Es, [_] =>> C] containsOnly C) = refl

  /** A covariant `F` gives `F[e] <: F[Any]` for every element (invariant `F` still needs `refl`). */
  given [Es <: Tuple, F[+_]] => (Tuple.Map[Es, F] containsOnly F[Any]) = refl

  given [Tup <: Tuple: Of[T], T] => (Tuple.Tail[Tup] containsOnly T) = refl

  given [Tup <: Tuple: Of[T], T] => (Tuple.Init[Tup] containsOnly T) = refl

  given [Tup <: Tuple: Of[T], N <: Int, T] => (Tuple.Take[Tup, N] containsOnly T) = refl

  given [Tup <: Tuple: Of[T], N <: Int, T] => (Tuple.Drop[Tup, N] containsOnly T) = refl

  given [Tup <: Tuple: Of[T], P[_ <: Tuple.Union[Tup]] <: Boolean, T] => (Tuple.Filter[Tup, P] containsOnly T) = refl

  given [Tup <: Tuple: Of[T], Y <: T, T] => (Tuple.Append[Tup, Y] containsOnly T) = refl

  given [Tup <: Tuple: Of[T], T] => (Tuple.Reverse[Tup] containsOnly T) = refl

  given [Tup1 <: Tuple: Of[T], Tup2 <: Tuple: Of[T], T] => (Tuple.Concat[Tup1, Tup2] containsOnly T) = refl

  given [Tup1 <: Tuple: Of[T1], Tup2 <: Tuple: Of[T2], T1, T2] => (Tuple.Zip[Tup1, Tup2] containsOnly (T1, T2)) = refl

  given [Tup <: Tuple: Of[T], This >: Tup <: Tuple, T] => (Tuple.Head[This] <:< T) =
    <:<.refl.asInstanceOf[(Tuple.Head[This] <:< T)]

  given [Tup <: Tuple: Of[T], This >: Tup <: Tuple, T] => (Tuple.Last[This] <:< T) =
    <:<.refl.asInstanceOf[(Tuple.Last[This] <:< T)]

  given [Tup <: Tuple: Of[T], This >: Tup <: Tuple, T] => (Tuple.Union[This] <:< T) =
    <:<.refl.asInstanceOf[(Tuple.Union[This] <:< T)]

sealed trait containsOnlyLowPriority:
  given [Tup <: Tuple: Of[T], This >: Tup <: Tuple, N <: Int, T] => (Tuple.Elem[This, N] <:< T) =
    <:<.refl.asInstanceOf[(Tuple.Elem[This, N] <:< T)]
  given Tuple containsOnly Any = containsOnly.refl

/**
 * Evidence that every element of a concrete tuple `Tup` conforms to `T`, found by induction over the tuple. It backs
 * `containsOnly` for concrete tuples: under capture checking an inferred tuple type carries a capture-set variable
 * (`(Int, Int)^'s1`), on which a match type such as `containsOnly.Loop` does not reduce, while these givens still
 * unify. It is a separate type so that each step of the induction searches only its two givens, not every
 * `containsOnly` given.
 */
infix sealed trait allConformTo[-Tup <: Tuple, +T]

object allConformTo:
  private val reusable = new allConformTo[Tuple, Nothing] {}

  given [T] => (EmptyTuple allConformTo T) = reusable

  given [H <: T, Tail <: Tuple, T] => (Tail allConformTo T) => ((H *: Tail) allConformTo T) = reusable
