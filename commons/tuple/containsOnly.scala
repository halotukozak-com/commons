package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.NamedTuple.{AnyNamedTuple, Names}
import scala.annotation.publicInBinary
import scala.deriving.Mirror

type Of[T] = [Tup <: Tuple] =>> Tup containsOnly T

infix sealed trait containsOnly[-Tup <: Tuple, +T] extends caps.Pure

object containsOnly extends containsOnlyLowPriority:

  private val reusable = new containsOnly[Tuple, Nothing] {}
  def refl[Tup <: Tuple, T]: Tup containsOnly T = reusable

  @deprecated("Kept for binary compatibility with 0.4.0; the evidence is found by induction now", "0.4.1")
  @publicInBinary private[commons] def given_containsOnly_Tup_T[Tup <: Tuple, T](using =:=[Any, Any])
    : containsOnly[Tup, T] =
    refl

  /** A constant map `[_] =>> C` makes every element `C`. Unifies even for abstract `Es`. */
  given [Es <: Tuple, C] => (Tuple.Map[Es, [_] =>> C] containsOnly C) = refl

  /** A covariant `F` gives `F[e] <: F[Any]` for every element (invariant `F` still needs `refl`). */
  given [Es <: Tuple, F[+_]] => (Tuple.Map[Es, F] containsOnly F[Any]) = refl

  /** The names of a named tuple are strings, although `Names` only says they form a tuple. */
  given [N <: AnyNamedTuple] => (Names[N] containsOnly String) = refl

  /** The labels of a mirror are strings, although `Mirror` only says they form a tuple. */
  given (m: Mirror) => (m.MirroredElemLabels containsOnly String) = refl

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

  infix opaque type allConformTo[Tup <: Tuple, T] = true // must not have variance

  object allConformTo:
    given [T] => allConformTo[EmptyTuple, T] = true
    given [H <: T, Tail <: Tuple, T] => (Tail allConformTo T) => allConformTo[H *: Tail, T] = true

  given [T] => (EmptyTuple containsOnly T) = refl
  given [H <: T, Tail <: Tuple, T] => (Tail allConformTo T) => ((H *: Tail) containsOnly T) = refl

sealed trait containsOnlyLowPriority:
  /** Every `F[e]` conforms to the upper bound of `F`, such as the result type of a match type. */
  given [Es <: Tuple, B, F[_] <: B] => (Tuple.Map[Es, F] containsOnly B) = containsOnly.refl

  given [Tup <: Tuple: Of[T], This >: Tup <: Tuple, N <: Int, T] => (Tuple.Elem[This, N] <:< T) =
    <:<.refl.asInstanceOf[(Tuple.Elem[This, N] <:< T)]
