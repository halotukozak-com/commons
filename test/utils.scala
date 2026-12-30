package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

inline def assumeTheSame[A, B]: Unit = compiletime.summonFrom:
  case _: (A =:= B) => ()
  case _ => compiletime.error(TypeRepr[A] + " is not the same type as " + TypeRepr[B])

inline def assumeSubtype[A, B]: Unit = compiletime.summonFrom:
  case _: (A <:< B) => ()
  case _ => compiletime.error(TypeRepr[A] + " is not a subtype of " + TypeRepr[B])

inline def assumeIs[A](using DummyImplicit)[V](inline value: V): Unit = inline value match
  case _: A => ()
  case _ => compiletime.error("Value is not of type " + TypeRepr[A] + ". Got: " + TypeRepr[V])

inline def assumeExists[A]: Unit = compiletime.summonFrom:
  case _: A => ()
  case _ => compiletime.error("No given instance of " + TypeRepr[A])
