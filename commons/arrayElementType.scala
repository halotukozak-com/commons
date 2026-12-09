package scala.quoted

import language.experimental.captureChecking

import scala.annotation.tailrec

/**
 * The element type of an `Array[t]` type. Newer compilers reject the quote pattern `case '[Array[t]]` (the capture
 * set of `Array[t]` is checked against the `AnyKind` bound of the pattern's type variable), so it is read off the
 * `TypeRepr` instead.
 */
private[quoted] def arrayElementType(arrayType: Type[?])(using Quotes): Type[?] =
  import quotes.reflect.*
  @tailrec def elem(tpe: TypeRepr): TypeRepr = tpe match
    case AppliedType(_, List(arg)) => arg
    case AnnotatedType(underlying, _) => elem(underlying)
    case other => elem(other.dealias)
  elem(TypeRepr.of(using arrayType)).asType
