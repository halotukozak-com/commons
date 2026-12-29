package halotukozak

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.annotation.publicInBinary
import scala.quoted.*

/**
 * The name of `T` as the compiler prints it: fully qualified, with aliases and opaque types kept as written and
 * annotations, captures included, left out.
 *
 * `T` has to be known at the call site. A generic method needs a `TypeRepr[T]` context parameter or has to be `inline`.
 * An instance found by implicit search (`summon`, a context parameter) sees `T` with its aliases expanded.
 */
opaque type TypeRepr[T <: AnyKind] <: String = String

object TypeRepr:
  // calls the macro directly: implicit search would hand it `T` with aliases already expanded
  inline def apply[T <: AnyKind]: TypeRepr[T] = ${ typeReprImpl[T] }

  inline given [T <: AnyKind] => TypeRepr[T] = ${ typeReprImpl[T] }

  @publicInBinary private[halotukozak] def typeReprImpl[T <: AnyKind: Type](using Quotes): Expr[TypeRepr[T]] = {
    import quotes.reflect.{report, AndType, AnnotatedType, AppliedType, OrType, Symbol, TypeBounds, TypeLambda}
    import quotes.reflect.{Refinement, TypeRef, TypeRepr as Repr}

    def typeParam(tpe: Repr): Option[Symbol] = tpe match
      case ref: TypeRef if ref.typeSymbol.isTypeParam => Some(ref.typeSymbol)
      case AppliedType(tycon, args) => (tycon :: args).collectFirst(Function.unlift(typeParam))
      case OrType(left, right) => typeParam(left).orElse(typeParam(right))
      case AndType(left, right) => typeParam(left).orElse(typeParam(right))
      case TypeBounds(low, high) => typeParam(low).orElse(typeParam(high))
      case Refinement(parent, _, info) => typeParam(parent).orElse(typeParam(info))
      case TypeLambda(_, _, body) => typeParam(body)
      case _ => None

    // capture checking annotates inferred type arguments, which would show up in the name
    def strip(tpe: Repr): Repr = tpe match
      case AnnotatedType(underlying, _) => strip(underlying)
      case AppliedType(tycon, args) => strip(tycon).appliedTo(args.map(strip))
      case OrType(left, right) => OrType(strip(left), strip(right))
      case AndType(left, right) => AndType(strip(left), strip(right))
      case other => other

    val tpe = strip(Repr.of[T])
    typeParam(tpe).foreach: param =>
      report.errorAndAbort(
        s"No TypeRepr for ${tpe.show}: type parameter ${param.name} is not known here. " +
          s"Add a `TypeRepr[...]` context parameter or make the enclosing method `inline`.",
      )
    Expr(tpe.show)
  }
