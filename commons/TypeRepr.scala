package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.annotation.{publicInBinary, tailrec}
import scala.quoted.*

/**
 * The name of `T` as the compiler prints it: fully qualified, with aliases and opaque types kept as written and
 * annotations, captures included, left out (except inside type lambdas and match types).
 *
 * `T` has to be known at the call site. A generic method needs a `TypeRepr[T]` context parameter or has to be `inline`.
 * An instance found by implicit search (`summon`, a context parameter) sees `T` with its aliases expanded.
 */
// the `inline` members live outside `opaqueTypeRepr`: next to the opaque type, capture checking rejects their expansion
trait TypeReprGivens:
  inline given [T <: AnyKind] => opaqueTypeRepr.TypeRepr[T] = ${ TypeRepr.typeReprImpl[T] }

object opaqueTypeRepr extends TypeReprGivens:
  opaque type TypeRepr[T <: AnyKind] <: String = String
  @publicInBinary private[halotukozak] def wrap[T <: AnyKind](name: String): TypeRepr[T] = name

export opaqueTypeRepr.TypeRepr

object TypeRepr:
  inline def apply[T <: AnyKind]: TypeRepr[T] = ${ typeReprImpl[T] }

  @publicInBinary private[halotukozak] def typeReprImpl[T <: AnyKind: Type](using Quotes): Expr[TypeRepr[T]] = {
    import quotes.reflect.{TypeRepr as Repr, *}

    @tailrec def firstTypeParam(pending: List[Repr]): Maybe[Symbol] = pending match
      case Nil => null
      case (ref: TypeRef) :: _ if ref.typeSymbol.isTypeParam => ref.typeSymbol
      // a local alias can hide a type parameter, in what it stands for or in its prefix
      case (ref: TypeRef) :: rest =>
        val expanded = ref.dealias
        firstTypeParam(if expanded == ref then ref.qualifier :: rest else expanded :: rest)
      case AppliedType(tycon, args) :: rest => firstTypeParam(tycon :: args ::: rest)
      case OrType(left, right) :: rest => firstTypeParam(left :: right :: rest)
      case AndType(left, right) :: rest => firstTypeParam(left :: right :: rest)
      case TypeBounds(low, high) :: rest => firstTypeParam(low :: high :: rest)
      case Refinement(parent, _, info) :: rest => firstTypeParam(parent :: info :: rest)
      case TypeLambda(_, bounds, body) :: rest => firstTypeParam(body :: bounds ::: rest)
      case MethodType(_, params, result) :: rest => firstTypeParam(result :: params ::: rest)
      case ByNameType(result) :: rest => firstTypeParam(result :: rest)
      case MatchType(bound, scrutinee, cases) :: rest => firstTypeParam(bound :: scrutinee :: cases ::: rest)
      case MatchCase(pattern, result) :: rest => firstTypeParam(pattern :: result :: rest)
      case _ :: rest => firstTypeParam(rest)

    // capture checking annotates inferred type arguments, which would show up in the name
    def strip(tpe: Repr): Repr = tpe match
      case AnnotatedType(underlying, _) => strip(underlying)
      case AppliedType(tycon, args) => strip(tycon).appliedTo(args.map(strip))
      case OrType(left, right) => OrType(strip(left), strip(right))
      case AndType(left, right) => AndType(strip(left), strip(right))
      case TypeBounds(low, high) => TypeBounds(strip(low), strip(high))
      case Refinement(parent, name, info) => Refinement(strip(parent), name, strip(info))
      // type lambdas and match types are left as they are: they bind names that a rebuilt copy would lose
      case other => other

    val tpe = strip(Repr.of[T])
    firstTypeParam(List(tpe)) match
      case null => '{ opaqueTypeRepr.wrap[T](${ Expr(tpe.show) }) }
      case param =>
        report.errorAndAbort(
          s"No TypeRepr for ${tpe.show}: type parameter ${param.name} is not known here. " +
            s"Add a `TypeRepr[...]` context parameter or make the enclosing method `inline`.",
        )
  }
