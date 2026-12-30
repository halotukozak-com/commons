package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.quoted.*
import scala.quoted.QuotedFactoryGivens.given

// Compile-time only: this code runs inside the compiler, where coverage cannot see it.
// $COVERAGE-OFF$

// Opt-in (`import halotukozak.commons.{maybeToExprFactory, maybeFromExprFactory}`), deliberately not in the
// `ToExprFactory`/`FromExprFactory` companions: an instance for `T | Null` matches any not-yet-inferred type (`T | Null`
// satisfies every lower bound), so from implicit scope it made unrelated derivations such as `Box(Box("x"))` ambiguous.

/** For a nullable `T | Null` (`Maybe[T]`): `null` becomes a `null` literal. */
given maybeToExprFactory: [T: ToExprFactory] => ToExprFactory[T | Null]:
  def apply()(using Type[T | Null]): ToExpr[T | Null] = new ToExpr[T | Null]:
    def apply(x: T | Null)(using Quotes): Expr[T | Null] = summon[Type[T | Null]] match
      case '[t | Null] =>
        given Type[T] = Type.of[t].asInstanceOf[Type[T]]
        x match
          case null => '{ null }
          case v => Expr(v.asInstanceOf[T])

/** For a nullable `T | Null` (`Maybe[T]`): a `null` literal becomes `null`. */
given maybeFromExprFactory: [T: FromExprFactory] => FromExprFactory[T | Null]:
  def apply()(using Type[T | Null]): FromExpr[T | Null] = new FromExpr[T | Null]:
    def unapply(x: Expr[T | Null])(using Quotes): Option[T | Null] = summon[Type[T | Null]] match
      case '[t | Null] =>
        given Type[T] = Type.of[t].asInstanceOf[Type[T]]
        val result: Option[T | Null] = x match
          case '{ null } => Some(null)
          case '{ ${ Expr(y) }: T } => Some(y)
          case _ => None
        result
