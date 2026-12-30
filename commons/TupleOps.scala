package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import scala.collection.Factory
import scala.compiletime.ops.boolean.||
import scala.compiletime.ops.int.S
import scala.reflect.ClassTag

import scala.annotation.publicInBinary

extension (tup: Tuple) {
  def foreach(f: [t] => t => Unit): Unit = tup.productIterator.foreach(f[Any](_))

  def indices: Indices[tup.type] = Tuple.fromArray(Array.range(0, tup.size)).asInstanceOf[Indices[tup.type]]

  inline def hasDuplicates: HasDuplicates[tup.type] = compiletime.constValue[HasDuplicates[tup.type]]

  def mapAs[T](using tup.type containsOnly T)[F[_ <: T]](f: [t <: T] => t => F[t])
    : Tuple.Map[tup.type, [X] =>> F[X & T]] =
    tup.map[[X] =>> F[X & T]]([t] => (t: t) => f(t.asInstanceOf[t & T]))

  @publicInBinary
  private def toArrayOf[T](using tup.type containsOnly T)(using ClassTag[T]): Array[T]^ = tup match
    case EmptyTuple => Array.empty[T]
    case self: Product =>
      val arr = new Array[T](self.productArity)
      var i = 0
      while i < arr.length do
        arr(i) = self.productElement(i).asInstanceOf[T]
        i += 1
      arr

  def to[C](
    using ev: tup.type containsOnly ?,
  )(
    factory: Factory[ev.type match { case containsOnly[_, t] => t }, C],
  ): C = factory.fromSpecific(
    tup.productIterator.asInstanceOf[Iterator[ev.type match { case containsOnly[_, t] => t }]],
  )
}

type Indices[Tup <: Tuple] <: Tuple = Tup match
  case EmptyTuple => EmptyTuple
  case h *: t => 0 *: IndicesAux[t, 1]

type IndicesAux[Tup <: Tuple, N <: Int] <: Tuple = Tup match
  case EmptyTuple => EmptyTuple
  case h *: t => N *: IndicesAux[t, S[N]]

type HasDuplicates[Tup <: Tuple] <: Boolean = Tup match
  case EmptyTuple => false
  case h *: t => Tuple.Contains[t, h] || HasDuplicates[t]

def realCons(x: Any, tup: Tuple): x.type *: tup.type =
  runtime.Tuples.cons(x, tup).asInstanceOf[x.type *: tup.type]
