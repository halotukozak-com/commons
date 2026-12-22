import halotukozak.commons.raise.*
import scala.collection.mutable.ListBuffer

// Outside the `commons` package on purpose: this is what a library's user can do
private final class Logging(log: ListBuffer[String])(using scope: Accumulating[::[String]])
  extends Accumulating[::[String]]:
  def raise(e: ::[String]): Nothing =
    log ++= e
    scope.raise(e)

  override def raiseWithValue[A](e: ::[String], value: A): A =
    log ++= e
    scope.raiseWithValue(e, value)

  def hasErrors: Boolean = scope.hasErrors
  def abortOnErrors(): Unit = scope.abortOnErrors()

class AccumulatingWrapperTest extends munit.FunSuite:
  private def step()(using Raise[::[String]]): Int = Ior.Both(::("a", Nil), 1).!! + 1

  test("a scope wrapping an accumulating one sees each error and goes on with the value") {
    val log = ListBuffer.empty[String]
    val result = accumulating[::[String], Int]:
      step()(using new Logging(log))
    assertEquals(result, Ior.Both(::("a", Nil), 2))
    assertEquals(log.toList, List("a"))
  }
