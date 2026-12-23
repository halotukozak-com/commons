//> using target.platform jvm

package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import dotty.tools.dotc.Driver
import dotty.tools.dotc.reporting.{Diagnostic, StoreReporter}

import java.io.StringReader
import java.nio.file.Files
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger
import scala.util.Using.Releasable

class UseTest extends munit.FunSuite:

  // capture checking runs after the typer, where `compileErrors` stops: these snippets go through the whole compiler
  private def errors(body: String): List[String] =
    val src = Files.createTempFile("use-", ".scala").nn
    val out = Files.createTempDirectory("use-out-").nn
    object reporter extends StoreReporter(null, fromTyperState = false):
      def messages: List[String] =
        if infos == null then Nil else infos.nn.toList.collect { case e: Diagnostic.Error => e.message }
    Files.writeString(
      src,
      s"""import language.experimental.captureChecking
         |import language.experimental.separationChecking
         |import halotukozak.commons.use
         |import java.io.StringReader
         |
         |class Res extends AutoCloseable, caps.ExclusiveCapability:
         |  def read(): Int = 1
         |  def close(): Unit = ()
         |class Log extends caps.SharedCapability
         |
         |$body
         |""".stripMargin,
    )
    val classpath = sys.props.getOrElse("java.class.path", "").nn
    new Driver()
      .process(caps.freeze(Array("-classpath", classpath, "-d", out.toString, src.toString)), reporter, null): Unit
    reporter.messages

  private class Tracked(closeFailure: Option[Throwable] = None) extends AutoCloseable:
    val closed = AtomicInteger()
    def close(): Unit =
      closed.incrementAndGet(): Unit
      closeFailure.foreach(throw _)

  test("releases the resource after the result is computed"):
    val resource = Tracked()
    assertEquals(resource.use(_.closed.get), 0)
    assertEquals(resource.closed.get, 1)

  test("releases the resource when the body throws"):
    val resource = Tracked()
    intercept[IllegalStateException](resource.use(_ => throw IllegalStateException("body")))
    assertEquals(resource.closed.get, 1)

  test("keeps the body's exception and suppresses the one from release"):
    val release = IllegalArgumentException("release")
    val thrown = intercept[IllegalStateException]:
      Tracked(Some(release)).use(_ => throw IllegalStateException("body"))
    assertEquals(thrown.getSuppressed.nn.toList, List(release))

  test("uses a given Releasable"):
    val released = ConcurrentLinkedQueue[String]()
    given Releasable[StringBuilder] = builder => released.add(builder.toString): Unit
    assertEquals(StringBuilder("a").use(_.length), 1)
    assertEquals(released.toString, "[a]")

  test("values that do not hold the resource leave the scope"):
    assertEquals(
      errors(
        """def data: String = StringReader("a").use(_.read().toString)
          |def outer(log: Log): Log^{log} = Res().use(_ => log)
          |def closure(log: Log): () ->{log} Log^{log} = Res().use(_ => () => log)
          |def parameter(res: Res^): Int = res.use(_.read())""".stripMargin,
      ),
      Nil,
    )

  for (name, body) <- List(
      "the resource" -> "def leak = Res().use(x => x)",
      "a closure over the resource" -> "def leak = Res().use(x => () => x.read())",
      "a Java resource" -> "def leak = StringReader(\"a\").use(x => x)",
      "the caller's exclusive reference" -> "def leak =\n  val res = Res()\n  res.use(_ => res)",
    )
  do
    test(s"$name cannot leave the scope"):
      assert(errors(body).nonEmpty)
