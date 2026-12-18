//> using target.platform jvm

package halotukozak.commons

import language.experimental.captureChecking
import language.experimental.separationChecking

import dotty.tools.dotc.Driver
import dotty.tools.dotc.reporting.{Diagnostic, StoreReporter}

import java.nio.file.Files

// munit's `compileErrors` stops after the typer, and capture checking runs later: these snippets go through the whole
// compiler instead
class RaiseCaptureTest extends munit.FunSuite:

  private def compile(body: String): List[Diagnostic] =
    val src = Files.createTempFile("raise-capture-", ".scala").nn
    val out = Files.createTempDirectory("raise-capture-out-").nn
    object reporter extends StoreReporter(null, fromTyperState = false):
      def errors: List[Diagnostic] =
        if infos == null then Nil else infos.nn.toList.filter(_.isInstanceOf[Diagnostic.Error])
    Files.writeString(
      src,
      s"""import language.experimental.captureChecking
         |import halotukozak.commons.raise.*
         |
         |$body
         |""".stripMargin,
    )
    val classpath = sys.props.getOrElse("java.class.path", "").nn
    new Driver()
      .process(caps.freeze(Array("-classpath", classpath, "-d", out.toString, src.toString)), reporter, null): Unit
    reporter.errors

  test("a raise used inside its scope compiles"):
    assertEquals(compile("def ok: Option[Int] = option { raise(); 1 }").map(_.message), Nil)

  test("a raise cannot escape its scope in a closure"):
    val errors = compile("def leak: Option[() -> Nothing] = option { () => raise() }")
    assert(errors.exists(_.message.contains("cannot flow into capture set")), errors.map(_.message))

  test("a raise cannot escape `either` in a closure"):
    val errors = compile("def leak: Either[String, () -> Nothing] = either { () => raise(\"boom\") }")
    assert(errors.exists(_.message.contains("cannot flow into capture set")), errors.map(_.message))

  test("catchToNull around a raise compiles"):
    val errors = compile(
      """import halotukozak.commons.{catchToNull, apply}
        |def ok: Option[Int] = option { catchToNull[NumberFormatException]("x".toInt); raise(); 1 }
        |def okEither: Either[String, Int] = either { catchToNull[RuntimeException](raise("boom")); 1 }""".stripMargin,
    )
    assertEquals(errors.map(_.message), Nil)

  test("catchToNull infers the result type and keeps it nullable"):
    val errors = compile(
      """import halotukozak.commons.{catchToNull, apply, Maybe}
        |def ok: Maybe[Int] = catchToNull[NumberFormatException]("1".toInt)
        |def bad: Int = catchToNull[NumberFormatException]("1".toInt)""".stripMargin,
    )
    assertEquals(errors.size, 1, errors.map(_.message))

  test("a raise cannot escape through catchToNull in a closure"):
    val errors = compile(
      """import halotukozak.commons.{catchToNull, apply}
        |def leak: Option[() -> Nothing] = option { catchToNull[RuntimeException](() => raise()) }""".stripMargin,
    )
    assert(errors.exists(_.message.contains("cannot flow into capture set")), errors.map(_.message))

  test("catchToNull rejects a type that is not a Throwable"):
    val errors = compile(
      """import halotukozak.commons.{catchToNull, apply}
        |def bad = catchToNull[String](1)""".stripMargin,
    )
    assert(errors.nonEmpty)
