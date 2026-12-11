package org.scalafmt.cli

import org.scalafmt.dynamic.exceptions.{PositionExceptionImpl, RangePosition}

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.file.Paths

import FileTestOps.*
import munit.FunSuite

class ScalafmtCliReporterTest extends FunSuite {

  private val file = Paths.get("foo.scala")

  private val parseError = PositionExceptionImpl(
    file,
    "object A {",
    "short",
    "long",
    RangePosition(0, 0, 0, 0, 0, 0),
    null,
  )

  private val reports: Seq[ScalafmtCliReporter => ExitCode] = Seq(
    _.fail(parseError)(file),
    _.fail(new RuntimeException("outer", parseError))(file),
    _.fail(new RuntimeException("boom"))(file),
    reporter => {
      reporter.error(file, "msg")
      reporter.getExitCode
    },
  )

  private def outcomes(conf: String): Seq[(ExitCode, Boolean)] = reports
    .map { report =>
      val err = new ByteArrayOutputStream()
      val options = baseCliOptions.copy(
        configStr = Some(conf),
        common = baseCliOptions.common.copy(err = new PrintStream(err)),
      )
      val exit = report(new ScalafmtCliReporter(options))
      (exit, err.size() != 0)
    }

  private def check(obtained: Seq[(ExitCode, Boolean)])(expected: ExitCode*)(
      implicit loc: munit.Location,
  ): Unit = assertEquals(obtained, expected.map(x => (x, !x.isOk)))

  test("ignoreWarnings unset") {
    def obtained = outcomes("")
    check(obtained)(
      ExitCode.ParseError,
      ExitCode.ParseError,
      ExitCode.UnexpectedError,
      ExitCode.UnexpectedError,
    )
  }

  test("ignoreWarnings = true") {
    def obtained = outcomes("runner.ignoreWarnings = true")
    check(obtained)(ExitCode.Ok, ExitCode.Ok, ExitCode.Ok, ExitCode.Ok)
  }

  test("ignoreWarnings = [parse]") {
    def obtained = outcomes("runner.ignoreWarnings = [parse]")
    check(obtained)(
      ExitCode.Ok,
      ExitCode.Ok,
      ExitCode.UnexpectedError,
      ExitCode.UnexpectedError,
    )
  }

  test("ignoreWarnings = [format]") {
    def obtained = outcomes("runner.ignoreWarnings = [format]")
    check(obtained)(
      ExitCode.ParseError,
      ExitCode.ParseError,
      ExitCode.Ok,
      ExitCode.Ok,
    )
  }

}
