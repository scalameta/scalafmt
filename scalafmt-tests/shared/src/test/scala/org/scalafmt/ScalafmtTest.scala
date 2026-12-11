package org.scalafmt

import org.scalafmt.config.{FormatEvent, ScalafmtConfig}

import org.scalameta.logger

class ScalafmtTest extends SharedFunSuiteBase {
  def check(
      original: String,
      expected: String,
      config: ScalafmtConfig = ScalafmtConfig.default,
  )(implicit loc: munit.Location): Unit =
    test(logger.revealWhitespace(original).take(30)) {
      val obtained = Scalafmt.formatCode(original, config).get
      if (obtained != expected) logger.elem(obtained)
      assertEquals(obtained, expected)
    }
  check(
    """|
       |object A    {  println   ("HELLO!"  )  }
       |
       |
       |// comment
       |      """.stripMargin,
    """|object A { println("HELLO!") }
       |
       |// comment
       |""".stripMargin,
  )
  check(
    """|object A {
       |  val x = 2
       |  val xx = 3
       |}
       |    """.stripMargin,
    """|object A {
       |  val x  = 2
       |  val xx = 3
       |}
       |""".stripMargin,
    config.ScalafmtConfig.defaultWithAlign,
  )
  check(
    """|object A { function(aaaaaaaa, bbbbbbbbbb, ddddd(eeeeeeeeee, fffffff, gggggggg)) }
       |    """.stripMargin,
    """|object A {
       |  function(
       |    aaaaaaaa,
       |    bbbbbbbbbb,
       |    ddddd(eeeeeeeeee, fffffff, gggggggg)
       |  )
       |}
       |""".stripMargin,
    config.ScalafmtConfig.default.copy(maxColumn = 40),
  )

  test("formatCode with an event callback that throws") {
    object Crash extends RuntimeException("crash")
    val style = ScalafmtConfig.default
    val runner = style.runner.copy(eventCallback = {
      case _: FormatEvent.CreateFormatOps => throw Crash
      case _ =>
    })
    def load() = Scalafmt.formatCode("object A", style.copy(runner = runner))
    assertEquals(load().formatted, Formatted.Failure(Crash))
  }

  test("formatCode with a file override and an event callback that throws") {
    object Crash extends RuntimeException("crash")
    val style = ScalafmtConfig.fromHoconString(
      """|fileOverride {
         |  "glob:**/A.scala" { maxColumn = 40 }
         |}""".stripMargin,
    ).get
    val runner = style.runner.copy(eventCallback = {
      case _: FormatEvent.CreateFormatOps => throw Crash
      case _ =>
    })
    def load() = Scalafmt
      .formatCode("object A", style.copy(runner = runner), filename = "A.scala")
    assertEquals(load().config.maxColumn, 40)
  }

}
