package org.scalafmt

import org.scalafmt.config.ScalafmtConfig
import org.scalafmt.util.HasTests

class RangeTest extends SharedFunSuiteBase {
  test("range preserves indent") {
    val original =
      """|object a {
         |val x = 1
         |val y = 2
         |}
         |      """.stripMargin
    val expected =
      """|object a {
         |val x = 1
         |  val y = 2
         |}
         |      """.stripMargin
    val obtained = Scalafmt
      .format(original, HasTests.unitTest40, range = Set(Range(2, 2).inclusive))
      .get
    assertNoDiff(obtained, expected)
  }

  test("inserted braces outside the range") {
    val style = ScalafmtConfig.fromHoconString(
      """|maxColumn = 40
         |runner.dialect = scala3
         |rewrite.scala3.optionalBraces.enabled = true
         |rewrite.scala3.optionalBraces.insert.span.min = 1
         |""".stripMargin,
    ).get
    val original =
      """|object a {
         |  def f(c: Boolean) =
         |    if c then
         |      ggggggggggggggggggg(xxxxxxxxx, yyyyyyyyyyyy)
         |    else
         |      ggggggggggggggggggg(xxxxxxxxx, yyyyyyyyyyyy)
         |    i
         |}
         |""".stripMargin
    val expected =
      """|object a {
         |  def f(c: Boolean) = {
         |    if c then {
         |      ggggggggggggggggggg(xxxxxxxxx, yyyyyyyyyyyy) }
         |    else
         |    {
         |      ggggggggggggggggggg(xxxxxxxxx, yyyyyyyyyyyy)
         |    }
         |    i }
         |}
         |""".stripMargin
    val obtained = Scalafmt
      .format(original, style, range = Set(Range(0, 0).inclusive)).get
    assertNoDiff(obtained, expected)
  }

  test("dangling paren converted inside and outside the range") {
    val style = ScalafmtConfig.fromHoconString(
      """|maxColumn = 40
         |runner.dialect = scala3
         |rewrite.scala3.convertToNewSyntax = true
         |rewrite.scala3.optionalBraces.enabled = true
         |rewrite.scala3.optionalBraces.insert.span.min = 1
         |""".stripMargin,
    ).get
    val original =
      """|object a {
         |  if (
         |    aaaaaaaaaaaaaaaa && bbbbbbbbbbbbbbbbbbbbbbbbb
         |  ) f()
         |  if (
         |    aaaaaaaaaaaaaaaa && bbbbbbbbbbbbbbbbbbbbbbbbb
         |  ) f()
         |}
         |""".stripMargin
    val expected =
      """|object a {
         |  if {
         |    aaaaaaaaaaaaaaaa && bbbbbbbbbbbbbbbbbbbbbbbbb
         |  } then f()
         |  if {
         |    aaaaaaaaaaaaaaaa && bbbbbbbbbbbbbbbbbbbbbbbbb
         |  }
         |  then f()
         |}
         |""".stripMargin
    val obtained = Scalafmt
      .format(original, style, range = Set(Range(1, 3).inclusive)).get
    assertNoDiff(obtained, expected)
  }

  test("inserted brace after a comment outside the range") {
    val style = ScalafmtConfig.fromHoconString(
      """|runner.dialect = scala3
         |rewrite.scala3.optionalBraces.enabled = true
         |rewrite.scala3.optionalBraces.insert.blankGaps.min = 1
         |""".stripMargin,
    ).get
    val original =
      """|object a:
         |  def f(c: Boolean) =
         |    if c then
         |      g(1)
         |
         |    else
         |      h(1)
         |
         |      h(2) // h(3)
         |""".stripMargin
    val expected =
      """|object a {
         |  def f(c: Boolean) =
         |    if c then
         |      g(1)
         |
         |    else
         |
         |    {
         |      h(1)
         |
         |      h(2) // h(3)
         |
         |    }
         |}
         |""".stripMargin
    val obtained = Scalafmt
      .format(original, style, range = Set(Range(0, 0).inclusive)).get
    assertNoDiff(obtained, expected)
  }

  test("import rename converted outside the range, align.loose") {
    val style = ScalafmtConfig.fromHoconString(
      """|runner.dialect = scala212source3
         |align.preset = more
         |align.loose = 1
         |rewrite.scala3.convertToNewSyntax = true
         |rewrite.rules = [Imports]
         |rewrite.imports.sort = ascii
         |""".stripMargin,
    ).get
    val original =
      """|import a.{b => zz} // one
         |
         |object  x
         |""".stripMargin
    val expected =
      """|import a.b as zz // one
         |
         |object x
         |""".stripMargin
    val obtained = Scalafmt
      .format(original, style, range = Set(Range(2, 2).inclusive)).get
    assertNoDiff(obtained, expected)
  }

  test("import rename converted and moved out of the range, align.loose") {
    val style = ScalafmtConfig.fromHoconString(
      """|runner.dialect = scala212source3
         |align.preset = more
         |align.loose = 1
         |rewrite.scala3.convertToNewSyntax = true
         |rewrite.rules = [Imports]
         |rewrite.imports.sort = ascii
         |rewrite.imports.groups = [[".*"]]
         |""".stripMargin,
    ).get
    val original =
      """|import b.{c => zz} // one
         |import a.d
         |
         |object  x
         |""".stripMargin
    val expected =
      """|import a.d
         |import b.c as zz // one
         |
         |object  x
         |""".stripMargin
    val obtained = Scalafmt
      .format(original, style, range = Set(Range(0, 0).inclusive)).get
    assertNoDiff(obtained, expected)
  }
}
