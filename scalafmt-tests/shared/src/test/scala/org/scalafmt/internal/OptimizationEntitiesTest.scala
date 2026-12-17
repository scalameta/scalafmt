package org.scalafmt.internal

import org.scalafmt.config.ScalafmtConfig

import scala.meta.*

class OptimizationEntitiesTest extends munit.FunSuite {

  // braces go around a sole stat only if its span reaches maxColumn
  private val insert =
    """|maxColumn = 5
       |rewrite.scala3.optionalBraces.enabled = true
       |rewrite.scala3.optionalBraces.insert.span.min = 1
       |""".stripMargin

  // whether the sole stat of the last one-stat block starts a statement
  private def isStatementStart(code: String, cfg: String = ""): Boolean = {
    val style = ScalafmtConfig.fromHoconString("runner.dialect = scala3\n" + cfg)
      .get
    val tree = style.runner.parse(Input.String(code)).get
    val stat = tree.collect {
      case t: Term.Block if t.stats.lengthCompare(1) == 0 => t.stats.head
    }.last
    val ops = new FormatOps(tree, style)
    ops.optimizationEntities.isStatementStart(ops.tokens.getHead(stat).idx)
  }

  private val returnWithComment =
    """|object a:
       |  def f: Boolean =
       |    return
       |      s != c
       |      // c
       |""".stripMargin

  private val colonArgument =
    """|object a:
       |  def f =
       |    locally:
       |      if (c) a else b
       |""".stripMargin

  test("comment-made block after return")(
    assertEquals(isStatementStart(returnWithComment), false),
  )

  test("colon argument")(assertEquals(isStatementStart(colonArgument), false))

  test("colon argument, inserting braces")(
    assertEquals(isStatementStart(colonArgument, insert), true),
  )

  test("comment-made block after then, inserting braces") {
    val code =
      """|object a:
         |  def f =
         |    if c then
         |      g(x, y)
         |      // c
         |    else h
         |""".stripMargin
    assertEquals(isStatementStart(code, insert), true)
  }

  test("braced argument") {
    val code =
      """|object a:
         |  def f =
         |    locally {
         |      if (c) a else b
         |    }
         |""".stripMargin
    assertEquals(isStatementStart(code), true)
  }

  test("braced block in parentheses, a comment line after its stat") {
    val code =
      """|object a:
         |  val x =
         |    ({
         |      if (c) a
         |      else b
         |      // c
         |    })
         |""".stripMargin
    assertEquals(isStatementStart(code), true)
  }

  test("braced block, braces removed") {
    val code =
      """|object a:
         |  def f = {
         |    g
         |  }
         |""".stripMargin
    val cfg = "rewrite.rules = [RedundantBraces]"
    assertEquals(isStatementStart(code, cfg), false)
  }

}
