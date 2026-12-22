package org.scalafmt
package config

import scala.meta.*

class TreePatternTest extends SharedFunSuiteBase {

  import TreePattern.Field.{absent, present}

  private def parse(code: String): Tree =
    dialects.Scala3(code).parse[Stat].get match {
      case t: Defn.Def => t.body
      case t => t
    }

  // each field that a pattern may specify, with the value of its accessor
  private def namedFields(tree: Tree): Seq[(String, Any)] = tree match {
    case t: Term.If =>
      Seq("cond" -> t.cond, "thenp" -> t.thenp, "elsep" -> t.elsep)
    case t: Term.Try => Seq(
        "expr" -> t.expr,
        "catchClause" -> t.catchClause,
        "finallyp" -> t.finallyp,
      )
    case t: Term.TryWithHandler =>
      Seq("expr" -> t.expr, "catchp" -> t.catchp, "finallyp" -> t.finallyp)
    case t: Term.While => Seq("expr" -> t.expr, "body" -> t.body)
    case t: Term.For => Seq("enumsBlock" -> t.enumsBlock, "body" -> t.body)
    case t: Term.ForYield => Seq("enumsBlock" -> t.enumsBlock, "body" -> t.body)
    case t => fail(s"no fields listed for ${t.productPrefix}")
  }

  Seq(
    "def f = if (c) a else b",
    "def f = try a catch { case _ => b } finally c",
    "def f = try a catch h finally c",
    "def f = while (c) a",
    "def f = for (x <- xs) a",
    "def f = for (x <- xs) yield a",
  ).foreach(code =>
    test(s"productFields and productElement agree: $code") {
      val tree = parse(code)
      val fields = tree.productFields
      namedFields(tree).foreach { case (name, value) =>
        val idx = fields.indexOf(name)
        assertNotEquals(idx, -1, s"$name in $fields")
        assertEquals(tree.productElement(idx), value, name)
      }
    },
  )

  test("the parser's stand-in for a missing else covers no token")(
    parse("def f = if (c) a") match {
      case t: Term.If =>
        assertEquals(t.elsep.structure, "Lit.Unit()")
        assertEquals(t.elsep.pos.isEmpty, true)
      case t => fail(s"not an if: ${t.structure}")
    },
  )

  Seq(
    ("elsep", present, "def f = if (c) a else b", true),
    ("elsep", present, "def f = if (c) a", false),
    ("elsep", absent, "def f = if (c) a", true),
    ("elsep", absent, "def f = if (c) a else b", false),
    ("elsep", present, "def f = if (c) a else ()", true),
    ("elsep", absent, "def f = if (c) a else ()", false),
    ("finallyp", present, "def f = try a finally c", true),
    ("finallyp", absent, "def f = try a catch { case _ => b }", true),
    ("catchClause", present, "def f = try a finally c", false),
    ("catchClause", present, "def f = try a catch { case _ => b }", true),
    ("elsep", absent, "def f = while (c) a", true),
    ("elsep", present, "def f = while (c) a", false),
  ).foreach { case (field, presence, code, expected) =>
    test(s"fields { $field = $presence }: $code") {
      val pattern = TreePattern(fields = Map(field -> presence))
      assertEquals(pattern.getMatcher.matches(parse(code)), expected)
    }
  }

  test("fields with regex: both must match") {
    val pattern =
      TreePattern(regex = Some("^Term\\.If$"), fields = Map("elsep" -> absent))
    assertEquals(pattern.getMatcher.matches(parse("def f = if (c) a")), true)
    assertEquals(pattern.getMatcher.matches(parse("def f = while (c) a")), false)
  }

}
