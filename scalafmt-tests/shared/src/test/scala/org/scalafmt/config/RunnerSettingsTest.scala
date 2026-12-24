package org.scalafmt
package config

import scala.meta.*

class RunnerSettingsTest extends SharedFunSuiteBase {
  test("sbt dialect supports trailing commas")(
    RunnerSettings.sbt.getDialect(
      """|
         |lazy
         |val x = project(
         |  a,
         |
         |
         |  b,
         |)
         |        """.stripMargin,
    ).parse[Source].get,
  )

  test("source parser: a comment in the tree") {
    val tree = RunnerSettings.default.parse(Input.String("object a // c\n")).get
    assertEquals(tree.structure.contains("// c"), false)
  }
}
