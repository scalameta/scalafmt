package org.scalafmt
package config

import org.scalafmt.rewrite.Imports

import metaconfig.{Conf, Configured}

class ScalafmtConfigTest extends SharedFunSuiteBase {

  test("project.matcher") {
    val config = ScalafmtConfig.fromHoconString(
      """|
         |project.excludeFilters = [
         |  "scalafmt-benchmarks/src/resources"
         |  "/sbt-test/"
         |  "bin/issue"
         |]
         |      """.stripMargin,
    ).get
    assert(config.project.matcher.matches("qux/Kazbar.scala"))
    assert(!config.project.matcher.matches("foo/sbt-test/src/main"))
  }

  test("file overrides") {
    val config = ScalafmtConfig.fromHoconString {
      """
        |newlines.source = fold
        |newlines.topLevelBodyIfMinStatements = [before,after]
        |fileOverride {
        |  "glob:**/src/test/scala/**" {
        |    newlines.source = unfold
        |    newlines.topLevelBodyIfMinStatements = []
        |  }
        |}
        |      """.stripMargin
    }.get
    val nlCfg1 = config.getConfigFor("/x/src/main/scala/foo.scala").get.newlines
    val nlCfg2 = config.getConfigFor("/x/src/test/scala/bar.scala").get.newlines
    assertEquals(nlCfg1.source, Newlines.fold)
    assertEquals(nlCfg2.source, Newlines.unfold)
    assertEquals(
      nlCfg1.topLevelBodyIfMinStatements,
      Seq(Newlines.before, Newlines.after),
    )
    assertEquals(nlCfg2.topLevelBodyIfMinStatements, Seq.empty)
  }

  test("align preset no override") {
    val config = ScalafmtConfig.fromHoconString(
      """|
         |align = none
         |align.stripMargin = true
         |      """.stripMargin,
    ).get
    // none was ignored
    assertEquals(config.align, Align(stripMargin = true))
  }

  test("align preset with override") {
    val config = ScalafmtConfig.fromHoconString(
      """
        |align.preset = none
        |align.stripMargin = true
      """.stripMargin,
    ).get
    assertEquals(config.align, Align.none.copy(stripMargin = true))
  }

  test("dialect override") {
    val config1 = ScalafmtConfig.fromHoconString(
      """|
         |runner.dialect = scala213
         |""".stripMargin,
    ).get
    assert(!config1.runner.getDialect.allowToplevelTerms)
    val config2 = ScalafmtConfig.fromHoconString(
      """|
         |runner.dialectOverride.allowToplevelTerms = true
         |runner.dialect = scala213
         |""".stripMargin,
    ).get
    assert(config2.runner.getDialect.allowToplevelTerms)
  }

  test("hasRewriteRules-and-withoutRewriteRules trailingCommas") {
    val config1 = ScalafmtConfig.fromHoconString(
      """|
         |runner.dialect = scala213
         |rewrite.trailingCommas = never
         |""".stripMargin,
    ).get
    assert(config1.hasRewrites)
    val config2 = config1.withoutRewrites
    assert(!config2.hasRewrites)
  }

  test("hasRewriteRules-and-withoutRewriteRules docstrings") {
    val config1 = ScalafmtConfig.fromHoconString(
      """|
         |runner.dialect = scala213
         |rewrite.trailingCommas = keep
         |docstrings.removeEmpty = true
         |""".stripMargin,
    ).get
    assert(config1.hasRewrites)
    val config2 = config1.withoutRewrites
    assert(!config2.hasRewrites)
  }

  test("convert") {
    ConfParsed.fromString {
      """|binPack.unsafeCallSite = false # callSite = never
         |indentOperator.topLevelOnly = true # exemptScope = oldTopLevel
         |newlines.alwaysBeforeMultilineDef = true # forceBeforeMultilineAssign = [{ scope = def }]
         |importSelectors = false # binPack.importSelectors = unfold
         |fileOverride {
         |  "pat1": "scala213"
         |  "pat2" {
         |    binPack.unsafeCallSite = true # callSite = always
         |  }
         |  "pat3" {
         |    importSelectors = true # binPack.importSelectors = fold
         |  }
         |}
         |""".stripMargin
    }.conf match {
      case Configured.Ok(value) => assertEquals(
          Conf.printHocon(ScalafmtConfig.decoder.convert(value)),
          """|binPack.callSite = Never
             |binPack.importSelectors = unfold
             |fileOverride.pat1 = "scala213"
             |fileOverride.pat2.binPack.callSite = Always
             |fileOverride.pat3.binPack.importSelectors = fold
             |indent.infix = [
             |  {
             |    exemptScope = [
             |      oldTopLevel
             |    ]
             |  }
             |]
             |newlines.forceBeforeMultilineAssign = [
             |  {
             |    scope = def
             |  }
             |]""".stripMargin,
        )
      case Configured.NotOk(err) => fail(err.msg)
    }
  }

  Seq(
    """align.tokens = [{code = "=", owners = [{}]}]""",
    "rewrite.insertBraces.overrideFor = [{owner = [{}]}]",
    "rewrite.scala3.optionalBraces.insert.owners.exclude = [{}]",
    "indent.contCtrlKeywords.include = [{}]",
    "indent.contCtrlKeywords.include = [{ fields { elsep = absent } }]",
  ).foreach(conf =>
    test(s"tree pattern must not be empty: $conf")(
      ScalafmtConfig.fromHoconString(conf) match {
        case Configured.Ok(_) => fail("expected an error")
        case Configured.NotOk(err) =>
          assert(clue(err.msg).contains("tree pattern must set regex or parents"))
      },
    ),
  )

  test("indent.contCtrlKeywords: patterns beside indent.yieldKeyword") {
    ScalafmtConfig.fromHoconString(
      """|indent.yieldKeyword = false
         |indent.contCtrlKeywords.include = [
         |  { regex = "^Term\\.If$", fields { elsep = absent } }
         |  { regex = "^Term\\.While$" }
         |]
         |""".stripMargin,
    ) match {
      case Configured.Ok(x) =>
        assertEquals(x.indent.yieldKeyword, false)
        assertEquals(
          x.indent.contCtrlKeywords,
          TreePatterns.Filter(include =
            TreePatterns(Seq(
              TreePattern(
                regex = Some("^Term\\.If$"),
                fields = Map("elsep" -> TreePattern.Field.absent),
              ),
              TreePattern(regex = Some("^Term\\.While$")),
            )),
          ),
        )
      case Configured.NotOk(err) => fail(err.msg)
    }
  }

  test("indent.contCtrlKeywords: a list instead of include and exclude")(
    ScalafmtConfig.fromHoconString(
      """indent.contCtrlKeywords = [{ regex = "^Term\\.If$" }]""",
    ) match {
      case Configured.Ok(_) => fail("expected an error")
      case Configured.NotOk(err) =>
        assert(clue(err.msg).contains("Type mismatch"))
    },
  )

  Seq("false" -> "Type mismatch", "none" -> "present").foreach {
    case (value, msg) => test(s"tree pattern fields: elsep = $value") {
        val conf = "rewrite.scala3.optionalBraces.insert.owners.exclude = " +
          s"[{ fields { elsep = $value } }]"
        ScalafmtConfig.fromHoconString(conf) match {
          case Configured.Ok(_) => fail("expected an error")
          case Configured.NotOk(err) => assert(clue(err.msg).contains(msg))
        }
      }
  }

  for {
    source <- Seq("fold", "unfold")
    param <- Seq("beforeBody", "keywordAfterCurly")
  } test(s"newlines.$param = keep with newlines.source = $source")(
    ScalafmtConfig.fromHoconString(
      s"newlines.source = $source\nnewlines.$param = keep",
    ) match {
      case Configured.Ok(_) => fail("expected an error")
      case Configured.NotOk(err) =>
        assert(clue(err.msg).contains(s"newlines.$param=keep"))
    },
  )

  for {
    source <- Seq("fold", "unfold")
    style <- Seq("keep", "none")
  } test(
    s"newlines.infix.termSite.style = $style with newlines.source = $source",
  )(
    ScalafmtConfig.fromHoconString(
      s"newlines.source = $source\nnewlines.infix.termSite.style = $style",
    ) match {
      case Configured.Ok(_) => fail("expected an error")
      case Configured.NotOk(err) =>
        assert(clue(err.msg).contains("newlines.infix.XXX.style is keep or none; reduce maxCountPerFileForKeep or maxCountPerFile instead"))
    },
  )

  // the output, or the configuration error
  private def formatWithInsertBraces(endMarkerInsert: String): String =
    ScalafmtConfig.fromHoconString(
      s"""|runner.dialect = scala3
          |rewrite.insertBraces.minLines = 2
          |rewrite.scala3.endMarker.insert.$endMarkerInsert
          |""".stripMargin,
    ) match {
      case Configured.Ok(style) => Scalafmt.format(
          """|object a:
             |  def g(xs: List[List[Int]]): Unit = {
             |    for (x <- xs)
             |      x.foreach { y =>
             |        step(y)
             |
             |        log(y)
             |      }
             |    done()
             |  }
             |""".stripMargin,
          style,
        ).get
      case Configured.NotOk(err) => err.msg
    }

  Seq(
    "blankGaps.min = 1" ->
      "can't use: [\n\trewrite.insertBraces.settings.minBreaks != 0 && rewrite.scala3.endMarker.insert.enabled\n]",
    "blankGaps.min = 0" ->
      "can't use: [\n\trewrite.insertBraces.settings.minBreaks != 0 && rewrite.scala3.endMarker.insert.enabled\n]",
    "breaks.min = 0" ->
      "can't use: [\n\trewrite.insertBraces.settings.minBreaks != 0 && rewrite.scala3.endMarker.insert.enabled\n]",
  ).foreach { case (endMarkerInsert, expected) =>
    test(s"rewrite.insertBraces with endMarker.insert.$endMarkerInsert")(
      assertEquals(formatWithInsertBraces(endMarkerInsert), expected),
    )
  }

  {
    import Newlines.{BeforeAssign, BeforeAssignScope}

    def read(conf: String) = ScalafmtConfig.fromHoconString(conf).get.newlines

    Seq(
      "forceBeforeMultilineAssign = never" -> "forceBeforeMultilineAssign = []",
      "forceBeforeMultilineAssign = anyMember" ->
        "forceBeforeMultilineAssign = [{ scope = anyMember }]",
      "alwaysBeforeMultilineDef = false" -> "forceBeforeMultilineAssign = []",
      "forceBeforeAssign = Never" -> "forceBeforeAssign = []",
    ).foreach { case (conf, converted) =>
      test(s"newlines.$conf, converted") {
        def parse(value: String) = ConfParsed.fromString(s"newlines.$value")
          .conf.get
        assertEquals(
          Conf.printHocon(ScalafmtConfig.decoder.convert(parse(conf))),
          Conf.printHocon(parse(converted)),
        )
      }
    }

    Seq(
      "" -> Seq(BeforeAssign(BeforeAssignScope.`def`)),
      "newlines.forceBeforeMultilineAssign = null" ->
        Seq(BeforeAssign(BeforeAssignScope.`def`)),
      "newlines.forceBeforeMultilineAssign = []" -> Nil,
    ).foreach { case (conf, expected) =>
      test(s"newlines.beforeMultilineDef = unfold, $conf")(assertEquals(
        read(s"newlines.beforeMultilineDef = unfold\n$conf")
          .beforeMultilineAssign,
        expected,
      ))
    }

    test("newlines.forceBeforeMultilineAssign: printed, read back") {
      val newlines = read(
        """|newlines.forceBeforeMultilineAssign = [
           |  { scope = def }
           |  { body = [{ regex = "^Term.If$" }] }
           |]""".stripMargin,
      )
      val ifExpr = TreePatterns(Seq(TreePattern(Some("^Term.If$"))))
      assertEquals(
        newlines.beforeMultilineAssign,
        Seq(
          BeforeAssign(BeforeAssignScope.`def`),
          BeforeAssign(BeforeAssignScope.any, ifExpr),
        ),
      )
      val param = "forceBeforeMultilineAssign"
      val written = Newlines.codec.write(newlines) match {
        case x: Conf.Obj => x.field(param).get
        case x => fail(s"expected an object: $x")
      }
      val printed = Conf
        .printHocon(Conf.Obj("newlines" -> Conf.Obj(param -> written)))
      assertEquals(read(printed), newlines)
    }
  }

  Seq(
    "foo" -> "Invalid 'foo'; expected one of: any, def, anymember, topmember",
    "[def, { scope = any }]" ->
      "found    : String (value: \"def\")\n  expected : Object",
    "[{ scope = def, foo = 1 }]" -> "found option 'foo' which wasn't expected",
  ).foreach { case (value, error) =>
    val conf = s"newlines.forceBeforeMultilineAssign = $value"
    test(conf)(ScalafmtConfig.fromHoconString(conf) match {
      case Configured.Ok(_) => fail("expected an error")
      case Configured.NotOk(err) => assert(err.msg.contains(error), err.msg)
    })
  }

  Seq(
    "newlines.alwaysBeforeElseAfterCurlyIf = true" -> Newlines.unfold,
    "newlines.alwaysBeforeElseAfterCurlyIf = false" -> Newlines.keep,
    "newlines.source = fold\nnewlines.alwaysBeforeElseAfterCurlyIf = false" ->
      Newlines.fold,
  ).foreach { case (conf, expected) =>
    test(conf)(assertEquals(
      ScalafmtConfig.fromHoconString(conf).get.newlines.getKeywordAfterCurly,
      expected,
    ))
  }

  Seq(
    "" -> Newlines.keep,
    "newlines.source = keep" -> Newlines.keep,
    "newlines.source = fold" -> Newlines.fold,
    "newlines.source = unfold" -> Newlines.fold,
  ).foreach { case (conf, expected) =>
    test(s"newlines.keywordAfterCurly default: $conf")(assertEquals(
      ScalafmtConfig.fromHoconString(conf).get.newlines.getKeywordAfterCurly,
      expected,
    ))
  }

  Seq(
    "" -> Nil,
    "runner.ignoreWarnings = false" -> Nil,
    "runner.ignoreWarnings = no" -> Nil,
    "runner.ignoreWarnings = off" -> Nil,
    "runner.ignoreWarnings = \"false\"" -> Nil,
    "runner.ignoreWarnings = []" -> Nil,
    "runner.ignoreWarnings = true" -> Seq(FailureKind.parse, FailureKind.format),
    "runner.ignoreWarnings = yes" -> Seq(FailureKind.parse, FailureKind.format),
    "runner.ignoreWarnings = on" -> Seq(FailureKind.parse, FailureKind.format),
    "runner.ignoreWarnings = \"true\"" ->
      Seq(FailureKind.parse, FailureKind.format),
    "runner.ignoreWarnings = [parse]" -> Seq(FailureKind.parse),
    "runner.ignoreWarnings = [parse, format]" ->
      Seq(FailureKind.parse, FailureKind.format),
    "runner.ignoreWarnings = all" -> Seq(FailureKind.parse, FailureKind.format),
  ).foreach { case (conf, expected) =>
    test(s"runner.ignoreWarnings decoded: $conf")(assertEquals(
      ScalafmtConfig.fromHoconString(conf).get.runner.ignoreWarnings,
      expected,
    ))
  }

  test("runner.ignoreWarnings with an unknown value")(
    ScalafmtConfig.fromHoconString("runner.ignoreWarnings = [foo]") match {
      case x: Configured.NotOk =>
        assert(clue(x.error.msg).contains("Invalid 'foo'"))
      case x => fail(s"expected an error: $x")
    },
  )

  Seq("true", "yes").foreach(value =>
    test(s"convert runner.ignoreWarnings = $value") {
      val conf = ConfParsed.fromString(s"runner.ignoreWarnings = $value").conf
      assertEquals(
        conf.map(x => Conf.printHocon(ScalafmtConfig.decoder.convert(x))),
        Configured.Ok(
          """|runner.ignoreWarnings = [
             |  parse
             |  format
             |]""".stripMargin,
        ),
      )
    },
  )

  Seq(
    "runner.ignoreWarnings = true" ->
      Some(Right(Seq(FailureKind.parse, FailureKind.format))),
    "runner.ignoreWarnings = [parse]" -> Some(Right(Seq(FailureKind.parse))),
    "runner.ignoreWarnings = all" ->
      Some(Right(Seq(FailureKind.parse, FailureKind.format))),
    "" -> None,
  ).foreach { case (conf, expected) =>
    test(s"ConfParsed.ignoreWarnings: $conf")(
      assertEquals(ConfParsed.fromString(conf).ignoreWarnings, expected),
    )
  }

  test("ConfParsed.ignoreWarnings with an unknown value")(
    ConfParsed.fromString("runner.ignoreWarnings = [foo]")
      .ignoreWarnings match {
      case Some(Left(msg)) => assert(clue(msg).contains("Invalid 'foo'"))
      case x => fail(s"expected an error: $x")
    },
  )

  Seq(Seq(FailureKind.parse) -> Conf.Lst(Conf.Str("parse")), Nil -> Conf.Lst(Nil))
    .foreach { case (value, expected) =>
      test(s"runner.ignoreWarnings encoded: $value") {
        val runner = RunnerSettings.default.copy(ignoreWarnings = value)
        RunnerSettings.encoder.write(runner) match {
          case x: Conf.Obj =>
            assertEquals(x.field("ignoreWarnings"), Some(expected))
          case x => fail(s"expected an object: $x")
        }
      }
    }

  test("runner.ignoreWarnings in fileOverride") {
    val config = ScalafmtConfig.fromHoconString(
      """|fileOverride {
         |  "glob:**/x.scala" {
         |    runner.ignoreWarnings = [parse]
         |  }
         |}
         |""".stripMargin,
    ).get
    assertEquals(config.runner.ignoreWarnings, Nil)
    assertEquals(
      config.getConfigFor("/a/x.scala").get.runner.ignoreWarnings,
      Seq(FailureKind.parse),
    )
  }

  Seq(
    ("none", Imports.RemoveRedundantSelectors.none, "none"),
    ("false", Imports.RemoveRedundantSelectors.none, "none"),
    ("all", Imports.RemoveRedundantSelectors.all, "all"),
    ("true", Imports.RemoveRedundantSelectors.all, "all"),
    ("some", Imports.RemoveRedundantSelectors.some, "some"),
  ).foreach { case (value, decoded, printed) =>
    test(s"rewrite.imports.removeRedundantSelectors = $value") {
      val conf = s"rewrite.imports.removeRedundantSelectors = $value"
      val imports = ScalafmtConfig.fromHoconString(conf).get.rewrite.imports
      assertEquals(imports.removeRedundantSelectors, decoded)
      Imports.Settings.codec.write(imports) match {
        case x: Conf.Obj => assertEquals(
            x.field("removeRedundantSelectors"),
            Some(Conf.Str(printed)),
          )
        case x => fail(s"expected an object: $x")
      }
    }
  }

}
