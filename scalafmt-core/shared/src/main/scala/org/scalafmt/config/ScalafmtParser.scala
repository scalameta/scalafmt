package org.scalafmt.config

import scala.meta.*
import scala.meta.inputs.Input
import scala.meta.parsers.{Parse, Parsed, ParserOptions}

import metaconfig.ConfCodecEx

sealed class ScalafmtParser(val parse: Parse[? <: Tree])

object ScalafmtParser {
  case object Case extends ScalafmtParser(Parse.parseCase)
  case object Stat extends ScalafmtParser(Parse.parseStat)
  case object Source extends ScalafmtParser(SourceParser)

  implicit val codec: ConfCodecEx[ScalafmtParser] = ConfCodecEx
    .oneOf[ScalafmtParser](Case, Stat, Source)

  private object SourceParser extends Parse[Tree] {
    override def apply(input: Input, dialect: Dialect): Parsed[Tree] =
      getParser(input)(input, dialect)

    override def apply(
        input: Input,
    )(implicit dialect: Dialect, options: ParserOptions): Parsed[Tree] =
      getParser(input)(input)

    private def getParser(input: Input): Parse[? <: Tree] = {
      val isAmmonite = input.isInstanceOf[Input.Ammonite]
      if (isAmmonite) Parse.parseAmmonite else Parse.parseSource
    }
  }
}
