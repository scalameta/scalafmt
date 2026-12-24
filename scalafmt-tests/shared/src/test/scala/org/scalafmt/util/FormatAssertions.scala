package org.scalafmt.util

import org.scalafmt.Error.{FormatterChangedAST, FormatterOutputDoesNotParse}
import org.scalafmt.Scalafmt
import org.scalafmt.config.RunnerSettings

import org.scalameta.logger
import scala.meta.internal.inputs.*
import scala.meta.parsers.{Parse, ParseException, ParserOptions}
import scala.meta.testkit.StructurallyEqual
import scala.meta.{Dialect, Tree}

import java.io.ByteArrayInputStream

import munit.diff.Diff

trait FormatAssertions {

  private implicit val parserOptions: ParserOptions = ParserOptions.default
    .withCaptureComments(false)

  def assertFormatPreservesAst(
      filename: String,
      original: String,
      obtained: String,
      runner: RunnerSettings,
  ): Unit = assertFormatPreservesAst(filename, original, obtained)(
    runner.getParser,
    runner.getDialectForParser,
  )

  def assertFormatPreservesAst[T <: Tree](
      filename: String,
      original: String,
      obtained: String,
  )(implicit ev: Parse[T], dialect: Dialect): Unit = {
    import scala.meta.*
    def parse(code: String) = ev(Scalafmt.toInput(code, filename))
    parse(original) match {
      case Parsed.Error(pos, message, _) =>
        val msgWithPos = pos.formatMessage("error", message)
        val error = s"original does not parse ($msgWithPos) [$filename]"
        logger.debug(error)
        throw FormatterOutputDoesNotParse(error, pos.startLine)
      case Parsed.Success(originalParsed) => parse(obtained) match {
          case Parsed.Success(obtainedParsed) =>
            StructurallyEqual(originalParsed, obtainedParsed).left
              .foreach(diff => throw FormatterChangedAST(diff.toString, obtained))
          case Parsed.Error(pos, _, details: ParseException) =>
            throw FormatterOutputDoesNotParse(
              parseException2Message(details, obtained),
              pos.startLine,
            )
          case _ =>
        }
      case _ =>
    }
  }

  def formatAst(ast: String): String = {
    import scala.sys.process.*
    val input = new ByteArrayInputStream(ast.getBytes("UTF-8"))
    val command = List(
      "clang-format",
      "-style={ContinuationIndentWidth: 2, ColumnLimit: 120}",
    )
    (command #< input).!!.trim
  }

  /** Creates diff from structures. WARNING: slow for large asts.
    */
  def diffAsts(original: String, obtained: String): String =
    new Diff(original.replace("(", "\n("), obtained.replace("(", "\n("))
      .unifiedDiff.linesIterator.mkString("\n")

  // TODO(olafur) move this to scala.meta?

  def parseException2Message(e: ParseException, obtained: String): String = {
    val range = 3
    val startLine = e.pos.startLine
    val lines = obtained.linesIterator
    val linesBeforeCaret = lines.slice(startLine - range + 1, startLine + 1)
    val linesAfterCaret = lines.take(range)
    val sb = new StringBuilder()
    def add(str: String): Unit = if (str.nonEmpty) sb.append(str).append('\n')
    add(e.shortMessage)
    linesBeforeCaret.foreach(add)
    add(" " * e.pos.startColumn + "^") // arrow
    linesAfterCaret.foreach(add)
    add("====== full result: ======")
    add(obtained.trim())
    sb.result()
  }
}
