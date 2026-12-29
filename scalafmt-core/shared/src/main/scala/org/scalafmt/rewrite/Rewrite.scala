package org.scalafmt
package rewrite

import org.scalafmt.config.{RewriteSettings, ScalafmtConfig}
import org.scalafmt.internal.*
import org.scalafmt.util.{TokenOps, TokenTraverser, TreeOps}

import scala.meta.tokens.Token as T
import scala.meta.{Token as _, *}

import scala.collection.mutable

import metaconfig.ConfCodecEx

case class RewriteCtx(
    style: ScalafmtConfig,
    input: Input,
    tree: Tree,
    range: Set[Range],
) {

  import RewriteCtx.*

  implicit val dialect: Dialect = style.dialect

  private val patchBuilder = new PatchBuilderMap(mutable.LongMap.empty)

  val tokens: Tokens = tree.tokens
  val tokenTraverser = new TokenTraverser(tokens, input)(style)
  private lazy val matchingParens = TreeOps
    .getMatchingDelims(tokens)(TokenOps.hash)(identity)

  @inline
  def getMatchingOrNull(a: T): T = matchingParens.get(TokenOps.hash(a))

  @inline
  def isMatching(a: T, b: => T): Boolean = getMatchingOrNull(a).nnHas(_ eq b)

  @inline
  def getIndex(token: T): Int = tokenTraverser.getIndex(token)

  /** Returns the new text, or null if there are no patches. */
  def applyPatches: String = {
    if (patchBuilder.isEmpty) return null

    // pre-sized, coder-matched builder; append directly, avoiding an intermediate
    // mapped iterator, mkString's regrowth, and a Some per patched token
    val sb = FormatWriter.presizedStringBuilder(input.text)
    val chars = input.chars
    var beg = 0
    var idx = 0
    while (idx < tokens.length) {
      val tok = tokens(idx)
      val patch = patchBuilder.getOrNull(tok)
      idx += 1
      if (patch ne null) {
        sb.appendAll(chars, beg, tok.start - beg).append(patch.newTok)
        // `tok.end` might not count all characters of a unicode escape
        beg = if (idx < tokens.length) tokens(idx).start else chars.length
      }
    }
    sb.appendAll(chars, beg, chars.length - beg).toString
  }

  private val isExcluded = (tp: TokenPatch) => tokenTraverser.isExcluded(tp.tok)
  private val addPatch = (tp: TokenPatch) => patchBuilder.update(tp)

  def addPatchSet(ps: Iterable[TokenPatch]): Unit =
    if (!ps.exists(isExcluded)) ps.foreach(addPatch)

  def addPatchSet(ps: TokenPatch*): Unit = addPatchSet(ps)

  /** Removes the tokens from `beg` until `end`. */
  def removeTokens(beg: Int, end: Int)(implicit
      builder: Rewrite.PatchBuilder,
  ): Unit = {
    var idx = beg
    while (idx < end) {
      builder += TokenPatch.Remove(tokens(idx))
      idx += 1
    }
  }

  // end is inclusive
  def removeLFToAvoidEmptyLine(beg: Int, end: Int, replacementEndsLine: Boolean)(
      implicit builder: Rewrite.PatchBuilder,
  ): Unit = {
    // the indentation before a replacement stays
    val beforeBegIdx =
      if (replacementEndsLine) beg else tokenTraverser.atNonHSpaceBefore(beg)
    if (!replacementEndsLine && !tokenTraverser.isLineBoundary(beforeBegIdx))
      return

    val afterEnd = tokenTraverser.getNonHSpaceAfter(end)
    if (!afterEnd.is[T.AtEOLorF]) return

    val patch = afterEnd match {
      // drop the first line end; what is left must end with one
      case t: T.MultiNL => TokenPatch.Replace(t, t.text.drop(t.tokens.head.len))
      case _ => TokenPatch.Remove(afterEnd)
    }
    builder += patch
    // if nothing is left of the line, drop its indentation too
    removeTokens(beforeBegIdx + 1, beg)
  }

}

trait Rewrite

abstract class RewriteFactory extends Rewrite {
  def create(implicit ctx: RewriteCtx): RewriteSession

  /** Must be true if the session reads the comments attached to trees. */
  def readsComments(style: ScalafmtConfig): Boolean = false

  def hasChanged(v1: RewriteSettings, v2: RewriteSettings): Boolean = false
}

abstract class RewriteSession(implicit ctx: RewriteCtx) {
  def rewrite(tree: Tree): Unit
  implicit val dialect: Dialect = ctx.dialect
}

object Rewrite {

  type PatchBuilder =
    scala.collection.mutable.Builder[TokenPatch, Seq[TokenPatch]]

  private val rewrites = Seq[sourcecode.Text[Rewrite]](
    RedundantBraces,
    RedundantParens,
    Imports,
    SortImports,
    AsciiSortImports,
    PreferCurlyFors,
    ExpandImportSelectors,
    AvoidInfix,
    SortModifiers,
    RemoveSemicolons,
    RewriteLiterals,
    ProcedureSyntax,
  )

  implicit val reader: ConfCodecEx[Rewrite] = ConfCodecEx.oneOf(rewrites*)

  val name2rewrite: Map[String, Rewrite] = rewrites.view
    .map(x => x.source -> x.value).toMap

  val default: Seq[Rewrite] = name2rewrite.values.toSeq

  def apply(input: Input, style: ScalafmtConfig, range: Set[Range]): String = {
    val rewrites = style.rewrite.rewriteFactoryRules
    if (rewrites.isEmpty) return null

    val captureComments = rewrites.exists(_.readsComments(style))
    style.runner.parse(input, captureComments) match {
      case Parsed.Success(ast) =>
        val ctx = RewriteCtx(style, input, ast, range)
        val rewriteSessions = {
          val arr = Array.newBuilder[RewriteSession]
          rewrites.foreach { x =>
            val session = x.create(ctx)
            if (session ne null) arr += session
          }
          arr.result()
        }
        if (rewriteSessions.nonEmpty) ast.dfs { tree =>
          var idx = 0
          while (idx < rewriteSessions.length) {
            rewriteSessions(idx).rewrite(tree)
            idx += 1
          }
        }
        ctx.applyPatches
      case _ => null
    }
  }

}

object RewriteCtx {

  // https://www.scala-lang.org/files/archive/spec/2.13/06-expressions.html#prefix-infix-and-postfix-operations
  def isSimpleExprOr(
      expr: Tree,
  )(orElse: PartialFunction[Tree, Boolean]): Boolean = expr match {
    case _: Lit | _: Name | _: Term.Interpolate => true
    case _: Term.New | _: Term.NewAnonymous => true
    case _: Term.Apply | _: Term.ApplyUnary => true
    case _: Term.Select | _: Term.SelectMatch | _: Term.PartialFunction => true
    case _ => orElse.applyOrElse(expr, (_: Tree) => false)
  }

  @inline
  def isPrefixExpr(expr: Tree): Boolean =
    isSimpleExprOr(expr)(PartialFunction.empty)

  @inline
  def isPostfixExpr(expr: Tree)(implicit style: ScalafmtConfig): Boolean =
    isSimpleExprOr(expr) {
      case _: Term.SelectPostfix | _: Term.ApplyInfix => true
      case _: Term.Match => style.dialect.allowMatchAsOperator
    }

  @inline
  private def lookupKey(tok: T): Long = tok.start.toLong << 32 |
    tok.end.toLong & 0xffffffffL

  class PatchBuilderMap(val self: mutable.LongMap[TokenPatch]) extends AnyVal {

    def isEmpty: Boolean = self.isEmpty

    def getOrNull(tok: T): TokenPatch = self.getOrNull(lookupKey(tok))

    def update(tp: TokenPatch) = {
      val key = lookupKey(tp.tok)
      val prev = self.getOrNull(key)
      val next = if (null eq prev) tp else TokenPatch.merge(prev, tp)
      self.update(key, next)
    }
  }

}
