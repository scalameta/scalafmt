package org.scalafmt.rewrite

import org.scalafmt.config.ScalafmtConfig
import org.scalafmt.internal.*

import scala.meta.*
import scala.meta.tokens.Token as T

object RemoveSemicolons extends Rewrite with FormatTokensRewrite.RuleFactory {

  override def enabled(implicit style: ScalafmtConfig): Boolean = true

  override def create(implicit ftoks: FormatTokens): FormatTokensRewrite.Rule =
    new RemoveSemicolons

}

class RemoveSemicolons(implicit val ftoks: FormatTokens)
    extends FormatTokensRewrite.Rule {

  import FormatTokensRewrite.*

  override def enabled(implicit style: ScalafmtConfig): Boolean =
    RemoveSemicolons.enabled

  override def onToken(implicit
      ft: FT,
      session: Session,
      style: ScalafmtConfig,
  ): Replacement = {
    val skip = ft.right.is[T.Semicolon] &&
      (ft.rightOwner match {
        case t: Term.EnumeratorsBlock => t.enums.lengthCompare(1) == 0 ||
          ftoks.nextNonCommentAfter(ft).right.is[T.KwIf] || {
            val head = ftoks.getHead(t)
            val last = ftoks.getLastNonTrivial(t)
            (ftoks.getClosingIfWithinParens(last)(head) eq null) || {
              // a rule may have removed the parens or replaced them with braces
              val lp = session.rewrittenOnLeft(head)
              (lp eq null) || !lp.left.is[T.LeftParen]
            }
          }
        case _: Tree.Block | _: Case => true
        case _ => false
      })
    if (skip) removeToken else null
  }

  override def onRight(lt: Replacement, hasFormatOff: Boolean)(implicit
      ft: FT,
      session: Session,
      style: ScalafmtConfig,
  ): (Replacement, Replacement) = null

}
