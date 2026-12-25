package org.scalafmt
package rewrite

import org.scalafmt.config.*
import org.scalafmt.internal.*
import org.scalafmt.util.TreeOps.*

import scala.meta.*
import scala.meta.tokens.{Token as T, *}

import scala.annotation.tailrec
import scala.reflect.ClassTag

object RemoveScala3OptionalBraces extends FormatTokensRewrite.RuleFactory {

  private def settings(implicit
      style: ScalafmtConfig,
  ): RewriteScala3Settings.RemoveOptionalBraces =
    style.rewrite.scala3.optionalBraces

  override def enabled(implicit style: ScalafmtConfig): Boolean =
    style.dialect.allowSignificantIndentation && settings.enabled

  def isInsertEnabled(implicit style: ScalafmtConfig): Boolean = enabled &&
    settings.isInsertEnabled

  override def create(implicit ftoks: FormatTokens): FormatTokensRewrite.Rule =
    new RemoveScala3OptionalBraces

}

private class RemoveScala3OptionalBraces(implicit val ftoks: FormatTokens)
    extends FormatTokensRewrite.RuleWithAppend {

  import FormatTokensRewrite.*
  import RemoveScala3OptionalBraces.settings

  private def allowOldSyntax(implicit style: ScalafmtConfig): Boolean =
    ConvertToNewScala3Syntax.enabled || settings.oldSyntaxToo

  override def enabled(implicit style: ScalafmtConfig): Boolean =
    RemoveScala3OptionalBraces.enabled

  override def onToken(implicit
      ft: FT,
      session: Session,
      style: ScalafmtConfig,
  ): Replacement = ft.right match {
    case x: T.LeftBrace => ft.meta.rightOwner match {
        case _ if ftoks.nextNonCommentAfter(ft).right.is[T.RightBrace] => null
        case t: Term.Block if t.stats.nonEmpty =>
          val pft = ftoks.prevNonComment(ft)
          val removeRepl =
            if (settings.isRemoveEnabled) onLeftForBlock(t, pft) else null
          if (removeRepl ne null) removeRepl
          else if (
            isSingleStatBlock(t) && settings.isInsertEnabled &&
            (session.rule[RedundantBraces] ne null) && {
              val triple = getOptionalBraces(pft)
              (triple ne null) && triple._3 &&
              (allowOldSyntax || !isOldSyntax(ownerOf(triple._1), pft.left))
            }
          ) Replacement(this, ft, ReplacementType.Replace, style)
          else null
        case _ if !settings.isRemoveEnabled => null
        case t: Template.Body if !t.isEmpty =>
          if (t.parent.parent.is[Defn.Given]) removeToken
          else replaceToken(":")(new T.Colon(x.input, x.dialect, x.start))
        case t: Term.ArgClause => onLeftForArgClause(t)
        case t: Term.PartialFunction => t.parent match {
            case Some(p: Term.ArgClause) if (headTokenOrNull(p) match {
                  case px: T.LeftBrace => px eq x
                  case px: T.LeftParen =>
                    shouldRewriteArgClauseWithLeftParen[RedundantBraces](px)
                  case _ => false
                }) => onLeftForArgClause(p)
            case _ => null
          }
        case t: Term.EnumeratorsBlock
            if allowOldSyntax || !t.parent.is[Term.For] || {
              val rbFt = ftoks.matchingRight(ft)
              ftoks.nextNonComment(rbFt).right.is[T.KwDo]
            } => removeToken
        case _: Tree.CasesBlock => removeToken
        case _: Ctor.Block if ftoks.prevNonComment(ft).left.is[T.Equals] =>
          removeToken
        case _ => null
      }
    case _ if settings.isInsertEnabled && isOpenerReplacedByBrace(ft) =>
      insertOnToken(replaceOpener = true)
    case _ if !settings.isRemoveEnabled => null
    case _: T.LeftParen
        if !ftoks.nextNonCommentAfter(ft).right.is[T.RightParen] =>
      ft.meta.rightOwner match {
        case t: Term.ArgClause => onLeftForArgClause(t)
        case _ => null
      }
    case _ => null
  }

  override def appendOnToken(implicit
      ft: FT,
      session: Session,
      style: ScalafmtConfig,
  ): Replacement =
    if (!settings.isInsertEnabled || isOpenerReplacedByBrace(ft)) null
    // `canInsert` is false for `for`, the only region at `}`; skip the lookup
    else if (ft.right.is[T.RightBrace] && !allowOldSyntax) null
    else insertOnToken(replaceOpener = false)

  // scalameta cannot parse `{` after a refinement's `with`
  private def isOpenerReplacedByBrace(ft: FT): Boolean = ft.right match {
    case _: T.Colon => true
    case _: T.KwWith => ft.meta.rightOwner.is[Type.Refine]
    case _ => false
  }

  private[rewrite] def getOptionalBraces(ft: FT, nextFt: FT = null)(implicit
      session: Session,
      style: ScalafmtConfig,
  ): (OptionalBraces, FT, Boolean) = {
    // a replacement may change the owner, such as `do` of a `for`
    val leftFt = session.rewrittenOnLeft(ft)
    OptionalBraces
      .getWithBrace(if (leftFt eq null) ft else leftFt, nextFt, session)
  }

  private def insertOnToken(replaceOpener: Boolean)(implicit
      ft: FT,
      session: Session,
      style: ScalafmtConfig,
  ): Replacement = getOptionalBraces(ftoks.next(ft))
    .nnMap { case (ob, _, skip) =>
      val block = ob.block
      if (skip) null
      else if (block.parent.is[Case] && !ft.right.is[T.KwMatch])
        if (replaceOpener) removeToken else null
      else if (isColonArgFunction(ob.owner)) null
      else if (!canInsert(ob, ft.right)) null
      else {
        val rawLast = ftoks.getRawLast(block)
        if (rawLast eq null) null
        else {
          val last = ftoks.getOnOrAfterOwned(rawLast, block)
          val open = ftoks.matchingLeftOrNull(last)
          // end the region after the comments that trail its last line
          val rb = ftoks.nextNonCommentSameLine(
            // close inside the delimiters that open at or before the inserted {
            if ((open ne null) && open.idx <= ft.idx) rawLast else last,
          )
          val rt = ft.right
          val lb = new T.LeftBrace(rt.input, rt.dialect, rt.start)
          if (replaceOpener) {
            val owner = block match {
              case t: Type.Refine => t.body
              case _ => null
            }
            replaceToken("{", owner, afterRight = rb.idx)(lb)
          } else {
            val owner = block match {
              case t: Tree.WithCasesBlock if rt.is[T.KwMatch] => t.casesBlock
              case t: Template => t.body
              // the parser assigns braces around enumerators to their block
              case _ => block.parent match {
                  case Some(p: Term.EnumeratorsBlock) => p
                  case _ => block
                }
            }
            val meta = ft.meta
              .copy(right = ft.meta.right.copy(text = "{", owner = owner))
            val how = appendTokensType(ft.copy(right = lb, meta = meta))
            Replacement(this, ft, how, style, afterRight = rb.idx)
          }
        }
      }
    }

  private def canInsert(ob: OptionalBraces, opener: T)(implicit
      style: ScalafmtConfig,
  ): Boolean = {
    val filters = settings.insertFilters
    allowOldSyntax && filters.isEmpty || {
      val owner = ownerOf(ob)
      !isDisallowedOldSyntax(owner, opener) &&
      filters.forall(_.owners.matches(owner))
    }
  }

  private def ownerOf(ob: OptionalBraces): Tree = ob.owner ??
    ob.block.parentOrNull

  private def isColonArgFunction(owner: Tree): Boolean = owner match {
    case t: Term.FunctionLike => ftoks.tokenBefore(t).left.is[T.Colon]
    case _ => false
  }

  override def onRight(left: Replacement, hasFormatOff: Boolean)(implicit
      ft: FT,
      session: Session,
      style: ScalafmtConfig,
  ): (Replacement, Replacement) = {
    val toBraces = left.how match {
      case ReplacementType.Replace => left.ft.right.is[T.LeftBrace]
      case rt: ReplacementType.AppendAfter => rt.ft.right.is[T.LeftBrace]
      case _ => false
    }
    if (toBraces) onRightToBraces(left, hasFormatOff)
    else onRightFromBraces(left, hasFormatOff)
  }

  private def onRightFromBraces(left: Replacement, hasFormatOff: Boolean)(
      implicit
      ft: FT,
      session: Session,
      style: ScalafmtConfig,
  ): (Replacement, Replacement) = {
    val nextFt = ftoks.nextNonCommentAfter(ft)
    val notOkToRewrite = hasFormatOff || { // can't force significant indentation
      val cfg = settings
      !cfg.removeFilters.forall { x =>
        import RewriteScala3Settings.Between
        val checks = Iterator[(Between, Between => Boolean)](
          (x.span, _.satisfied(session.getSpan(left))),
          (x.blankGaps, _.satisfied(session.getBlankGaps(left))),
        ).flatMap { case (bw, f) => if (bw.enabled) Some(f(bw)) else None }
        (x.owners.isEmpty || x.owners.matches(ownerOfRemoved(left))) && {
          if (!cfg.preferInsert) checks.contains(true)
          else checks.hasNext && !checks.contains(false)
        }
      }
    } ||
      (nextFt.meta.rightOwner match {
        case t: Term.Name => t.parent.exists {
            case p: Term.SelectPostfix => p.name eq t // select without `.`
            case p: Term.ApplyInfix if p.op eq t =>
              !style.dialect.allowInfixOperatorAfterNL || {
                val head = headTokenOrNull(t)
                (head ne null) && !head.isSymbolicInfixOperator
              }
            case _ => false
          }
        case _: Term.Select => nextFt.noBreak &&
          (style.newlines.getSelectChains eq Newlines.keep)
        case _ => false
      }) ||
      (left.ft.right match {
        case _: T.Colon => !shouldRewriteColonOnRight(left) ||
          !skipRightToBraces(left)
        case _ => false
      })
    ft.right match {
      case _ if notOkToRewrite => null
      case _: T.RightParen if RewriteTrailingCommas.checkIfPrevious =>
        (left, removeToken)
      case x: T.RightBrace =>
        val replacement = ft.meta.rightOwner match {
          case t: Term.EnumeratorsBlock
              if allowOldSyntax && t.parent.is[Term.For] &&
                !nextFt.right.is[T.KwDo] =>
            replaceToken("do", t.parentOrNull)(
              new T.KwDo(x.input, x.dialect, x.start),
            )
          case _ => removeToken
        }
        (left, replacement)
      case _ => null
    }
  }

  /** The owner of the body's region once we remove the braces; most factories
    * do not return a region while `{` is next.
    */
  private def ownerOfRemoved(
      left: Replacement,
  )(implicit session: Session, style: ScalafmtConfig): Tree = {
    val ob =
      if (left.ft.right.is[T.Colon]) { // we replaced `{` or `(`
        val owner = left.ft.meta.rightOwner
        val clause = owner match {
          case _: Term.ArgClause | _: Template.Body => owner
          case _ => owner.parentOrNull // its clause, whose head may be `(`
        }
        OptionalBraces.getAfterColon(ftoks.getHead(clause))
      } else getOptionalBraces(
        ftoks.prevNonComment(left.ft),
        ftoks.nextNonCommentAfter(left.ft),
      ).nnMap(_._1)
    ob.nnMap(ownerOf)
  }

  /** @param spanExcess
    *   the length of the trailing tokens that we exclude from the span
    */
  private[rewrite] def skipRightToBraces(
      left: Replacement,
      spanExcess: Int = 0,
  )(implicit session: Session, style: ScalafmtConfig): Boolean = {
    // left must be a LeftBrace
    val cfg = settings
    !cfg.insertFilters.exists { ib =>
      val isSingleStatBlock = isTreeSingleExpr(left.how match {
        case x: ReplacementType.AppendAfter => x.ft.rightOwner
        case _ => left.ft.rightOwner
      })
      def getSpan = session.getSpan(left) - spanExcess
      def getBlankGaps = session.getBlankGaps(left)
      val checkSpan = (x: RewriteScala3Settings.Between) =>
        if (isSingleStatBlock) {
          val range = getSpan
          range >= style.maxColumn && x.satisfied(range)
        } else x.satisfied(getSpan)
      val checkBlankGaps = (x: RewriteScala3Settings.Between) =>
        if (isSingleStatBlock) {
          val range = getBlankGaps
          range >= 1 && x.satisfied(range)
        } else x.satisfied(getBlankGaps)
      val checks = Iterator((ib.span, checkSpan), (ib.blankGaps, checkBlankGaps))
        .flatMap { case (bw, f) => if (bw.enabled) Some(f(bw)) else None }
      if (cfg.preferInsert) checks.contains(true)
      else checks.hasNext && !checks.contains(false)
    }
  }

  private def onRightToBraces(left: Replacement, hasFormatOff: Boolean)(implicit
      ft: FT,
      session: Session,
      style: ScalafmtConfig,
  ): (Replacement, Replacement) = {
    // decide on the span without the comments that trail the last line
    val notOkToRewrite = skipRightToBraces(left, trailingCommentsLength(ft))
    // had the braces already but RedundantBraces is on
    val maybeKeep =
      (left.how eq ReplacementType.Replace) && (ftoks(left.idx) eq left.ft)
    if (maybeKeep)
      if (notOkToRewrite) session.rule[RedundantBraces].nnMap(r =>
        {
          implicit val ft: FT = left.ft
          implicit val style: ScalafmtConfig = left.style
          r.onLeftBrace(ft.rightOwner)
        }.nnMap(r.onRight(_, hasFormatOff)),
      )
      else null
    else if (notOkToRewrite) null
    else {
      val rt = ft.right
      val rbt = new T.RightBrace(rt.input, rt.dialect, rt.end)
      val lbm = (left.how match {
        case how: ReplacementType.AppendAfter => how.ft
        case _ => left.ft
      }).meta
      val between = // as usual, a `}` after a comment needs to dangle
        if (!rt.is[T.Comment] || lbm.newlinesBetween > 0) lbm.between
        else Array[T](new T.LF(rt.input, rt.dialect, rt.end))
      val rbm = lbm.copy(between = between, right = lbm.right.copy(text = "}"))
      val replType = appendTokensType(FT(rt, rbt, rbm))
      (left, Replacement(this, ft, replType, style))
    }
  }

  @tailrec
  private def trailingCommentsLength(ft: FT, length: Int = 0): Int =
    if (!ft.right.is[T.Comment] || ft.hasBreak) length
    else trailingCommentsLength(ftoks.prev(ft), length + ft.right.len)

  @tailrec
  private def onLeftForBlock(tree: Term.Block, pft: FT)(implicit
      ft: FT,
      session: Session,
      style: ScalafmtConfig,
  ): Replacement = tree.parentOrNull match {
    case null => null
    case t: Term.Block
        if (pft.meta.leftOwner eq t) && pft.left.is[T.LeftBrace] &&
          hasSingleElement(t, tree) && session.isRemovedOnLeft(pft, true) =>
      onLeftForBlock(t, ftoks.prevNonCommentBefore(pft))
    case t: Term.If =>
      val ok = pft.left match {
        case _: T.KwIf => true
        case _: T.KwThen => true
        case x @ (_: T.KwElse | _: T.RightParen) => !isDisallowedOldSyntax(t, x)
        case _ => false
      }
      if (ok) removeToken else null
    case t: Term.While =>
      val ok = pft.left match {
        case _: T.KwDo => true
        case x: T.RightParen => !isDisallowedOldSyntax(t, x)
        case _ => false
      }
      if (ok) removeToken else null
    case t: Term.For =>
      val ok = pft.left match {
        case _: T.KwDo => true
        case x @ (_: T.RightParen | _: T.RightBrace) =>
          !isDisallowedOldSyntax(t, x)
        case _ => false
      }
      if (ok) removeToken else null
    case _: Term.ForYield => removeToken
    case _: Term.Try => removeToken
    case _: Term.Throw => removeToken
    case _: Term.Return => removeToken
    case _: Defn.ExtensionGroup => removeToken
    case t: Defn.Def =>
      if (tree ne t.body) null
      else if (pft.left.is[T.Equals]) removeToken
      else null
    case p: Tree.WithBody => if (p.body eq tree) removeToken else null
    case p: Term.ArgClause => headTokenOrNull(p) match {
        case _: T.LeftBrace => onLeftForArgClause(p)
        case px: T.LeftParen
            if shouldRewriteArgClauseWithLeftParen[RedundantParens](px) =>
          onLeftForArgClause(p)
        case _ => null
      }
    case _ => null
  }

  /** Whether `opener` opens a region of `owner` in deprecated control syntax
    * (see `oldSyntaxToo`).
    */
  private def isOldSyntax(owner: Tree, opener: T): Boolean = owner match {
    case t: Term.If => opener match {
        case _: T.RightParen => true
        case _: T.KwElse => !ftoks.tokenBefore(t.thenp).left.is[T.KwThen]
        case _ => false
      }
    case _: Term.While => opener match {
        case _: T.RightParen => true
        case _ => false
      }
    case _: Term.For => opener match {
        case _: T.RightParen | _: T.RightBrace => true
        case _ => false
      }
    case _ => false
  }

  private def isDisallowedOldSyntax(owner: Tree, opener: T)(implicit
      style: ScalafmtConfig,
  ): Boolean = !allowOldSyntax && isOldSyntax(owner, opener)

  private def shouldRewriteArgClauseWithLeftParen[A <: Rule](
      lp: T,
  )(implicit ft: FT, session: Session, tag: ClassTag[A]): Boolean = {
    val prevFt = ftoks.prevNonComment(ft)
    prevFt.left.eq(lp) && session.claimedRule(prevFt.meta.idx - 1)
      .nnHas(x => tag.runtimeClass.isInstance(x.rule))
  }

  private[rewrite] def onLeftForArgClause(
      tree: Term.ArgClause,
  )(implicit ft: FT, style: ScalafmtConfig): Replacement = {
    val cfg = settings
    val ok = style.dialect.allowFewerBraces && cfg.fewerBraces.span.max > 0 &&
      (ft.right.is[T.LeftBrace] ||
        cfg.fewerBraces.parensToo &&
        (style.dialect.allowInfixOperatorAfterNL ||
          style.newlines.infix.sourceIgnoredAt(ft)(tree))) &&
      isSeqSingle(tree.values)
    if (!ok) return null

    tree.parent match {
      case Some(p: Term.Apply) if (p.parent match {
            case Some(pp: Term.Apply) => pp.fun ne p
            case _ => true
          }) =>
        val x = ft.right // `{` or `(`
        replaceToken(":")(new T.Colon(x.input, x.dialect, x.start))
      case _ => null
    }
  }

  private[rewrite] def onLeftForArgClause(lft: FT, left: Replacement)(
      tree: Term.ArgClause,
  ): Replacement = {
    implicit val ft: FT = lft
    implicit val style: ScalafmtConfig = left.style
    val repl = onLeftForArgClause(tree)
    if (repl ne null) {
      repl.copySpanFrom(left)
      repl.advanceSpanRange(left.idx + 1, lft.idx, ftoks.arr)
    }
    repl
  }

  private def shouldRewriteColonOnRight(
      left: Replacement,
  )(implicit session: Session, style: ScalafmtConfig): Boolean = {
    def shouldRewriteArgClause(ac: Term.ArgClause): Boolean =
      0 == ac.values.lengthCompare(1) &&
        settings.fewerBraces.span.satisfied(session.getSpan(left))
    val lft = left.ft
    lft.meta.rightOwner match {
      case t: Term.ArgClause => shouldRewriteArgClause(t)
      case t @ (_: Term.Block | _: Term.PartialFunction) => t.parent match {
          case Some(p: Term.ArgClause) => shouldRewriteArgClause(p)
          case _ => false
        }
      case _ => true // template etc
    }
  }

}
