package org.scalafmt
package internal

import org.scalafmt.config.*
import org.scalafmt.util.ParamClauseParent
import org.scalafmt.util.PolicyOps.*
import org.scalafmt.util.TreeOps.*

import org.scalameta.FileLine
import scala.meta.*
import scala.meta.classifiers.Classifier
import scala.meta.tokens.Token as T

import scala.annotation.tailrec

abstract class OptionalBraces {

  /** this is really the end-marker owner */
  def owner: Tree
  def block: Tree
  def splits: Seq[Split]
}

object OptionalBraces {

  trait Rewrites {

    /** `ft` with the rewrite's replacement of `ft.left`, or null if the rewrite
      * removed `ft.left`
      */
    def rewrittenOnLeft(ft: FT): FT

  }

  object Rewrites {

    /** the tokens themselves, outside a rewrite */
    object Source extends Rewrites {
      def rewrittenOnLeft(ft: FT): FT = ft
    }

  }

  private trait Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces
  }

  // Optional braces in templates after `:|with`
  // Optional braces after any token that can start indentation:
  // )  }  =  =>  ?=>  <-  catch  do  else  finally  for
  // if  match  return  then  throw  try  while  yield

  def getWithBrace(
      ft: FT,
      nextFt: FT = null,
      rewrites: Rewrites = Rewrites.Source,
  )(implicit
      style: ScalafmtConfig,
      ftoks: FormatTokens,
  ): (OptionalBraces, FT, Boolean) = {
    val impl: Factory = ft.left match {
      case _ if !style.dialect.allowSignificantIndentation => null
      case _: T.Colon => ColonEolImpl
      case _: T.KwWith => WithImpl
      case _: T.RightArrow => RightArrowImpl
      case _: T.ContextArrow => ContextArrowImpl
      case _: T.RightParen => RightParenImpl
      case _: T.RightBrace => RightBraceImpl
      case _: T.KwFor => ForImpl
      case _: T.KwWhile => WhileImpl
      case _: T.KwDo => DoImpl
      case _: T.Equals => EqualsImpl
      case _: T.KwTry => TryImpl
      case _: T.KwCatch => CatchImpl
      case _: T.KwFinally => FinallyImpl
      case _: T.KwMatch => MatchImpl
      case _: T.KwThen => ThenImpl
      case _: T.KwIf => IfImpl
      case _: T.KwElse => ElseImpl
      case _: T.KwReturn | _: T.ContextArrow | _: T.LeftArrow | _: T.KwThrow |
          _: T.KwYield => BlockImpl
      case _ => null
    }
    if (impl eq null) null
    else {
      implicit val ift: FT = ft
      implicit val irewrites: Rewrites = rewrites
      val nft = if (nextFt ne null) nextFt else ftoks.nextNonComment(ft)
      impl.create(nft).nnMap { ob =>
        val skip = nft.right.is[T.LeftBrace] && nft.meta.rightOwner == ob.block
        (ob, nft, skip)
      }
    }
  }

  def get(
      ft: FT,
  )(implicit style: ScalafmtConfig, ftoks: FormatTokens): OptionalBraces =
    getWithBrace(ft) match {
      case (ob, _, false) => ob
      case _ => null
    }

  def at(ft: FT)(implicit style: ScalafmtConfig, ftoks: FormatTokens): Boolean =
    get(ft) ne null

  /** the region after a colon in place of the `{` or `(` of a template body or
    * an argument clause
    * @param ft
    *   the head of that template body or argument clause
    */
  def getAfterColon(
      ft: FT,
  )(implicit style: ScalafmtConfig, ftoks: FormatTokens): OptionalBraces =
    ColonEolImpl.create(ft)(style, ft, ftoks, Rewrites.Source)

  /** whether `ft.left` is a `(` that opens the body of a control structure */
  def isBodyOpenParen(ft: FT)(implicit style: ScalafmtConfig): Boolean =
    style.dialect.allowSignificantIndentation && ft.left.is[T.LeftParen] && {
      val body = ft.leftOwner
      isTokenHeadOrBefore(ft.left, body) &&
      (body.parentOrNull match {
        case p: Term.If => (p.thenp eq body) || (p.elsep eq body)
        case p: Term.While => p.body eq body
        case p: Term.ForClause => p.body eq body
        case p: Term.Do => p.body eq body
        case p: Term.TryClause => (p.expr eq body) || p.finallyp.contains(body)
        case _ => false
      })
    }

  /** whether `ft.left` is a `(` that opens the body of a control structure, and
    * we keep the break after it; the source has no break before it
    */
  def isBodyOpenParenWithBreak(
      ft: FT,
  )(implicit style: ScalafmtConfig, ftoks: FormatTokens): Boolean = {
    import ftoks.*
    !style.newlines.getBeforeBody.ignoreSourceSplit && isBodyOpenParen(ft) &&
    prevNonCommentSameLineBefore(ft).noBreak && {
      val nft = nextNonCommentSameLine(ft)
      nft.hasBreak && !nextNonComment(nft).right.isAny[T.LeftBrace, T.RightParen]
    }
  }

  private def getSplits(
      tree: Tree,
      forceNL: Boolean,
      danglingKeyword: Boolean = true,
      indentOpt: Int = -1,
      forceNLIfTrailingStandaloneComments: Boolean = true,
      nlModOpt: NewlineT = null,
  )(implicit
      fileLine: FileLine,
      style: ScalafmtConfig,
      ft: FT,
      ftoks: FormatTokens,
  ): Seq[Split] = {
    import ftoks.*
    val end = getOnOrAfterLast(tree)
    val nonTrivialEnd = prevNonComment(end)
    val slbExpire = nextNonCommentSameLine(nonTrivialEnd)
    val maybeClose =
      if (isTokenHeadOrBefore(ft.left, tree)) null
      else getClosingIfWithinParens(nonTrivialEnd)(getHead(tree))
    val close =
      if (maybeClose eq null) nextNonCommentSameLine(end)
      else prevNonCommentSameLine(maybeClose)
    def nlPolicy(implicit fileLine: FileLine) = Policy ? danglingKeyword && {
      val couldBeTucked = close.right.is[T.CloseDelim] &&
        close.rightOwner.is[Member.SyntaxValuesClause]
      if (!couldBeTucked) decideNewlinesOnlyAfterClose(close)
      else decideNewlinesOnlyAfterToken(rank = 1, ifAny = true)(close)
    }
    val indentLen =
      if (indentOpt >= 0) indentOpt else style.indent.getSignificant
    val indent = Indent(indentLen, close, ExpiresOn.After)
    def nlOnly = forceNLIfTrailingStandaloneComments &&
      slbExpire.right.is[T.Comment] && slbExpire.idx < close.idx
    val nlMod = nlModOpt ?? Newline2x(ft)
    if (forceNL || nlMod.isDouble || nlOnly)
      Seq(Split(nlMod, 0).withIndent(indent).withPolicy(nlPolicy))
    else if (isBodyOpenParenWithBreak(nextAfterNonCommentSameLine(ft)))
      Seq(Split(Space, 0))
    else Seq(
      Split(Space, 0).withSingleLine(slbExpire).withIndent(indent),
      Split(nlMod, 1).withIndent(indent).withPolicy(nlPolicy),
    )
  }

  // https://dotty.epfl.ch/docs/reference/other-new-features/indentation.html#variant-indentation-marker-
  // TODO: amend for additional cases when the parser supports them
  private object ColonEolImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = {
      import ftoks.*
      val lo = ft.meta.leftOwner
      def createImpl(ownerOpt: => Tree) = new OptionalBraces {
        def owner = ownerOpt
        def block: Tree = lo
        def splits = getSplits(lo, forceNL = true)
      }
      lo match {
        case t: Template.Body if getHead(t) eq ft =>
          createImpl(t.parent.parent.orNull)
        case t: Pkg.Body if getHead(t) eq ft => createImpl(t.parentOrNull)
        case t: Stat.Block if getHead(t) eq ft => createImpl(t.parentOrNull)
        case t: Term.ArgClause if getHead(t) eq ft => onArgClause(t, t.values)
        case t: Term => t.parent match {
            case Some(p: Term.ArgClause)
                if hasSingleElement(p, t) && (getHead(p) eq ft) =>
              val stats = t match {
                case b: Term.Block => b.stats
                case _ => t :: Nil
              }
              onArgClause(p, stats)
            case _ => null
          }
        case _ => null
      }
    }

    private def onArgClause(ac: Term.ArgClause, args: List[Tree])(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
    ): OptionalBraces = {
      import ftoks.*
      def funcSplit(arg: Member.Function)(implicit fl: FileLine) = {
        val end = getLast(arg)
        getFuncArrow(arg).nnFold(Split(Space, 0).withSingleLine(end)) { arrow =>
          val afterArrow = nextNonCommentSameLine(arrow)
          /* TODO: dialect doesn't indicate if one-line lambdas are allowed.
           * On the other hand, with experimental features, that would force
           * use of Scala3Future which is not granular and might be overkill. */
          val nlOnly = style.newlines.unfold ||
            style.newlines.keepBreak(afterArrow) ||
            !style.runner.dialectFeatures
              .contains(RunnerSettings.DialectFeature.relaxedLambdaSyntax)
          val policy =
            if (nlOnly) decideNewlinesOnlyAfterToken(afterArrow)
            else Policy.onlyFor(afterArrow, "FBARR") { ss =>
              val slb = SingleLineBlock(end)
              val opt = OptimalToken(end, killOnFail = true)
              ss.map(s =>
                if (s.isNL) s
                else s.andPolicy(slb)
                  .withOptimalAt(opt, extend = true, ignore = !s.noCost),
              )
            }
          Split(Space, 0).withSingleLine(afterArrow).andPolicy(policy)
        }
      }
      @tailrec
      def isSelect(ma: Member.Apply): Boolean = ma.fun match {
        case x: Member.Apply => isSelect(x)
        case x => x.is[Term.Select]
      }
      val useIndent = ac.parent match {
        case Some(p: Term.Apply) =>
          (style.getFewerBraces() match {
            case Indents.FewerBraces.never => false
            case Indents.FewerBraces.always => true
            case Indents.FewerBraces.beforeSelect => p.parent.is[Term.Select]
          }) && !isSelect(p) // select is taken care off elsewhere
        case _ => false
      }
      val indent =
        if (useIndent) style.indent.main + style.indent.getSignificant else -1
      new OptionalBraces {
        def owner = ac.parentOrNull
        def block: Tree = ac
        def splits = args match {
          case (tf: Member.Function) :: Nil
              if (style.newlines.beforeCurlyLambdaParams ne
                Newlines.BeforeCurlyLambdaParams.always) &&
                // https://dotty.epfl.ch/docs/internals/syntax.html
                (tf.paramClause match { // LambdaStart
                  case tpc @ Term.ParamClause(tp :: Nil, mod) => mod.isEmpty &&
                    tp.mods.isEmpty && tp.decltpe.isEmpty ||
                    isEnclosedWithinParens(tpc)
                  case _ => true // multiple params are always in parens
                }) =>
            getSplits(ac, forceNL = false, indentOpt = indent) match {
              case Seq(s, rs*) if !s.isNL => funcSplit(tf)(s.fileLine) +: rs
              case ss => ss
            }
          case _ => getSplits(ac, forceNL = true, indentOpt = indent)
        }
      }
    }
  }

  private object WithImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = {
      val lo = ft.meta.leftOwner
      def createImpl(tb: Tree.Block, ownerOpt: => Tree) =
        if (
          nft.right.is[T.LeftBrace] && (nft.meta.rightOwner eq tb) ||
          tb.begOffset > nft.right.start
        ) null
        else new OptionalBraces {
          def owner = ownerOpt
          def block: Tree = lo
          def splits = getSplits(lo, forceNL = true)
        }
      lo match {
        case t: Template => createImpl(t.body, t.parentOrNull)
        case t: Type.Refine => createImpl(t.body, t)
        case _ => null
      }
    }
  }

  private object BlockImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = {
      val leftOwner = ft.meta.leftOwner
      findTreeWithParentSimple(nft.meta.rightOwner)(_ eq leftOwner) match {
        case t: Term.Block =>
          val b = getBlockWithNonSingleTermStat(t)
          if ((b eq null) || b.stats.isEmpty) null
          else if (WithStats.skip(nft, b.stats.head)) null
          else new WithStats(t, t.parentOrNull)
        case _ => null
      }
    }
  }

  private object RightParenImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = {
      import ftoks.*
      def createImpl[A <: Tree](ownerTree: A, blockTree: Tree)(
          splitsRef: A => Seq[Split],
      ) = new OptionalBraces {
        def owner: Tree = ownerTree
        def block: Tree = blockTree
        def splits = splitsRef(ownerTree)
      }
      def createKwDo(ownerTree: Tree.WithBody) =
        if (nft.right.is[T.KwDo]) null
        else createImpl(ownerTree, ownerTree.body)(_.body match {
          case t: Term.Block =>
            if (!isTreeSingleExpr(t)) getSplits(t, forceNL = true)
            // the block exists only for the comment line; indent as without it
            else if (getLastNotTrailingComment(t).nnHas(_.isLeft))
              getSplits(t, forceNL = true, indentOpt = style.indent.main)
            else Nil
          case _ => Nil
        })
      ft.meta.leftOwner match {
        case ParamClauseParent(pp: Defn.ExtensionGroup)
            if !nft.right.is[T.LeftBrace] && (tokenBefore(pp.body) eq ft) =>
          createImpl(pp, pp.body)(pp =>
            getSplits(pp.body, shouldBreakInOptionalBraces(ft)),
          )
        case t: Term.If if !nft.right.is[T.KwThen] && {
              !isTreeSingleExpr(t.thenp) || t.thenp.is[Tree.CasesBlock] || {
                val x = getLastNotTrailingComment(t.thenp)
                (x ne null) && x.isLeft
              } ||
              !ifWithoutElse(t) &&
              (isElsePWithOptionalBraces(t) ||
                existsBlockIfWithoutElse(t.thenp, false))
            } => createImpl(t, t.thenp)(getSplitsForIf(_))
        case t: Term.EnumeratorsBlock => t.parent match {
            case Some(p: Term.For) => createKwDo(p)
            case _ => null
          }
        case t: Term.While => createKwDo(t)
        case _ => null
      }
    }
  }

  private object RightBraceImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.meta.leftOwner match {
      case t: Term.EnumeratorsBlock if !nft.right.is[T.KwDo] =>
        t.parent match {
          case Some(p: Term.For) =>
            val body = p.body
            def getBlockSplits(indent: Int = -1) = {
              val ss = getSplits(body, true, indentOpt = indent)
              /* match the cost of a single-expression body (`checkComment`);
               * at 0, the enumerators would stay on the line of `{` */
              if (ftoks.isAttachedCommentThenBreak(ft)) ss.penalize(1) else ss
            }
            new OptionalBraces {
              def owner: Tree = p
              def block: Tree = body
              def splits: Seq[Split] = body match {
                case b: Term.Block =>
                  if (!isTreeSingleExpr(b)) getBlockSplits()
                  else {
                    val x = ftoks.getLastNotTrailingComment(b)
                    if ((null eq x) || x.isRight) Nil
                    else getBlockSplits(style.indent.main)
                  }
                case _ => Nil // the router handles the splits of a single expression
              }
            }
          case _ => null
        }
      case _ => null
    }
  }

  private object RightArrowImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.meta.leftOwner match {
      case t: Case => // unsupported except for right brace, or when ends in comment
        new OptionalBraces {
          def owner: Tree = null
          def block: Tree = t.body
          def splits = {
            val x = ftoks.getLastNotTrailingComment(t)
            if ((x eq null) || x.isRight) Nil else Seq(Split(Newline2x(ft), 0))
          }
        }
      case t @ Tree.WithBody(b: Tree.CasesBlock) if nft.right.is[T.KwCase] =>
        new OptionalBraces {
          def owner: Tree = t
          def block: Tree = b
          def splits = getSplits(b, forceNL = true)
        }
      case t: Term.FunctionLike => FunctionArrowImpl.get(t)
      case _ => BlockImpl.create(nft)
    }
  }

  private object ContextArrowImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.leftOwner match {
      case t: Term.FunctionLike => FunctionArrowImpl.get(t)
      case _ => BlockImpl.create(nft)
    }
  }

  private object FunctionArrowImpl {
    def get(t: Term.FunctionLike)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
    ): OptionalBraces = {
      val skip = isTreeSingleExpr(t.body) || isBlockFunction(t)
      if (skip) null // not really optional braces
      else new OptionalBraces {
        def owner: Tree = t
        def block: Tree = t.body
        def splits = {
          val (afterCurlySpace, afterCurlyNewlines) = Modification
            .getSpaceAndNewlineAfterCurlyLambda(ft.newlinesBetween)
          getSplits(
            t.body,
            forceNL = !afterCurlySpace || isTreeMultiStatBlock(t.body),
            nlModOpt = afterCurlyNewlines,
          )
        }
      }
    }
  }

  private object ForImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.meta.leftOwner match {
      case t: Tree.WithEnumeratorsBlock if isSeqMulti(t.enums) =>
        val x = t.enumsBlock
        if (WithStats.skip(nft, x.enums.head)) null
        else {
          val last = ftoks.getLast(x)
          /* a comment line at the end belongs to the enumerators' region, as the
           * parser reads it */
          val body = if (last.left.is[T.Comment]) x else x.enums.last
          new WithStats(body, t, nlOnly = false)
        }
      case _ => null
    }
  }

  private object WhileImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.meta.leftOwner match {
      case t: Term.While => t.expr match {
          case b: Term.Block
              if isMultiStatBlock(b) && ftoks.matchingRightOrNull(nft)
                .orHas(_.left.end < b.endOffset) =>
            new OptionalBraces {
              def owner: Tree = t
              def block: Tree = b
              def splits = {
                val dangle = style.danglingParentheses.ctrlSite
                val forceNL = !nft.right.is[T.LeftParen]
                getSplits(b, forceNL = forceNL, danglingKeyword = dangle)
              }
            }
          case _ => null
        }
      case _ => null
    }
  }

  private object DoImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = {
      val lo = ft.meta.leftOwner
      def createImpl(body: Tree) = new OptionalBraces {
        def owner = lo
        def block: Tree = body
        def splits = getSplitsMaybeBlock(body)
      }
      lo match {
        case t: Tree.WithBody => createImpl(t.body)
        case _ => null
      }
    }
  }

  private object EqualsImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.meta.leftOwner match {
      case t: Ctor.Secondary =>
        if (t.body.stats.isEmpty) null
        else if (WithStats.skip(nft, t.body.init)) null
        else new WithStats(t.body, t.parentOrNull)
      case t @ Tree.WithBody(b) =>
        val block = b match {
          case x: Term.Block => getBlockWithNonSingleTermStat(x)
          case x: Tree.CasesBlock => x
          case _ => null
        }
        if (block eq null) getMaybeFewerBracesSelectSplits(b)
        else WithStats(nft, block.stats.head, b, t)
      case _ => BlockImpl.create(nft)
    }
  }

  private object TryImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = {
      val lo = ft.meta.leftOwner
      def createImpl(expr: Term, finallyp: Option[Term], usesOB: => Boolean) =
        new OptionalBraces {
          def owner = lo
          def block: Tree = expr
          def splits =
            if (!isTreeSingleExpr(expr)) getSplits(expr, true)
            else if (finallyp.exists(isTreeUsingOptionalBraces) || usesOB)
              getSplits(expr, shouldBreakInOptionalBraces(ft))
            else Nil
        }
      ft.meta.leftOwner match {
        case t: Term.Try =>
          createImpl(t.expr, t.finallyp, isCatchUsingOptionalBraces(t))
        case t: Term.TryWithHandler => createImpl(t.expr, t.finallyp, false)
        case _ => null
      }
    }
  }

  private def isCatchUsingOptionalBraces(
      tree: Term.Try,
  )(implicit ftoks: FormatTokens): Boolean = tree.catchp.headOption
    .exists(x => !ftoks.tokenBefore(x).left.is[T.LeftBrace])

  private object CatchImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.meta.leftOwner match {
      case t: Term.Try => t.catchClause match {
          case Some(cb: Term.CasesBlock) =>
            val nlOnly = cb.cases match {
              // to avoid next expression being interpreted as body
              case head :: Nil => shouldBreakInOptionalBraces(ft) ||
                t.finallyp.isEmpty &&
                (isEmptyTree(head.body) || {
                  val x = ftoks.getLast(cb)
                  (x ne null) && {
                    val xend = ftoks.nextNonCommentSameLine(x)
                    xend.right match {
                      case _: T.Comment => !xend.hasBlankLine
                      case _ => false
                    }
                  }
                })
              case _ => true
            }
            new OptionalBraces {
              def owner: Tree = t
              def block: Tree = cb
              def splits = getSplits(
                cb,
                forceNL = nlOnly,
                forceNLIfTrailingStandaloneComments = false,
              )
            }
          case _ => null
        }
      case _ => null
    }
  }

  private object FinallyImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = {
      val lo = ft.meta.leftOwner
      def createImpl(usingOB: => Boolean)(finallyExpr: Tree) = {
        val isMulti = !isTreeSingleExpr(finallyExpr)
        def usesOB = isMulti || usingOB
        def forceNL = isMulti || shouldBreakInOptionalBraces(ft)
        new OptionalBraces {
          def owner = lo
          def block: Tree = finallyExpr
          def splits = if (usesOB) getSplits(finallyExpr, forceNL) else Nil
        }
      }
      lo match {
        case t: Term.Try => t.finallyp match {
            case Some(x) => createImpl(
                isCatchUsingOptionalBraces(t) ||
                  isTreeUsingOptionalBraces(t.expr),
              )(x)
            case _ => null
          }
        case t: Term.TryWithHandler => t.finallyp match {
            case Some(x) => createImpl(isTreeUsingOptionalBraces(t.expr))(x)
            case _ => null
          }
        case _ => null
      }
    }
  }

  private object MatchImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.meta.leftOwner match {
      case t @ Tree.WithCasesBlock(x) => WithStats
          .fromStats(nft, x.cases, t, t, indentOpt = style.indent.matchSite)
      case _ => null
    }
  }

  private object ThenImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.meta.leftOwner match {
      case t: Term.If => new OptionalBraces {
          def owner: Tree = t
          def block: Tree = t.thenp
          def splits = getSplitsForIf(t)
        }
      case _ => null
    }
  }

  private object IfImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.meta.leftOwner match {
      case t: Term.If => t.cond match {
          case b: Term.Block
              if ftoks.matchingRightOrNull(nft)
                .nnFold(isMultiStatBlock(b))(_.left.end < b.endOffset) =>
            new OptionalBraces {
              def owner: Tree = t
              def block: Tree = b
              def splits = {
                val dangle = style.danglingParentheses.ctrlSite
                val forceNL = !nft.right.is[T.LeftParen]
                getSplits(b, forceNL, dangle)
              }
            }
          case _ => null
        }
      case _ => null
    }
  }

  private object ElseImpl extends Factory {
    def create(nft: FT)(implicit
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
        rewrites: Rewrites,
    ): OptionalBraces = ft.meta.leftOwner match {
      case t: Term.If =>
        val forceNL = getTreeSingleExpr(t.elsep) match {
          case x: Term.If =>
            val forceNL = ftoks.isJustBeforeTree(nft)(x) && {
              /* read past a `{` that we remove: if the braces stay, `{` follows
               * `else`, and the output keeps only the break after `{` */
              val eft = if (ft.right.is[T.LeftBrace]) ftoks.next(ft) else ft
              eft.hasBreak && (eft.right.is[T.Comment] || style.newlines.keep)
            }
            if (forceNL) MaybeBool.True else MaybeBool.Maybe
          case _: Tree.CasesBlock | null => MaybeBool.True
          case _ if {
                val x = ftoks.getLastNotTrailingComment(t)
                (x ne null) && x.isLeft
              } => MaybeBool.True
          case _ if !isThenPWithOptionalBraces(t) => MaybeBool.Maybe
          case _ => MaybeBool(shouldBreakInOptionalBraces(ft))
        }
        if (forceNL eq MaybeBool.Maybe) null
        else new OptionalBraces {
          def owner: Tree = t
          def block: Tree = t.elsep
          def splits = getSplits(t.elsep, forceNL.asBoolean)
        }
      case _ => null
    }
  }

  private def getSplitsMaybeBlock(tree: Tree, danglingKeyword: Boolean = true)(
      implicit
      fileLine: FileLine,
      style: ScalafmtConfig,
      ft: FT,
      ftoks: FormatTokens,
  ): Seq[Split] = {
    val forceNL = !hasSingleTermStatIfBlock(tree) ||
      shouldBreakInOptionalBraces(ft) || tree.is[Tree.CasesBlock]
    getSplits(tree, forceNL, danglingKeyword)
  }

  private def getMaybeFewerBracesSelectSplits(body: Tree)(implicit
      ft: FT,
      style: ScalafmtConfig,
      ftoks: FormatTokens,
  ): OptionalBraces = {
    import ftoks.*
    val selectLike = Select.first(body, enclosed = true)
    val keep = selectLike.nnHas(_.qual match {
      case q @ (_: Term.ForClause | _: Term.ApplyInfix |
          _: Term.SelectPostfix) => !isEnclosedInMatching(q)
      case _ => false
    })
    if (!keep) return null
    new OptionalBraces {
      def splits: Seq[Split] = {
        val noFbIndent = style.getFewerBraces() == Indents.FewerBraces.never
        val indentLen =
          if (noFbIndent) style.indent.getSignificant
          else style.indent.main + style.indent.getSignificant
        val dot = prev(prevNonCommentBefore(selectLike.nameFt))
        val beforeDot = prevNonCommentSameLine(dot)
        val policy = Policy.End <= beforeDot ==>
          Policy.onRight(dot, "NL-NOIND-SELECT") {
            case Decision(`beforeDot`, ss) => ss.flatMap(s =>
                if ((dot eq beforeDot) && !s.isNL) None
                else Some(s.deActivateFor(SplitTag.SelectChainFirstNL)),
              )
            case Decision(_, ss) => ss
                .map(_.deActivateFor(SplitTag.SelectChainFirstNL))
          }
        val nlSplit = Split(Newline2x(ft), 1, policy)
          .withIndent(indentLen, beforeDot, ExpiresOn.After)
        Seq(nlSplit)
      }
      def block: Tree = body
      def owner: Tree = body.parentOrNull
    }
  }

  private class WithStats(
      body: Tree,
      val owner: Tree,
      nlOnly: Boolean = true,
      indentOpt: Int = -1,
  )(implicit
      fileLine: FileLine,
      style: ScalafmtConfig,
      ft: FT,
      ftoks: FormatTokens,
  ) extends OptionalBraces {
    def splits: Seq[Split] = {
      val forceNL = nlOnly || shouldBreakInOptionalBraces(ft)
      getSplits(body, forceNL = forceNL, indentOpt = indentOpt)
    }
    def block: Tree = body
  }

  private object WithStats {

    def skip(nft: FT, head: Tree)(implicit ftoks: FormatTokens): Boolean =
      (head eq null) || !ftoks.isJustBeforeTree(nft)(head)

    def apply(
        nft: FT,
        head: Tree,
        body: Tree,
        owner: Tree,
        nlOnly: Boolean = true,
        indentOpt: Int = -1,
    )(implicit
        fileLine: FileLine,
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
    ): WithStats =
      if (skip(nft, head)) null
      else new WithStats(body, owner, nlOnly, indentOpt)

    def fromStats(
        nft: FT,
        stats: Seq[Tree],
        body: Tree,
        owner: Tree,
        nlOnly: Boolean = true,
        indentOpt: Int = -1,
    )(implicit
        fileLine: FileLine,
        style: ScalafmtConfig,
        ft: FT,
        ftoks: FormatTokens,
    ): WithStats =
      if (stats.isEmpty) null
      else apply(nft, stats.head, body, owner, nlOnly, indentOpt)
  }

  private def getSplitsForIf(t: Term.If)(implicit
      fileLine: FileLine,
      style: ScalafmtConfig,
      ft: FT,
      ftoks: FormatTokens,
  ): Seq[Split] = {
    def nestedIf(x: Term.If) = {
      val forceNL = shouldBreakInOptionalBraces(ft) ||
        !ifWithoutElse(t) && existsOpenIfWithoutElse(x)
      getSplits(t.thenp, forceNL)
    }
    t.thenp match {
      case x: Term.If => nestedIf(x)
      case Term.Block((x: Term.If) :: Nil) => nestedIf(x)
      case x => getSplitsMaybeBlock(x, false)
    }
  }

  // an `else` after the closing paren can't attach to an `if` within the parens
  private def existsOpenIfWithoutElse(
      t: Term.If,
  )(implicit ftoks: FormatTokens): Boolean = !ftoks.isEnclosedWithinParens(t) &&
    (t.thenp match {
      case x: Term.If if existsOpenIfWithoutElse(x) => true
      case _ => t.elsep match {
          case x: Term.If => existsOpenIfWithoutElse(x)
          case _ => ifWithoutElse(t)
        }
    })

  private def isThenPWithOptionalBraces(
      tree: Term.If,
  )(implicit ftoks: FormatTokens, rewrites: Rewrites): Boolean = {
    import ftoks.*
    val thenp = tree.thenp
    val before = tokenJustBeforeWithBraces(thenp)
    // a rule may have turned `)` into `then`, or removed the `{` of `thenp`
    rewrites.rewrittenOnLeft(prevNonComment(before)).nnMap(_.left) match {
      case _: T.KwThen => true
      case _: T.LeftBrace => false
      case _ => !isTreeSingleExpr(thenp) &&
        (!rewrites.rewrittenOnLeft(next(before))
          .nnHas(_.left.is[T.LeftBrace]) || {
          val m = matchingRightOrNull(before)
          (m ne null) && m.left.end < thenp.endOffset
        })
    }
  }

  @tailrec
  private def isElsePWithOptionalBraces(
      tree: Term.If,
  )(implicit ftoks: FormatTokens, rewrites: Rewrites): Boolean = {
    val elsep = tree.elsep
    !ftoks.tokenJustBeforeWithBraces(elsep).right.is[T.LeftBrace] &&
    (elsep match {
      case t: Term.If => isThenPWithOptionalBraces(t) ||
        !ifWithoutElse(t) && isElsePWithOptionalBraces(t)
      case Term.Block((t: Term.If) :: Nil) => isThenPWithOptionalBraces(t) ||
        !ifWithoutElse(t) && isElsePWithOptionalBraces(t)
      case t => !isTreeSingleExpr(t)
    })
  }

  private def shouldBreakInOptionalBraces(
      ft: FT,
  )(implicit style: ScalafmtConfig): Boolean = {
    val beforeBody = style.newlines.getBeforeBody
    if (beforeBody.ignoreSourceSplit) beforeBody eq Newlines.unfold
    else ((beforeBody eq Newlines.keep) || ft.right.is[T.Comment]) &&
    ft.hasBreak
  }

  private def isTreeUsingOptionalBraces(tree: Tree)(implicit
      ftoks: FormatTokens,
  ): Boolean = !isTreeSingleExpr(tree) && !ftoks.tokenBefore(tree)
    .left.is[T.LeftBrace]

  def indentAndBreakBeforeCtrl[A](tree: Tree, split: Split)(implicit
      style: ScalafmtConfig,
      classifier: Classifier[T, A],
      ftoks: FormatTokens,
  ): Split = {
    import ftoks.*
    if (!style.dialect.allowSignificantIndentation) return null

    val beg = getHead(tree)
    if (tree.is[Term.Block] && !isWithoutBraces(tree, beg) && !split.isNL)
      return null
    val end = getLastNonTrivial(tree)

    val close = getClosingIfWithinParens(end)(beg)
    val kw = nextAfterNonComment(if (close eq null) end else next(close))
    if (!kw.left.is[A]) return null

    val indent = style.indent.ctrlSite.getOrElse(style.indent.getSignificant)
    // after parens, keep the source break unless the source is ignored
    val breakBeforeKw = style.danglingParentheses.ctrlSite &&
      ((close eq null) || style.newlines.sourceIgnored)
    def policy =
      if (split.isNL) decideNewlinesOnlyBeforeClose(kw)
      else decideNewlinesOnlyBeforeCloseOnBreak(kw)
    split.withIndent(indent, kw, ExpiresOn.Before)
      .andPolicy(if (breakBeforeKw) policy else null)
  }

}
