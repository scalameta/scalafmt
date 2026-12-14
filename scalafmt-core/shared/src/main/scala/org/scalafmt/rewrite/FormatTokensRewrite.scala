package org.scalafmt
package rewrite

import org.scalafmt.config.ScalafmtConfig
import org.scalafmt.internal.*
import org.scalafmt.util.StyleMap

import scala.meta.Tree
import scala.meta.classifiers.*
import scala.meta.tokens.Token as T

import scala.annotation.tailrec
import scala.collection.mutable
import scala.reflect.ClassTag

class FormatTokensRewrite(
    ftoks: FormatTokens,
    styleMap: StyleMap,
    rules: Seq[FormatTokensRewrite.Rule],
    range: Set[Range],
) {

  import FormatTokensRewrite.*

  private val arr = ftoks.arr

  /*
   * The algorithm is as follows:
   * - NB: each rewrite rule acts upon and modifies only the right token
   * - copy tokens which are not rewritten
   * - for rewritten tokens
   *   - add the old token to the lookup map, so we can find the replacement
   *   - for a replaced token, append it
   *   - for a removed token, merge whitespace into the next token
   * - finally, reassign indices and copy left from previous token's right
   */
  def rewrite: FormatTokens = {
    val result = Array.newBuilder[FT]
    result.sizeHint(arr.length)

    val tokenMap = new FormatTokens.TokenToIndexMapBuilder
    tokenMap.sizeHint(arr.length)

    val shiftedIndexMap = mutable.Map.empty[Int, Int]

    var remapped = false // tokenMap doesn't have isEmpty
    var appended = 0 // prior to scala 2.13, result didn't have length
    var nextidxToCopy = 0
    var lastToken: T = null // the right of the last format token in result

    def copySlice(end: Int): Unit = {
      val append = end - nextidxToCopy
      require(append >= -1) // make sure rewritten tokens are sorted
      if (append > 0) {
        appended += append
        result ++= arr.view.slice(nextidxToCopy, end)
        nextidxToCopy = end
        lastToken = arr(end - 1).right
      }
    }

    def append(xft: FT): Unit = {
      appended += 1
      result += xft
      lastToken = xft.right
    }
    /* inside the range, drop the whitespace copied into an appended token;
     * after a comment, keep one line break, or `//` would comment it out */
    val appendNew = (xft: FT) =>
      append(
        if (!xft.inside(range)) xft
        else lastToken match {
          case c: T.Comment =>
            if (xft.meta.newlinesBetween == 1) xft
            else xft.withBetween(Array[T](new T.LF(c.input, c.dialect, c.end)))
          case _ =>
            if (xft.between.isEmpty) xft else xft.withBetween(NoWhitespace)
        },
      )
    def appendAllNew(xft: FT, xfts: Seq[FT]): Unit = {
      appendNew(xft)
      if (xfts.nonEmpty) xfts.foreach(appendNew)
    }

    val rewrittenTokens = getRewrittenTokens
    var repl: Replacement = null
    while ({
      repl = rewrittenTokens.next()
      null ne repl
    }) {
      val ft = repl.ft
      val idx = ft.meta.idx
      val ftOld = arr(idx)
      val rtOld = ftOld.right

      copySlice(idx)

      @inline
      def advance(): Unit = nextidxToCopy += 1 // covers current element
      @inline
      def mapOld(dstidx: Int) = {
        remapped = true
        tokenMap.add(dstidx)(rtOld)
      }

      def replace(): Unit = {
        advance()
        append(ft)
        if (rtOld ne ft.right) mapOld(appended + getReplacedShift(ftOld, ft))
      }
      def remove(dstidx: Int): Unit = {
        advance()
        mapOld(dstidx)
        val nextIdx = idx + 1
        val nextFt = ftoks.at(nextIdx)
        val rtMeta = nextFt.meta
        val bw = mergeWhitespaceLeftToRight(ftOld.meta, rtMeta)
        if (bw ne null) arr(nextIdx) = nextFt.withBetween(bw)
      }
      repl.how match {
        case ReplacementType.Remove => remove(appended)
        case ReplacementType.Replace => replace()
        case r: ReplacementType.RemoveAndResurrect =>
          if (r.idx == idx) { // we moved here
            replace()
            shiftedIndexMap.put(idx, appended)
          } else // we moved from here
            remove(shiftedIndexMap.remove(r.idx).getOrElse(appended))
        case r: ReplacementType.AppendAfter =>
          if (idx == nextidxToCopy) {
            advance()
            append(ftOld)
          }
          remapped = true
          appendAllNew(r.ft, r.fts)
        case r: ReplacementType.ReplaceAndAppend =>
          replace()
          remapped = true
          appendAllNew(r.ft, r.fts)
      }
    }

    if (!remapped) ftoks
    else {
      copySlice(arr.length)
      val newarr = result.result()
      @tailrec
      def iter(idx: Int): Unit = if (idx < newarr.length) {
        val ft = newarr(idx)
        // reset all indices and set left from previous right (or first left)
        val (left, leftMeta) =
          if (idx == 0) {
            val headft = arr(0)
            headft.left -> headft.meta.left
          } else {
            val prevft = newarr(idx - 1)
            prevft.right -> prevft.meta.right
          }
        val newMeta = ft.meta.copy(idx = idx, left = leftMeta)
        newarr(idx) = ft.copy(left = left, meta = newMeta)
        tokenMap.add(idx)(left)
        iter(idx + 1)
      }
      iter(0)

      locally {
        val ft = newarr.last
        tokenMap.add(ft.meta.idx)(ft.right)
      }
      new FormatTokens(tokenMap.result())(newarr)
    }
  }

  /*
   * The algorithm is as follows:
   * - NB: each rewrite rule acts upon and modifies only the right token
   * - for every paired token (parens, braces, etc.), keep track of the index
   *   and the rule which applied to the open token, and use the same rule to
   *   the close token; if open wasn't rewritten, skip close; if close refuses
   *   to rewrite, reset the open replacement
   * - also, for paired tokens, observe if there is any intervening format:off
   *   and pass that information to the rule processing the close token; e.g.,
   *   in case of scala3 optional braces, with significant indentation, having
   *   a format:off anywhere between the two braces makes them non-optional
   * - for standalone tokens, simply invoke the rule and record any rewrites
   */
  private def getRewrittenTokens: Replacements = {
    implicit val session: Session = new Session(rules, arr)
    val tokens = session.tokens
    val leftDelimIndex = new mutable.ListBuffer[Int]()
    val formatOffStack = new mutable.ListBuffer[Boolean]()
    val afterRightStack = new mutable.ListBuffer[Replacement]()
    arr.foreach { implicit ft =>
      val formatOff = ft.meta.formatOff
      implicit val style = if (formatOff) null else styleMap.at(ft.right)

      def applyRules: Int = session.applyRules(rules)
      def afterRight(repl: Replacement): Unit =
        if (repl.afterRight >= 0) afterRightStack.prepend(repl)

      ft.right match {
        case _: T.OpenDelim =>
          formatOffStack.prepend(formatOff)
          val ldelimIdxOpt =
            if (formatOff) -1
            else session.claimedRule
              .nnFold(applyRules)(c => session.applyRule(c.rule))
          val ldelimIdx =
            if (ldelimIdxOpt >= 0) ldelimIdxOpt else session.claim(null)
          leftDelimIndex.prepend(ldelimIdx)

        case _: T.CloseDelim =>
          val lfmtOff = formatOffStack.remove(0)
          val ldelimIdx = leftDelimIndex.remove(0)
          if (lfmtOff && formatOffStack.nonEmpty) formatOffStack.update(0, true)
          val left = tokens(ldelimIdx)
          if (left ne null) {
            val ko = formatOff || session.claimedRule.nnHas(_.rule ne left.rule)
            if (ko) session(ldelimIdx) = null
            else left.onRightAndClaim(lfmtOff, ldelimIdx)
          }

        // above, only paired tokens
        // below, only non-paired tokens

        case _ if !formatOff =>
          val tx = applyRules
          if (tx >= 0) afterRight(tokens(tx))

        case _: T.Comment => // formatOff gets set only by comment
          if (formatOffStack.nonEmpty) formatOffStack.update(0, true)

        case _ =>
      }

      session.advanceSpanTo(ft.idx)

      val ftAfterIdx = ft.idx + 1
      while (
        afterRightStack.nonEmpty &&
        afterRightStack.head.afterRight == ftAfterIdx
      ) {
        val left = afterRightStack.remove(0)
        if (session.contains(left))
          if (formatOff) session(left) = null
          else {
            val (ltRepl, rtRepl) = left.onRightOrNull(hasFormatOff = false)
            session(left) = ltRepl
            if (rtRepl ne null) {
              if (!rtRepl.how.isInstanceOf[ReplacementType.AppendAfter])
                throw Error.InvariantViolated(rtRepl.ft)(
                  s"closing with a non-append at ${rtRepl.idx}",
                )
              session.appendOnRight(rtRepl)
            }
          }
      }

      if (!formatOff) session.applyAppendRules(rules).nnFor { repl =>
        session.appendOnRight(repl)
        afterRight(repl)
      }
    }
    new Replacements {
      private var idx = 0
      private var repl: Replacement = null
      def next(): Replacement = {
        while ((repl eq null) && idx < tokens.length) {
          repl = tokens(idx)
          idx += 1
        }
        val res = repl
        if (res ne null) repl = res.nextAppend
        res
      }
    }
  }

}

object FormatTokensRewrite {

  private val factories = Seq(
    RemoveScala3OptionalBraces,
    ConvertToNewScala3Syntax,
    RemoveEmptyDocstrings,
    RewriteTrailingCommas,
  )

  private[rewrite] trait Rule {
    def enabled(implicit style: ScalafmtConfig): Boolean
    // act on or modify only ft.right; process standalone or open (left) delim
    def onToken(implicit
        ft: FT,
        session: Session,
        style: ScalafmtConfig,
    ): Replacement
    // act on or modify only ft.right; process close (right) delim
    def onRight(left: Replacement, hasFormatOff: Boolean)(implicit
        ft: FT,
        session: Session,
        style: ScalafmtConfig,
    ): (Replacement, Replacement)

    protected final def removeToken(implicit
        ft: FT,
        style: ScalafmtConfig,
    ): Replacement = removeToken(Nil)

    protected final def removeToken(
        claim: List[Int] = Nil,
    )(implicit ft: FT, style: ScalafmtConfig): Replacement =
      Replacement(this, ft, ReplacementType.Remove, style, claim)

    protected final def appendTokensType(ft: FT, fts: FT*) =
      new ReplacementType.AppendAfter(ft, fts*)

    protected final def replaceToken(
        text: String,
        owner: Tree = null,
        claim: List[Int] = Nil,
        rtype: ReplacementType = ReplacementType.Replace,
        afterRight: Int = -1,
    )(tok: T)(implicit ft: FT, style: ScalafmtConfig): Replacement = {
      val mOld = ft.meta.right
      val mNew = mOld.copy(text = text, owner = owner ?? mOld.owner)
      val ftNew = ft.copy(right = tok, meta = ft.meta.copy(right = mNew))
      Replacement(this, ftNew, rtype, style, claim, afterRight)
    }

    protected final def replaceTokenBy(
        text: String,
        owner: Tree = null,
        claim: List[Int] = Nil,
        rtype: ReplacementType = ReplacementType.Replace,
    )(f: T => T)(implicit ft: FT, style: ScalafmtConfig): Replacement =
      replaceToken(text, owner, claim, rtype)(f(ft.right))

    protected final def replaceTokenIdent(text: String, t: T)(implicit
        ft: FT,
        style: ScalafmtConfig,
    ): Replacement = replaceToken(text)(
      new T.Ident(t.input, t.dialect, t.start, t.start + text.length, text),
    )

  }

  private[rewrite] trait RuleWithAppend extends Rule {
    def appendOnToken(implicit
        ft: FT,
        session: Session,
        style: ScalafmtConfig,
    ): Replacement
  }

  private[scalafmt] trait RuleFactory {
    def enabled(implicit style: ScalafmtConfig): Boolean
    def create(implicit ftoks: FormatTokens): Rule
    def priority: Int = 0
  }

  private def getFactories(implicit style: ScalafmtConfig): Seq[RuleFactory] =
    factories ++ style.rewrite.rules.collect { case x: RuleFactory => x }

  def getEnabledFactories(implicit style: ScalafmtConfig): Seq[RuleFactory] =
    getFactories.filter(_.enabled)

  def apply(
      ftoks: FormatTokens,
      styleMap: StyleMap,
      range: Set[Range],
  ): FormatTokens = {
    val enabledFactories = getEnabledFactories(styleMap.init).sortBy(_.priority)
    val rules = enabledFactories.map(_.create(ftoks))
    if (rules.isEmpty) ftoks
    else new FormatTokensRewrite(ftoks, styleMap, rules, range).rewrite
  }

  private[rewrite] trait WithSpan {
    private[FormatTokensRewrite] var spanShift: Int = 0
    private[FormatTokensRewrite] var blankGapId: Int = 0

    def advanceSpan(implicit ft: FT): Unit = {
      spanShift += ft.right.len
      if (ft.hasBlankLine) blankGapId += 1
    }

    def advanceSpanRange(beg: Int, end: Int, arr: Array[FT]): Int = {
      var idx = beg
      while (idx <= end) {
        advanceSpan(arr(idx))
        idx += 1
      }
      idx
    }
  }

  private[rewrite] class Session(rules: Seq[Rule], arr: Array[FT])
      extends WithSpan with OptionalBraces.Rewrites {

    private implicit val implicitSession: Session = this
    // map FT index to index in tokens below
    private val claimed = new Array[Int](arr.length)
    java.util.Arrays.fill(claimed, -1)
    private[FormatTokensRewrite] val tokens =
      new mutable.ArrayBuffer[Replacement]()
    private[FormatTokensRewrite] var maxClaimed = -1
    private var spanFtIdx: Int = 0

    def spanAt(ftIdx: Int): Int = arr(ftIdx).right.len
    def getSpan(repl: Replacement) = spanShift - repl.spanShift
    def getBlankGaps(repl: Replacement) = blankGapId - repl.blankGapId

    private def getSpanDelta(repl: Replacement): Int =
      if (repl eq null) 0 else repl.getSpanDelta

    def advanceSpanTo(ftIdx: Int): Unit =
      spanFtIdx = super.advanceSpanRange(spanFtIdx, ftIdx, arr)

    private def mergingBlanks(repl: Replacement) = repl.isRemove && arr(repl.idx)
      .hasBlankLine && arr(repl.idx + 1).hasBlankLine

    private def slotOf(ftIdx: Int): Int =
      if (ftIdx < 0 || ftIdx >= claimed.length) -1 else claimed(ftIdx)

    /** replace the head of the entry in slot `idx`, keeping its appends */
    def update(idx: Int, repl: Replacement): Unit = {
      val orepl = tokens(idx)
      if ((null eq orepl) || !orepl.isAppend) replace(idx, null, orepl, repl)
      else if ((repl ne null) && (repl ne orepl)) {
        repl.nextAppend = orepl
        tokens(idx) = repl
        addSpan(repl)
      }
    }

    /** replace `left`, the head or an append; remove it if `repl` is null */
    def update(left: Replacement, repl: Replacement): Unit = if (left ne repl) {
      val idx = slotOf(left.idx)
      if (idx >= 0) {
        var prev: Replacement = null
        var orepl = tokens(idx)
        while ((orepl ne null) && (orepl ne left)) {
          prev = orepl
          orepl = orepl.nextAppend
        }
        if (orepl ne null) replace(idx, prev, orepl, repl)
      }
    }

    /** put `repl` in place of `orepl`, which follows `prev` or heads slot `idx`
      */
    private def replace(
        idx: Int,
        prev: Replacement,
        orepl: Replacement,
        repl: Replacement,
    ): Unit = if (orepl ne repl) {
      def getBlankGapDelta(r: Replacement) =
        if ((r ne null) && mergingBlanks(r)) -1 else 0
      val next = if (orepl eq null) null else orepl.nextAppend
      val node =
        if (repl eq null) next
        else {
          repl.nextAppend = next
          repl
        }
      if (prev eq null) tokens(idx) = node else prev.nextAppend = node
      val delta = getSpanDelta(repl) - getSpanDelta(orepl)
      val blankGapDelta = getBlankGapDelta(repl) - getBlankGapDelta(orepl)
      spanShift += delta
      blankGapId += blankGapDelta
      if ((repl ne null) && (orepl ne null)) repl
        .copySpanFrom(orepl, delta, blankGapDelta)
    }

    /** whether `repl` is still the head or an append of its entry */
    def contains(repl: Replacement): Boolean = {
      val idx = slotOf(repl.idx)
      idx >= 0 && {
        var x = tokens(idx)
        while ((x ne null) && (x ne repl)) x = x.nextAppend
        x ne null
      }
    }

    private def append(repl: Replacement): Unit = {
      tokens.append(repl)
      if (repl ne null) addSpan(repl)
    }

    private def addSpan(repl: Replacement): Unit = {
      spanShift += repl.getSpanDelta
      if (mergingBlanks(repl)) blankGapId -= 1
      repl.copySpanFrom(this)
    }

    /** add `repl`, an `AppendAfter` built from `ft`, after the right of `ft` */
    def appendOnRight(repl: Replacement)(implicit ft: FT): Unit = {
      val ftIdx = ft.idx
      if (repl.idx != ftIdx) throw Error
        .InvariantViolated(ft)(s"appending after ${repl.idx} at $ftIdx")
      val head = claimedRule(ftIdx)
      if ((head eq null) || head.idx != ftIdx) {
        claimed(ftIdx) = tokens.length
        append(repl)
      } else {
        var last = head
        while (last.nextAppend ne null) last = last.nextAppend
        last.nextAppend = repl
        addSpan(repl)
      }
    }

    /** the first append after the right of the FT at `ftIdx`, or null */
    def appendedOnRight(ftIdx: Int): Replacement = {
      val head = claimedRule(ftIdx)
      if ((head eq null) || head.idx != ftIdx) null
      else if (head.isAppend) head
      else head.nextAppend
    }

    def getClaimed(ftIdx: Int): (Int, Replacement) = {
      val x = slotOf(ftIdx)
      if (x < 0) null
      else {
        val repl = tokens(x)
        val ok = (repl eq null) || repl.idx == ftIdx
        if (ok) (x, repl) else null
      }
    }

    @inline
    def claimedRule(implicit ft: FT): Replacement = claimedRule(ft.meta.idx)

    @inline
    def claimedRuleOnLeft(ft: FT): Replacement = claimedRule(ft.meta.idx - 1)

    @inline
    def claimedRule(ftIdx: Int): Replacement = {
      val idx = slotOf(ftIdx)
      if (idx < 0) null else tokens(idx)
    }

    @inline
    def claim(repl: Replacement)(implicit ft: FT): Int = {
      if (repl ne null) repl.how match {
        case rt: ReplacementType.RemoveAndResurrect =>
          getClaimed(rt.idx) match {
            case (oidx, x) if x != null && x.isRemove =>
              this(oidx) = repl.copy(ft = repl.ft.withIdx(rt.idx))
            case _ =>
          }
        case _: ReplacementType.AppendAfter => throw Error
            .InvariantViolated(repl.ft)(s"claiming an append at ${repl.idx}")
        case _ =>
      }
      justClaim(ft.idx)(repl)
    }

    private def justClaim(ftIdx: Int)(repl: Replacement): Int = {
      advanceSpanTo(ftIdx)
      val idx = tokens.length
      val claimedIdx = claimed(ftIdx)
      val preClaimed = claimedIdx >= 0
      if (
        preClaimed && {
          val oldrepl = tokens(claimedIdx)
          oldrepl == null || oldrepl.idx == ftIdx
        }
      ) {
        this(claimedIdx) = repl
        claimedIdx
      } else {
        require(ftIdx > maxClaimed, s"claiming token at $ftIdx <= $maxClaimed")
        maxClaimed = ftIdx
        claimed(ftIdx) = idx
        append(repl)
        idx
      }
    }

    private[FormatTokensRewrite] def applyRule(
        attemptedRule: Rule,
    )(implicit ft: FT, style: ScalafmtConfig): Int =
      if (attemptedRule.enabled) {
        val repl = attemptedRule.onToken
        if (repl eq null) -1
        else {
          val idx = claim(repl)
          var xs = repl.claim
          while (xs.nonEmpty) {
            val x = xs.head
            if (claimed(x) < 0) claimed(x) = idx
            xs = xs.tail
          }
          idx
        }
      } else -1

    private[FormatTokensRewrite] def applyRules(
        rules: Seq[Rule],
    )(implicit ft: FT, style: ScalafmtConfig): Int = {
      @tailrec
      def iter(remainingRules: Seq[Rule]): Int = remainingRules match {
        case r +: rs =>
          val res = applyRule(r)
          if (res >= 0) res else iter(rs)
        case _ => -1
      }
      iter(rules)
    }

    @tailrec
    private[FormatTokensRewrite] final def applyAppendRules(
        rules: Seq[Rule],
    )(implicit ft: FT, style: ScalafmtConfig): Replacement = rules match {
      case r +: rs => r match {
          case r: RuleWithAppend if r.enabled =>
            val res = r.appendOnToken
            if (res eq null) applyAppendRules(rs) else res
          case _ => applyAppendRules(rs)
        }
      case _ => null
    }

    def rule[A >: Null <: Rule](implicit
        tag: ClassTag[A],
        sc: ScalafmtConfig,
    ): A = rules.find(tag.runtimeClass.isInstance) match {
      case Some(x) =>
        val rule = x.asInstanceOf[A]
        if (rule.enabled) rule else null
      case _ => null
    }

    def isRemovedOnLeftOpt(x: FT): MaybeBool = {
      val ftIdx = x.meta.idx - 1
      val repl = claimedRule(ftIdx)
      if ((repl eq null) || repl.idx != ftIdx) MaybeBool.Maybe
      else MaybeBool(repl.isRemove)
    }

    def isRemovedOnLeft(x: FT, ok: Boolean): Boolean = isRemovedOnLeftOpt(x)
      .getBoolean(!ok) == ok

    def rewrittenOnLeft(ft: FT): FT = {
      val ftIdx = ft.meta.idx - 1
      val repl = claimedRule(ftIdx)
      if ((repl eq null) || repl.idx != ftIdx) ft
      else if (repl.isRemove) null
      else if (repl.how ne ReplacementType.Replace) ft
      else {
        val rft = repl.ft
        if (rft.right eq ft.left) ft
        else ft.copy(left = rft.right, meta = ft.meta.copy(left = rft.meta.right))
      }
    }

  }

  private[rewrite] case class Replacement(
      rule: Rule,
      ft: FT,
      how: ReplacementType,
      style: ScalafmtConfig,
      // list of FT indices, with the claimed token on the **right**
      claim: List[Int] = Nil,
      afterRight: Int = -1,
  ) extends WithSpan {
    def getSpanDelta(implicit session: Session): Int = how.getSpanDelta(ft)
    def copySpanFrom(other: WithSpan, span: Int = 0, gap: Int = 0): Unit = {
      spanShift = other.spanShift + span
      blankGapId = other.blankGapId + gap
    }

    /** the next append of the same entry; mutable, since the stack and the
      * callbacks hold appends by identity while their regions are open
      */
    private[FormatTokensRewrite] var nextAppend: Replacement = null

    @inline
    def isRemove: Boolean = how eq ReplacementType.Remove
    @inline
    def isAppend: Boolean = how.isInstanceOf[ReplacementType.AppendAfter]
    @inline
    def idx: Int = ft.meta.idx

    def onRight(hasFormatOff: Boolean)(implicit
        ft: FT,
        session: Session,
        style: ScalafmtConfig,
    ): (Replacement, Replacement) =
      if (rule.enabled) rule.onRight(this, hasFormatOff) else null

    private[FormatTokensRewrite] def onRightOrNull(
        hasFormatOff: Boolean,
    )(implicit
        ft: FT,
        session: Session,
        style: ScalafmtConfig,
    ): (Replacement, Replacement) = onRight(hasFormatOff) ?? (null, null)

    def onRightAndClaim(hasFormatOff: Boolean, leftIdx: Int)(implicit
        ft: FT,
        session: Session,
        style: ScalafmtConfig,
    ): Unit = {
      val (ltRepl, rtRepl) = onRightOrNull(hasFormatOff)
      session(leftIdx) = ltRepl
      session.claim(rtRepl)
    }
  }

  private[rewrite] trait Replacements {
    def next(): Replacement // null when done
  }

  private[rewrite] sealed trait ReplacementType {
    def getSpanDelta(xft: FT)(implicit session: Session): Int
  }
  private[rewrite] object ReplacementType {
    object Remove extends ReplacementType {
      override def toString: String = "REMOVE"
      def getSpanDelta(xft: FT)(implicit session: Session): Int =
        -session.spanAt(xft.idx)
    }
    object Replace extends ReplacementType {
      override def toString: String = "REPLACE"
      def getSpanDelta(xft: FT)(implicit session: Session): Int =
        -session.spanAt(xft.idx) + xft.right.len
    }
    class RemoveAndResurrect(val idx: Int) extends ReplacementType {
      override def toString: String = s"REMOVE/RESURRECT($idx)"
      def getSpanDelta(xft: FT)(implicit session: Session): Int =
        -session.spanAt(idx) + xft.right.len
    }
    class AppendAfter(val ft: FT, val fts: FT*) extends ReplacementType {
      override def toString: String = "APPEND/AFTER"
      def getSpanDelta(xft: FT)(implicit session: Session): Int = fts
        .foldLeft(ft.right.len)(_ + _.right.len)
    }
    class ReplaceAndAppend(val ft: FT, val fts: FT*) extends ReplacementType {
      override def toString: String = "REPLACE/APPEND"
      def getSpanDelta(xft: FT)(implicit session: Session): Int =
        -session.spanAt(xft.idx) + fts.foldLeft(ft.right.len)(_ + _.right.len)
    }
  }

  private val NoWhitespace = Array.empty[T]

  /** The offset from the replacement at which to map the replaced token;
    * nonzero if the replacement belongs outside every tree that the replaced
    * token bounds
    */
  private def getReplacedShift(ftOld: FT, ft: FT): Int = {
    val owner = ftOld.meta.rightOwner
    val newOwner = ft.meta.rightOwner
    val rt = ftOld.right
    val isClosed = rt.is[T.CloseDelim]
    // how far a tree extends past the replaced token
    def outward(tree: Tree): Int =
      if (isClosed) tree.endOffset - rt.end else rt.start - tree.begOffset
    @tailrec
    def isWithinBounded(tree: Tree): Boolean = {
      val out = outward(tree)
      if (out >= 0) out == 0
      else tree.parent match {
        case Some(p) => isWithinBounded(p)
        case _ => true
      }
    }
    val attached =
      (owner eq newOwner) || outward(owner) != 0 || isWithinBounded(newOwner)
    if (attached) 0 else if (isClosed) -1 else 1
  }

  private def mergeWhitespaceLeftToRight(lt: FT.Meta, rt: FT.Meta): Array[T] = {
    import FT.isNL
    val rtBW = rt.between
    val rtNumNL = rt.newlinesBetween
    if (rtNumNL >= 2) null // right has a blank line, nothing to get from left
    else {
      val ltBW = lt.between
      if (rtNumNL >= lt.newlinesBetween) null // right has at least as many newlines
      else {
        // left has more newlines than right (so it's non-empty)
        /* for special comment handling: if right ends in a newline, we must
         * end in a newline as well; otherwise, append at least one space */
        val rtEndsInNL = rtNumNL != 0 && isNL(rtBW.last)
        if (rtEndsInNL == isNL(ltBW.last)) ltBW
        else {
          val numNL = math.min(2, ltBW.count(isNL))
          val arr = new Array[T](numNL + (if (rtEndsInNL) 0 else 1))
          // copy just the newlines from left
          ltBW.view.filter(isNL).copyToArray(arr, 0, numNL)
          // copy the space from the right (or create one if rtBW is empty)
          if (!rtEndsInNL) arr(numNL) = rtBW.lastOption.getOrElse {
            val lastNL = arr(numNL - 1)
            new T.Space(lastNL.input, lastNL.dialect, lastNL.start + 1)
          }
          arr
        }
      }
    }
  }

}
