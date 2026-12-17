package org.scalafmt
package internal

import org.scalafmt.config.ScalafmtConfig
import org.scalafmt.rewrite.FormatTokensRewrite
import org.scalafmt.util.*

import scala.meta.*
import scala.meta.tokens.{Token as T, Tokens}

import scala.annotation.tailrec

import TokenOps.*

class FormatTokens(leftTok2tok: FormatTokens.TokenToIndexMap)(val arr: Array[FT])
    extends IndexedSeq[FT] {

  private def this(arr: Array[FT]) = this {
    val result = new FormatTokens.TokenToIndexMapBuilder
    result.sizeHint(arr.length)
    arr.foreach(t => result.add(t.meta.idx)(t.left))
    result.add(arr.last.meta.idx)(arr.last.right)
    result.result()
  }(arr)

  private lazy val matchingDelims: java.util.HashMap[Int, FT] = TreeOps
    .getMatchingDelims(arr)(_.idx)(_.left)

  override def length: Int = arr.length
  override def apply(idx: Int): FT = arr(idx)

  private def getAt(tok: T, isBefore: Boolean)(idx: Int): FT =
    if (idx >= arr.length) arr.last
    else {
      val ft = arr(idx)
      if (ft.left eq tok) ft
      else if (isBefore) if (ft.left.start <= tok.start) ft else at(idx - 1)
      else if (ft.left.start >= tok.start) ft
      else at(idx + 1)
    }

  private def get(tok: T, isBefore: Boolean): FT = {
    val idx = leftTok2tok.getIndex(hash(tok))
    getAt(tok, isBefore)(
      if (idx >= 0) idx
      else FormatTokens.throwNoToken(tok, "Missing token index"),
    )
  }

  def at(off: Int): FT =
    if (off < 0) arr.head else if (off < arr.length) arr(off) else arr.last

  // get token; if rewritten, the one before
  @inline
  def before(tok: T): FT = get(tok, true)
  // get token; if rewritten, the one after
  @inline
  def after(tok: T): FT = get(tok, false)
  @inline
  def apply(tok: T): FT = before(tok)

  /** If the token is missing:
    *   - to go backward, start from the next token
    *   - to go forward, start from the previous token This ensures that the
    *     next token in the direction of search is counted.
    */
  def apply(tok: T, off: Int): FT =
    apply(if (off < 0) after(tok) else before(tok), off)
  def apply(ft: FT, off: Int): FT = at(ft.meta.idx + off)

  @inline
  def hasNext(ft: FT): Boolean = ft.meta.idx < arr.length - 1
  @inline
  def hasPrev(ft: FT): Boolean = ft.meta.idx > 0

  @inline
  def prev(ft: FT): FT = apply(ft, -1)
  @inline
  def next(ft: FT): FT = apply(ft, 1)

  // built once; passing `next` or `prev` itself allocates a closure per call
  private val toNext: FT => FT = next
  private val toPrev: FT => FT = prev

  @inline
  private def matching(idx: Int, tok: T): FT = {
    val ft = matchingDelims.get(idx)
    if (ft ne null) ft
    else FormatTokens.throwNoToken(tok, "Missing matching token index")
  }
  @inline
  def matchingLeft(ft: FT): FT = matching(ft.idx, ft.left)
  @inline
  def matchingRight(ft: FT): FT = matching(ft.idx + 1, ft.right)
  @inline
  def matchingOrNull(idx: Int): FT = matchingDelims.get(idx)
  @inline
  def matchingLeftOrNull(ft: FT): FT = matchingOrNull(ft.idx)
  @inline
  def matchingRightOrNull(ft: FT): FT = matchingOrNull(ft.idx + 1)

  def getHeadAndLastIfEnclosed(tree: Tree): (FT, FT) = {
    val head = getHead(tree)
    if (head eq null) null
    else {
      val other = matchingLeftOrNull(head)
      val enclosed = (other ne null) && (getLastNonTrivial(tree) eq other)
      head -> (if (enclosed) other else null)
    }
  }

  def getDelimsIfEnclosed(tree: Tree): (FT, FT) = getHeadAndLastIfEnclosed(tree)
    .nnIf(_.nnHas(_._2 ne null))

  def getHeadIfEnclosed(tree: Tree): FT = getDelimsIfEnclosed(tree).nnMap(_._1)

  def getLastIfEnclosed(tree: Tree): FT = getDelimsIfEnclosed(tree).nnMap(_._2)

  def isEnclosedInMatching(tree: Tree): Boolean = getDelimsIfEnclosed(tree) ne
    null

  @inline
  def getBracesIfEnclosed(tree: Tree): (FT, FT) = getDelimsIfEnclosed(tree)
    .nnIf(_.nnHas(_._1.left.is[T.LeftBrace]))

  @inline
  def isEnclosedInBraces(tree: Tree): Boolean = getDelimsIfEnclosed(tree)
    .nnHas(_._1.left.is[T.LeftBrace])

  def isEnclosedWithinParens(tree: Tree): Boolean =
    getClosingIfWithinParens(tree) ne null

  def getClosingIfWithinParens(tree: Tree): FT =
    getClosingIfWithinParensOrBraces(tree) match {
      case Right(x) => x
      case _ => null
    }

  def getClosingIfWithinParens(last: FT)(head: FT): FT =
    getClosingIfWithinParensOrBraces(last)(head) match {
      case Right(x) => x
      case _ => null
    }

  def isEnclosedWithinParensOrBraces(tree: Tree): Boolean =
    getClosingIfWithinParensOrBraces(tree) ne null

  def getClosingIfWithinParensOrBraces(last: FT)(head: FT): Either[FT, FT] = {
    val innerMatched = matchingLeftOrNull(last) eq head
    if (innerMatched && last.left.is[T.RightParen]) Right(prev(last))
    else {
      val afterLast = nextNonComment(last)
      val outer = matchingRightOrNull(afterLast)
      if ((outer eq null) || (outer ne prevNonCommentBefore(head)))
        if (innerMatched) Left(prev(last)) else null
      else if (afterLast.right.is[T.RightParen]) Right(afterLast)
      else Left(afterLast)
    }
  }

  def getClosingIfWithinParensOrBraces(tree: Tree): Either[FT, FT] = {
    val head = getHead(tree)
    if (head eq null) null
    else getClosingIfWithinParensOrBraces(getLastNonTrivial(tree))(head)
  }

  def getLastExceptParen(tree: Tree): FT = {
    val last = getLast(tree)
    val closing = getClosingIfWithinParens(prevNonComment(last))(getHead(tree))
    if (closing ne null) closing else last
  }

  // a paren which closes the entire previous part, followed by its keyword
  def isParenWithNextKeyword(ft: FT): Boolean = ft.left.is[T.RightParen] && {
    @tailrec
    def iter(xs: List[Tree]): Boolean = xs match {
      case x :: rest => (getClosingIfWithinParens(x) eq ft) ||
        (getLastNonTrivial(x) eq ft) && isEnclosedInMatching(x) || iter(rest)
      case _ => false
    }
    iter(ft.rightOwner.children)
  }

  // `f` drives the scan: `Right(a)` stops with the found `a`, `Left(nextFt)`
  // advances to `nextFt` (may jump), `null` stops empty. Returns the found `a`,
  // or `null` if the scan stops empty or can no longer advance.
  @tailrec
  final def findTokenEx[A >: Null](f: FT => Either[FT, A])(ft: FT): A =
    f(ft) match {
      case Right(a) => a
      case Left(nextFt) if nextFt ne ft => findTokenEx(f)(nextFt)
      case _ => null
    }

  // Direct, allocation-free scan: advance via `iter` until `f` holds, or until
  // `iter` can no longer advance (returns that last token). Hot path
  // (`nextNonComment`/`prevNonComment`/...).
  final def findToken(ft: FT, iter: FT => FT)(f: FT => Boolean): FT = {
    var curr = ft
    while (!f(curr)) {
      val nextFt = iter(curr)
      if (nextFt eq curr) return curr
      curr = nextFt
    }
    curr
  }

  final def nextNonCommentSameLine(curr: FT): FT =
    findToken(curr, toNext)(ft => ft.hasBreak || !ft.right.is[T.Comment])

  final def nextNonCommentSameLineAfter(curr: FT): FT =
    nextNonCommentSameLine(next(curr))

  final def nextAfterNonCommentSameLine(curr: FT): FT =
    next(nextNonCommentSameLine(curr))

  final def nextNonComment(curr: FT): FT =
    findToken(curr, toNext)(!_.right.is[T.Comment])

  final def nextNonComment(curr: FT.Meta): FT = nextNonComment(arr(curr.idx))

  @inline
  final def nextNonCommentAfter(curr: FT): FT = nextNonComment(next(curr))

  @inline
  final def nextAfterNonComment(curr: FT): FT = next(nextNonComment(curr))

  final def prevNonCommentSameLine(curr: FT): FT =
    findToken(curr, toPrev)(ft => ft.hasBreak || !ft.left.is[T.Comment])

  final def prevNonComment(curr: FT): FT =
    findToken(curr, toPrev)(!_.left.is[T.Comment])

  @inline
  final def prevNonCommentBefore(curr: FT): FT = prevNonComment(prev(curr))

  @inline
  final def prevBeforeNonComment(curr: FT): FT = prev(prevNonComment(curr))

  @inline
  final def prevNonCommentSameLineBefore(curr: FT): FT =
    prevNonCommentSameLine(prev(curr))

  def prevNotTrailingComment(curr: FT): Either[FT, FT] = curr.left match {
    case _: T.Comment =>
      val prev = prevNonCommentSameLineBefore(curr)
      if (prev.hasBreak) Left(curr) else Right(prev)
    case _ => Right(curr)
  }

  // stop before inserted braces; see getLeftIfInInsertedBlock
  @tailrec
  final def getOnOrBeforeOwned(ft: FT, tree: Tree): FT = {
    val prevFt = prevNonCommentBefore(ft)
    if (prevFt == ft || prevFt.meta.leftOwner != tree) ft
    else if (prevFt.left.is[T.LeftBrace] && (null ne asNonBlockTerm(tree))) ft
    else getOnOrBeforeOwned(prevFt, tree)
  }

  private def asNonBlockTerm(tree: Tree): Term = tree match {
    case _: Tree.Block => null
    case t: Term => t
    case _ => null
  }

  private def getLeftIfInInsertedBlock(tree: Term): FT = {
    val head = getRawHead(tree)
    if (head eq null) null else getInsertedLeftBraceBefore(head, tree)
  }

  def getLeftIfInInsertedBlock(tree: Tree): FT = {
    val term = asNonBlockTerm(tree) // block would own the braces
    if (null eq term) null else getLeftIfInInsertedBlock(term)
  }

  def isBlockOrInInsertedBlock(tree: Tree): Boolean = tree match {
    case _: Tree.Block => true
    case t: Term => getLeftIfInInsertedBlock(t) ne null
    case _ => false
  }

  @tailrec
  private[scalafmt] final def getInsertedLeftBraceBefore(
      ft: FT,
      tree: Tree,
  ): FT = {
    val prevFt = prevNonCommentBefore(ft)
    // assume that only an inserted brace can be owned by tree yet come before it
    if ((prevFt eq ft) || (prevFt.leftOwner ne tree)) null
    else if (prevFt.left.is[T.LeftBrace]) prevFt
    else getInsertedLeftBraceBefore(prevFt, tree)
  }

  def isRightIfInInsertedBlock(ft: FT, tree: Tree): Boolean = {
    val lb = getLeftIfInInsertedBlock(tree)
    (lb ne null) && (matchingLeftOrNull(ft) eq lb)
  }

  /** Whether `ft.left` belongs to `tree` in the formatted output. */
  private def isLeftWithin(ft: FT, tree: Tree): Boolean = {
    val owner = ft.leftOwner
    if (owner eq tree)
      !(ft.left.is[T.RightBrace] && isRightIfInInsertedBlock(ft, tree))
    else ft.left.is[T.RightBrace] && {
      val last = findLastVisibleTokenOrNull(owner)
      @tailrec
      def iter(t: Tree): Boolean = t.parent match {
        case Some(p) => (p eq tree) ||
          (findLastVisibleTokenOrNull(p) eq last) && iter(p)
        case _ => false
      }
      (last ne ft.left) && iter(owner)
    }
  }

  @tailrec
  final def getOnOrAfterOwned(ft: FT, tree: Tree): FT = {
    val nextFt = nextAfterNonComment(ft)
    val ok = (nextFt eq ft) || !isLeftWithin(nextFt, tree)
    if (ok) ft else getOnOrAfterOwned(nextFt, tree)
  }

  // head/last token come from the tree's Origin (TreeOps/TokenOps), avoiding a
  // `tree.tokens` slice; so there's no `(tokens: Tokens, tree)` overload to let
  // callers reuse a slice -- there's nothing to reuse.

  def getRawHead(tree: Tree): FT = {
    val head = TreeOps.headTokenOrNull(tree)
    if (head eq null) null else after(head)
  }

  def getHead(tree: Tree): FT = {
    val head = getRawHead(tree)
    if (head eq null) null else getOnOrBeforeOwned(head, tree)
  }

  def getOnOrAfterLast(tree: Tree): FT = {
    val last = findLastVisibleToken(tree)
    val beforeLast = before(last)
    val res = getOnOrAfterOwned(beforeLast, tree)
    val ok = (res eq beforeLast) && res.right.is[T.Comment] &&
      (res.noBreak || res.right.pos.startLine == last.pos.startLine)
    if (ok) next(res) else res
  }

  def getRawLast(tree: Tree): FT = {
    val last = findLastVisibleTokenOrNull(tree)
    if (last eq null) null else apply(last)
  }

  def getLast(tree: Tree): FT = {
    val last = getRawLast(tree)
    if (last eq null) null else getOnOrAfterOwned(last, tree)
  }

  def getLastNonTrivial(tree: Tree): FT = {
    val last = getLast(tree)
    if (last eq null) null else prevNonComment(last)
  }

  def getLastNotTrailingComment(tree: Tree): Either[FT, FT] = {
    val last = getLast(tree)
    if (last eq null) null else prevNotTrailingComment(last)
  }

  /* the following methods return the first format token such that
   * its `right` is after the parameter and is not a comment */
  @inline
  def tokenAfter(ft: FT): FT = nextNonComment(ft)
  @inline
  def tokenAfter(token: T): FT = tokenAfter(before(token))
  def tokenAfter(tree: Tree): FT = {
    val last = getLast(tree)
    if (last eq null) null else nextNonComment(last)
  }
  def tokenAfter(trees: Seq[Tree]): FT =
    if (trees.isEmpty) null else tokenAfter(trees.last)

  /* the following methods return the last format token such that
   * its `left` is before the parameter */
  @inline
  def justBefore(token: T): FT = apply(token, -1)
  @inline
  def tokenJustBefore(ft: FT): FT = prev(ft)
  def tokenJustBefore(tree: Tree): FT = {
    val head = getHead(tree)
    if (head eq null) null else prev(head)
  }
  def tokenJustBefore(trees: Seq[Tree]): FT =
    if (trees.isEmpty) null else tokenJustBefore(trees.head)

  /** `tokenJustBefore(tree)`, or the token before the braces inserted around
    * `tree`
    */
  def tokenJustBeforeWithBraces(tree: Tree): FT = {
    val head = getHead(tree)
    if (head eq null) null
    else prev {
      val lb =
        if (null eq asNonBlockTerm(tree)) null
        else getInsertedLeftBraceBefore(head, tree)
      if (lb eq null) head else lb
    }
  }

  def isTokenHeadOf(tok: T, tree: Tree): Boolean = {
    val head = getHead(tree)
    (head ne null) && (head.left eq tok)
  }

  def isJustBeforeTree(ft: FT)(tree: Tree): Boolean =
    isTokenHeadOf(ft.right, tree)

  /* the following methods return the last format token such that
   * its `left` is before the parameter and is not a comment */
  @inline
  def tokenOnOrBefore(token: T): FT = prevNonComment(before(token))
  @inline
  def tokenBefore(ft: FT): FT = prevNonCommentBefore(ft)
  @inline
  def tokenBefore(token: T): FT = prevNonComment(justBefore(token))
  def tokenBefore(tree: Tree): FT = {
    val ft = tokenJustBefore(tree)
    if (ft eq null) null else prevNonComment(ft)
  }
  def tokenBefore(trees: Seq[Tree]): FT =
    if (trees.isEmpty) null else tokenBefore(trees.head)

  @inline
  def isBreakAfterRight(ft: FT): Boolean = next(ft).hasBreakOrEOF

  @inline
  def hasBreakAfterRightBeforeNonComment(ft: FT): Boolean =
    nextNonCommentSameLineAfter(ft).hasBreakOrEOF

  @inline
  def hasBreakBeforeNonComment(ft: FT): Boolean = ft.hasBreak ||
    hasBreakAfterRightBeforeNonComment(ft)

  @inline
  def isRightCommentThenBreak(ft: FT): Boolean = ft.right.is[T.Comment] &&
    hasBreakAfterRightBeforeNonComment(ft)

  @inline
  def isRightCommentWithBreak(ft: FT): Boolean = ft.right.is[T.Comment] &&
    hasBreakBeforeNonComment(ft)

  @inline
  def isAttachedCommentThenBreak(ft: FT): Boolean = ft.noBreak &&
    isRightCommentThenBreak(ft)

  def isEmpty(tree: Tree): Boolean = {
    val head = getRawHead(tree)
    (head eq null) || head.left.end > TreeOps.lastTokenOrNull(tree).end
  }

  // Maps token to number of non-whitespace bytes before the token's position.
  private final lazy val offsets: Array[FormatTokens.Offsets] = {
    val result = new Array[FormatTokens.Offsets](arr.length)
    var offsets = new FormatTokens.Offsets(0, 0, 0)
    var litEnd = 0 // the end of the interpolation or xml being measured
    var idx = 0
    while (idx < arr.length) {
      result(idx) = offsets
      val t = arr(idx)
      offsets =
        if (idx < litEnd) offsets.plus(t, 0) // width already accounted
        else {
          val isInterp = t.left.isAny[T.Interpolation.Start, T.Xml.Start]
          val end = if (isInterp) matchingLeftOrNull(t) else null
          if (end eq null) offsets + t
          else {
            // find the widest line within interpolation
            var maxWidth = 0
            var column = 0
            litEnd = idx
            while (litEnd <= end.idx) {
              val (head, last) = State.getColumnsLeft(arr(litEnd), column)
              if (head > maxWidth) maxWidth = head
              column = last
              litEnd += 1
            }
            offsets.plus(t, maxWidth)
          }
        }
      idx += 1
    }
    result
  }

  private def offsetDiff(left: Int, right: Int)(
      f: FormatTokens.Offsets => Int,
  ): Int = {
    val lastIdx = offsets.length - 1
    val rightIdx = if (right >= lastIdx) lastIdx else right + 1
    f(offsets(rightIdx)) - f(offsets(left))
  }
  def offsetDiff(left: FT, right: FT)(f: FormatTokens.Offsets => Int): Int =
    offsetDiff(left.idx, right.idx)(f)
  def offsetDiff(tree: Tree)(f: FormatTokens.Offsets => Int): Int =
    offsetDiff(getHead(tree), getLast(tree))(f)
  def width(left: Int, right: Int): Int = offsetDiff(left, right)(_.width)
  def width(left: FT, right: FT): Int = width(left.idx, right.idx)
  def width(tree: Tree): Int = {
    val head = getRawHead(tree)
    if (head eq null) 0 else width(head, apply(findLastVisibleToken(tree)))
  }
  def span(left: Int, right: Int): Int = offsetDiff(left, right)(_.nonWs)
  def span(left: FT, right: FT): Int = span(left.idx, right.idx)
  def span(tree: Tree): Int = {
    val head = getRawHead(tree)
    if (head eq null) 0 else span(head, apply(findLastVisibleToken(tree)))
  }

  @tailrec
  final def getNonMultilineEnd(ft: FT, inInterp: Int = 0): FT = {
    def nft = next(ft)
    ft.right match {
      case _: T.Comment =>
        if (ft.hasBreak) ft
        else if (ft.rightHasNewline) null
        else {
          val xft = nft
          if (xft.hasBreak) xft else getNonMultilineEnd(xft, inInterp = inInterp)
        }
      case _: T.Interpolation.Id | _: T.Xml.Start =>
        getNonMultilineEnd(nft, inInterp = inInterp + 1)
      case _: T.Constant.String if ft.rightHasNewline => null
      case _ if inInterp == 0 => nft
      case _: T.Interpolation.End | _: T.Xml.End =>
        if (inInterp == 1) nft
        else getNonMultilineEnd(nft, inInterp = inInterp - 1)
      case _: T.Interpolation.Part | _: T.Xml.Part if ft.rightHasNewline => null
      case _ => getNonMultilineEnd(nft, inInterp = inInterp)
    }
  }

}

object FormatTokens {

  /** Convert scala.meta Tokens to FormatTokens.
    *
    * Since tokens might be very large, we try to allocate as little memory as
    * possible.
    */
  def apply(
      tokens: Tokens,
      owners: Array[Tree],
      transform: ScalafmtConfig => ScalafmtConfig,
      range: Set[Range],
  )(implicit style: ScalafmtConfig): (FormatTokens, StyleMap) = {
    var left: T = null
    var lmeta: FT.TokenMeta = null
    val result = Array.newBuilder[FT]
    var ftIdx = 0
    var prevNonWsIdx = -1
    var fmtWasOff = false
    def process(right: T, tokIdx: Int): Unit = if (!right.is[T.Whitespace]) {
      val rmeta = FT.TokenMeta(owners(tokIdx), right.text)
      if (left eq null) fmtWasOff = style.isFormatOff(right)
      else {
        val between = tokens.arraySlice(prevNonWsIdx + 1, tokIdx)
        val fmtIsOff = fmtWasOff || style.isFormatOff(right)
        fmtWasOff = if (fmtWasOff) !style.isFormatOn(right) else fmtIsOff
        val meta = FT.Meta(between, ftIdx, fmtIsOff, lmeta, rmeta)
        result += FT(left, right, meta)
        ftIdx += 1
      }
      left = right
      lmeta = rmeta
      prevNonWsIdx = tokIdx
    }
    tokens.foreachWithIndex(process)

    val ftoks = new FormatTokens(result.result())
    val styleMap = new StyleMap(ftoks, style, transform)

    FormatTokensRewrite(ftoks, styleMap, range) -> styleMap
  }

  private def throwNoToken(t: T, msg: String): Nothing =
    throw new NoSuchElementException(
      s"$msg ${t.structure} @${t.pos.startLine}:${t.pos.startColumn}: `$t`",
    )

  class TokenToIndexMapBuilder {
    private var builder = new TokenToIndexMap(16)
    def sizeHint(size: Int): Unit = builder = new TokenToIndexMap(size)
    def add(idx: Int)(token: T): Unit = builder.update(hash(token), idx)
    def result(): TokenToIndexMap = builder
  }

  /** Open-addressing `Long`→`Int` map (linear probing), replacing
    * `mutable.LongMap[Int]` which boxes the `Int` *value* on every insert and
    * lookup. Parallel primitive arrays ⇒ zero boxing of key or value.
    *
    * Occupancy lives in the **value** slot, not the key: an empty slot has
    * `vals == 0`, and stored indices are offset by `+1` (token indices are
    * always `>= 0`). So *any* `Long` hash works as a key — negative, zero, or
    * positive — with no key sentinel. Bucketing uses the unsigned shift `>>>`,
    * so negative hashes still map into `[0, cap)`. Auto-grows (init-time only),
    * so correctness never depends on the `sizeHint`.
    */
  final class TokenToIndexMap(sizeHint: Int) {

    private[this] var cap = {
      var c = 16
      val target = if (sizeHint > 0) sizeHint * 2 else 16
      while (c < target) c <<= 1
      c
    }
    private[this] var shift = 64 - java.lang.Integer.numberOfTrailingZeros(cap)
    private[this] var keys = new Array[Long](cap)
    private[this] var vals = new Array[Int](cap) // 0 = empty, else idx + 1
    private[this] var size = 0
    private[this] var maxFill = cap - (cap >> 2) // grow past 0.75 load

    @inline
    private[this] def slotOf(key: Long, sh: Int): Int =
      (key * 0x9e3779b97f4a7c15L >>> sh).toInt // Fibonacci hash, unsigned

    def update(key: Long, idx: Int): Unit = {
      var i = slotOf(key, shift)
      while (vals(i) != 0) {
        if (keys(i) == key) { vals(i) = idx + 1; return }
        i += 1; if (i == cap) i = 0
      }
      keys(i) = key
      vals(i) = idx + 1
      size += 1
      if (size >= maxFill) grow()
    }

    /** Stored index for `key`, or `-1` if absent (real indices are `>= 0`). */
    def getIndex(key: Long): Int = {
      var i = slotOf(key, shift)
      while (vals(i) != 0) {
        if (keys(i) == key) return vals(i) - 1
        i += 1; if (i == cap) i = 0
      }
      -1
    }

    private[this] def grow(): Unit = {
      val oldKeys = keys
      val oldVals = vals
      val oldCap = cap
      cap <<= 1
      shift = 64 - java.lang.Integer.numberOfTrailingZeros(cap)
      maxFill = cap - (cap >> 2)
      keys = new Array[Long](cap)
      vals = new Array[Int](cap)
      var j = 0
      while (j < oldCap) {
        val v = oldVals(j)
        if (v != 0) {
          val k = oldKeys(j)
          var i = slotOf(k, shift)
          while (vals(i) != 0) { i += 1; if (i == cap) i = 0 }
          keys(i) = k
          vals(i) = v
        }
        j += 1
      }
    }

  }

  class Offsets(val nonWs: Int, val width: Int, val nonWsNonPunct: Int) {
    def +(ft: FT): Offsets = {
      val (head, last) = State.getColumnsLeft(ft, 0)
      plus(ft, head.max(last))
    }

    // `width` is the token's own, or a whole interpolation's or xml's
    def plus(ft: FT, width: Int): Offsets = {
      val tok = ft.left
      def tokLenUnless(flag: Boolean) = if (flag) 0 else tok.len
      val owner = ft.leftOwner
      val nonPunct = tok match {
        case _: T.Punct | _: T.KwThen | _: T.Comment => 0
        case _: T.KwDo => tokLenUnless(owner.is[Term.While])
        case _: T.At => tokLenUnless(owner match {
            case t: Pat.Bind => t.rhs.is[Pat.SeqWildcard]
            case _ => false
          })
        case _: T.Colon => tokLenUnless(owner match {
            case _: Template | _: Term.Apply | _: Term.Repeated => true
            case t: Pat.Bind => t.rhs.is[Pat.SeqWildcard]
            case _ => false
          })
        case _: T.Underscore =>
          tokLenUnless(owner.isAny[Term.Repeated, Pat.SeqWildcard])
        case _: T.Ident => tokLenUnless(
            owner.is[Term.EndMarker] || owner.parent.is[Term.EndMarker],
          )
        case _: T.Keyword => tokLenUnless(owner.parent.is[Term.EndMarker])
        case _ => tok.len
      }
      new Offsets(
        this.nonWs + tok.len,
        this.width + width,
        this.nonWsNonPunct + nonPunct,
      )
    }
  }

  def apply(topSourceTree: Tree, range: Set[Range])(
      baseStyle: ScalafmtConfig,
  ): (FormatTokens, StyleMap) = {
    val (owners, transform) = TreeOps.getOwnersAndTransform(topSourceTree)
    apply(topSourceTree.tokens, owners, transform, range)(baseStyle)
  }

}
