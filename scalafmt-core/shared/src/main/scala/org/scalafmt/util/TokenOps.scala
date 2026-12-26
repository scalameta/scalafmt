package org.scalafmt
package util

import org.scalafmt.config.ScalafmtConfig
import org.scalafmt.internal.*

import scala.meta.*
import scala.meta.classifiers.Classifier
import scala.meta.tokens.{Token as T, *}
import scala.meta.trees.Origin

import scala.annotation.tailrec

/** Stateless helper functions on [[scala.meta.Token]].
  */
object TokenOps {

  /** For convenience when experimenting with different hashing strategies.
    */
  type TokenHash = Long

  val isHSpace = (t: T) => t.is[T.HSpace]
  val isTrivia = (t: T) => t.is[T.Trivia]
  val isHTrivia = (t: T) => t.is[T.HTrivia]
  val isComment = (t: T) => t.is[T.Comment]
  val isWhitespace = (t: T) => t.is[T.Whitespace]

  /** Returns the texts of the tokens, except those to `skip`, with `sep`
    * between them.
    * @param buffer
    *   to build the text in; the method clears it first
    */
  def textWithout(
      tokens: Tokens,
      skip: T => Boolean,
      sep: String,
      buffer: StringBuilder,
  ): String = {
    buffer.clear()
    var idx = 0
    while (idx < tokens.length) {
      val token = tokens(idx)
      if (!skip(token)) {
        if (buffer.nonEmpty) buffer.append(sep)
        buffer.append(token.text)
      }
      idx += 1
    }
    buffer.result()
  }

  /** Custom hash code for token.
    *
    * The default hashCode is slow because it prevents conflicts between tokens
    * from different source files. We only care about getting a unique
    * identifier for the token inside this source file.
    *
    * The hash code works like this this:
    *   - Top 8 bits go to a hashCode of productPrefix, a unique identifier for
    *     the tokens class
    *   - Next 28 bits go to the tokens **start** offset byte
    *   - Final 28 bits go to the tokens **end** offset byte.
    *
    * The only chance for collision is if two empty length tokens with the same
    * type lie next to each other. @xeno-by said this should not happen.
    */
  @inline
  def hash(token: T): TokenHash = {
    val longHash: Long = token.productPrefix.hashCode.toLong << 62 - 8 |
      token.start.toLong << 62 - (8 + 28) | token.end
    longHash
  }

  def isDocstring(text: String): Boolean = text.length > 4 &&
    text.startsWith("/**") // excludes /**/

  def blankLineBeforeDocstring(ft: FT)(implicit
      style: ScalafmtConfig,
  ): Boolean = style.docstrings.forceBlankLineBefore &&
    isDocstring(ft.meta.right.text) &&
    // we need Pkg in case docstring comes before the first statement and not owned by Pkg.Body
    ft.meta.rightOwner.isAny[Pkg, Tree.Block]

  def findLastVisibleTokenIndex(tokens: Tokens): Int = tokens
    .rskipIf(_.isAny[T.Whitespace, T.EOF], tokens.length - 1)

  // Tree overloads that avoid the `tree.tokens` slice: a parsed tree's origin
  // indexes into the shared full-input array, so we scan that range directly
  // with the same predicate as the `Tokens` variants above. Fall back to the
  // slice for non-parsed origins.
  def findLastVisibleTokenOrNull(tree: Tree): T = tree.origin match {
    case o: Origin.ParsedPartial =>
      val all = o.allInputTokens()
      val lo = o.begTokenIdx
      var i = o.endTokenIdx - 1
      while (i >= lo && all(i).isAny[T.Whitespace, T.EOF]) i -= 1
      if (i < lo) null else all(i)
    case _ =>
      val tokens = tree.tokens
      val idx = findLastVisibleTokenIndex(tokens)
      if (idx < 0) null else tokens(idx)
  }
  def findLastVisibleToken(tree: Tree): T = tree.origin match {
    case o: Origin.ParsedPartial =>
      val all = o.allInputTokens()
      val lo = o.begTokenIdx
      var i = o.endTokenIdx - 1
      while (i > lo && all(i).isAny[T.Whitespace, T.EOF]) i -= 1
      all(i.max(lo)) // matches the slice variant's `.max(0)` when all trivia
    case _ =>
      val tokens = tree.tokens
      tokens(findLastVisibleTokenIndex(tokens).max(0))
  }

  @inline
  def withNoIndent(ft: FT): Boolean = ft.between.lastOption.is[T.AtEOL]

  @inline
  def rhsIsCommentedOut(ft: FT): Boolean = ft.right.is[T.Comment] &&
    rhsIsCommentedOutIfComment(ft)

  @inline
  def rhsIsCommentedOutIfComment(ft: FT): Boolean = withNoIndent(ft) &&
    isSingleLineIfComment(ft.right)

  @inline
  def isLeftCommentThenBreak(ft: FT): Boolean = ft.left.is[T.Comment] &&
    ft.hasBreak

  def isSingleLineIfComment(c: T): Boolean = {
    val off = c.start
    c.end - off >= 2 && {
      val chars = c.input.chars
      chars(off) == '/' && chars(off + 1) == '/'
    }
  }

  val booleanOperators = Set("&&", "||")

  def isBoolOperator(token: T): Boolean = booleanOperators.contains(token.syntax)

  def identModification(ident: T.Ident): Modification = {
    val lastCharacter = ident.syntax.last
    Space(!Character.isLetterOrDigit(lastCharacter) && lastCharacter != '`')
  }

  @inline
  def getMod(ft: FT): Modification = Space.orNL(ft.newlinesBetween)

  def endsWithSymbolIdent(tok: T): Boolean = tok match {
    case tok: T.Ident => !tok.value.last.isLetterOrDigit && !tok.isBackquoted
    case _ => false
  }

  def isSymbolicIdent(tok: T): Boolean = tok match {
    case tok: T.Ident => isSymbolicName(tok.value)
    case _ => false
  }

  def isSymbolicName(name: String): Boolean = {
    val head = name.head
    // DESNOTE(2017-02-03, pjrt) Variable names can start with a letter or
    // an `_`, operators cannot. This check should suffice.
    !head.isLetter && head != '_'
  }

  def getXmlLastLineIndent(tok: T.Xml.Part): Option[Int] = {
    val part = tok.value
    val afterLastNL = part.lastIndexOf('\n') + 1
    if (afterLastNL <= 0) None
    else {
      val nonWs = part.indexWhere(!_.isWhitespace, afterLastNL)
      Some((if (nonWs < 0) part.length else nonWs) - afterLastNL)
    }
  }

  def getIndentTrigger(tree: Tree): T = TreeOps.headTokenOrNull(tree)

  def getEndOfBlock(ft: FT)(
      f: FT => MaybeBool,
  )(implicit style: ScalafmtConfig, ftoks: FormatTokens): (FT, Boolean) =
    ft.left match {
      case _: T.OpenDelim =>
        val ok = f(ft)
        if (ok eq MaybeBool.Maybe) null
        else ftoks.matchingLeftOrNull(ft).nnMap(_ -> ok.asBoolean)
      case _ => OptionalBraces.get(ft).nnMap { ob =>
          val last = ftoks.getLast(ob.block)
          if (last eq null) null else ftoks.nextNonCommentSameLine(last) -> true
        }
    }

  def getEndOfBlock(ft: FT, parens: => Boolean, brackets: => Boolean = false)(
      implicit
      style: ScalafmtConfig,
      ftoks: FormatTokens,
  ): (FT, Boolean) = getEndOfBlock(ft) {
    case FT(_: T.LeftParen, _, _) =>
      if (parens) MaybeBool.True else MaybeBool.Maybe
    case FT(_: T.LeftBracket, _, _) =>
      if (brackets) MaybeBool.True else MaybeBool.Maybe
    case _ => MaybeBool.True
  }

  def insideBlock[A](start: FT, end: FT)(implicit
      classifier: Classifier[T, A],
      ftoks: FormatTokens,
  ): TokenRanges = insideBlock(start, end, x => classifier(x.left))

  def insideBlock(start: FT, end: FT, matches: FT => Boolean)(implicit
      ftoks: FormatTokens,
  ): TokenRanges = insideBlock(x =>
    if (!matches(x)) null else ftoks.matchingLeftOrNull(x).nnMap(_ -> true),
  )(start, end)

  def insideBracesBlock(
      start: FT,
      end: FT,
      parens: Boolean = false,
      brackets: Boolean = false,
  )(implicit style: ScalafmtConfig, ftoks: FormatTokens): TokenRanges =
    insideBlock(
      getEndOfBlock(_, parens = parens, brackets = brackets),
    )(start, end)

  def insideBlock(
      matches: FT => (FT, Boolean),
  )(start: FT, end: FT)(implicit ftoks: FormatTokens): TokenRanges = {
    var result = TokenRanges.empty

    @tailrec
    def run(tok: FT): Unit = if (tok.idx < end.idx) {
      val nextTokOpt = matches(tok).nnMap { case (closeFt, keep) =>
        if (tok.left.start >= closeFt.left.end) null
        else if (keep) {
          result = result.append(TokenRange(tok, closeFt))
          // the range covers the split after its last token; resume after it
          ftoks.next(closeFt)
        } else closeFt
      }
      val nextTok = if (nextTokOpt ne null) nextTokOpt else ftoks.next(tok)
      if (nextTok ne tok) run(nextTok)
    }

    run(ftoks.next(start))
    result
  }

}
