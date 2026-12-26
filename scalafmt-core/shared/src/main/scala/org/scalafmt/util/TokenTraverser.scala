package org.scalafmt
package util

import org.scalafmt.config.ScalafmtConfig

import scala.meta.*
import scala.meta.tokens.Token as T

import scala.annotation.tailrec

class TokenTraverser(tokens: Tokens, input: Input)(implicit
    style: ScalafmtConfig,
) {

  private[this] val excludedTokens = {
    val excluded = Set.newBuilder[TokenOps.TokenHash]
    var formatOff = false
    var i = 0
    while (i < tokens.length) {
      val tok = tokens(i)
      if (!formatOff) { if (style.isFormatOff(tok)) formatOff = true }
      else if (style.isFormatOn(tok)) formatOff = false
      else excluded += TokenOps.hash(tok)
      i += 1
    }
    if (input.isInstanceOf[Input.Ammonite]) {
      val realTokens = tokens.dropWhile(_.is[T.BOF])
      realTokens.headOrNull match {
        // shebang in .sc files
        case t: T.Ident if t.value.startsWith("#!") =>
          var idx = 0
          while (
            idx < realTokens.length && {
              val tok = realTokens(idx)
              val ok = !tok.is[T.AtEOL]
              if (ok) excluded += TokenOps.hash(tok)
              ok
            }
          ) idx += 1
        case _ =>
      }
    }

    excluded.result()
  }

  final def isExcluded(token: T): Boolean = excludedTokens.nonEmpty &&
    (token ne null) && excludedTokens.contains(TokenOps.hash(token))

  /** Returns the index of the token, or -1 if `tokens` does not have it. */
  def getIndex(token: T): Int =
    if (token eq null) -1
    else {
      // a map would have to hash every token of the file
      val start = token.start
      var idx = 0
      var end = tokens.length
      while (idx < end) {
        val mid = idx + end >>> 1
        if (tokens(mid).start <= start) idx = mid + 1 else end = mid
      }
      idx -= 1
      // an empty token starts where the next one does
      while (idx >= 0 && tokens(idx) != token)
        if (tokens(idx).start == start) idx -= 1 else idx = -1
      idx
    }

  def nextNonTrivialToken(token: T): T = {
    val idx = getIndex(token)
    if (idx < 0) null else tokens.findNotOrNull(TokenOps.isTrivia, idx + 1)
  }

  def prevNonTrivialToken(token: T): T = tokens
    .rfindNotOrNull(TokenOps.isTrivia, getIndex(token) - 1)

  @tailrec
  final def findAtOrAfter(off: Int)(pred: T => MaybeBool): T =
    if (off >= tokens.length) null
    else {
      val token = tokens(off)
      pred(token) match {
        case MaybeBool.True => token
        case MaybeBool.False => null
        case _ => findAtOrAfter(off + 1)(pred)
      }
    }

  @tailrec
  final def findAtOrBefore(off: Int)(pred: T => MaybeBool): T =
    if (off < 0) null
    else {
      val token = tokens(off)
      pred(token) match {
        case MaybeBool.True => token
        case MaybeBool.False => null
        case _ => findAtOrBefore(off - 1)(pred)
      }
    }

  def atNonHSpaceBefore(index: Int): Int = tokens
    .rskipIf(TokenOps.isHSpace, index - 1)
  def getNonHSpaceAfter(index: Int): T = tokens
    .findNotOrNull(TokenOps.isHSpace, index + 1)

  def isLineBoundary(index: Int): Boolean = index >= 0 &&
    index < tokens.length && tokens(index).is[T.AtEOLorF]

  def onlyWhitespaceBefore(index: Int): Boolean =
    isLineBoundary(atNonHSpaceBefore(index))

}
