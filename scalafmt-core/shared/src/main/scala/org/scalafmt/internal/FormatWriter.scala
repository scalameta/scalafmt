package org.scalafmt
package internal

import org.scalafmt.config.*
import org.scalafmt.internal.RegexCompat.*
import org.scalafmt.rewrite.RedundantBraces
import org.scalafmt.util.TokenOps.*
import org.scalafmt.util.{LiteralOps, TreeOps}
import org.scalafmt.{Error, Formatted, Scalafmt}

import scala.meta.internal.Scaladoc
import scala.meta.internal.parsers.ScaladocParser
import scala.meta.{Token as T, *}

import java.nio.CharBuffer
import java.util.regex.Pattern
import java.util as ju

import scala.annotation.{switch, tailrec}
import scala.collection.{AbstractIterator, mutable}

/** Produces formatted output from sequence of splits.
  */
class FormatWriter(formatOps: FormatOps) {

  import FormatWriter.*
  import formatOps.*
  import formatOps.tokens.*

  def mkString(state: State): String = {
    implicit val sb: StringBuilder =
      presizedStringBuilder(arr.head.left.input.text)
    val locations = getFormatLocations(state)
    val evtCb = styleMap.init.runner.eventCallback
    if (evtCb ne null) evtCb(FormatEvent.Written(locations))

    var delayedAlign = 0
    var totalAlignShift = 0
    locations.foreach { entry =>
      val location = entry.curr
      implicit val style: ScalafmtConfig = location.style
      val ft = location.formatToken
      def ltext = ft.meta.left.text
      var skipWs = false

      ft.left match {
        case _ if entry.previous.formatToken.meta.formatOff => sb.append(ltext) // checked the state for left
        case _: T.Comment => entry.formatComment
        case _: T.Interpolation.Part | _: T.Constant.String => entry
            .formatMarginized(totalAlignShift)
        case _: T.Constant.Int => LiteralOps.prettyPrintInteger(ltext)
        case _: T.Constant.Long => LiteralOps.prettyPrintInteger(ltext)
        case t: T.Constant.Float => LiteralOps.prettyPrintFloat(t, ltext)
        case t: T.Constant.Double => LiteralOps.prettyPrintDouble(t, ltext)
        case _ =>
          val syntax = location.replace ?? ltext
          sb.append(style.rewrite.tokens.getOrElse(syntax, syntax))
      }

      location.optionalBraces.toSeq.sortBy { case (indent, _) => -indent }
        .foreach { case (indent, owner) =>
          val label = getEndMarkerLabel(owner)
          if (label != null) {
            val (nest, isTop) = locations.getNest(owner.parent)
            val numBlanks = locations.getBlanks(owner, owner, nest, isTop)
              .nnFold(0) { case (blanks, _, last) =>
                val numBlanks = blanks.beforeEndMarker
                if (numBlanks > 0) numBlanks
                else locations.extraBlankTokens.get(last.meta.idx)
                  .fold(0)(x => if (x > 0) 1 else 0)
              }
            sb.append(locations.getNewlines(numBlanks))
              .append(getIndentation(indent)).append("end ").append(label)
          }
        }

      // missing braces
      if (location.missingBracesIndent.nonEmpty) {
        location.missingBracesIndent.toSeq.sorted(Ordering.Int.reverse)
          .foreach(i => locations.startNewLine(getIndentation(i)).append("}"))
        if (location.missingBracesOpenOrTuck) {
          skipWs = true
          sb.append(" ")
        } else if (ft.right.is[T.RightParen]) skipWs = true
      } else if (location.missingBracesOpenOrTuck) sb.append(" {")

      if (!skipWs) {
        val alignShift = entry.formatWhitespace(delayedAlign)
        if (location.state.mod.isNL) {
          delayedAlign = 0
          totalAlignShift = 0
        } else if (alignShift > 0) {
          delayedAlign = 0
          totalAlignShift += alignShift
        } else delayedAlign = -alignShift
      }
    }

    sb.toString()
  }

  private def getFormatLocations(state: State): FormatLocations = {
    val toks = tokens.arr
    val depth = state.depth
    require(toks.length >= depth, "splits !=")
    val result = new Array[FormatLocation](depth)
    // 1 yes, 0 tbd, -1 no
    var useCRLF = initStyle.lineEndings.fold(-1) {
      case LineEndings.unix => -1
      case LineEndings.windows => 1
      case LineEndings.keep => 0
    }

    @tailrec
    def iter(cur: State, lineId: Int, gapId: Int, prevEol: FT): Unit = {
      val prev = cur.prev
      val idx = prev.depth
      val ft = toks(idx)
      val mod = cur.mod
      val nextEol = if (mod.isNL) ft else prevEol
      cur.updatedWithSubsequentEOL(nextEol)
      if (useCRLF == 0 && ft.hasCRLF) useCRLF = 1
      if (idx == 0) // done
        result(idx) = FormatLocation(ft, cur, initStyle, lineId, gapId)
      else {
        val nl = mod.newlines
        val nLineId = lineId + nl + ft.meta.left.countNL
        val nGapId = gapId + (if (nl > 1) 1 else 0)
        result(idx) = FormatLocation(ft, cur, styleMap.at(ft), nLineId, nGapId)
        iter(prev, nLineId, nGapId, nextEol)
      }
    }
    if (depth != 0) iter(state, 0, 0, toks.last)

    if (depth == toks.length) { // format completed
      val initStyle = styleMap.init
      if (initStyle.dialect.allowEndMarker) {
        if (initStyle.rewrite.scala3.endMarker.remove.enabled)
          checkRemoveEndMarkers(result)
        if (initStyle.rewrite.scala3.endMarker.insert.enabled)
          checkInsertEndMarkers(result)
      }
      if (initStyle.rewrite.insertBraces.isEnabled) checkInsertBraces(result)
      if (initStyle.rewrite.bracesToParensForOneLineApply)
        replaceRedundantBraces(result)
    }

    new FormatLocations(result, LineEndings.eol(useCRLF > 0))
  }

  private def replaceRedundantBraces(locations: Array[FormatLocation]): Unit = {
    // iterate backwards, to encounter closing braces first
    var idx = locations.length - 1
    while (0 <= idx) {
      val loc = locations(idx)
      val tok = loc.formatToken
      if (tok.left.is[T.RightBrace]) { // look for "foo { bar }"
        val beg = matchingLeft(tok).idx
        val bloc = locations(beg)
        implicit val style = bloc.style
        if (
          RedundantBraces.canRewriteWithParensOnRightBrace(tok) &&
          style.rewrite.trailingCommas.isOptional &&
          loc.leftLineId == bloc.leftLineId
        ) {
          val state = bloc.state
          val inParentheses = style.spaces.inParentheses
          // remove space before "{"
          if (0 != beg && state.prev.mod.length != 0) {
            val prevState = state.prev
            prevState.split = prevState.split.withMod(NoSplit)
            locations(beg - 1).shift -= 1
          }

          // update "{"
          bloc.replace = "("
          if (!inParentheses && state.mod.length != 0) {
            // remove space after "{"
            state.split = state.split.withMod(NoSplit)
            bloc.shift -= 1
          }

          val prevEndLoc = locations(idx - 1)
          val prevEndState = prevEndLoc.state
          if (!inParentheses && prevEndState.mod.length != 0) {
            // remove space before "}"
            prevEndState.split = prevEndState.split.withMod(NoSplit)
            prevEndLoc.shift -= 1
          }

          // update "}"
          loc.replace = ")"
        }
      }
      idx -= 1
    }
  }

  private def getOptionalBracesOwner(
      floc: FormatLocation,
      minBlockStats: Int,
  ): Tree = {
    implicit val style = floc.style
    val ob = OptionalBraces.get(floc.formatToken)
    if (ob eq null) return null
    val res = ob.owner
    /* if we add the end marker, it might turn a single-stat expression (or
     * block) into a multi-stat block and thus potentially change how that
     * parent expression would have been formatted; so, avoid those cases.
     */
    val ok = (res ne null) &&
      (res.parent match {
        case Some(t: Term.Block) => t.stats.lengthCompare(minBlockStats) >= 0
        case Some(_: Template.Body | _: Source | _: Pkg.Body) => true
        case _ => false
      })
    if (ok) res else null
  }

  private def checkRemoveEndMarkers(locations: Array[FormatLocation]): Unit = {
    var removedLines = 0

    // "<left> end name <right>"
    def process(getOwner: => Tree)(idx: Int): Unit = {
      val endIdx = locations.lastIndexWhere(_.isNotRemoved, idx)
      val loc2 = locations(idx + 2)
      val cfg = loc2.style.rewrite.scala3.endMarker
      def processBody(begFt: FT, needBreak: Boolean): Unit = {
        val bLoc = locations(begFt.idx)
        val eLoc = locations(endIdx)
        val ok = verifySpanInRange(cfg.preferInsert)(
          (cfg.remove.breaks, getNumBreaks(needBreak)),
          (cfg.remove.blankGaps, getBlankGapsDiff),
        )(bLoc, eLoc)
        if (ok) {
          val loc2 = locations(idx + 2)
          locations(idx + 1) = locations(idx + 1).remove
          locations(idx + 2) = loc2.remove
          locations(endIdx) = eLoc.copy(state = loc2.state)
          removedLines += 1
        }
      }
      def processOwner(owner: Tree): Unit = cfg.spanHas match {
        case RewriteScala3Settings.EndMarker.SpanHas.lastBlockOnly =>
          val body = getEndMarkerBody(owner)
          if (body ne null) processBody(tokenBefore(body), needBreak = true)
        case RewriteScala3Settings.EndMarker.SpanHas.all =>
          processBody(getHead(owner), needBreak = false)
      }

      // won't remove end marker if followed by comment
      if (endIdx >= 0 && loc2.hasBreakAfter) getOwner match {
        case Tree.NoTree =>
        case x => processOwner(x)
      }
    }

    (1 until locations.length - 2).foreach { idx =>
      val x = locations(idx)
      val floc =
        if (removedLines > 0 && x.isNotRemoved) {
          val floc = x.copy(leftLineId = x.leftLineId + removedLines)
          locations(idx) = floc
          floc
        } else x

      val ft = floc.formatToken
      val em = ft.rightOwner
      if (em.is[Term.EndMarker] && floc.hasBreakAfter && soft.KwEnd(ft.right))
        process(em.parent match {
          case Some(p: Tree.Block) =>
            var found = false
            var needStats = if (p.is[Term.Block]) 2 else 0 // block can't remain with just one stat
            var owner: Tree = Tree.NoTree
            val ok = p.stats.exists(x =>
              if (found) { needStats -= 1; needStats <= 0 }
              else if (x eq em) { found = true; needStats <= 0 }
              else { owner = x; needStats -= 1; false }, // captures the last before em
            )
            if (ok) owner else Tree.NoTree
          case _ => Tree.NoTree
        })(idx)
    }
  }

  private def checkInsertEndMarkers(locations: Array[FormatLocation]): Unit =
    locations.foreach { floc =>
      val owner = getOptionalBracesOwner(floc, 2)
      if (owner ne null) {
        val (endFt, maybeEndMarkerFt) = {
          val last = nextNonCommentSameLine(getOnOrAfterLast(owner))
          last.right match {
            case _: T.Semicolon =>
              val newLast = nextNonCommentSameLineAfter(last)
              (newLast, nextNonComment(newLast))
            case _: T.Comment => (last, nextNonCommentAfter(last))
            case _ => (last, last)
          }
        }
        val ok = maybeEndMarkerFt.meta.rightOwner match {
          case em: Term.EndMarker => em.parent != owner.parent
          case _ => true
        }
        if (ok) {
          val end = endFt.meta.idx
          val eLoc = locations(end)
          def updateOwner(f: OptionalBraces => OptionalBraces): Unit =
            locations(end) = eLoc.copy(optionalBraces = f(eLoc.optionalBraces))
          if (eLoc.hasBreakAfter) {
            val cfg = floc.style.rewrite.scala3.endMarker
            def okSpan(loc: FormatLocation, needBreak: Boolean = false) =
              verifySpanInRange(!cfg.preferInsert)(
                (cfg.insert.breaks, getNumBreaks(needBreak)),
                (cfg.insert.blankGaps, getBlankGapsDiff),
              )(loc, eLoc)

            val bLoc = locations(getHead(owner).idx)
            val begIndent = bLoc.state.prev.indentation
            def appendOwner(): Unit = updateOwner(_ + (begIndent -> owner))
            def removeOwner(): Unit = updateOwner(_ - begIndent)

            cfg.spanHas match {
              case RewriteScala3Settings.EndMarker.SpanHas.lastBlockOnly =>
                if (okSpan(floc, true)) appendOwner() else removeOwner()
              case RewriteScala3Settings.EndMarker.SpanHas.all =>
                if (!eLoc.optionalBraces.contains(begIndent) && okSpan(bLoc))
                  appendOwner()
            }
          }
        }
      }
    }

  private def checkInsertBraces(locations: Array[FormatLocation]): Unit = {
    import RewriteSettings.InsertBraces.*
    def checkInfix(tree: Tree): Boolean = tree match {
      case ai: Term.ApplyInfix => isEnclosedWithinParens(ai) ||
        prevNonCommentSameLine(tokenJustBefore(ai.op)).noBreak &&
        checkInfix(ai.lhs) &&
        (ai.argClause.values match {
          case head :: Nil => checkInfix(head)
          case _ => true
        })
      case _ => true
    }
    var addedLines = 0
    val willAddLines = new mutable.ListBuffer[Int]
    locations.foreach { x =>
      val idx = x.formatToken.meta.idx
      val floc =
        if (addedLines > 0 && x.isNotRemoved) {
          val floc = x.copy(leftLineId = x.leftLineId - addedLines)
          locations(idx) = floc
          floc
        } else x
      if (willAddLines.nonEmpty && willAddLines(0) == idx) {
        addedLines += 1
        willAddLines.remove(0)
      }
      @tailrec
      def hasBreakAfter(i: Int): Boolean = i < locations.length && {
        val x = locations(i)
        if (!x.isNotRemoved) hasBreakAfter(i + 1)
        else if (x.hasBreakAfter) true
        else if (!x.formatToken.right.is[T.Comment]) false
        else hasBreakAfter(i + 1)
      }
      @tailrec
      def noAnnoFor(tree: Tree): Boolean = tree.parent match {
        case Some(p @ (_: Term | _: Term.ArgClause)) => noAnnoFor(p)
        case Some(p: Init) => !p.parent.is[Mod.Annot]
        case _ => true
      }
      implicit val style = floc.style
      implicit val ib = style.rewrite.insertBraces
      val ft = floc.formatToken
      val ok = !ft.meta.formatOff && ib.isEnabled && hasBreakAfter(idx) &&
        (!style.rewrite.scala3.optionalBraces.enabled &&
          style.indent.main == style.indent.getSignificant ||
          !OptionalBraces.at(ft)) && floc.missingBracesIndent.isEmpty
      val mb = if (ok) MissingBraces.getBlocks(ft) else null
      val owner = mb.nnMap(_.tree).nnIf(x => checkInfix(x) && noAnnoFor(x))
      if (owner ne null) {
        val endFt = nextNonCommentSameLine(getLast(owner))
        val end = endFt.meta.idx
        val eLoc = locations(end)
        val begIndent = floc.state.prev.indentation
        def checkOtherSpan(fMinSpan: Settings => Int)(
            ranges: MissingBraces.AllRanges,
        ): Boolean = ranges.exists { case (b, e) =>
          val settings = ib.settingsFor(b)
          val minSpan = fMinSpan(settings)
          minSpan > 0 && {
            val bft = tokenBefore(b)
            val bIdx =
              if (settings.countBreakBefore) bft.idx
              else nextNonCommentSameLine(bft).meta.idx + 1
            // a rewrite may put a token within the tree after its last one
            val eIdx =
              findToken(getLast(e), toNext)(_.right.start >= e.endOffset).idx
            val span = getLineDiff(locations(bIdx), locations(eIdx))
            minSpan <=
              (if (bIdx <= idx && eIdx > idx) span + addedLines else span)
          }
        }
        def checkSpan: Boolean = {
          val settings = ib.settingsFor(owner)
          val diff = getLineDiff(floc, eLoc) + addedLines - settings.minBreaks
          (if (settings.countBreakBefore) diff >= 0 else diff > 0) ||
          checkOtherSpan(_.minBreaks)(mb.all) ||
          checkOtherSpan(_.getNonBlocksMinBreaks)(mb.non)
        }
        if (
          !endFt.meta.formatOff && eLoc.hasBreakAfter &&
          !eLoc.missingBracesIndent.contains(begIndent) && checkSpan
        ) {
          // an inserted brace has no source break to keep
          val addLine = style.newlines.keywordAfterCurlyBreaks(false) ||
            (endFt.right match {
              case _: T.KwElse | _: T.KwCatch | _: T.KwFinally =>
                !TreeOps.isCurlyWithNextKeyword(owner, endFt)
              case _ => true
            })
          if (addLine) willAddLines.prepend(end)
          locations(idx) = floc.copy(missingBracesOpenOrTuck = true)
          locations(end) = eLoc.copy(
            missingBracesOpenOrTuck = !addLine &&
              (eLoc.missingBracesIndent.isEmpty || eLoc.missingBracesOpenOrTuck),
            missingBracesIndent = eLoc.missingBracesIndent + begIndent,
          )
        }
      }
    }
  }

  class FormatLocations(val locations: Array[FormatLocation], val eol: String) {

    val tokenAligns: Map[Int, Int] = alignmentTokens

    // cache newlines to some level
    private val extraNewlines: IndexedSeq[String] = {
      val size = 4
      val buf = new mutable.ArrayBuffer[String](size)
      buf += eol
      // use the previous indentation to add another newline
      (1 until size).foreach(_ => buf += eol + buf.last)
      buf.toIndexedSeq
    }

    // see if blank level is cached first
    private[internal] def getNewlines(extra: Int): String =
      if (extra < extraNewlines.length) extraNewlines(extra)
      else eol * (1 + extra)

    private[internal] def startNewLine(indent: String)(implicit
        sb: StringBuilder,
    ) = sb.append(eol).append(indent)

    def foreach(f: Entry => Unit): Unit = Iterator.range(0, locations.length)
      .foreach { i =>
        val entry = new Entry(i)
        if (entry.curr.isNotRemoved) f(entry)
      }

    class Entry(val i: Int) {

      val curr = locations(i)
      private implicit val style: ScalafmtConfig = curr.style
      def previous = locations(math.max(i - 1, 0))

      @inline
      def tok = curr.formatToken
      @inline
      def state = curr.state
      @inline
      def prevState = curr.state.prev

      private def appendWhitespace(alignOffset: Int, delayedAlign: Int)(implicit
          sb: StringBuilder,
      ): Int = {
        val mod = state.mod
        def align = tokenAligns.get(i).fold(0)(_ + alignOffset) + delayedAlign
        def shiftAlign(required: Int): Int = {
          val extra = align
          sb.append(getIndentation(required + extra))
          extra
        }
        mod match {
          case nl: NewlineT =>
            val extraBlanks =
              if (i == locations.length - 1) 0
              else extraBlankTokens.getOrElse(i, if (nl.isDouble) 1 else 0)
            sb.append(getNewlines(extraBlanks))
            if (nl.noIndent) 0 else shiftAlign(state.indentation)

          case p: Provided =>
            sb.append(p.betweenText)
            0

          case NoSplit if style.align.delayUntilSpace => -align // delay

          case _ => shiftAlign(mod.length)
        }
      }

      def formatWhitespace(delayedAlign: Int)(implicit sb: StringBuilder): Int = {

        import org.scalafmt.config.TrailingCommas

        /* If we are mutating trailing commas ('always' or 'never'), we should
         * have removed them first in RewriteTrailingCommas; now we simply need
         * to append them in case of 'always', but only when dangling */
        def isClosedDelimWithNewline(expectedNewline: Boolean): Boolean =
          getClosedDelimWithNewline(expectedNewline) ne null

        def getClosedDelimWithNewline(whenNL: Boolean): FT = {
          @tailrec
          def iter(floc: FormatLocation, hadNL: Boolean): FT = {
            val isNL = floc.hasBreakAfter
            if (isNL && !whenNL) null
            else {
              val ft = floc.formatToken
              def gotNL = hadNL || isNL
              ft.right match {
                case _: T.Comment =>
                  val idx = ft.meta.idx + 1
                  if (idx == locations.length) null
                  else iter(locations(idx), gotNL)
                case _ =>
                  val ok = gotNL == whenNL &&
                    TreeOps
                      .rightIsCloseDelimForTrailingComma(tok.left, ft, whenNL)
                  if (ok) ft else null
              }
            }
          }

          iter(curr, false)
        }

        @inline
        def ws(offset: Int) = appendWhitespace(offset, delayedAlign)

        val noExtraOffset = !dialect.allowTrailingCommas ||
          tok.left.is[T.Comment] || previous.formatToken.meta.formatOff

        if (noExtraOffset) ws(0)
        else style.getTrailingCommas match {
          // remove comma if no newline
          case TrailingCommas.keep
              if tok.left.is[T.Comma] &&
                (isClosedDelimWithNewline(false) ||
                  (tok.meta.leftOwner match {
                    // closing paren could have been removed by rewrite
                    case x: Term.ArgClause => getLast(x) eq tok
                    case _ => false
                  })) =>
            sb.setLength(sb.length - 1)
            if (!tok.right.is[T.RightParen]) ws(1)
            else if (style.spaces.inParentheses) {
              sb.append(getIndentation(1 + delayedAlign)); 0
            } else delayedAlign
          // append comma if newline
          case TrailingCommas.always
              if !tok.left.is[T.Comma] && isClosedDelimWithNewline(true) =>
            sb.append(',')
            ws(-1)
          // append comma if newline and multiple args
          case TrailingCommas.multiple if !tok.left.is[T.Comma] && {
                val delim = getClosedDelimWithNewline(true)
                (delim ne null) && isCloseDelimForTrailingCommasMultiple(delim)
              } =>
            sb.append(',')
            ws(-1)
          case _ => ws(0)
        }
      }

      def formatMarginized(
          alignShift: Int,
      )(implicit sb: StringBuilder): Unit = {
        val text = tok.meta.left.text
        val tupleOpt = tok.left match {
          case _ if !style.assumeStandardLibraryStripMargin => None
          case _ if !tok.meta.left.hasNL => None
          case _: T.Constant.String => TreeOps
              .getStripMarginChar(tok.meta.leftOwner).map { pipe =>
                def isPipeFirstChar = text.find(_ != '"').contains(pipe)
                val noAlign = !style.align.stripMargin || curr.hasBreakBefore
                val thisOffset =
                  if (style.align.stripMargin) if (isPipeFirstChar) 3 else 2
                  else style.indent.main
                val prevIndent =
                  if (noAlign) prevState.indentation
                  else prevState.prev.column + prevState.prev.split.length
                (pipe, thisOffset + prevIndent)
              }
          case _: T.Interpolation.Part => TreeOps
              .getStripMarginCharForInterpolate(tok.meta.leftOwner).map {
                val alignPipeOffset = if (style.align.stripMargin) 1 else 0
                (_, prevState.indentation + alignPipeOffset)
              }
          case _ => None
        }
        tupleOpt match {
          case Some((pipe, indent)) =>
            val spaces = getIndentation(indent + alignShift)
            val matcher = RegexCompat.getStripMarginPattern(pipe).matcher(text)
            var pos = 0
            while (matcher.find()) {
              sb.add(text, pos, matcher.start()).append(eol)
              if (matcher.start(1) >= 0) sb.append(spaces).append(pipe)
              pos = matcher.end()
            }
            sb.add(text, pos, text.length)
          case _ => sb.append(text)
        }
      }

      def formatComment(implicit sb: StringBuilder): Unit = {
        val text = tok.meta.left.text
        if (text.startsWith("//")) new FormatSlc(text).format()
        else if (text == "/**/") sb.append(text)
        else if (isDocstring(text)) formatDocstring(text)
        else new FormatMlc(text).format()
      }

      private def formatOnelineDocstring(
          text: String,
      )(implicit sb: StringBuilder): Boolean = curr.isStandalone && {
        val matcher = onelineDocstring.matcher(text)
        matcher.matches() &&
        (style.docstrings.oneline match {
          case Docstrings.Oneline.fold => true
          case Docstrings.Oneline.unfold => false
          case Docstrings.Oneline.keep => matcher.start(1) == -1 &&
            matcher.start(3) == -1
        }) && {
          val content = matcher.group(2)
          val folding = (style.docstrings.wrap eq Docstrings.Wrap.keep) ||
            content.length <= // 7 is the length of "/** " and " */"
            style.docstringsWrapMaxColumn - prevState.indentation - 7
          if (folding) sb.append("/** ").append(content).append(" */")
          folding
        }
      }

      private def formatDocstring(
          text: String,
      )(implicit sb: StringBuilder): Unit =
        if (style.docstrings.style eq Docstrings.keep) sb.append(text)
        else if (!formatOnelineDocstring(text)) new FormatMlDoc(text).format()

      private abstract class FormatCommentBase(
          protected val maxColumn: Int,
          protected val extraIndent: Int = 1,
          protected val leadingMargin: Int = 0,
      )(implicit sb: StringBuilder) {
        protected final val breakBefore = curr.hasBreakBefore
        protected final val indent = prevState.indentation
        // extra 1 is for "*" (in "/*" or " *") or "/" (in "//")
        protected final val maxLength = maxColumn - indent - extraIndent - 1

        protected final def getFirstLineLength =
          if (breakBefore) leadingMargin
          else prevState.prev.column - prevState.prev.indentation +
            prevState.split.length

        protected final def canRewrite = style.comments.wrap match {
          case Comments.Wrap.no => false
          case Comments.Wrap.trailing => curr.hasBreakAfter
          case Comments.Wrap.standalone => breakBefore && curr.hasBreakAfter
        }

        protected final type WordIter = Iterator[String]

        protected class WordFormatter(
            appendLineBreak: () => Unit,
            extraMargin: String = " ",
            likeNonText: String => Boolean = _ => false,
        ) {
          final def apply(
              iter: WordIter,
              lineLength: Int,
              atLineBeg: Boolean,
              needSpaceIfAtLineBeg: Boolean = true,
          ): Int = iterate(
            iter,
            sb.length - lineLength,
            0,
            atLineBeg,
            needSpaceIfAtLineBeg,
          )

          @tailrec
          private def iterate(
              iter: WordIter,
              lineBeg: Int,
              linesSoFar: Int,
              atLineBeg: Boolean = false,
              needSpaceIfAtLineBeg: Boolean = false,
          ): Int =
            if (iter.hasNext) {
              val word = iter.next()
              var lines = linesSoFar
              var nextLineBeg = lineBeg
              def nextLineLength = 1 + word.length + sb.length - lineBeg
              if (atLineBeg) {
                /* looks like a tag but not tag;
                 * parser will interrupt text parsing but will not match tag either */
                if (likeNonText(word)) throw Error
                  .IdempotencyViolated("output will be parsed differently")
                if (needSpaceIfAtLineBeg) sb.append(' ')
              } else if (nextLineLength > maxLength && !likeNonText(word)) {
                appendLineBreak()
                lines += 1
                nextLineBeg = sb.length
                sb.append(extraMargin)
              } else sb.append(' ')
              sb.append(word)
              iterate(iter, nextLineBeg, lines)
            } else linesSoFar
        }

        protected def terminateMlc(begpos: Int, lines: Int): Unit =
          if (lines == 0 && style.comments.wrapSingleLineMlcAsSlc) sb
            .setCharAt(begpos - 1, '/')
          else sb.append(" */")
      }

      private class FormatSlc(text: String)(implicit sb: StringBuilder)
          extends FormatCommentBase(style.maxColumn) {
        def format(): Unit = {
          val len = State.getLineLength(text, 0, text.length)
          val isCommentedOut = prevState.mod match {
            case m: NewlineT if m.noIndent => true
            case _ => indent == 0
          }
          if (isCommentedOut) sb.add(text, 0, len)
          else {
            val nonSlash = text.indexWhere(_ != '/', 2)
            val hasSpace = nonSlash < 0 || // else space not needed
              !State.nonSpace(text.charAt(nonSlash))
            val column = prevState.column - text.length + len +
              (if (hasSpace) 0 else 1)
            if (column > maxColumn && canRewrite) reFormat(nonSlash, len)
            else if (hasSpace) sb.add(text, 0, len)
            else sb.add(text, 0, nonSlash).append(' ').add(text, nonSlash, len)
          }
        }
        private def reFormat(nonSlash: Int, end: Int): Unit = {
          val useSlc = breakBefore && style.comments.wrapStandaloneSlcAsSlc
          val appendLineBreak: () => Unit =
            if (useSlc) {
              val spaces: String = getIndentation(indent)
              () => startNewLine(spaces).append("//")
            } else {
              val spaces: String = getIndentation(indent + 1)
              () => startNewLine(spaces).append('*')
            }
          val beg = text.indexWhere(State.nonSpace, 2.max(nonSlash))
          val contents = CharBuffer.wrap(text, beg, end)
          val wordIter = splitAsIterator(slcDelim)(contents)
          sb.append(if (useSlc) "//" else "/*")
          val curlen = sb.length
          val wf = new WordFormatter(appendLineBreak)
          val lines = wf(wordIter, getFirstLineLength, breakBefore)
          if (!useSlc) terminateMlc(curlen, lines)
        }
      }

      private class FormatMlc(text: String)(implicit sb: StringBuilder)
          extends FormatCommentBase(style.maxColumn) {
        private val spaces: String = getIndentation(indent + 1)

        def format(): Unit =
          // don't rewrite comments which contain nested comments
          if (canRewrite && text.lastIndexOf("/*") == 0) {
            val sectionIter = new SectIter {
              private val lineIter = {
                val header = mlcHeader.matcher(text)
                val beg = if (header.lookingAt()) header.end() else 2
                val contents = text.substring(beg, text.length - 2)
                splitAsIterator(mlcLineDelim)(contents).buffered
              }
              private def paraEnds: Boolean = lineIter.head.isEmpty

              override def hasNext = lineIter.hasNext
              override def next(): Iterator[WordIter] = new ParaIter

              class ParaIter extends AbstractIterator[WordIter] {
                private var hasPara: Boolean = true
                override def hasNext: Boolean = hasPara && lineIter.hasNext && {
                  hasPara = !paraEnds
                  if (!hasPara) while ({
                    lineIter.next()
                    lineIter.hasNext && paraEnds
                  }) {}
                  hasPara
                }
                override def next() = new ParaLineIter()
                  .flatMap(splitAsIterator(slcDelim))

                class ParaLineIter extends AbstractIterator[String] {
                  private var hasLine: Boolean = true
                  override def hasNext: Boolean = hasLine
                  override def next(): String = {
                    val head = lineIter.next()
                    hasLine = lineIter.hasNext && !paraEnds &&
                      !mlcParagraphEnd.matcher(head).find() &&
                      !mlcParagraphBeg.matcher(lineIter.head).find()
                    head
                  }
                }
              }
            }
            sb.append("/*")
            val curlen = sb.length
            val lines = iterSections(sectionIter)
            terminateMlc(curlen, lines)
          } else {
            val matcher = RegexCompat.leadingAsteriskSpace.matcher(text)
            var pos = 0
            def append(): Unit = sb.add(text, pos, matcher.start()).append(eol)
            while (matcher.find()) {
              val end = matcher.end()
              val endMargin = matcher.end(1)
              if (endMargin == end) { // no asterisk
                append()
                pos = if (end < text.length) matcher.start(1) else text.length
              } else if (end < text.length && text.charAt(end) != '*') {
                append()
                sb.append(spaces); pos = endMargin
              }
            }
            val lastLength = State.getLineLength(text, pos, text.length)
            sb.add(text, pos, pos + lastLength)
          }

        private def appendLineBreak(): Unit = startNewLine(spaces).append('*')

        private val wf = new WordFormatter(appendLineBreak)

        private type ParaIter = Iterator[WordIter]
        private def iterParagraphs(
            iter: ParaIter,
            firstLineLen: Int,
            atLineBeg: Boolean,
        ): Int = {
          var lines = wf(iter.next(), firstLineLen, atLineBeg)
          while (iter.hasNext) {
            appendLineBreak()
            lines += 1 + wf(iter.next(), leadingMargin, true)
          }
          lines
        }

        private type SectIter = Iterator[ParaIter]
        private def iterSections(iter: SectIter): Int = {
          var lines =
            iterParagraphs(iter.next(), getFirstLineLength, breakBefore)
          while (iter.hasNext) {
            appendLineBreak()
            appendLineBreak()
            lines += 2 + iterParagraphs(iter.next(), leadingMargin, true)
          }
          lines
        }
      }

      private class FormatMlDoc(wrap: Docstrings.Wrap)(text: String)(implicit
          sb: StringBuilder,
      ) extends FormatCommentBase(
            if (wrap eq Docstrings.Wrap.keep) style.maxColumn
            else style.docstringsWrapMaxColumn,
            if (style.docstrings.style eq Docstrings.SpaceAsterisk) 2 else 1,
            if (style.docstrings.style eq Docstrings.AsteriskSpace) 1 else 0,
          ) {

        def this(text: String)(implicit sb: StringBuilder) = this(
          if (curr.isStandalone) style.docstrings.wrap else Docstrings.Wrap.keep,
        )(text)

        private val spaces: String = getIndentation(indent + extraIndent)
        private val margin = getIndentation(1 + leadingMargin)
        private var numBreaks: Int = 0
        private var lastBreak: Int = -1

        def format(): Unit = {
          val noWrap = (wrap eq Docstrings.Wrap.keep) ||
            ScaladocParser.parse(text).forall { doc =>
              val sbLen = sb.length
              try { formatWithWrap(doc); false }
              catch { case _: Throwable => sb.setLength(sbLen); true }
            }
          if (noWrap) formatNoWrap()
        }

        private def formatWithWrap(doc: Scaladoc): Unit = {
          sb.append("/**")
          val afterOpen = sb.length
          val eol = text.indexOf('\n')
          val hadBlankFirstLine = eol > 0 &&
            State.getLineLength(text, 3, eol) == 0 // 3 skips "/**"
          val (sbLen, beforeText) =
            if (style.docstrings.skipFirstLineIf(hadBlankFirstLine)) {
              appendBreak()
              (0, sb.length) // 0 force margin but not extra asterisk
            } else {
              sb.append(' ')
              val len = sb.length
              (len, afterOpen)
            }
          numBreaks = 0
          val paras = doc.para.iterator
          paras.foreach { para =>
            para.terms
              .foreach(formatTerm(_, margin, sbNonEmpty = sb.length != sbLen))
            if (paras.hasNext) appendBreak()
          }
          if (sb.length == sbLen) sb.append('*')
          else if (
            (style.docstrings.oneline eq Docstrings.Oneline.fold) &&
            numBreaks <= 1
          ) {
            if (numBreaks == 1) sb.setLength(lastBreak)
            sb.delete(afterOpen, beforeText)
            sb.append(' ').append('*')
          }
          sb.append('/')
        }

        private def formatTerm(
            term: Scaladoc.Term,
            termIndent: String,
            sbNonEmpty: Boolean,
        ): Unit = {
          def forceFirstLine(): Unit = {
            // don't output on top line
            // lists/fenced code blocks are sensitive to margin
            sb.setLength(sb.length - 1) // remove space
            appendBreak()
          }
          val sbInit = sb.length
          if (sbNonEmpty) sb.append(termIndent)
          term match {
            case t: Scaladoc.CodeBlock =>
              sb.append("{{{")
              val nested = t.code.headOption.exists(_.endsWith("// scala"))
              formatCodeBlock(nested, t.code, margin, isRelative = false)
              sb.append(termIndent).append("}}}")
              appendBreak()
            case t: Scaladoc.MdCodeBlock =>
              // first spaces (after asterisk) on all lines must align
              if (!sbNonEmpty && leadingMargin != 0) {
                forceFirstLine()
                sb.append(termIndent)
              }
              sb.append(t.fence)
              if (t.info.nonEmpty) {
                sb.append(t.info.head)
                t.info.tail.foreach(x => sb.append(' ').append(x))
              }
              val nested = t.info.headOption.contains("scala")
              formatCodeBlock(nested, t.code, termIndent, isRelative = true)
              sb.append(termIndent).append(t.fence)
              appendBreak()
            case t: Scaladoc.Heading =>
              val delimiter = "=" * t.level
              sb.append(delimiter).append(t.title).append(delimiter)
              appendBreak()
            case t: Scaladoc.Tag =>
              sb.append(t.tag.tag)
              t.label.foreach(x => sb.append(' ').append(x.syntax))
              if (t.desc.isEmpty) appendBreak()
              else {
                val tagIndent = getIndentation(2 + termIndent.length)
                t.desc match {
                  case Seq(text: Scaladoc.Text)
                      if wrap eq Docstrings.Wrap.fold =>
                    formatTextAfterMargin(text, tagIndent, sb.length - sbInit)
                  case desc =>
                    appendBreak()
                    desc.foreach(formatTerm(_, tagIndent, sbNonEmpty = true))
                }
              }
            case t: Scaladoc.ListBlock =>
              // outputs margin space and appends new line, too
              // therefore, let's start by "rewinding"
              if (sbNonEmpty || leadingMargin == 0) sb
                .setLength(sb.length - termIndent.length)
              else forceFirstLine()
              val listIndent = // shift initial only by 2
                if (termIndent ne margin) termIndent
                else getIndentation(margin.length + 2)
              formatListBlock(listIndent)(t)
            case t: Scaladoc.Text => formatTextAfterMargin(t, termIndent)
            case t: Scaladoc.Table => formatTable(t, termIndent)
          }
        }

        private def formatTextAfterMargin(
            text: Scaladoc.Text,
            termIndent: String,
            lineLengthSoFar: Int = 0,
        ): Unit = {
          def likeNonText(word: String): Boolean = // if parser can be confused
            word.startsWith("```") || word.startsWith("~~~") || // code fence
              word.length > 1 &&
              word.charAt(0) == '@' && State.nonSpace(word.charAt(1)) || // tag
              word.startsWith("=") || // heading
              word.startsWith("|") || word.startsWith("+-") || // table
              word == "-" || { // list, this and next
                val idx = word.length - 1
                idx > 0 && word(idx) == '.' && {
                  def chars() = word.iterator.take(idx) // each time new iter
                  idx == 1 && Character.isLowerCase(word(0)) || // allows `{a-z}.`
                  idx <= 2 && chars().forall(Character.isDigit) || // allows `{1-99}.`
                  idx <= 3 && chars().forall { ch => // allows `{i-x}.` using roman numerals
                    val lch = Character.toLowerCase(ch)
                    lch == 'i' || lch == 'v' || lch == 'x'
                  }
                }
              }

          val wf = new WordFormatter(appendBreak, termIndent, likeNonText)
          val wordIter = text.parts.iterator.buffered
          val words = wordIter.map { info =>
            val text = info.part.syntax
            wordIter.headOption match {
              case Some(next) if next.attachedToPrevious =>
                val partsb = new StringBuilder()
                partsb.append(text)
                while ({ // poor man's do-while
                  partsb.append(wordIter.next().part.syntax)
                  wordIter.headOption.exists(_.attachedToPrevious)
                }) {}
                partsb.result()
              case _ => text
            }
          }
          val lineLength = math.max(lineLengthSoFar, termIndent.length)
          wf(words, lineLength, lineLengthSoFar == 0, false)
          appendBreak()
        }

        private def formatCodeBlock(
            nested: Boolean,
            code: Seq[String],
            termIndent: String,
            isRelative: Boolean,
        ): Unit = {
          val ok = nested && formatScalaCodeBlock(code, termIndent)
          if (!ok) formatCodeBlock(code, termIndent, isRelative)
        }

        private def formatCodeBlock(
            code: Seq[String],
            termIndent: String,
            isRelative: Boolean,
        ): Unit = {
          val offsetOpt =
            if (isRelative) None
            else {
              val minSpaces = code.foldLeft(Int.MaxValue) { (res, x) =>
                val matcher = docstringLeadingSpace.matcher(x)
                if (matcher.lookingAt()) math.min(res, matcher.end())
                else if (x.nonEmpty) 0
                else res
              }
              if (minSpaces < Int.MaxValue) {
                val offset = minSpaces - termIndent.length()
                val spaces = if (offset > 0) getIndentation(offset) else ""
                Some((spaces, minSpaces))
              } else None
            }

          appendBreak()
          code.foreach { x =>
            if (x.nonEmpty) {
              sb.append(termIndent)
              offsetOpt match {
                case Some((offset, lineStart)) =>
                  sb.append(offset)
                  sb.add(x, lineStart, x.length)
                case _ => sb.append(x)
              }
            }
            appendBreak()
          }
        }

        private def formatScalaCodeBlock(
            code: Seq[String],
            termIndent: String,
        ): Boolean = {
          val codeStyle = style.copy(
            runner = style.runner.forCodeBlock,
            lineEndings = Some(LineEndings.unix),
            // let's not wrap docstrings, to avoid recursion
            docstrings = style.docstrings.withoutRewrites,
            maxColumn = style.maxColumn - spaces.length - termIndent.length - 1,
          )
          Scalafmt.format(code.mkString("\n"), codeStyle) match {
            case Formatted.Success(res) =>
              val formattedCode = res.split('\n')
              formatCodeBlock(formattedCode, termIndent, isRelative = true)
              true
            case _ => false
          }
        }

        private def formatListBlock(
            listIndent: String,
        )(block: Scaladoc.ListBlock): Unit = block.items.foreach { item =>
          val prefix = item.prefix
          val itemIndent = getIndentation(listIndent.length + prefix.length + 1)
          sb.append(listIndent).append(prefix).append(' ')
          formatTextAfterMargin(item.text, itemIndent)
          item.terms.foreach(formatTerm(_, itemIndent, sbNonEmpty = true))
        }

        private def formatTable(
            table: Scaladoc.Table,
            termIndent: String,
        ): Unit = {
          val align = table.align
          def getRowMax(f: Scaladoc.Table.Row => Int): Int = table.rows
            .foldLeft(f(table.header)) { case (out, row) => math.max(out, f(row)) }
          val colsRange = 0 until getRowMax(_.cols.length)
          val maxLengths = colsRange
            .map(x => getRowMax(_.cols.view.drop(x).headOption.fold(0)(_.length)))

          @inline
          def beforeAll(): Unit = sb.append(termIndent)
          @inline
          def beforeEach(): Unit = sb.append('|')
          @inline
          def afterAll(): Unit = { sb.append('|'); appendBreak() }
          @inline
          def getAlign(col: Int) =
            if (col < align.length) align(col) else Scaladoc.Table.Left
          def formatCols(useMargin: Boolean)(f: Int => Unit): Unit = {
            if (useMargin) beforeAll()
            colsRange.foreach { x => beforeEach(); f(x) }
            afterAll()
          }

          def formatRow(useMargin: Boolean)(row: Scaladoc.Table.Row): Unit =
            formatCols(useMargin) { col =>
              val cell = if (col < row.cols.length) row.cols(col) else ""
              val pad = maxLengths(col) - cell.length
              val lpad = getAlign(col).leftPad(pad)
              sb.append(getIndentation(1 + lpad)).append(cell)
                .append(getIndentation(1 + pad - lpad))
            }
          formatRow(false)(table.header)
          formatCols(true)(col => sb.append(getAlign(col).syntax(maxLengths(col))))
          table.rows.foreach(formatRow(true))
        }

        private def formatNoWrap(): Unit = {
          // remove "/*" (keep one asterisk) and "*/"
          val off = 2 // matcher.region is broken in scala-native
          val matcher = docstringLine
            .matcher(CharBuffer.wrap(text, off, text.length - 2))
          sb.append("/**")
          val sbLen = sb.length
          @tailrec
          def iter(prevWasBlank: Boolean): Unit = if (matcher.find()) {
            val (marginBeg, marginEnd) = {
              val beg2 = matcher.start(2)
              // +1 is for leading asterisk
              if (beg2 >= 0) (beg2 + 1, matcher.end(2))
              else (matcher.start(), matcher.end(1))
            }
            val contentBeg = marginEnd + off
            val contentLen = State
              .getLineLength(text, contentBeg, off + matcher.end())
            if (contentLen == 0) iter(true)
            else {
              if (sb.length != sbLen) {
                if (prevWasBlank) appendBreak()
                appendBreak().append(margin)
              } else if (style.docstrings.skipFirstLineIf(prevWasBlank))
                appendBreak().append(margin)
              else sb.append(' ')
              val extraMargin = marginEnd - marginBeg - margin.length
              if (extraMargin > 0) sb.append(getIndentation(extraMargin))
              sb.add(text, contentBeg, contentBeg + contentLen)
              iter(false)
            }
          }
          iter(false)
          appendBreak().append('/')
        }

        @inline
        private def appendBreak() = {
          numBreaks += 1
          lastBreak = sb.length
          startNewLine(spaces).append('*')
        }

      }

    }

    /** Returns how many extra spaces are needed to align tokens, as configured
      * by `initStyle.align.tokens`.
      */
    // TODO(olafur) Refactor implementation to make it maintainable. It's super
    // imperative and error-prone right now.
    private def alignmentTokens: Map[Int, Int] = {
      lazy val noAlignTokens = styleMap.forall(_.align.tokens.isEmpty)
      if (locations.length != tokens.length || noAlignTokens) Map.empty[Int, Int]
      else {
        val state =
          new AlignState(locations, styleMap.init.align.multiline.spansBlock)
        implicit val finalResult = Map.newBuilder[Int, Int]

        while (!state.done()) {
          val columnCandidates = IndexedSeq.newBuilder[AlignStop]

          def processLineEnd(
              wasSlc: Boolean,
              alignKind: AlignKind = AlignKind.No,
          )(implicit floc: FormatLocation): Unit = {
            val isBlankLine = floc.state.mod.isBlankLine ||
              extraBlankTokens.contains(floc.formatToken.idx)

            def addLine(): Unit = if (state.alignContainer ne null) {
              val candidates = columnCandidates.result()
              val block = state.getOrCreateBlock()
              val blockWasEmpty = block.isEmpty
              if (!blockWasEmpty || !isBlankLine) {
                val alignLine = new AlignLine(
                  candidates,
                  state.getColumn(floc.state.prev),
                  floc.style,
                )
                val appendToEmptyBlock = blockWasEmpty || {
                  val sameOwner = state.wasSameContainer()
                  val notAdded = !block.tryAppendToBlock(alignLine, sameOwner)

                  (isBlankLine || notAdded && state.shouldFlush()) && {
                    flushAlignBlock(block)
                    !isBlankLine
                  }
                }

                if (appendToEmptyBlock) block.appendToEmptyBlock(alignLine)
              }

              state.setPrevBlock(block)
            }

            def flush(): Unit = if (isBlankLine || state.alignContainer.eq(null)) {
              val toFlush = state.getBlockToFlush(
                getAlignContainer(isSlc = wasSlc)._1,
                isBlankLine,
              )
              if (toFlush ne null) flushAlignBlock(toFlush)
            }

            if (isBlankLine || !state.takeSkipLine()) {
              addLine()
              flush()
            }
            state.resetLine(alignKind)
          }

          def isEligible(isSlc: Boolean)(implicit
              floc: FormatLocation,
          ): Boolean = isSlc || !floc.style.align.multiline.skipsMultiline ||
            onSingleLine(getAlignStatement(floc.formatToken.rightOwner))

          def processEligible(isSlc: Boolean, alignKind: AlignKind)(implicit
              floc: FormatLocation,
          ): Unit = {
            val (container, depth) = getAlignContainer(isSlc)
            def appendCandidate() = columnCandidates += {
              val isLeft = isLeftAlign(floc, alignKind)
              val col = state.getColumn(getAlignColumnState(floc, isLeft))
              val hashKey = getAlignHashKey(floc)
              new AlignStop(col, depth, floc, hashKey, isSlc, isLeft)
            }
            if (state.alignContainer eq null) state.alignContainer = container
            else if (state.alignContainer ne container)
              if (isSlc) {
                val prevFt = prevNonCommentSameLine(floc.formatToken)
                if (state.alignContainer.endOffset >= prevFt.left.end)
                  appendCandidate()
              } else if (
                container.begOffset <= state.alignContainer.begOffset &&
                container.endOffset >= state.alignContainer.endOffset
              ) {
                state.alignContainer = container
                columnCandidates.clear()
              }
            if (state.alignContainer eq container) appendCandidate()
          }

          @tailrec
          def processLine(wasSlc: Boolean): Unit = {
            implicit val floc: FormatLocation = state.getAndNext()
            val ft = floc.formatToken
            if (state.done()) processLineEnd(wasSlc = wasSlc)
            else if (wasSlc || floc.hasBreakAfter)
              processLineEnd(wasSlc = wasSlc, shouldAlign(ft, slc = false))
            else if (ft.leftHasNewline) processLineEnd(wasSlc = false)
            else {
              val isSlc = ft.right.is[T.Comment] && state.get().hasBreakAfter &&
                !ft.rightHasNewline
              val alignKind = shouldAlign(ft, isSlc)
              if (alignKind != AlignKind.No && isEligible(isSlc))
                processEligible(isSlc, alignKind)
              processLine(wasSlc = isSlc)
            }
          }

          if (state.pending ne null) {
            implicit val floc: FormatLocation = state.pending
            state.pending = null
            /* this candidate faces the same test as any other; its column is
             * the new line's indentation, which is `RT`, since no text precedes
             * it on the line for `LT` to measure */
            if (isEligible(isSlc = false))
              processEligible(isSlc = false, AlignKind.RT)
          }
          processLine(wasSlc = false)
        }
        state.flush(flushAlignBlock)
        finalResult.result()
      }
    }

    private def isEarlierLine(t: Tree)(implicit fl: FormatLocation): Boolean = {
      val idx = getHead(t).meta.idx + 1
      idx <= fl.formatToken.meta.idx && // e.g., leading comments
      locations(idx).leftLineId != fl.leftLineId
    }

    private def onSingleLine(t: Tree): Boolean = {
      val head = getRawHead(t)
      val last = getRawLast(t)
      (head ne null) && (last ne null) &&
      getLineDiff(locations, head, last) == 0
    }

    object AlignContainer {
      object WithBody {
        def unapply(tree: Tree): Option[(List[meta.Mod], Tree)] = tree match {
          case wm: Stat.WithMods => tree match {
              case t: Tree.WithBody => Some(wm.mods -> t.body)
              case t: Stat.WithTemplate => Some(wm.mods -> t.templ)
              case _ => None
            }
          case _ => None
        }
      }
    }

    @tailrec
    private def getAlignContainerParent(
        child: Tree,
        depth: Int,
        maybeParent: Option[Tree] = None,
    )(implicit fl: FormatLocation): (Tree, Int) =
      maybeParent.orElse(child.parent) match {
        case Some(p: Tree.Block) => (p, depth)
        case Some(
              p @ (_: Term.Select | _: Pat.Var | _: Term.ApplyInfix |
              _: Template | _: Member.ParamClauseGroup),
            ) => getAlignContainerParent(p, depth)
        case Some(p: Term.Apply) if (p.argClause.values match {
              case (_: Term.Apply) :: Nil => true
              case _ => p.fun eq child
            }) => getAlignContainerParent(p, depth)
        // containers that can be traversed further if on same line
        case Some(p @ (_: Case | _: Enumerator)) =>
          if (isEarlierLine(p)) (p, depth) else getAlignContainerParent(p, depth)
        // containers that can be traversed further if lhs single-line
        case Some(p @ AlignContainer.WithBody(mods, b)) =>
          val keepGoing = {
            val beg = mods.lastOption.fold(getRawHead(p))(m => next(tokenAfter(m)))
            val useBody = b.eq(child) || p.eq(child)
            val beforeBody = if (useBody) tokenJustBefore(b) else null
            val end = beforeBody ?? getRawLast(p)
            getLineDiff(locations, beg, end) == 0
          }
          if (keepGoing) getAlignContainerParent(p, depth) else (p, depth)
        case Some(p: Term.ForYield) if child ne p.body => (p, depth)
        case Some(p: Member.ParamClause) => p.parent match {
            // if all on single line, keep going
            case Some(q) if onSingleLine(q) =>
              getAlignContainerParent(p, depth + 1)
            // if this one not on single line, use parent as the owner
            case Some(q) if !onSingleLine(p) => // skip ParamClauseGroup
              val ac =
                if (q.is[Member.ParamClauseGroup]) q.parent.getOrElse(q) else q
              (ac, depth)
            case _ => (p, depth) // this one on single line, but the rest are not
          }
        case Some(p: Member.SyntaxValuesClause) =>
          val isEnclosed = isEnclosedInMatching(p)
          getAlignContainerParent(p, if (isEnclosed) depth + 1 else depth)
        case Some(p) => (p.parent.getOrElse(p), depth)
        case _ => (child, depth)
      }

    private def getAlignContainer(isSlc: Boolean)(implicit
        fl: FormatLocation,
    ): (Tree, Int) = fl.formatToken.rightOwner match {
      case t @ (_: Case | _: Term.Apply | _: Init | _: Ctor.Primary)
          if !isSlc => getAlignContainerParent(t, depth = 0, Some(t))

      case t => getAlignContainer(t)
    }

    @tailrec
    private def getAlignContainer(t: Tree, depth: Int = 0)(implicit
        fl: FormatLocation,
    ): (Tree, Int) = t match {
      case x: Tree.Block if fl.formatToken.right.is[T.Comment] => (x, depth)

      case _: Mod => t.parent match {
          case Some(p) => getAlignContainer(p, depth)
          case None => (t, depth)
        }

      case _ => getAlignContainerParent(t, depth)
    }

    private def flushAlignBlock(
        block: AlignBlock,
    )(implicit builder: mutable.Builder[(Int, Int), Map[Int, Int]]): Unit = {
      if (block.hasMultiple) flushMultiEntryAlignBlock(block)
      block.clear()
    }

    private def flushMultiEntryAlignBlock(
        block: AlignBlock,
    )(implicit builder: mutable.Builder[(Int, Int), Map[Int, Int]]): Unit = {
      val loose = block.lines.head.style.align.loose
      if (loose > 0) keepLooseAlignStops(block, loose)
      val endIndex = locations.length - 1
      block.foreach { x =>
        if (x.style.align.multiline.spansBlock) {
          val headStop = x.stops.head
          val ftIndex = headStop.ft.meta.idx
          if (ftIndex < endIndex)
            shiftStateColumnIndent(ftIndex + 1, headStop.shift)
        }
        val stops = x.stops
        var previousShift = 0
        var stopIdx = 0
        while (stopIdx < stops.length) {
          val stop = stops(stopIdx)
          stopIdx += 1
          if (stop.isActive) {
            val currentShift = stop.shift
            val offset = currentShift - previousShift
            if (offset > 0) {
              builder += stop.ft.meta.idx -> offset
              previousShift = currentShift
            }
          }
        }
      }
    }

    /** Limits each column of the block to the stops that the input aligns, as
      * `align.loose` specifies; every other stop keeps its unaligned column.
      */
    private def keepLooseAlignStops(block: AlignBlock, loose: Int): Unit = {
      val lines = block.lines
      /* For each line, the index of its next stop. The active stops of a line
       * come first, in the order of `refStops`. */
      val nextStops = new Array[Int](lines.length)
      val stops = new mutable.ArrayBuffer[LooseAlignStop](lines.length)
      /* In a column, the input lines up the stops that have the same edge. They
       * align if one has more than `loose` spaces, or if there are at least two
       * and one is padded. */
      val edges = new ju.BitSet
      val padded = new ju.BitSet
      val aligned = new ju.BitSet
      var refStopIdx = 0
      while (refStopIdx < block.refStops.length) {
        val ref = block.refStops(refStopIdx)
        refStopIdx += 1
        val column = ref.shiftedColumn
        stops.clear()
        edges.clear()
        padded.clear()
        aligned.clear()

        var lineIdx = 0
        while (lineIdx < lines.length) {
          val lineStops = lines(lineIdx).stops
          val idx = nextStops(lineIdx)
          if (idx < lineStops.length && lineStops(idx).shiftedColumn.eq(column)) {
            nextStops(lineIdx) = idx + 1
            val stop = lineStops(idx)
            // aligning the previous stop moved the rest of the line
            val shift = if (idx > 0) lineStops(idx - 1).shift else 0
            // take the stop out of `column` until we know that it aligns
            stop.shiftedColumn = new AlignStopColumn(stop.column + shift)
            val x = new LooseAlignStop(stop, getLooseAlignAnchor(stop, stops))
            stops += x
            val edge = x.edge
            if (x.canAlign && !aligned.get(edge)) {
              val isPadded = padded.get(edge) || {
                val ok = x.isPadded
                if (ok) padded.set(edge)
                ok
              }
              if (x.spaces > loose || isPadded && edges.get(edge)) aligned
                .set(edge)
              edges.set(edge)
            }
          }
          lineIdx += 1
        }

        // one output column, the tightest, for all edges that align
        column.reset()
        var stopIdx = 0
        while (stopIdx < stops.length) {
          val x = stops(stopIdx)
          if (x.canAlign && aligned.get(x.edge)) {
            column.column = column.column.max(x.stop.shifted)
            x.stop.shiftedColumn = column
          }
          stopIdx += 1
        }
      }
    }

    /** The stop of the same column on the earlier line where the statement of
      * the given stop begins; null if there is none, or if the given stop does
      * not start its line.
      */
    private def getLooseAlignAnchor(
        stop: AlignStop,
        prevStops: mutable.ArrayBuffer[LooseAlignStop],
    ): LooseAlignStop = {
      if (!stop.floc.hasBreakAfter) return null
      val head = getRawHead(getAlignStatement(stop.ft.rightOwner))
      if (head eq null) return null
      val lineId = locations(head.idx).leftLineId
      // an earlier line has a higher id
      val last = prevStops.findLastOrNull(_.lineId >= lineId)
      if ((null ne last) && last.lineId == lineId) last else null
    }

    /** A stop of a column, with the input around it.
      *
      * @param anchor
      *   if the stop starts its line, the stop that it must line up with in the
      *   input to align; null if there is none
      */
    private class LooseAlignStop(val stop: AlignStop, anchor: LooseAlignStop) {
      private val padFloc =
        if (!stop.floc.style.align.delayUntilSpace) stop.floc
        else getAlignPadLocation(stop.ft.idx)
      private val padFt = padFloc.formatToken
      private def isDelayed: Boolean = padFloc ne stop.floc

      /** The width of the input whitespace that alignment pads; -1 if the
        * whitespace has a line break.
        */
      val spaces: Int =
        if (!padFt.noBreak) -1
        else if (isDelayed) { // a rule can remove the next token, such as `(`
          val beg = padFt.left.end
          padFt.left.input.text.indexWhere(State.nonSpace, beg) - beg
        } else padFt.between.foldLeft(0)(_ + _.len)

      /** The input column of the point that alignment lines up. */
      val edge: Int =
        if (isDelayed)
          if (spaces < 0) padFt.right.pos.startColumn
          else padFt.left.pos.endColumn + spaces
        else if (stop.isLeft) stop.ft.right.pos.startColumn
        else stop.ft.right.pos.endColumn

      /** Whether the stop can align: at the start of a line, it can line up
        * with another statement by coincidence, so only its anchor counts.
        */
      def canAlign: Boolean =
        !stop.floc.hasBreakAfter || (anchor ne null) && anchor.edge == edge

      /** Whether the unaligned output has fewer spaces before the stop than the
        * input or, at the start of a line, does not line it up with its anchor.
        * Extra spaces before a closing delimiter count for the stop after it:
        * `{ 1   } // one`. Call this method before the column is aligned.
        */
      def isPadded: Boolean =
        if (spaces < 0) (anchor ne null) && anchor.stop.shifted != stop.shifted
        else if (spaces > (if (padFloc.state.mod eq NoSplit) 0 else 1)) true
        else !isDelayed && {
          val right = stop.ft.right
          val minSpaces = if (stop.floc.style.spaces.inParentheses) 2 else 1
          hasAlignSpacesBeforeClose(right.input.text, right.start, minSpaces)
        }

      def lineId: Int = locations(stop.ft.idx + 1).leftLineId

    }

    /** The location whose whitespace receives a delayed alignment. */
    @tailrec
    private def getAlignPadLocation(idx: Int): FormatLocation = {
      val floc = locations(idx)
      val next = idx + 1
      if (floc.state.mod.ne(NoSplit) || next == locations.length) floc
      else getAlignPadLocation(next)
    }

    private def shiftStateColumnIndent(startIdx: Int, offset: Int): Unit =
      // look for StateColumn; it returns indent=0 for withStateOffset(0)
      locations(startIdx).state.modExt.indents.iterator.foreach(x =>
        if (x.hasStateColumn) {
          val indent = x.withStateOffset(0)
          @tailrec
          def updateLocation(idx: Int): Unit = {
            val floc = locations(idx)
            if (indent.notExpiredBy(floc.formatToken)) {
              val state = floc.state
              if (state.split.isNL) floc.state.indentation += offset
              val nextIdx = idx + 1
              if (nextIdx < locations.length) updateLocation(nextIdx)
            }
          }
          updateLocation(startIdx)
        },
      )

    private class ExtraBlankTokens {

      val extraBlankMap = new mutable.HashMap[Int, Int]
      val allowNonTop = initStyle.newlines.allowNonTopStatBlankLines
      def setIdx(idx: Int, cnt: Int) = extraBlankMap.updateWith(idx) {
        case Some(v) if v > cnt => Some(v)
        case _ => Some(cnt)
      }
      @inline
      def setIdxCheck(idx: => Int, cnt: Int, force: => Boolean) =
        if (cnt > 0) setIdx(idx, cnt) else if (cnt < 0 && force) setIdx(idx, 0)
      @inline
      def setFt(ft: FT) = setIdx(ft.meta.idx, 1)
      @inline
      def setFtCheck(ft: FT, cnt: Int, force: => Boolean) =
        setIdxCheck(ft.meta.idx, cnt, force)
      def setTopStats(owner: Tree, notUnindentedPkg: Boolean)(
          stats: Seq[Tree],
      ): Unit = {
        val (nest, isTop) = getNest(Some(owner))
        if (nest < 0) return
        val end = owner.endOffset
        def setStat(
            stat: Tree,
            idx: Int,
            isLast: Boolean,
        ): (Int, Newlines.NumBlanks) = setStats(idx, stat, stat, isLast)
        def blanks(cnt: => Int, edge: Boolean, edgeCnt: => Int): Int =
          if (!edge) cnt
          else {
            val e = edgeCnt
            if (e == Newlines.NumBlanks.unset) math.min(cnt, 1) else e
          }
        @inline
        def blanksBefore(cnt: Newlines.NumBlanks, isFirst: Boolean): Int =
          blanks(cnt.before, isFirst, cnt.beforeAllOrUnset)
        @inline
        def blanksAfter(cnt: Newlines.NumBlanks, isLast: Boolean): Int =
          blanks(cnt.after, isLast, cnt.afterAllOrUnset)
        def setStats(
            idx: Int,
            stat: Tree,
            statLast: Tree,
            isLast: Boolean,
        ): (Int, Newlines.NumBlanks) = getBlanks(stat, statLast, nest, isTop)
          .nnMap { case (x, head, last) =>
            val beforeCnt = blanksBefore(x, notUnindentedPkg && idx == 0)
            val beforeFt = leadingComment(head)
            setFtCheck(beforeFt, beforeCnt, head eq beforeFt)
            val afterFt = trailingComment(last, end)
            val lastIdx = afterFt.meta.idx
            val afterCnt = blanksAfter(x, isLast)
            setIdxCheck(lastIdx, afterCnt, last eq afterFt)
            (lastIdx, x)
          }
        def setEndMarker(
            stat: Term.EndMarker,
            prevIdx: Int,
            prevBlanks: Newlines.NumBlanks,
            isLast: Boolean,
        ): Unit = {
          val last = getLast(stat)
          if (prevBlanks.beforeEndMarker <= 0) extraBlankMap.remove(prevIdx)
          else extraBlankMap.update(prevIdx, prevBlanks.beforeEndMarker)
          val cnt = blanksAfter(prevBlanks, isLast)
          val afterFt = trailingComment(last, end)
          setFtCheck(afterFt, cnt, afterFt eq last)
        }
        @tailrec
        def iter(
            rest: Seq[Tree],
            idx: Int,
            previous: (Int, Newlines.NumBlanks),
            imports: (Int, ImportExportStat, ImportExportStat),
        ): Unit = {
          val stat = rest.head
          val newRest = rest.tail
          val isLast = newRest.isEmpty
          val ok = stat match {
            case t: Term.EndMarker =>
              previous.nnFor { case (prevIdx, prevBlanks) =>
                setEndMarker(t, prevIdx, prevBlanks, isLast)
              }
              false
            case t: Pkg => indentedPackage(t)
            case _: ImportExportStat => false
            case _ => true
          }
          val newImports = stat match {
            case t: ImportExportStat =>
              val (idxHead, head) = imports match {
                case null => (idx, t)
                case (i, h, _) => (i, h)
              }
              if (!isLast) (idxHead, head, t)
              else {
                setStats(idxHead, head, t, isLast = true)
                null
              }
            case _ =>
              imports.nnFor { case (idxHead, head, last) =>
                setStats(idxHead, head, last, isLast = false)
              }
              null
          }
          val newPrevious = if (ok) setStat(stat, idx, isLast) else null
          if (!isLast) iter(newRest, idx + 1, newPrevious, newImports)
        }
        iter(stats, 0, null, null)
      }
      def insideBody(stats: Seq[Stat], nl: Newlines, ba: Newlines.BeforeAfter) =
        stats.lengthCompare(nl.topLevelBodyMinStatements) >= 0 &&
          nl.topLevelBodyIfMinStatements.contains(ba)
      def beforeBody(stats: Seq[Stat])(altOk: Newlines => Boolean): Unit = {
        val ft = tokenJustBefore(stats.head)
        val nl = locations(ft.meta.idx).style.newlines
        val ok = insideBody(stats, nl, Newlines.before) || altOk(nl)
        if (ok) setFt(leadingComment(ft))
      }
      def afterBody(owner: Tree, stats: Seq[Stat]): Unit = {
        val ft = getLast(stats.last)
        val nl = locations(ft.meta.idx).style.newlines
        if (insideBody(stats, nl, Newlines.after))
          setFt(trailingComment(ft, owner.endOffset))
      }

      private def traverse(tree: Tree): Unit = tree.dfsIf(traverseFunc)

      private def traverseSeq(t: Tree, notUnindentedPkg: Boolean = true)(
          seq: Seq[Tree],
      ): Unit = if (seq.nonEmpty) {
        setTopStats(t, notUnindentedPkg)(seq)
        seq.foreach(traverse)
      }

      private def traverseSeqWith[A <: Tree](
          t: Tree,
          notUnindentedPkg: Boolean = true,
      )(seq: Seq[A])(f: Seq[A] => Unit): Unit = if (seq.nonEmpty) {
        f(seq)
        traverseSeq(t, notUnindentedPkg)(seq)
      }

      private val traversePf: PartialFunction[Tree, Unit] = {
        case t: Source => traverseSeq(t)(t.stats)
        case t: Stat.WithTemplate => traverse(t.templ)
        case t: Template => traverseSeqWith(t.body)(t.body.stats) { stats =>
            beforeBody(stats)(_.beforeTemplateBodyIfBreakInParentCtors && {
              val beg = leadingComment(t).meta.idx
              val end = templateCurlyOrLastNonTrivial(t).meta.idx
              locations(beg).leftLineId != locations(end).leftLineId
            })
            afterBody(t, stats)
          }
        case _: Template.Body => // it was processed above
        case t: Defn.ExtensionGroup => traverseSeqWith(t)(t.body match {
            case b: Term.Block => b.stats
            case b => List(b)
          }) { stats =>
            beforeBody(stats)(_ => false)
            afterBody(t, stats)
          }
        case t: Pkg => traverse(t.body)
        case t: Pkg.Body =>
          if (indentedPackage(t)) traverseSeqWith(t)(t.stats) { stats =>
            beforeBody(stats)(_ => false)
            afterBody(t, stats)
          }
          else traverseSeqWith(t, notUnindentedPkg = false)(t.stats) { stats =>
            val ok = stats.head match {
              case t: Pkg => indentedPackage(t)
              case _ => true
            }
            if (ok) beforeBody(stats)(_.hasTopStatBlankLines)
          }
        case _ if !allowNonTop => // everything else is not "top-level"
        case t: Tree.Block => traverseSeq(t)(t.stats)
      }

      private val traverseFunc: Tree => Boolean = traversePf.lift(_).isEmpty

      if (locations.length == tokens.length) traverse(topSourceTree)

    }

    lazy val extraBlankTokens: Map[Int, Int] =
      new ExtraBlankTokens().extraBlankMap.toMap

    @tailrec
    final def getNest(
        parent: Option[Tree],
        curNest: Int = 0,
        isTop: Boolean = true,
    ): (Int, Boolean) = parent match {
      case Some(_: Source) | None => (curNest, isTop)
      case Some(t: Tree.Block) => getNest(t.parent, curNest, isTop)
      case Some(t: Pkg) =>
        if (!indentedPackage(t)) (curNest, isTop)
        else getNest(t.parent, curNest + 1, isTop)
      case Some(t: Template) => // skip Stat.WithTemplate
        getNest(t.parent.parent, curNest + 1, isTop)
      case Some(t @ (_: Defn.ExtensionGroup)) =>
        getNest(t.parent, curNest + 1, isTop)
      case Some(t) => getNest(t.parent, curNest + 1, isTop = false)
    }

    def getBlanks(
        statHead: Tree,
        statLast: Tree,
        nest: Int,
        isTop: Boolean,
    ): (Newlines.NumBlanks, FT, FT) = {
      val head = tokenJustBefore(statHead)
      val last = getLast(statLast)
      val bLoc = locations(head.meta.idx + 1)
      val eLoc = locations(last.meta.idx)
      val params = Newlines.TopStatBlanksParams( // set search parameters
        numBreaks = getLineDiff(bLoc, eLoc),
        nest = nest,
        blankGaps = getBlankGapsDiff(bLoc, eLoc),
        isTop = isTop,
      )
      bLoc.style.newlines.getTopStatBlankLines(statHead)(params)
        .nnMap((_, head, last))
    }

  }

  private def getAlignHashKey(location: FormatLocation): Int = {
    val ft = location.formatToken
    val align = location.style.align
    val ownerKey = {
      val treeKind = ft.meta.rightOwner.productPrefix
      align.treeCategory.getOrElse(treeKind, treeKind)
    }
    val tokenKey = {
      val syntax = ft.right.productPrefix
      align.tokenCategory.getOrElse(syntax, syntax)
    }
    (tokenKey, ownerKey).hashCode()
  }

}

object FormatWriter {

  private val NoLine = Int.MaxValue

  sealed trait AlignKind
  private object AlignKind {
    case object No extends AlignKind
    case object RT extends AlignKind
    case object LT extends AlignKind
  }

  /** A StringBuilder pre-sized to `source.length` plus an overflow margin (the
    * formatted output is normally within a few % of the source), with its coder
    * matched to the source. scalafmt only inserts ASCII, so the output is
    * Latin1 iff the source is; if the source has any non-Latin1 char
    * (>=U+0100), force the still-empty builder to UTF16 up front (the inflate
    * discards only the tiny default buffer) so appends never hit a mid-stream
    * Latin1->UTF16 inflate that copies the accumulated output. Capacity is a
    * perf hint only -- a wrong value can only mis-size, never change the
    * output.
    */
  private[scalafmt] def presizedStringBuilder(
      source: CharSequence,
  ): StringBuilder = {
    val n = source.length
    val cap = n + n / 8
    var i = 0
    var utf16 = false
    while (i < n && !utf16) { utf16 = source.charAt(i) >= 0x100; i += 1 }
    if (!utf16) new StringBuilder(cap)
    else {
      val b = new StringBuilder()
      // append the first non-Latin1 code point, then clear: inflates the (empty)
      // buffer to UTF16 so later appends never trigger a mid-stream inflate
      b.append(0x100.toChar).setLength(0)
      b.ensureCapacity(cap)
      b
    }
  }

  type OptionalBraces = Map[Int, Tree]

  case class FormatLocation(
      formatToken: FT,
      state: State,
      style: ScalafmtConfig,
      leftLineId: Int, // counts back from the end of the file
      leftBlankGapId: Int, // accumulates number of blank gaps, also from end
      var shift: Int = 0,
      optionalBraces: OptionalBraces = Map.empty,
      // if indent is empty, indicates open; otherwise, whether to tuck
      missingBracesOpenOrTuck: Boolean = false,
      missingBracesIndent: Set[Int] = Set.empty,
      var replace: String = null,
  ) {
    def hasBreakAfter: Boolean = state.split.isNL
    def hasBreakBefore: Boolean =
      // first token is BOF
      formatToken.meta.idx <= 1 || state.prev.split.isNL
    def isStandalone: Boolean = hasBreakAfter && hasBreakBefore
    @inline
    def isNotRemoved: Boolean = leftLineId != NoLine
    @inline
    def remove: FormatLocation = copy(leftLineId = NoLine)
  }

  class AlignState(locations: Array[FormatLocation], isMultiline: Boolean) {

    // all blocks must be here, to get final flush
    private val blocks = new java.util.HashMap[Tree, AlignBlock]

    private var idx: Int = 0
    private var columnShift: Int = 0
    private var prevAlignContainer: Tree = _
    private var prevBlock: AlignBlock =
      if (isMultiline) null else createBlock(null)
    var alignContainer: Tree = _
    private var skipLine: Boolean = false
    var pending: FormatLocation = _

    private def createBlock(x: Tree) = blocks
      .computeIfAbsent(x, _ => new AlignBlock)

    def getOrCreateBlock(): AlignBlock =
      if (isMultiline) createBlock(alignContainer) else prevBlock

    def getBlockToFlush(x: => Tree, isBlankLine: Boolean): AlignBlock =
      // don't flush unless blank line
      if (isMultiline) if (isBlankLine) blocks.get(x) else null else prevBlock

    def shouldFlush(): Boolean = !isMultiline ||
      (alignContainer eq prevAlignContainer)

    def wasSameContainer(): Boolean = isMultiline ||
      (alignContainer eq prevAlignContainer)

    def done(): Boolean = idx >= locations.length
    def get(): FormatLocation = locations(idx)

    def getAndNext(): FormatLocation = {
      val floc = get()
      idx += 1
      columnShift += floc.shift
      floc
    }

    def resetLine(
        alignKind: AlignKind,
    )(implicit floc: FormatLocation, ftoks: FormatTokens): Unit = {
      columnShift = 0
      alignContainer = null
      val ignoreLineStart = alignKind == AlignKind.No ||
        floc.style.dialect.allowSignificantIndentation &&
        ftoks.getRawHead(getAlignStatement(floc.formatToken.rightOwner)).orHas(
          x => locations(x.idx).state.indentation >= floc.state.indentation,
        )
      if (!ignoreLineStart) floc.style.align.atLineStart match {
        case Align.AtLineStart.skip => skipLine = true
        case Align.AtLineStart.all => pending = floc
        case _ =>
      }
    }

    def takeSkipLine(): Boolean = {
      val res = skipLine
      skipLine = false
      res
    }

    def getColumn(state: State): Int = state.column + columnShift

    def setPrevBlock(block: AlignBlock): Unit = {
      prevBlock = block
      prevAlignContainer = alignContainer
    }

    def flush(f: AlignBlock => Unit): Unit = blocks.values().forEach(f(_))

  }

  class AlignStopColumn(var column: Int = -1) {
    @inline
    def reset(): Unit = column = -1
  }
  class AlignStop(
      val column: Int,
      val depth: Int,
      val floc: FormatLocation,
      val hashKey: Int,
      val isSlc: Boolean,
      val isLeft: Boolean,
  ) {
    var shiftedColumn: AlignStopColumn = new AlignStopColumn
    @inline
    def ft = floc.formatToken
    @inline
    def shifted = shiftedColumn.column
    @inline
    def shifted_=(value: Int) = shiftedColumn.column = value
    @inline
    def isActive = shifted >= 0
    @inline
    def shift = shifted - column
  }

  class AlignLine(
      val stops: IndexedSeq[AlignStop],
      val eolColumn: Int,
      val style: ScalafmtConfig,
  ) {
    @inline
    def noOverflow(shift: Int) = eolColumn + shift <= style.maxColumn
  }

  class AlignBlock(
      buffer: mutable.ArrayBuffer[AlignLine] = new mutable.ArrayBuffer[AlignLine],
      var refStops: IndexedSeq[AlignStop] = IndexedSeq.empty,
  ) {
    def appendToEmptyBlock(line: AlignLine): Unit = {
      refStops = line.stops
      buffer += line
      refStops.foreach(s => s.shifted = s.column)
    }

    def tryAppendToBlock(line: AlignLine, sameOwner: Boolean)(implicit
        floc: FormatLocation,
    ): Boolean = {
      val curStops = line.stops
      val refLen = refStops.length
      val curLen = curStops.length
      val newStopLen = refLen.max(curLen)

      def lastRefIsComment = refStops(refLen - 1).ft.right.is[T.Comment]
      def lastCurIsComment = curStops(curLen - 1).ft.right.is[T.Comment]

      // compute new stops for the block
      var refShift = 0
      var curShift = 0
      val newColumns = new mutable.ArrayBuffer[Int](newStopLen)
      val newStops = new mutable.ArrayBuffer[AlignStop](newStopLen)

      @tailrec
      def iter(refIdx: Int, curIdx: Int, refOk: Boolean = true): Boolean = {
        val refStop = if (refOk && refIdx < refLen) refStops(refIdx) else null
        val curStop = if (curIdx < curLen) curStops(curIdx) else null

        @inline
        def shiftRefColumn() = refShift + refStop.shifted
        @inline
        def shiftCurColumn() = curShift + curStop.column
        def retainRefStop(): Unit = {
          newStops += refStop
          newColumns += shiftRefColumn()
        }
        def appendCurStop(): Unit = {
          newStops += curStop
          newColumns += shiftCurColumn()
        }
        def updateStop(): Unit = {
          val refColumn = shiftRefColumn()
          val curColumn = shiftCurColumn()
          val diff = curColumn - refColumn
          if (diff > 0) {
            refShift += diff
            newColumns += curColumn
          } else {
            curShift -= diff
            newColumns += refColumn
          }
          curStop.shiftedColumn = refStop.shiftedColumn
          newStops += curStop
        }
        @inline
        def endRef() = Some((refIdx, curIdx + 1, false))
        @inline
        def endCur() = Some((refIdx + 1, curLen, true))
        def noMatch() =
          if (newStops.isEmpty) None
          else {
            val refRest = refLen - refIdx
            val curRest = curLen - curIdx
            val truncateCur = refRest > curRest ||
              refRest == curRest && (hasMultiple || lastCurIsComment)
            if (truncateCur) {
              retainRefStop()
              endCur()
            } else {
              appendCurStop()
              endRef()
            }
          }

        // skip checking if they match if both continue to a single line of comment
        // in order to vertical align adjacent single lines of comment
        // see: https://github.com/scalameta/scalafmt/issues/1242
        def matchStops() = (refStop.isSlc, curStop.isSlc) match {
          case (false, false) =>
            val isMatchPossible = sameOwner &&
              (floc.style.align.multiline.eq(Align.Multiline.all) ||
                refStop.ft.rightOwner.endOffset <=
                curStop.ft.rightOwner.begOffset)
            if (isMatchPossible) {
              val cmpDepth = Integer.compare(refStop.depth, curStop.depth)
              if (0 < cmpDepth) {
                retainRefStop()
                Some((refIdx + 1, curIdx, true))
              } else if (0 > cmpDepth) {
                appendCurStop()
                Some((refIdx, curIdx + 1, true))
              } else if (refStop.hashKey == curStop.hashKey) {
                updateStop()
                Some((refIdx + 1, curIdx + 1, true))
              } else noMatch()
            } else noMatch()
          case (true, true) => // both are comments
            updateStop()
            None
          case (true, _) if newStops.nonEmpty || lastCurIsComment => // ref is comment
            appendCurStop()
            endRef()
          case (_, true) if newStops.nonEmpty || lastRefIsComment => // cur is comment
            retainRefStop()
            endCur()
          case _ => None
        }

        {
          if (refStop == null && curStop == null) // reached end together
            None
          else if (refStop == null) { // refStops are shorter
            appendCurStop()
            endRef()
          } else if (curStop == null) { // curStops are shorter
            retainRefStop()
            endCur()
          } else matchStops()
        } match {
          case Some((ridx, cidx, rok)) => iter(ridx, cidx, rok)
          case None => finalize(if (refOk) refIdx + 1 else refIdx)
        }
      }

      def finalize(endRefIdx: Int): Boolean = newStops.nonEmpty &&
        (line.style.align.allowOverflow || // check overflow
          line.noOverflow(curShift) && buffer.forall(bl =>
            bl.style.align.allowOverflow ||
              bl.stops.findLastOrNull(_.isActive).orHas { bs =>
                val shiftedColumn = bs.shifted
                val idx = newStops.lastIndexWhere(ns =>
                  ns.isActive && ns.shifted <= shiftedColumn,
                )
                idx >= 0 && bl.noOverflow(newColumns(idx) - bs.column)
              },
          )) && {
          // now we mutate
          newStops.indices.foreach(idx => newStops(idx).shifted = newColumns(idx))
          refStops.view.drop(endRefIdx).foreach(_.shiftedColumn.reset())

          buffer += line
          refStops = newStops.toIndexedSeq
          true
        }

      iter(0, 0)
    }

    def clear(): Unit = {
      buffer.clear()
      refStops = IndexedSeq.empty
    }

    @inline
    def lines: collection.IndexedSeq[AlignLine] = buffer
    @inline
    def isEmpty: Boolean = buffer.isEmpty
    @inline
    def hasMultiple: Boolean = buffer.lengthCompare(1) > 0
    @inline
    def foreach[A](f: AlignLine => A): Unit = buffer.foreach(f)
  }

  /** Separator length gap needed to align blocks with different token lengths
    * by expression names, not tokens themselves.
    *
    * Without considering gaps:
    * ```
    * libraryDependencies ++= Seq(
    *   "org.scalacheck"  %% "scalacheck" % scalacheckV,
    *   "io.get-coursier" % "interface"   % "0.0.17"
    * )
    * ```
    *
    * Taking gaps into account:
    * ```
    * libraryDependencies ++= Seq(
    *   "org.scalacheck" %% "scalacheck" % scalacheckV,
    *   "io.get-coursier" % "interface"  % "0.0.17"
    * )
    * ```
    */
  def getAlignColumnState(floc: FormatLocation, isLeft: Boolean): State =
    if (isLeft) floc.state.prev else floc.state

  def isLeftAlign(floc: FormatLocation, alignKind: AlignKind): Boolean =
    // if we didn't care about align token lengths, we'd always "useLeft"
    alignKind == AlignKind.LT || floc.formatToken.right.is[T.Comment]

  /** The statement a token to align by belongs to. An infix operator belongs to
    * the whole chain, not to the application it heads: in `aa % bb % cc`, both
    * `%` belong to `aa % bb % cc`.
    */
  private def getAlignStatement(t: Tree): Tree = {
    @tailrec
    def loop(t: Tree, res: Tree): Tree = t.parentOrNoTree match {
      case p: Term.ApplyInfix if !p.isAssignment => loop(p, p)
      case p: Term.ArgClause => loop(p, res)
      case p: Term.Block => loop(p, res)
      case _ => res
    }
    loop(t, t)
  }

  /** Owner of the token to align by; not meaningful for a comment align stop.
    *
    * Historically, we match infix operator as infix expression, since initially
    * we didn't have a way to match parent trees.
    */
  private def getNonSlcAlignOwner(ft: FT): Tree = ft.rightOwner match {
    case x: Term.Name => x.parent match {
        case Some(p: Term.ApplyInfix) => p
        case _ => x
      }
    case x => x
  }

  private def shouldAlign(ft: FT, slc: Boolean)(implicit
      floc: FormatLocation,
  ): AlignKind = {
    val code = if (slc) "//" else ft.meta.right.text
    // Corner case when line ends with comment
    def getOwner = if (slc) ft.leftOwner else getNonSlcAlignOwner(ft)
    floc.style.alignMap.get(code) match {
      case Some(x) if x.isEmpty || x.matches(getOwner) => AlignKind.RT
      // owner-anchored (empty-code) tokens ignore the token text; never on comments
      case None if !slc && floc.style.alignByOwner.matches(getOwner) =>
        AlignKind.LT
      case _ => AlignKind.No
    }
  }

  /** Whether the text before `end` finishes with closing delimiters, and one of
    * them has extra spaces before it on its line. A comma or a semicolon can
    * follow a delimiter.
    *
    * @param minBeforeParen
    *   the number of spaces before a `)` that counts as extra
    */
  private def hasAlignSpacesBeforeClose(
      text: String,
      end: Int,
      minBeforeParen: Int,
  ): Boolean = {
    @tailrec
    def iter(pos: Int, minSpaces: Int): Boolean = {
      val idx = text.lastIndexWhere(_ != ' ', pos - 1)
      idx >= 0 && {
        val ch = text.charAt(idx)
        val spaces = pos - idx - 1
        spaces >= minSpaces && State.nonSpace(ch) ||
        ((ch: @switch) match {
          case ')' => iter(idx, minBeforeParen)
          case '}' => iter(idx, 2) // one space is usual
          case ',' | ';' => iter(idx, Int.MaxValue)
          case _ => false
        })
      }
    }
    iter(end, Int.MaxValue)
  }

  // cache indentations to some level
  private val indentations: IndexedSeq[String] = {
    val size = 64
    val buf = new mutable.ArrayBuffer[String](size)
    buf += ""
    // use the previous indentation to add another space
    (1 until size).foreach(_ => buf += " " + buf.last)
    buf.toIndexedSeq
  }

  // see if indentation level is cached first
  private def getIndentation(len: Int): String =
    if (len < indentations.length) indentations(len) else " " * len

  private def splitAsIterator(regex: Pattern)(
      value: CharSequence,
  ): Iterator[String] = regex.split(value).iterator

  /** [[https://dotty.epfl.ch/docs/reference/other-new-features/indentation.html#the-end-marker]]
    */
  private def getEndMarkerLabel(tree: Tree): String = tree match {
    // templates
    case _: Term.NewAnonymous => "new"
    case t: Defn.Class => t.name.text
    case t: Defn.Object => t.name.text
    case t: Defn.Trait => t.name.text
    case t: Defn.Enum => t.name.text
    case t: Defn.Given =>
      val label = t.name.text
      if (label.isEmpty) "given" else label
    case t: Pkg.Object => t.name.text
    // definitions
    case t: Defn.Def => t.name.text
    case t: Defn.Macro => t.name.text
    case t: Defn.GivenAlias =>
      val label = t.name.text
      if (label.isEmpty) "given" else label
    case t: Defn.Type => t.name.text
    case t: Defn.Val => t.pats match {
        case (p: Pat.Var) :: Nil => p.name.text
        case _ => "val"
      }
    case t: Defn.Var => t.pats match {
        case (p: Pat.Var) :: Nil => p.name.text
        case _ => "var"
      }
    // other
    case t: Pkg => t.ref match {
        case x: Term.Name => x.text
        case x: Term.Select => x.name.text
        case _ => null
      }
    case _: Ctor.Secondary => "this"
    case _: Defn.ExtensionGroup => "extension"
    case _: Term.If => "if"
    case _: Term.While => "while"
    case _: Term.MatchLike | _: Type.Match => "match"
    case _: Term.ForClause => "for"
    case _: Term.TryClause => "try"
    case _ => null
  }

  private def getEndMarkerBody(tree: Tree): Tree = tree match {
    case t: Stat.WithTemplate => t.templ.body
    case t: Tree.WithBody => t.body
    case t: Pkg => t.body
    case t: Ctor.Secondary => t.body
    case t: Tree.WithCasesBlock => t.casesBlock
    case t: Term.If => if (TreeOps.ifWithoutElse(t)) t.thenp else t.elsep
    case t: Term.TryClause => t.finallyp.orElse(t.catchClause).getOrElse(t.expr)
    case _ => null
  }

  @inline
  private def getLineDiff(beg: FormatLocation, end: FormatLocation): Int =
    beg.leftLineId - end.leftLineId

  private def getNumBreaks(
      needBreak: Boolean,
  )(beg: FormatLocation, end: FormatLocation)(implicit
      ftoks: FormatTokens,
  ): Int = {
    val hasBreak = needBreak && ftoks.hasBreakBeforeNonComment(beg.formatToken)
    getLineDiff(beg, end) - (if (hasBreak) 1 else 0)
  }

  @inline
  private def getBlankGapsDiff(beg: FormatLocation, end: FormatLocation): Int =
    beg.leftBlankGapId - end.leftBlankGapId

  @inline
  private def getLineDiff(toks: Array[FormatLocation], beg: FT, end: FT): Int =
    getLineDiff(toks(beg.meta.idx), toks(end.meta.idx))

  def isEmptyDocstring(text: String): Boolean = emptyDocstring.matcher(text)
    .matches()

  private implicit class ImplicitStringBuilder(private val sb: StringBuilder)
      extends AnyVal {
    def add(csq: CharSequence, beg: Int, end: Int): StringBuilder = sb
      .append(CharBuffer.wrap(csq, beg, end))
  }

  private type SpanCheck =
    (RewriteScala3Settings.Between, (FormatLocation, FormatLocation) => Int)

  private def verifySpan(
      all: Boolean,
  )(checks: SpanCheck*)(p: SpanCheck => Boolean): Boolean = {
    val it = checks.iterator.filter(_._1.enabled)
    if (all) it.hasNext && it.forall(p) else it.exists(p)
  }

  private def verifySpanInRange(
      all: Boolean,
  )(checks: SpanCheck*)(bLoc: FormatLocation, eLoc: FormatLocation): Boolean =
    verifySpan(all)(checks*) { case (bw, f) => bw.satisfied(f(bLoc, eLoc)) }

}
