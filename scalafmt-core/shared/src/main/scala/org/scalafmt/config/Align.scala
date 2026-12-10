package org.scalafmt.config

import scala.meta.*

import metaconfig.*

/** @param openParenCallSite
  *   If true AND bin-packing is true, then call-site arguments won't be aligned
  *   by the opening parenthesis. For example, this output will be disallowed
  *   {{{
  *   function1(a,
  *             b,
  *             c)
  *   }}}
  *
  * @param openParenDefnSite
  *   Same as [[openParenCallSite]], except definition site.
  *
  * @param tokens
  *   The tokens to vertically align by. The "owner" is the
  *   scala.meta.Tree.getClass.getName of the deepest tree node that "owns" the
  *   token to align by.
  *   - Examples:
  *     {{{
  *   align.tokens = ["="] // align = owned by any tree node (not recommended)
  *
  *   align.tokens = [
  *     { code = "=", owner = "Param" } // align = when owned by parameter tree nodes
  *   ]
  *     }}}
  *   - Pro tip. if you use for example {{{preset = defaultWithAlign}}} and want
  *     to add one extra token (for example "|>") to align by, write
  *     {{{
  *     align.tokens."+" = [ "|> ]
  *     }}}
  *   - NOTE. Adding more alignment tokens may potentially decrease the vertical
  *     alignment in formatted output. Customize at your own risk, I recommend
  *     you try and stick to the default settings.
  *
  * @param arrowEnumeratorGenerator
  *   If true, aligns by `<-` in for comprehensions.
  *
  * @param openParenCtrlSite
  *   If true, aligns by ( in if/while/for. If false, indents by continuation
  *   indent at call site.
  *
  * @param tokenCategory
  *   Customize which token kinds can align together. By default, only tokens
  *   with the same `Token.productPrefix` align. For example, to align = and <-,
  *   set the values to:
  *   {{{
  *     Map("Equals" -> "Assign", "LeftArrow" -> "Assign")
  *   }}}
  *   Note: Requires mixedTokens to be true.
  *
  * @param treeCategory
  *   Customize which tree kinds can align together. By default, only trees with
  *   the same `Tree.productPrefix` align. For example, to align Defn.Val and
  *   Defn.Var, set the values to:
  *   {{{
  *     Map("Defn.Var" -> "Assign", "Defn.Val" -> "Assign")
  *   }}}
  *   Note. Requires mixedOwners to be true.
  *
  * @param multiline
  *   Controls whether to include multiline statements in the search for tokens
  *   to align.
  *   - `adjacent`: a multiline statement's tokens align with tokens on adjacent
  *     lines
  *   - `all`: they align across the block, which ends only at a blank line
  *   - `none`: a multiline statement contributes no token, and a line left with
  *     none interrupts the alignment block
  *   - `skip`: the same, except the block ends only at a blank line, so the
  *     lines on either side still align with each other
  *
  * @param atLineStart
  *   Controls a token to align by which begins its line. Such a token follows a
  *   newline, and the line ends before it is examined, so it never becomes an
  *   align candidate.
  *   - `none`: it is not aligned; its line keeps its other tokens, and a line
  *     left with none interrupts the alignment block
  *   - `skip`: its line is left out of the alignment block, which survives,
  *     unless a blank line follows
  *   - `all`: it is aligned, and the empty cell before it is padded
  *
  * With significant indentation, a token is aligned only if its line is
  * indented further than the line its statement begins on.
  *
  * @param loose
  *   A value `N` above 0 limits which tokens align. The formatter aligns a
  *   token only if one of these holds for the spaces of the input where the
  *   formatter pads the token:
  *   - there are more than `N` spaces
  *   - the text after them lines up with text on another line
  *
  * The tokens that the formatter aligns in one column of an alignment block
  * line up together, even if the input has them in two groups.
  *
  * @param stripMargin
  *   If set, indent lines with a strip-margin character in a multiline string
  *   constant relative to the opening quotes (or the strip-margin character if
  *   present) on the first line; otherwise, indent relative to the beginning of
  *   the first line, as usual.
  */
case class Align(
    allowOverflow: Boolean = false,
    delayUntilSpace: Boolean = true,
    multiline: Align.Multiline = Align.Multiline.adjacent,
    atLineStart: Align.AtLineStart = Align.AtLineStart.none,
    loose: Int = 0,
    stripMargin: Boolean = true,
    closeParenSite: Boolean = false,
    private val openBracketCallSite: Option[Boolean] = None,
    openParenCallSite: Boolean = false,
    @annotation.ExtraName("ifWhileOpenParen")
    openParenCtrlSite: Boolean = false,
    private val openBracketDefnSite: Option[Boolean] = None,
    openParenDefnSite: Boolean = false,
    private[config] val openParenTupleSite: Option[Boolean] = None,
    beforeOpenParenDefnSite: Boolean = false,
    beforeOpenParenCallSite: Boolean = false,
    inInterpolation: Boolean = false,
    tokens: Seq[AlignToken] = Seq(AlignToken.caseArrow),
    arrowEnumeratorGenerator: Boolean = false,
    tokenCategory: Map[String, String] = Map(),
    treeCategory: Map[String, String] = Map(
      "Defn.Val" -> "given/val/var/def",
      "Defn.Var" -> "given/val/var/def",
      "Decl.Def" -> "given/val/var/def",
      "Defn.Def" -> "given/val/var/def",
      "Defn.Macro" -> "given/val/var/def",
      "Defn.GivenAlias" -> "given/val/var/def",
      "Defn.Class" -> "class/object/trait/enum",
      "Defn.Object" -> "class/object/trait/enum",
      "Defn.Trait" -> "class/object/trait/enum",
      "Defn.Enum" -> "class/object/trait/enum",
      "Enumerator.Generator" -> "for",
      "Enumerator.Val" -> "for",
    ),
) {

  def atDefnSite(owner: Tree): Boolean = (owner match {
    case _: Type.ParamClause => openBracketDefnSite
    case _ => None
  }).getOrElse(openParenDefnSite)

  def atCallSite(owner: Tree): Boolean = (owner match {
    case _: Member.Tuple => openParenTupleSite
    case _: Type.ArgClause => openBracketCallSite
    case _ => None
  }).getOrElse(openParenCallSite)

}

object Align {

  // no vertical alignment whatsoever, if you find any vertical alignment with
  // this settings, please report an issue.
  val none: Align = Align(
    stripMargin = false,
    openParenCallSite = false,
    openParenCtrlSite = false,
    openParenDefnSite = false,
    tokens = Seq.empty,
    tokenCategory = Map.empty,
    treeCategory = Map.empty,
  )
  // stable set of alignment operators, the previous defaultWithAlign.
  val some = Align()
  val default = some
  val more: Align = some.copy(tokens = AlignToken.default)
  implicit lazy val surface: generic.Surface[Align] = generic
    .deriveSurface[Align]
  implicit lazy val encoder: ConfEncoder[Align] = generic.deriveEncoder
  implicit lazy val decoder: ConfDecoderEx[Align] = Presets
    .mapDecoder(generic.deriveDecoderEx(default).noTypos, "align")

  // only for the truest vertical aligners, this setting is open for changes,
  // please open PR adding more stuff to it if you like.
  val most: Align = more.copy(
    allowOverflow = true,
    multiline = Multiline.all,
    arrowEnumeratorGenerator = true,
    tokenCategory = Map("Equals" -> "Assign", "LeftArrow" -> "Assign"),
  )
  val allValues = List(default, none, some, most)

  implicit val preset: PartialFunction[Conf, Align] = {
    case Conf.Str("none") | Conf.Bool(false) => Align.none
    case Conf.Str("some" | "default") => Align.some
    case Conf.Str("more") | Conf.Bool(true) => Align.more
    case Conf.Str("most") => Align.most
  }

  /** @param spansBlock
    *   the block ends only at a blank line, not when the container changes
    * @param skipsMultiline
    *   a token whose expression spans several lines is not aligned
    */
  sealed abstract class Multiline(
      val spansBlock: Boolean,
      val skipsMultiline: Boolean,
  ) {
    /* a default argument would live in `object Multiline`, which the case
     * objects would then initialize; `codec` reads them back as nulls */
    def this(spansBlock: Boolean) = this(spansBlock, skipsMultiline = false)
  }
  object Multiline {
    case object adjacent extends Multiline(spansBlock = false)
    case object all extends Multiline(spansBlock = true)
    case object none extends Multiline(spansBlock = false, skipsMultiline = true)
    case object skip extends Multiline(spansBlock = true, skipsMultiline = true)

    implicit val codec: ConfCodecEx[Multiline] = ConfCodecEx
      .oneOfCustom[Multiline](adjacent, all, none, skip) {
        case Conf.Bool(flag) =>
          if (flag) Conf.nameOf(all) else Conf.nameOf(adjacent)
      }
  }

  sealed abstract class AtLineStart
  object AtLineStart {
    case object none extends AtLineStart
    case object skip extends AtLineStart
    case object all extends AtLineStart

    implicit val codec: ConfCodecEx[AtLineStart] = ConfCodecEx
      .oneOf[AtLineStart](none, skip, all)
  }

  implicit val alignTokensDecoder: ConfDecoderEx[Seq[AlignToken]] = AlignToken
    .seqDecoder.except { case (_, conf) =>
      preset.lift(conf).map(x => Configured.Ok(x.tokens))
    }.contramapPartial { case Conf.Obj(List(("add", c))) =>
      Console.err.println(
        """'align.tokens.add' is deprecated; use align.tokens."+" instead.""",
      )
      Conf.Obj("+" -> c)
    }

}
