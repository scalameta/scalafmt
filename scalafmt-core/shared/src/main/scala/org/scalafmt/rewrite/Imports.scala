package org.scalafmt
package rewrite

import org.scalafmt.config.*
import org.scalafmt.util.*

import scala.meta.*
import scala.meta.contrib.equality.Structurally
import scala.meta.tokens.Token as T

import java.util.regex.Pattern

import scala.annotation.tailrec
import scala.collection.immutable.BitSet
import scala.collection.mutable

import metaconfig.*

object Imports extends RewriteFactory {

  case class Settings(
      sort: Sort = Sort.none,
      selectors: Option[Newlines.SourceHints] = None,
      contiguousGroups: ContiguousGroups = ContiguousGroups.only,
      private val groups: Seq[Seq[String]] = Nil,
      removeRedundantSelectors: RemoveRedundantSelectors =
        RemoveRedundantSelectors.none,
      sortCatchallGroup: SortCatchallGroup = SortCatchallGroup.tail,
  ) {
    private lazy val regex = groups.zipWithIndex
      .flatMap { case (patterns, index) => patterns.map((_, index)) }
      .sortBy(_._1)(Ordering.String.reverse) // longest pattern first
      .map { case (pattern, index) => Pattern.compile(pattern) -> index }
      .toIndexedSeq

    private[scalafmt] val numGroups = groups.length

    def noGroups: Boolean = sort.eq(Sort.none) && numGroups == 0

    def group(str: String): Int = regex.findOrNull(_._1.matcher(str).matches())
      .nnFold(numGroups)(_._2)
  }

  object Settings {
    implicit val surface: generic.Surface[Settings] = generic.deriveSurface
    implicit val codec: ConfCodecEx[Settings] = generic
      .deriveCodecEx(new Settings).noTypos.withSectionRenames(
        annotation.SectionRename { case Conf.Bool(value) =>
          if (value) Conf.nameOf(Newlines.unfold) else Conf.Null()
        }("expand", "selectors"),
      )

  }

  sealed abstract class ContiguousGroups
  object ContiguousGroups {
    case object no extends ContiguousGroups
    case object only extends ContiguousGroups

    implicit val codec: ConfCodecEx[ContiguousGroups] = ConfCodecEx
      .oneOf(only, no)
  }

  sealed abstract class SortCatchallGroup
  object SortCatchallGroup {
    case object full extends SortCatchallGroup
    case object none extends SortCatchallGroup
    case object tail extends SortCatchallGroup

    implicit val codec: ConfCodecEx[SortCatchallGroup] = ConfCodecEx
      .oneOf(full, none, tail)
  }

  sealed abstract class RemoveRedundantSelectors
  object RemoveRedundantSelectors {
    case object all extends RemoveRedundantSelectors
    case object none extends RemoveRedundantSelectors
    case object some extends RemoveRedundantSelectors

    implicit val codec: ConfCodecEx[RemoveRedundantSelectors] = ConfCodecEx
      .oneOfCustom[RemoveRedundantSelectors](all, none, some) {
        case Conf.Bool(flag) => Conf.nameOfCond(flag, all, none)
      }
  }

  class TokenRange(val beg: T, val end: T) {
    def contains(tok: T): Boolean = beg.start <= tok.start && tok.end <= end.end
  }

  override def hasChanged(v1: RewriteSettings, v2: RewriteSettings): Boolean =
    v1.imports ne v2.imports

  override def readsComments(style: ScalafmtConfig): Boolean =
    style.importSelectorsRewrite.ignoreSourceSplit ||
      !style.rewrite.imports.noGroups

  override def create(implicit ctx: RewriteCtx): RewriteSession = {
    val settings = ctx.style.rewrite.imports
    val selectors = ctx.style.importSelectorsRewrite
    if (!readsComments(ctx.style)) new RemoveRepeated
    else if (selectors eq Newlines.unfold) new ExpandFull
    else if (selectors eq Newlines.fold) new Fold
    else if (settings.numGroups != 0) new ExpandPart
    else new ExpandNone
  }

  private val allImportRules: Set[Rewrite] =
    Set(Imports, ExpandImportSelectors, SortImports, AsciiSortImports)

  def validateImports(obj: RewriteSettings): Configured[RewriteSettings] = {
    val (importRules, nonImportRules) = obj.rules
      .partition(allImportRules.contains)
    if (importRules.isEmpty) return Configured.Ok(obj) // nothing to do

    val errBuf = Seq.newBuilder[String]

    val sortOriginal = importRules.contains(SortImports)
    val sortAscii = importRules.contains(AsciiSortImports)
    if (sortAscii && sortOriginal) errBuf += "SortImports and AsciiSortImports"

    val sortIn = obj.imports.sort
    if (sortIn ne Sort.none)
      if (sortOriginal && (sortIn ne Sort.original)) errBuf +=
        s"SortImports and Imports with `sort=$sortIn"
      else if (sortAscii && (sortIn ne Sort.ascii)) errBuf +=
        s"AsciiSortImports and Imports with `sort=$sortIn"

    val expandRule = importRules.contains(ExpandImportSelectors)
    val selectorsIn = obj.imports.selectors
    selectorsIn.foreach(x =>
      if (expandRule && (x ne Newlines.unfold)) errBuf +=
        s"ExpandImportSelectors and Imports with `selectors=$x`",
    )

    val errors = errBuf.result()
    if (errors.nonEmpty) Configured.error(
      if (errors.lengthCompare(1) == 0) s"Incompatible rewrites: ${errors.head}"
      else errors.mkString("Incompatible rewrites:\n  ", "\n  ", ""),
    )
    else {
      val selectorsOut = selectorsIn
        .orElse(if (expandRule) Some(Newlines.unfold) else None)
      val sortOut =
        if (sortIn ne Sort.none) sortIn
        else if (sortAscii) Sort.ascii
        else if (sortOriginal) Sort.original
        else if (selectorsIn.contains(Newlines.fold)) Sort.fold
        else if (
          obj.imports.removeRedundantSelectors ne RemoveRedundantSelectors.none
        ) Sort.fold
        else Sort.none
      Configured.Ok(obj.copy(
        rules = Imports +: nonImportRules,
        imports = obj.imports.copy(selectors = selectorsOut, sort = sortOut),
      ))
    }
  }

  case class SelectorsText(
      pretty: String,
      raw: String,
      importees: Clause,
      commentsBefore: List[T] = Nil,
      commentsAfter: List[T] = Nil,
      padding: String = "",
  )

  /** Equal for statements that are duplicates. */
  private type StatementKey = (String, List[(String, ClauseKey)])
  private type StatementKeys = mutable.HashSet[StatementKey]

  /** Consecutive imports or exports. */
  private type ImportStats = IndexedSeq[ImportExportStat]
  private type ImportStatsGroups = List[ImportStats]

  /** The importees of one importer. */
  private type Clause = List[Importee]

  /** The importees of each of several importers. */
  private type Clauses = mutable.IndexedSeq[Clause]

  private class Grouping {
    private val buffer = mutable.ListBuffer.empty[GroupingEntry]
    private var result: GroupingEntries = null

    /** Adds the entry if it is new to `seen`. */
    def add(
        kw: String,
        ref: String,
        selectors: SelectorsText,
        seen: StatementKeys,
    ): Unit = if (seen.add((kw, (ref, new ClauseKey(selectors.importees)) :: Nil)))
      buffer += GroupingEntry(kw, ref, selectors)

    def entries(): GroupingEntries = {
      if (null eq result) {
        result = buffer.result()
        buffer.clear()
      }
      result
    }

    def clear(): Unit = result = null
  }

  private type GroupingEntries = List[GroupingEntry]

  case class GroupingEntry(kw: String, ref: String, selectors: SelectorsText) {
    lazy val labels = ref.split('.') :+ selectors.raw

    /** The reference as the source of the first selector has it. */
    def refText: String = selectors.importees.head.parent match {
      // a longer source text has trivia, such as a comment, that must stay
      case Some(x: Importer) if x.ref.text.length >= ref.length =>
        getRefAndDotAsInSource(x)
      case _ => ref
    }
  }

  private type Selectors = List[Selector]

  class Selector(val tree: Importee, val text: String)(implicit dialect: Dialect) {

    /** The text to sort by. If the formatter could change it, a second run
      * could change the order.
      */
    lazy val sortText: String = tree match {
      case t: Importee.Given => t.reprint()
      case _ => text
    }

  }

  sealed abstract class Sort {
    def sortGrouping(buf: GroupingEntries): GroupingEntries
    def sortGroupingTail(buf: GroupingEntries): GroupingEntries
    def sortSelector(buf: Selectors): Selectors
  }

  private[scalafmt] object Sort {

    implicit val reader: ConfCodecEx[Sort] = ConfCodecEx
      .oneOf[Sort](none, ascii, original, scalastyle)

    abstract class ByPosition extends Sort {

      /** Returns the named importees, then the others, each in source order. */
      override final def sortSelector(buf: Selectors): Selectors = buf
        .sortBy(_.tree)(NamedFirstOrdering)

      def sortGrouping(buf: GroupingEntries): GroupingEntries = buf
      def sortGroupingTail(buf: GroupingEntries): GroupingEntries = buf

    }

    case object none extends ByPosition
    case object fold extends ByPosition

    private object NamedFirstOrdering extends Ordering[Importee] {
      override def compare(x: Importee, y: Importee): Int = {
        val cmp = Ordering.Boolean.compare(isNamed(y), isNamed(x))
        if (cmp != 0) cmp else SourceOrdering.compare(x, y)
      }
    }

    abstract class SortBase extends Sort {
      val selectorOrdering: Ordering[String]
      val groupingOrdering: Ordering[String]

      private object SelectorTextOrdering extends Ordering[Selector] {
        override def compare(x: Selector, y: Selector): Int = selectorOrdering
          .compare(x.sortText, y.sortText)
      }

      private object GroupingEntryOrdering extends Ordering[GroupingEntry] {
        override def compare(x: GroupingEntry, y: GroupingEntry): Int = {
          val xarr = x.labels
          val yarr = y.labels
          compareArraySlices(xarr, 0, xarr.length, yarr, 0, yarr.length)
        }
      }

      private object GroupingEntryTailOrdering extends Ordering[GroupingEntry] {
        override def compare(x: GroupingEntry, y: GroupingEntry): Int = {
          val xarr = x.labels
          val yarr = y.labels
          if (xarr(0) != yarr(0)) 0 // don't reorder; assumes stable sort
          else compareArraySlices(xarr, 1, xarr.length, yarr, 1, yarr.length)
        }
      }

      private def compareArraySlices(
          xarr: Array[String],
          xbeg: Int,
          xend: Int,
          yarr: Array[String],
          ybeg: Int,
          yend: Int,
      ): Int = {
        val xlen = xend - xbeg
        val ylen = yend - ybeg
        val lencmp = xlen - ylen
        val cnt = if (lencmp < 0) xlen else ylen
        @tailrec
        def iter(i: Int): Int =
          if (i == cnt) lencmp
          else {
            val xlabel = xarr(i + xbeg)
            val ylabel = yarr(i + ybeg)
            val cmp =
              if (xlabel.isEmpty) if (ylabel.isEmpty) 0 else -1
              else if (ylabel.isEmpty) 1
              else groupingOrdering.compare(xlabel, ylabel)
            if (cmp != 0) cmp else iter(i + 1)
          }
        iter(0)
      }

      def sortSelector(buf: Selectors): Selectors = {
        // https://docs.scala-lang.org/scala3/reference/contextual/given-imports.html
        val others = new mutable.ListBuffer[Selector]
        val givens = new mutable.ListBuffer[Selector]
        val givenAlls = new mutable.ListBuffer[Selector]
        val wildcards = new mutable.ListBuffer[Selector]
        var rest = buf
        while (rest.nonEmpty) {
          val x = rest.head
          rest = rest.tail
          (x.tree match {
            case _: Importee.Given => givens
            case _: Importee.GivenAll => givenAlls
            case _: Importee.Wildcard => wildcards
            case _ => others
          }) += x
        }
        def sorted(obj: mutable.ListBuffer[Selector]) = obj.result()
          .sorted(SelectorTextOrdering)
        // don't sort wildcards
        sorted(others) ::: sorted(givens) ::: givenAlls.result() :::
          wildcards.result()
      }

      def sortGrouping(buf: GroupingEntries): GroupingEntries = buf
        .sorted(GroupingEntryOrdering)

      def sortGroupingTail(buf: GroupingEntries): GroupingEntries = buf
        .sorted(GroupingEntryTailOrdering)
    }

    case object ascii extends SortBase {
      override val selectorOrdering: Ordering[String] = Ordering.String
      override val groupingOrdering: Ordering[String] = Ordering.String
    }

    private abstract class FirstLetterRankOrdering extends Ordering[String] {
      protected def getRank(ch: Char): Int
      protected def compareTail(x: String, y: String): Int
      override final def compare(x: String, y: String): Int = {
        val cmp = Ordering.Int.compare(getRank(x.head), getRank(y.head))
        if (cmp != 0) cmp else compareTail(x, y)
      }
    }

    case object original extends SortBase {
      override val selectorOrdering: Ordering[String] = OriginalOrdering
      override val groupingOrdering: Ordering[String] = OriginalOrdering

      private object OriginalOrdering extends FirstLetterRankOrdering {
        protected def getRank(ch: Char): Int = Character.getType(ch) match {
          case Character.UPPERCASE_LETTER => 2
          case Character.LOWERCASE_LETTER => 1
          case _ => 0
        }
        override protected def compareTail(x: String, y: String): Int = x
          .compare(y)
      }
    }

    case object scalastyle extends SortBase {
      override val selectorOrdering: Ordering[String] = SelectorOrdering
      override val groupingOrdering: Ordering[String] = GroupingOrdering

      private object GroupingOrdering extends FirstLetterRankOrdering {
        protected def getRank(ch: Char): Int = Character.getType(ch) match {
          case Character.UPPERCASE_LETTER => 1
          case Character.LOWERCASE_LETTER => 2
          case _ => 0
        }
        override protected def compareTail(x: String, y: String): Int = x
          .compareToIgnoreCase(y)
      }

      private object SelectorOrdering extends FirstLetterRankOrdering {
        protected def getRank(ch: Char): Int = Character.getType(ch) match {
          case Character.UPPERCASE_LETTER => 2
          case Character.LOWERCASE_LETTER => 1
          case _ => 0
        }
        override protected def compareTail(x: String, y: String): Int = x
          .compareToIgnoreCase(y)
      }
    }

  }

  private final val isUnimport = (x: Importee) => x.is[Importee.Unimport]

  private final val isWildcard = (x: Importee) => x.is[Importee.Wildcard]

  private final val isWildcardOrUnimport =
    (x: Importee) => isWildcard(x) || isUnimport(x)

  private final val isGivenAll = (x: Importee) => x.is[Importee.GivenAll]

  private final val isGiven = (x: Importee) => x.is[Importee.Given]

  private final val isNameOrGiven =
    (x: Importee) => x.is[Importee.Name] || isGiven(x)

  private final val isARename =
    (x: Importee) => isUnimport(x) || x.is[Importee.Rename]

  private final val isAWildcard = (x: Importee) => isWildcard(x) || isGivenAll(x)

  private final val isAGiven = (x: Importee) => isGiven(x) || isGivenAll(x)

  private final val inGivenUnit = (x: Importee) => isAGiven(x) || isUnimport(x)

  private final def isNamed(importee: Importee): Boolean = importee
    .isAny[Importee.Name, Importee.Rename, Importee.Unimport]

  /** The member that a named importee refers to, else null. */
  private final def getMember(importee: Importee): String = importee match {
    case t: Importee.Name => t.name.value
    case _ => getRenamedMember(importee)
  }

  private final def getRenamedMemberName(importee: Importee): Name =
    importee match {
      case t: Importee.Rename => t.name
      case t: Importee.Unimport => t.name
      case _ => null
    }

  private final def getRenamedMember(importee: Importee): String =
    getRenamedMemberName(importee).nnMap(_.value)

  private final def getRename(importee: Importee): String = importee match {
    case t: Importee.Rename => t.rename.value
    case _: Importee.Unimport => "_"
    case _ => null
  }

  /** Equal for importees that are duplicates. */
  private class ImporteeKey(private val importee: Importee) {
    private val member = getMemberKey(importee)
    override def hashCode(): Int = member.##
    override def equals(obj: Any): Boolean = obj match {
      case x: ImporteeKey => member == x.member &&
        Structurally.equal(importee, x.importee) // ignore comments and spaces
      case _ => false
    }
  }

  /** Equal for importers with the same selectors, in any order. */
  private class ClauseKey(private val importees: Clause) {
    // equal clauses can differ in order and in the number of duplicates
    override def hashCode(): Int = {
      var res = Int.MaxValue
      var rest = importees
      while (rest.nonEmpty) {
        res = res.min(getMemberKey(rest.head).##)
        rest = rest.tail
      }
      res
    }
    override def equals(obj: Any): Boolean = obj match {
      case x: ClauseKey => keys == x.keys
      case _ => false
    }
    private def keys: Set[ImporteeKey] = importees.iterator
      .map(new ImporteeKey(_)).toSet
  }

  private final def getMemberKey(importee: Importee): String = importee match {
    // keep the backquotes; the parser can also read a plain `given` as a name
    case t: Importee.Name if t.name.value == "given" => t.name.text
    case _ => getMember(importee)
  }

  /** Whether two importees of different importers must not share an importer,
    * because in one importer they would mean something else.
    */
  private final def isConflict(a: Importee, b: Importee)(implicit
      dialect: Dialect,
  ): Boolean = a match {
    case _: Importee.Wildcard => isConflictWithWildcard(b)
    case _: Importee.Given | _: Importee.GivenAll => isConflictWithGiven(b)
    case _ => b match {
        case _: Importee.Wildcard => isConflictWithWildcard(a)
        case _: Importee.Given | _: Importee.GivenAll => isConflictWithGiven(a)
        case _ => getMember(a) == getMember(b) && getRename(a) != getRename(b)
      }
  }

  private final def isConflictWithWildcard(
      b: Importee,
  )(implicit dialect: Dialect): Boolean = isARename(b) ||
    // beside a wildcard, a Name `given` would be parsed as a GivenAll
    dialect.allowGivenImports && getMember(b) == "given"

  private final def isConflictWithGiven(b: Importee): Boolean = isUnimport(b)

  private object SourceOrdering extends Ordering[Tree] {
    override def compare(x: Tree, y: Tree): Int = Ordering.Int
      .compare(x.begOffset, y.begOffset)
  }

  /** Source order of the importers, then `textOrdering` within each one. */
  private class SourceImporterOrdering(textOrdering: Ordering[String])
      extends Ordering[SelectorsText] {
    override def compare(x: SelectorsText, y: SelectorsText): Int = {
      val xsrc = x.importees.earliest.parentOrNoTree
      val ysrc = y.importees.earliest.parentOrNoTree
      val cmp = SourceOrdering.compare(xsrc, ysrc)
      if (cmp != 0) cmp else textOrdering.compare(x.raw, y.raw)
    }
  }

  private val clauseHasGiven = (x: Clause) => x.hasGiven
  private val clauseHasGivenAll = (x: Clause) => x.hasGivenAll
  private val clauseHasRename = (x: Clause) => x.hasRename
  private val clauseHasUnimport = (x: Clause) => x.hasUnimport
  private val clauseHasWildcard = (x: Clause) => x.hasWildcard
  private val clauseHasUnimportAndWildcard =
    (x: Clause) => x.hasUnimport && x.hasWildcard

  private implicit class ImplicitImportees(private val obj: Clause)
      extends AnyVal {

    def hasWildcard: Boolean = obj.exists(isWildcard)
    def hasUnimport: Boolean = obj.exists(isUnimport)
    def hasGiven: Boolean = obj.exists(isAGiven)
    def hasGivenAll: Boolean = obj.exists(isGivenAll)
    def hasRename: Boolean = obj.exists(isARename)

    /** The importee that starts first in the source. */
    def earliest: Tree =
      if (obj.isEmpty) Tree.NoTree
      else {
        var res = obj.head
        var clause = obj.tail
        while (clause.nonEmpty) {
          val head = clause.head
          clause = clause.tail
          if (head.begOffset < res.begOffset) res = head
        }
        res
      }

    /** Whether the importer is a wildcard unit: it has a wildcard and renames
      * or unimports that limit the wildcard.
      */
    def isWildcardUnit: Boolean = hasWildcard && hasRename

    /** Whether the importer is a given unit: it has given importees and
      * unimports that limit them.
      */
    def isGivenUnit: Boolean = hasGiven && hasUnimport

    private def names(
        member: meta.Name,
        imports: Boolean = false,
        renames: Boolean = false,
        unimports: Boolean = false,
    ): Boolean = {
      var clause = obj
      while (clause.nonEmpty) {
        clause.head match {
          case t: Importee.Name if imports && t.name.value == member.value =>
            return true
          case t: Importee.Rename if renames && t.name.value == member.value =>
            return true
          case t: Importee.Unimport
              if unimports && t.name.value == member.value => return true
          case _ =>
        }
        clause = clause.tail
      }
      false
    }
    def imports(member: meta.Name): Boolean = names(member, imports = true)
    def importsOrRenames(member: meta.Name): Boolean =
      names(member, imports = true, renames = true)
    def unimports(member: meta.Name): Boolean = names(member, unimports = true)
    def hides(member: meta.Name): Boolean =
      names(member, renames = true, unimports = true)
    def wildcardImports(member: meta.Name): Boolean = hasWildcard &&
      !hides(member)

    /** The renames and unimports that belong to a wildcard or given unit. */
    def unitRenames: Clause =
      if (isWildcardUnit) obj.filter(isARename)
      else if (isGivenUnit) obj.filter(isUnimport)
      else Nil

  }

  private final val hasPlainWildcard =
    (x: Clause) => x.hasWildcard && !x.hasRename

  private implicit class ImplicitClauses(private val obj: Clauses)
      extends AnyVal {
    def hasUnimport: Boolean = obj.exists(clauseHasUnimport)
    def hasGivenAll: Boolean = obj.exists(clauseHasGivenAll)
    def hasRename: Boolean = obj.exists(clauseHasRename)
  }

  private abstract class Base(implicit ctx: RewriteCtx) extends RewriteSession {

    protected val settings = ctx.style.rewrite.imports
    protected val removing = settings.removeRedundantSelectors ne
      RemoveRedundantSelectors.none
    protected val mayKeepNamesImportedByWildcard =
      settings.removeRedundantSelectors eq RemoveRedundantSelectors.some
    private val sortsByText = settings.sort.isInstanceOf[Sort.SortBase]
    // we need `SelectorsText.raw` only to sort importers
    private val needRaw = sortsByText &&
      (settings.numGroups != 0 ||
        (ctx.style.importSelectorsRewrite eq Newlines.unfold))

    private val padBraces = ctx.style.spaces.inImportCurlyBraces
    private val openBrace = if (padBraces) "{ " else "{"
    private val closeBrace = if (padBraces) " }" else "}"

    // write now what ConvertToNewScala3Syntax writes, to sort by it
    private val toNewSyntax = ConvertToNewScala3Syntax.enabled(ctx.style)
    private val writesStar = toNewSyntax &&
      ConvertToNewScala3Syntax.convertsImportWildcard(ctx.style)
    // the formatter will write types in the new syntax, so sort them in it
    private val sortDialect =
      if (
        !sortsByText || !toNewSyntax ||
        !ctx.style.rewrite.scala3.newSyntax.deprecated
      ) dialect
      else dialect.withAllowUnderscoreAsTypePlaceholder(true)
        .withAllowStarAsTypePlaceholder(
          !dialect.allowUnderscoreAsTypePlaceholder,
        )
    private val writesAs = toNewSyntax &&
      ConvertToNewScala3Syntax.convertsImportRename(ctx.style)
    /* Check only that a range exists: the formatter applies it to the lines
     * after the rewrite, and would print the padding of those outside it. */
    private val keepsWidth = writesAs && ctx.style.align.loose > 0 &&
      ctx.range.isEmpty

    protected def processImports(stats: ImportStatsGroups): Unit

    override final def rewrite(tree: Tree): Unit = tree match {
      case t: Source => processStats(t.stats)
      case t: Pkg.Body => processStats(t.stats)
      case t: Template.Body => processStats(t.stats)
      case t: ImportExportStat if t.parent.isEmpty => processStats(t :: Nil)
      case _ =>
    }

    private def processStats(stats: List[Stat]): Unit = {
      if (!stats.exists(_.isInstanceOf[ImportExportStat])) return

      val seqSeqBuilder = List.newBuilder[ImportStats]
      val seqBuffer = new mutable.ArrayBuffer[ImportExportStat]

      def flush() = if (seqBuffer.nonEmpty) {
        seqSeqBuilder += seqBuffer.toIndexedSeq
        seqBuffer.clear()
      }

      var rest = stats
      while (rest.nonEmpty) {
        rest.head match {
          case t: ImportExportStat =>
            if (ctx.tokenTraverser.isExcluded(TreeOps.headTokenOrNull(t))) flush()
            else seqBuffer += t
          case _ => flush()
        }
        rest = rest.tail
      }
      flush()

      val importStats = seqSeqBuilder.result()
      if (importStats.nonEmpty) processImports(importStats)
    }

    /** Removes the statement, and its line if nothing else is there. */
    protected final def removeStat(stat: ImportExportStat): Unit = {
      val beg = TreeOps.headTokenOrNull(stat)
      processTokenRanges("", new TokenRange(beg, TreeOps.lastTokenOrNull(stat)))
    }

    protected final def processTokenRanges(
        importString: String,
        tokenRanges: TokenRange*,
    ): Unit = {
      val rng = tokenRanges.head
      val first = rng.beg
      // the text includes the line end after the range
      val isInSource = tokenRanges.lengthCompare(1) == 0 &&
        importString.length == rng.end.end - first.start + eol.length &&
        first.input.text.startsWith(importString, first.start)
      if (isInSource) return

      implicit val patchBuilder = Seq.newBuilder[TokenPatch]

      // replace the first token
      patchBuilder += TokenPatch.Replace(first, importString)

      // remove all tokens except first
      val endsWithNewline = importString.endsWith("\n")
      tokenRanges.foreach { rng =>
        val begIdx = ctx.tokenTraverser.getIndex(rng.beg)
        val endIdx = ctx.tokenTraverser.getIndex(rng.end)
        val isFirst = rng.beg eq first
        ctx.removeTokens(if (isFirst) begIdx + 1 else begIdx, endIdx + 1)
        ctx.removeLFToAvoidEmptyLine(begIdx, endIdx, isFirst && endsWithNewline)
      }
      ctx.addPatchSet(patchBuilder.result())
    }

    protected final def getSelector(selector: Importee): SelectorsText = {
      val item = toSelector(selector)
      val selectorString = item.text
      val commentsBefore = getCommentsBefore(selector)
      val commentsAfter = getCommentsAfter(selector)
      if (mustUseBraces(selector)) {
        val sb = textBuffer
        sb.clear()
        sb.append(openBrace)
        var comments = commentsBefore
        while (comments.nonEmpty) {
          val x = comments.head
          comments = comments.tail
          if (endsLine(x, skipComments = true)) {
            sb.appendNL
            if (x.pos.startColumn != 0) sb.append(' ')
            sb.append(x.text).appendNL
          } else sb.append(x.text).append(' ')
        }
        sb.append(selectorString)
        comments = commentsAfter
        while (comments.nonEmpty) {
          val x = comments.head
          comments = comments.tail
          sb.append(' ').append(x.text)
          if (TokenOps.isSingleLineIfComment(x)) sb.appendNL
        }
        val pretty = sb.append(closeBrace).result()
        val useRaw = needRaw &&
          (commentsBefore.nonEmpty || commentsAfter.nonEmpty || padBraces)
        val raw = if (useRaw) s"{$selectorString}" else pretty
        SelectorsText(pretty, raw, selector :: Nil)
      } else SelectorsText(
        selectorString,
        if (needRaw) item.sortText else selectorString,
        selector :: Nil,
        commentsBefore,
        commentsAfter,
        if (keepsWidth && hasArrow(selector)) {
          // replace the braces with spaces, to keep the column of a comment
          val width = openBrace.length + selector.text.length +
            closeBrace.length
          " " * (width - selectorString.length)
        } else "",
      )
    }

    protected final val getSelectors = (selectors: Clause) =>
      if (selectors.lengthCompare(1) == 0) getSelector(selectors.head)
      else {
        val tuples = settings.sort.sortSelector(selectors.map(toSelector))
        val sb = textBuffer
        sb.clear()
        sb.append(openBrace)
        var rest = tuples
        while (rest.nonEmpty) {
          val selector = rest.head
          rest = rest.tail
          val isLast = rest.isEmpty
          val commentsBefore = getCommentsBefore(selector.tree)
          val commentsAfter = getCommentsAfter(selector.tree)
          // comments are rare; avoid creating functions for each selector
          var comments = commentsBefore
          while (comments.nonEmpty) {
            val x = comments.head
            comments = comments.tail
            if (endsLine(x, skipComments = true)) {
              if (!sb.lastOption.contains('\n')) sb.appendNL
              sb.append(x.text).appendNL
            } else sb.append(x.text).append(' ')
          }
          sb.append(selector.text)
          // after the comma, a block comment would belong to the next selector
          comments = commentsAfter
          while (
            comments.nonEmpty && !TokenOps.isSingleLineIfComment(comments.head)
          ) {
            sb.append(' ').append(comments.head.text)
            comments = comments.tail
          }
          if (!isLast) sb.append(", ")
          while (comments.nonEmpty) {
            val x = comments.head
            comments = comments.tail
            if (isLast) sb.append(' ')
            sb.append(x.text).appendNL
          }
        }
        val pretty = sb.append(closeBrace).result()
        val raw =
          if (needRaw) tuples.iterator.map(_.sortText).mkString("{", ",", "}")
          else pretty
        SelectorsText(pretty, raw, selectors)
      }

    /** One per session; two threads must not share it. Between its `clear` and
      * `result`, do not call another method that uses it, such as `getText`.
      */
    private val textBuffer = new StringBuilder

    /** The text of the importee as the formatter writes it. */
    private def getText(importee: Importee): String = importee match {
      case _: Importee.Wildcard if writesStar => "*"
      case t: Importee.Rename if writesAs =>
        s"${t.name.text} as ${t.rename.text}"
      case t: Importee.Unimport if writesAs => s"${t.name.text} as _"
      case _: Importee.Rename | _: Importee.Unimport =>
        val tokens = importee.tokens
        // a line comment needs its line end
        if (tokens.exists(TokenOps.isComment)) importee.text
        else TokenOps.textWithout(tokens, TokenOps.isWhitespace, " ", textBuffer)
      case _ => importee.text
    }

    protected final def getRefAndDotToCompare(importer: Importer): String = {
      val tokens = importer.ref.tokens
      if (tokens.exists(TokenOps.isTrivia))
        appendDot(TokenOps.textWithout(tokens, TokenOps.isTrivia, "", textBuffer))
      else getRefAndDotAsInSource(importer)
    }

    private val toSelector = (importee: Importee) =>
      new Selector(importee, getText(importee))(sortDialect)

    private final def mustUseBraces(tree: Importee): Boolean = !writesAs &&
      hasArrow(tree)

    private def hasArrow(tree: Importee): Boolean = {
      val name = getRenamedMemberName(tree)
      (null ne name) && // in scala3, `as` doesn't need braces
      ctx.tokenTraverser.nextNonTrivialToken(TreeOps.lastTokenOrNull(name))
        .is[T.RightArrow]
    }

    /** Returns the comments that the parser attaches before the tree. */
    protected final def getCommentsBefore(tree: Tree): List[T] =
      getTokens(tree.begComment)

    /** Returns the comments that the parser attaches after the tree. */
    protected final def getCommentsAfter(tree: Tree): List[T] =
      getTokens(tree.endComment)

    private def getTokens(comments: Option[Tree.Comments]): List[T] =
      comments match {
        case Some(x) => x.values.map(TreeOps.headTokenOrNull)
        case _ => Nil
      }

    /** The spaces to write between an import and the comment after it. */
    private def spacesBefore(comment: T): String = {
      val prev = ctx.tokenTraverser.prevNonTrivialToken(comment)
      " " * (comment.start - prev.end)
    }

    /** Whether only spaces follow the token on its line.
      * @param skipComments
      *   whether comments may follow too
      */
    protected final def endsLine(
        tok: T,
        skipComments: Boolean = false,
    ): Boolean = {
      val pred = if (skipComments) TokenOps.isHTrivia else TokenOps.isHSpace
      ctx.tokens.findNotOrNull(pred, ctx.getIndex(tok) + 1).is[T.AtEOLorF]
    }

    /** Returns the indentation of the line that holds the token. */
    protected final def getIndent(tok: T): String = {
      @tailrec
      def iter(off: Int, nonWs: T): String =
        if (off == 0) ""
        else {
          val nextOff = off - 1
          ctx.tokens(nextOff) match {
            case t: T.AtEOL => t.input.text.substring(t.end, nonWs.start)
            case _: T.Whitespace => iter(nextOff, nonWs)
            case t => iter(nextOff, t)
          }
        }
      iter(ctx.tokenTraverser.getIndex(tok), tok)
    }

    private val eol = LineEndings
      .eol(ctx.style.lineEndings.contains(LineEndings.windows))

    protected implicit class ImplicitStringBuilder(private val sb: StringBuilder) {
      def appendNL: StringBuilder = sb.append(eol)

      /** Appends the comment as a line at the indentation; a column-0 comment
        * keeps column 0.
        * @param firstIndent
        *   the indentation of the first line; empty if it stays in the source
        */
      def appendCommentLine(
          comment: T,
          indent: String,
          firstIndent: String = "",
      ): StringBuilder = {
        if (sb.isEmpty) sb.append(firstIndent)
        else if (comment.pos.startColumn != 0) sb.append(indent)
        sb.append(comment.text).appendNL
      }

      /** Appends the comments after an import, on its line. */
      def appendCommentsAfter(comments: List[T]): StringBuilder = {
        if (comments.nonEmpty) {
          val head = comments.head
          sb.append(spacesBefore(head)).append(head.text)
          var rest = comments.tail
          while (rest.nonEmpty) {
            sb.append(' ').append(rest.head.text)
            rest = rest.tail
          }
        }
        sb
      }
    }

  }

  private abstract class ExpandBase(implicit ctx: RewriteCtx) extends Base {

    protected def addClausesToGroup(
        group: Grouping,
        kw: String,
        ref: String,
        importers: List[Importer],
        seen: StatementKeys,
    ): Unit

    /** Whether scalafmt writes each importer on its own, as under
      * `rewrite.imports.groups`.
      */
    protected def writesEachImporter: Boolean

    private val groups = Array.fill(settings.numGroups + 1)(new Grouping)

    private val folding = removing ||
      (ctx.style.importSelectorsRewrite eq Newlines.fold)

    // create the collections once; `processImports` can run for each statement
    private val foldMap = mutable.LinkedHashMap
      .empty[(String, String), mutable.ListBuffer[Importer]]

    /** Each element has the comments after one importer. */
    private val tailComments = mutable.ListBuffer.empty[List[T]]
    private val partialComments = mutable.ListBuffer.empty[List[T]]

    // no need to clear the counts; an importer is in only one call
    private lazy val countsToWrite = mutable.HashMap.empty[Importer, Int]
    private lazy val seenImports = mutable.HashMap.empty[Importer, Int]
    private val countImportee: Importee => Unit = _.parent match {
      case Some(p: Importer) =>
        countsToWrite(p) = countsToWrite.getOrElse(p, 0) + 1
      case _ =>
    }

    protected final def getGroupSort(group: Grouping): SortCatchallGroup =
      if (group ne groups.last) SortCatchallGroup.full
      else if (settings.numGroups == 0) SortCatchallGroup.none
      else settings.sortCatchallGroup

    /** Returns the importees of each importer, without duplicates and without
      * those that other importers make redundant. An importer that keeps none
      * is empty.
      */
    protected final def removeRedundant(importers: List[Importer]): Clauses = {
      val clauses = new mutable.ArrayBuffer[Clause](importers.length)
      var rest = importers
      while (rest.nonEmpty) {
        clauses += removeDuplicates(rest.head.importees)
        rest = rest.tail
      }
      // a name or a `given T` does not make other importees redundant
      if (clauses.length != 1 || !clauses.head.forall(isNameOrGiven)) {
        if (removing && !writesEachImporter) removeRepeatedImporters(clauses)
        removeRedundantImportees(clauses)
        // an importer that lost a given may now hold redundant importees
        if (removing && removeRepeatedGivens(clauses))
          removeRedundantImportees(clauses)
      }
      clauses
    }

    /** Removes from `clauses` each given importee that another importer makes
      * redundant.
      * @return
      *   whether it removed any
      */
    private def removeRepeatedGivens(clauses: Clauses): Boolean = {
      val first = clauses.indexWhere(clauseHasGiven)
      if (first < 0 || clauses.indexWhere(clauseHasGiven, first + 1) < 0) false
      else {
        val givens = mutable.HashMap
          .empty[ImporteeKey, mutable.ArrayBuffer[(Int, Importee)]]
        var idx = first
        while (idx < clauses.length) {
          var clause = clauses(idx)
          while (clause.nonEmpty) {
            val t = clause.head
            clause = clause.tail
            if (isAGiven(t)) givens
              .getOrElseUpdate(new ImporteeKey(t), new mutable.ArrayBuffer) +=
              idx -> t
          }
          idx += 1
        }
        val unimports = new Array[Set[String]](clauses.length)
        def unimportsOf(i: Int): Set[String] = {
          if (unimports(i) eq null) unimports(i) = clauses(i)
            .collect { case t: Importee.Unimport => t.name.value }.toSet
          unimports(i)
        }
        val dropped = mutable.HashSet.empty[Importee]
        val values = givens.valuesIterator
        while (values.hasNext) {
          val seq = values.next()
          if (seq.length > 1) {
            val keepsLast = writesEachImporter && isGiven(seq.head._2)
            // unimports can hide givens, so prefer importers with fewer of them
            val sorted = (if (keepsLast) seq.reverse else seq)
              .sortBy(x => unimportsOf(x._1).size)
            val kept = new mutable.ArrayBuffer[Set[String]]
            var idx = 0
            while (idx < sorted.length) {
              val x = sorted(idx)
              val u = unimportsOf(x._1)
              if (kept.exists(_.subsetOf(u))) dropped += x._2 else kept += u
              idx += 1
            }
          }
        }
        if (dropped.nonEmpty) clauses.mapInPlace(_.filterNot(dropped))
        dropped.nonEmpty
      }
    }

    /** Empties each of `clauses` that repeats an earlier one, whatever the
      * order of their importees.
      */
    protected final def removeRepeatedImporters(clauses: Clauses): Unit =
      if (clauses.length > 1) {
        val seen = mutable.HashSet.empty[ClauseKey]
        clauses.mapInPlace(x => if (seen.add(new ClauseKey(x))) x else Nil)
      }

    /** @param clauses
      *   the importers that share the reference; none may repeat an importee of
      *   its own, and any may become empty
      */
    private def removeRedundantImportees(clauses: Clauses): Unit = {
      if (removing) {
        // a plain `given` covers every `given T`
        if (clauses.hasGivenAll) clauses.mapInPlace(_.filterNot(isGiven))
        removeUnimports(clauses)
        removeRedundantNames(clauses)
      }
      val covered = getCoveredWildcards(clauses)
      if (mayKeepNamesImportedByWildcard && !writesEachImporter)
        moveNamesFromCoveredToKeptWildcards(clauses, covered)
      // drop the wildcard of a unit that another wildcard covers
      var idx = 0
      while (idx < clauses.length) {
        if (covered.contains(idx)) {
          val x = clauses(idx)
          // without a wildcard or a given, an unimport hides nothing
          if (x.hasRename) clauses(idx) = x.filterNot(
            if (!removing || x.hasGiven) isWildcard else isWildcardOrUnimport,
          )
        }
        idx += 1
      }
      if (removing) replaceUnimports(clauses)
      removeRepeatedRenames(clauses)
    }

    /** Returns the indices of the importers whose wildcard can go, because one
      * that stays imports every member that it does.
      */
    private def getCoveredWildcards(clauses: Clauses): BitSet =
      if (
        clauses.count(clauseHasWildcard) < 2 ||
        !removing && !clauses.exists(hasPlainWildcard)
      ) BitSet.empty
      else {
        val wildcards = new mutable.ArrayBuffer[(Int, Set[String])]
        var idx = 0
        while (idx < clauses.length) {
          var clause = clauses(idx)
          if (clause.hasWildcard) {
            val set = Set.newBuilder[String]
            while (clause.nonEmpty) {
              val t = clause.head
              val name = getRenamedMemberName(t)
              if (null ne name) set += name.value
              clause = clause.tail
            }
            wildcards += idx -> set.result()
          }
          idx += 1
        }
        val keeps = new mutable.BitSet(wildcards.length)
        val res = BitSet.newBuilder
        def covers(b: Int, a: Int): Boolean = b != a && {
          val h = wildcards(a)._2
          val hb = wildcards(b)._2
          (removing || hb.isEmpty) && (hb.size < h.size || keeps(b) || b < a) &&
          hb.subsetOf(h)
        }
        var a = 0
        while (a < wildcards.length) {
          if (keepsWildcard(clauses(wildcards(a)._1), clauses)) keeps += a
          a += 1
        }
        a = 0
        while (a < wildcards.length) {
          if (!keeps(a)) {
            var b = 0
            while (b < wildcards.length && !covers(b, a)) b += 1
            if (b < wildcards.length) res += wildcards(a)._1
          }
          a += 1
        }
        res.result()
      }

    /** Returns the importees without duplicates, keeping the earliest. */
    private def removeDuplicates(importees: Clause): Clause =
      if (importees.lengthCompare(1) <= 0) importees
      else {
        val keys = mutable.HashSet.empty[ImporteeKey]
        importees.filter(x => keys.add(new ImporteeKey(x)))
      }

    /** Whether the importer keeps its wildcard beside any other wildcard.
      * @param clauses
      *   the importers that share the reference, `clause` included
      */
    private def keepsWildcard(clause: Clause, clauses: Clauses): Boolean =
      ctx.dialect.allowGivenImports && clause.hasGivenAll ||
        mayKeepNamesImportedByWildcard && writesEachImporter && clause.exists {
          case t: Importee.Name =>
            val check = (x: Clause) => x.wildcardImports(t.name)
            check(clause) || clauses.exists(check)
          case _ => false
        }

    /** Removes from `clauses` the plain wildcards that another wildcard makes
      * redundant.
      */
    protected final def removeRepeatedWildcards(clauses: Clauses): Unit =
      if (clauses.count(hasPlainWildcard) > 1) {
        val mustStay =
          (x: Clause) => hasPlainWildcard(x) && keepsWildcard(x, clauses)
        val first =
          if (clauses.exists(mustStay)) null
          else clauses.findOrNull(hasPlainWildcard)
        clauses.mapInPlace(x =>
          if (!hasPlainWildcard(x) || (x eq first) || mustStay(x)) x
          else x.filterNot(isWildcard),
        )
      }

    /** Removes the unimports from `clauses`, except those without which the
      * importers would import more.
      */
    private def removeUnimports(clauses: Clauses): Unit =
      if (clauses.hasUnimport)
        /* An unimport goes only if the importers import no more without it, so
         * its loss cannot make another one redundant; no copy is needed. */
        clauses.mapInPlace { clause =>
          if (!clause.hasUnimport) clause
          else {
            val hasOwnWildcard = clause.hasWildcard
            val hasOwnGiven = clause.hasGiven
            def existsOther(f: Clause => Boolean): Boolean = clauses
              .exists(y => (y ne clause) && f(y))
            clause.filter {
              case x: Importee.Unimport => !clause.importsOrRenames(x.name) &&
                (hasOwnWildcard && !existsOther(y =>
                  y.imports(x.name) || y.wildcardImports(x.name),
                ) || hasOwnGiven && !existsOther(y =>
                  y.importsOrRenames(x.name) ||
                    y.hasGivenAll && !y.unimports(x.name),
                ))
              case _ => true
            }
          }
        }

    /** Moves renames into wildcard units, in place of unimports of the same
      * members. A rename also hides its member from the wildcard, so the
      * unimport is redundant.
      */
    private def replaceUnimports(clauses: Clauses): Unit =
      if (clauses.exists(clauseHasUnimportAndWildcard)) {
        val unimported = mutable.HashSet.empty[String]
        clauses.foreach(x =>
          if (x.isWildcardUnit) x.foreach {
            case t: Importee.Unimport => unimported += t.name.value
            case _ =>
          },
        )
        // importers are in source order, so the first rename is the earliest
        val replacements = mutable.HashMap.empty[String, Importee]
        clauses.foreach(x =>
          if (!x.isWildcardUnit) x.foreach {
            case t: Importee.Rename if unimported.contains(t.name.value) =>
              replacements.getOrElseUpdate(t.name.value, t)
            case _ =>
          },
        )
        if (replacements.nonEmpty) clauses.mapInPlace(x =>
          if (x.isWildcardUnit) x.map {
            case t: Importee.Unimport => replacements.getOrElse(t.name.value, t)
            case t => t
          }
          else x.filter {
            case t: Importee.Rename => replacements
                .getOrElse(t.name.value, null) ne t
            case _ => true
          },
        )
      }

    /** A rename or unimport that belongs to a unit stays, even if it is
      * repeated: it limits what the unit imports.
      */
    private def removeRepeatedRenames(clauses: Clauses): Unit =
      if (clauses.hasRename) {
        val keys = mutable.HashSet.empty[ImporteeKey]
        clauses.foreach(_.unitRenames.foreach(keys += new ImporteeKey(_)))
        if (removing || keys.nonEmpty) {
          val outside = mutable.HashSet.empty[ImporteeKey]
          clauses.mapInPlace { x =>
            // after `replaceUnimports`, two units can have the same rename
            val inUnit = x.unitRenames
            x.filter(t =>
              !isARename(t) || inUnit.contains(t) || {
                val key = new ImporteeKey(t)
                !keys.contains(key) && (!removing || outside.add(key))
              },
            )
          }
        }
      }

    private def removeRedundantNames(clauses: Clauses): Unit = {
      val wildcards = clauses.filter(clauseHasWildcard)
      if (wildcards.nonEmpty || clauses.count(_.nonEmpty) > 1) {
        val kept = mutable.HashSet.empty[String]
        // drop a plain `given` that the parser read as a name
        if (clauses.hasGivenAll) kept += "given"
        // with `groups`, keeping the first duplicate could change the output
        val step = if (writesEachImporter) -1 else 1
        var idx = if (writesEachImporter) clauses.length - 1 else 0
        while (idx >= 0 && idx < clauses.length) {
          val clause = clauses(idx)
          val keeps = keepsNamesImportedByWildcard(clause)
          clauses(idx) = clause.filter {
            case t: Importee.Name =>
              (keeps || wildcards.forall(_.hides(t.name))) &&
              kept.add(getMemberKey(t))
            case _ => true
          }
          idx += step
        }
      }
    }

    protected def keepsNamesImportedByWildcard(clause: Clause): Boolean =
      mayKeepNamesImportedByWildcard && clause.hasWildcard

    private def moveNamesFromCoveredToKeptWildcards(
        clauses: Clauses,
        covered: BitSet,
    ): Unit = {
      val iter = covered.iterator
      while (iter.hasNext) {
        val from = iter.next()
        var clause = clauses(from)
        while (clause.nonEmpty) {
          clause.head match {
            case t: Importee.Name =>
              var to = 0
              while (
                to < clauses.length &&
                (covered(to) || !clauses(to).wildcardImports(t.name))
              ) to += 1
              if (to < clauses.length) {
                clauses(from) = clauses(from).filterNot(_ eq t)
                clauses(to) = clauses(to) :+ t
              }
            case _ =>
          }
          clause = clause.tail
        }
      }
    }

    /** @param seen
      *   the statements written so far; the method adds those of `stats`
      * @param ranges
      *   the ranges of tokens that the text replaces; see `getTokenRange`
      */
    private def processImports(
        stats: ImportStats,
        seen: StatementKeys,
        ranges: TokenRange*,
    ): String = {
      val headTok = TreeOps.headTokenOrNull(stats.head)
      val indent = getIndent(headTok)
      val firstTok = ranges.head.beg
      // a range includes the indentation of a comment, but not of an import
      val writesFirstIndent = (firstTok ne headTok) &&
        ctx.tokenTraverser.onlyWhitespaceBefore(ctx.getIndex(firstTok))
      val firstCommentIndent = firstTok match {
        case t: T.HSpace => t.text
        case _ => ""
      }
      def addToGroup(kw: String, ref: String, importers: List[Importer]): Unit =
        addClausesToGroup(groups(settings.group(ref)), kw, ref, importers, seen)
      var idx = 0
      while (idx < stats.length) {
        val s = stats(idx)
        idx += 1
        val kw = TreeOps.headTokenOrNull(s).text
        var importers = s.importers
        while (importers.nonEmpty) {
          val i = importers.head
          importers = importers.tail
          val ref = getRefAndDotToCompare(i)
          if (!folding) addToGroup(kw, ref, i :: Nil)
          else foldMap.getOrElseUpdate((kw, ref), mutable.ListBuffer.empty)
            .append(i)
        }
      }
      if (folding) {
        foldMap.foreach { case ((kw, ref), v) => addToGroup(kw, ref, v.toList) }
        foldMap.clear()
      }

      // whether there are comments outside the selectors
      val hasComments = stats
        .exists(x => x.begComment.nonEmpty || x.importers.exists(_.hasComments))
      if (hasComments) {
        idx = 0
        while (idx < groups.length) {
          var entries = groups(idx).entries()
          while (entries.nonEmpty) {
            entries.head.selectors.importees.foreach(countImportee)
            entries = entries.tail
          }
          idx += 1
        }
      }
      val sb = new StringBuilder()
      @inline
      def appendIndent(): Unit =
        if (sb.nonEmpty || writesFirstIndent) sb.append(indent)
      def appendComment(comment: T): Unit = sb
        .appendCommentLine(comment, indent, firstCommentIndent)
      def appendComments(comments: List[T]): Unit = {
        var rest = comments
        while (rest.nonEmpty) {
          appendComment(rest.head)
          rest = rest.tail
        }
      }
      def processImporteeComments(tree: Importee): Unit = tree.parent match {
        case Some(p: Importer) =>
          val newSeen = seenImports.getOrElse(p, 0) + 1
          seenImports(p) = newSeen
          val isHead = newSeen == 1
          val isLast = newSeen == countsToWrite.getOrElse(p, 0)
          // for `a.b // c`, we write `// c` with the selector `b`
          if (isLast && p.endOffset != tree.endOffset) {
            val comments = getCommentsAfter(p)
            if (comments.nonEmpty)
              if (newSeen == p.importees.length) tailComments += comments
              else partialComments += comments
          }
          p.parent match {
            case Some(pp: ImportExportStat) if isHead =>
              if (pp.importers.findOrNull(countsToWrite.contains) eq p) {
                var comments = getCommentsBefore(pp)
                while (comments.nonEmpty) {
                  val x = comments.head
                  comments = comments.tail
                  if (ranges.exists(_.contains(x))) appendComment(x)
                }
              }
            case _ =>
          }
          // `import a as b`: the selector has the same comments; write once
          if (isHead && p.begOffset != tree.begOffset)
            appendComments(getCommentsBefore(p))
        case _ =>
      }

      idx = 0
      while (idx < groups.length) {
        val entries = groups(idx).entries()
        groups(idx).clear() // `processImports` can run again
        if (entries.nonEmpty) {
          if (sb.nonEmpty) sb.appendNL
          // sort and add empty line in all groups
          var sorted = getGroupSort(groups(idx)) match {
            case SortCatchallGroup.none => entries
            case SortCatchallGroup.full => settings.sort.sortGrouping(entries)
            case SortCatchallGroup.tail => settings.sort
                .sortGroupingTail(entries)
          }
          while (sorted.nonEmpty) {
            val entry = sorted.head
            sorted = sorted.tail
            import entry.*, selectors.*
            if (hasComments) importees.foreach(processImporteeComments)
            appendComments(commentsBefore)
            // prefer the comment of an importer that we write whole
            if (hasComments) tailComments ++= partialComments
            partialComments.clear()
            val trailingComments =
              if (commentsAfter.nonEmpty || tailComments.isEmpty) commentsAfter
              else tailComments.remove(0)
            if (hasComments) tailComments.foreach(appendComments)
            tailComments.clear()
            appendIndent()
            sb.append(kw).append(' ').append(refText).append(padding)
              .append(pretty).appendCommentsAfter(trailingComments).appendNL
          }
        }
        idx += 1
      }
      sb.result()
    }

    override protected def processImports(stats: ImportStatsGroups): Unit =
      if (!folding && settings.numGroups == 0) processEachLine(stats)
      else if (settings.contiguousGroups eq ContiguousGroups.only)
        processEachGroup(stats)
      else processAllGroups(stats)

    /** Returns the range of consecutive imports, with comments that move. */
    private def getTokenRange(
        head: ImportExportStat,
        last: ImportExportStat,
    ): TokenRange = {
      var first: T = null
      var comments = getCommentsBefore(head)
      while (comments.nonEmpty) {
        val x = comments.head
        comments = comments.tail
        if (staysInPlace(x)) first = null else if (first eq null) first = x
      }
      new TokenRange(
        if (first eq null) TreeOps.headTokenOrNull(head)
        else getIndentationOrToken(first),
        getCommentsAfter(last).lastOrNull ?? TreeOps.lastTokenOrNull(last),
      )
    }

    private def getIndentationOrToken(tok: T): T = {
      val idx = ctx.getIndex(tok) - 1
      ctx.tokens(idx) match {
        case t: T.HSpace if ctx.tokenTraverser.onlyWhitespaceBefore(idx) => t
        case _ => tok
      }
    }

    /** Whether a comment above the first of consecutive imports stays in place,
      * with all comments above it.
      */
    private def staysInPlace(comment: T): Boolean = {
      val tt = ctx.tokenTraverser
      val idx = ctx.getIndex(comment)
      def isAboveBlankLine = tt.getNonHSpaceAfter(idx).isInstanceOf[T.MultiEOL]
      // after an open brace, the comment belongs to the code below
      def followsCode = !ctx.tokens.rfindNotOrNull(TokenOps.isHTrivia, idx - 1)
        .isAny[T.AtEOL, T.LeftBrace]
      // a license or a `//> using` directive belongs to the file
      def isInHeader = ctx.tokens
        .rfindNotOrNull(x => x.is[T.Trivia] && !x.is[T.MultiEOL], idx - 1)
        .isAny[T.BOF, T.Shebang]
      // `format: on` belongs to the region that it ends
      ctx.style.isFormatOn(comment) && tt.isExcluded(ctx.tokens(idx - 1)) ||
      isAboveBlankLine || followsCode || isInHeader
    }

    private def processEachLine(stats: ImportStatsGroups): Unit = {
      var rest = stats
      while (rest.nonEmpty) {
        val imports = rest.head
        rest = rest.tail
        val seen = mutable.HashSet.empty[StatementKey]
        var idx = 0
        while (idx < imports.length) {
          val stat = imports(idx)
          val tokenRange = getTokenRange(stat, stat)
          val importString = processImports(IndexedSeq(stat), seen, tokenRange)
          processTokenRanges(importString, tokenRange)
          idx += 1
        }
      }
    }

    private def processEachGroup(stats: ImportStatsGroups): Unit = {
      var rest = stats
      while (rest.nonEmpty) {
        val group = rest.head
        rest = rest.tail
        val tokenRange = getTokenRange(group.head, group.last)
        val importString =
          processImports(group, mutable.HashSet.empty, tokenRange)
        processTokenRanges(importString, tokenRange)
      }
    }

    private def processAllGroups(stats: ImportStatsGroups): Unit = {
      val tokenRanges = stats.map(x => getTokenRange(x.head, x.last))
      val allStats = stats.iterator.flatten.toIndexedSeq
      val importString =
        processImports(allStats, mutable.HashSet.empty, tokenRanges*)
      processTokenRanges(importString, tokenRanges*)
    }

  }

  /** convert
    * {{{
    *   import a.{c, b}, d.{f, e}
    * }}}
    * to
    * {{{
    *   import a.b
    *   import a.c
    *
    *   import d.e
    *   import d.f
    * }}}
    */
  private class ExpandFull(implicit ctx: RewriteCtx) extends Fold {
    override protected def keepsNamesImportedByWildcard(
        clause: Clause,
    ): Boolean =
      // `unfold` separates names from the wildcard, so keep only separate ones
      mayKeepNamesImportedByWildcard && !clause.hasWildcard

    override protected final def getSelectorsToWrite(
        clauses: Clauses,
        group: Grouping,
    ): List[SelectorsText] = {
      removeRepeatedWildcards(clauses)
      val parts = new mutable.ArrayBuffer[Clause](clauses.length)
      var idx = 0
      while (idx < clauses.length) {
        splitByMember(clauses(idx), parts)
        idx += 1
      }
      val buf = new mutable.ListBuffer[SelectorsText]
      idx = 0
      while (idx < parts.length) {
        expand(parts(idx), buf)
        idx += 1
      }
      val res = buf.result()
      if (res.lengthCompare(1) <= 0) res
      else settings.sort match {
        case x: Sort.SortBase if settings.numGroups == 0 =>
          // only `groups` may reorder importers
          res.sorted(new SourceImporterOrdering(x.groupingOrdering))
        case _ => res.sortBy(_.importees.earliest)(SourceOrdering)
      }
    }

    /** Appends to `dst` each importee as an importer of its own, except those
      * that must stay together.
      */
    private def expand(
        clause: Clause,
        dst: mutable.ListBuffer[SelectorsText],
    ): Unit = {
      val wildcards = clause.count(isAWildcard)
      val keepTogether = wildcards > 1 && ctx.dialect.allowGivenImports ||
        wildcards != 0 && clause.hasRename
      val givenUnit = clause.isGivenUnit
      def expandAll(importees: Clause): Unit = {
        var rest = importees
        while (rest.nonEmpty) {
          dst += getSelector(rest.head)
          rest = rest.tail
        }
      }
      if (!keepTogether && !givenUnit) expandAll(clause)
      else {
        val (core, others) = clause.partition(x =>
          keepTogether && (isAWildcard(x) || isARename(x)) ||
            givenUnit && inGivenUnit(x),
        )
        dst += getSelectors(core)
        expandAll(others)
      }
    }
  }

  /** convert
    * {{{
    *   import a.{c, b}, d.{f, e}
    * }}}
    * to
    * {{{
    *   import a.{b, c}
    *
    *   import d.{e, f}
    * }}}
    */
  private class ExpandPart(implicit ctx: RewriteCtx) extends ExpandBase {
    override protected def writesEachImporter: Boolean = true

    override protected final def addClausesToGroup(
        group: Grouping,
        kw: String,
        ref: String,
        importers: List[Importer],
        seen: StatementKeys,
    ): Unit = {
      val add = (clause: Clause) =>
        if (clause.nonEmpty) group.add(kw, ref, getSelectors(clause), seen)
      if (!removing) importers.foreach(x => add(x.importees))
      else {
        val kept = removeRedundant(importers)
        removeRepeatedWildcards(kept)
        removeRepeatedImporters(kept)
        kept.foreach(add)
      }
    }
  }

  /** convert
    * {{{
    *   import a.c, d.f
    *   import a.b, d.e
    * }}}
    * to
    * {{{
    *   import a.{b, c}
    *   import d.{e, f}
    * }}}
    */
  private class Fold(implicit ctx: RewriteCtx) extends ExpandBase {

    override protected def writesEachImporter: Boolean = false

    override protected final def addClausesToGroup(
        group: Grouping,
        kw: String,
        ref: String,
        importers: List[Importer],
        seen: StatementKeys,
    ): Unit = {
      var rest = getSelectorsToWrite(removeRedundant(importers), group)
      while (rest.nonEmpty) {
        group.add(kw, ref, rest.head, seen)
        rest = rest.tail
      }
    }

    /** Returns the selectors to write for the importees left after removal, in
      * the order to add them to the group. It may change `clauses`.
      */
    protected def getSelectorsToWrite(
        clauses: Clauses,
        group: Grouping,
    ): List[SelectorsText] = {
      val sorting = settings.sort match {
        case x: Sort.SortBase
            if getGroupSort(group) ne SortCatchallGroup.none =>
          x.groupingOrdering
        case _ => null
      }
      val res = pack(clauses, sorting)
      if ((sorting eq null) || res.lengthCompare(1) <= 0) res
      else res.sortBy(_.importees.earliest)(SourceOrdering)
    }

    /** Appends to `dst` the importer, or its parts if it holds two importees of
      * one member and no wildcard. No part holds two importees of one member,
      * and a given unit stays whole in the first part.
      */
    protected final def splitByMember(
        clause: Clause,
        dst: mutable.ArrayBuffer[Clause],
    ): Unit = {
      // without duplicates, only a rename or an unimport can repeat a member
      val repeats = clause.lengthCompare(1) > 0 && clause.hasRename &&
        !clause.hasWildcard && {
          val members = mutable.HashSet.empty[String]
          clause.exists { x =>
            val member = getMember(x)
            (member ne null) && !members.add(member)
          }
        }
      if (!repeats) dst += clause
      else {
        val parts = new mutable.ArrayBuffer[mutable.ListBuffer[Importee]]
        val givenUnit = clause.isGivenUnit
        if (givenUnit) parts += mutable.ListBuffer(clause.filter(inGivenUnit)*)
        clause.foreach { x =>
          val member = getMember(x)
          if (!givenUnit || !inGivenUnit(x)) {
            val part = parts.findOrNull(p =>
              (member eq null) || !p.exists(getMember(_) == member),
            )
            if (part eq null) parts += mutable.ListBuffer(x) else part += x
          }
        }
        parts.foreach(dst += _.toList)
      }
    }

    /** Returns the selectors of the output importers. An output importer holds
      * input importers that do not conflict.
      * @param sorting
      *   the order of the importers' text, or null for source order
      */
    private def pack(
        clauses: Clauses,
        sorting: Ordering[String],
    ): List[SelectorsText] = {
      val items = new mutable.ArrayBuffer[Clause](clauses.length)
      var idx = 0
      while (idx < clauses.length) {
        val clause = clauses(idx)
        if (clause.nonEmpty) splitByMember(clause, items)
        idx += 1
      }
      if (items.length == 1) return getSelectors(items.head) :: Nil

      val packed = new mutable.ArrayBuffer[mutable.ArrayBuffer[Importee]]
      // selectors of an output importer made of one item, else null
      val selectorsOf = new mutable.ArrayBuffer[SelectorsText]
      def place(item: Clause, selectors: SelectorsText): Unit = {
        val i = packed.indexWhere(!_.exists(x => item.exists(isConflict(x, _))))
        if (i < 0) {
          packed += mutable.ArrayBuffer(item*); selectorsOf += selectors
        } else { packed(i) ++= item; selectorsOf(i) = null }
      }
      if (null ne sorting) items.map(getSelectors).sortBy(_.raw)(sorting)
        .foreach(x => place(x.importees, x))
      // no selectors yet
      else items.sortBy(_.earliest)(SourceOrdering).foreach(place(_, null))
      // duplicates keep the earliest
      List.tabulate(packed.length) { i =>
        val selectors = selectorsOf(i)
        if (selectors ne null) selectors
        else {
          val duplicates = mutable.LinkedHashMap.empty[ImporteeKey, Importee]
          packed(i).foreach { t =>
            val key = new ImporteeKey(t)
            val y = duplicates.getOrElse(key, null)
            if ((y eq null) || t.begOffset < y.begOffset) duplicates
              .update(key, t)
          }
          getSelectors(duplicates.values.toList)
        }
      }
    }

  }

  /** convert
    * {{{
    *   import a.{c, b}, d.{f, e}
    * }}}
    * to
    * {{{
    *   import a.{b, c}, d.{e, f}
    * }}}
    */
  private class ExpandNone(implicit ctx: RewriteCtx) extends Base {
    override protected def processImports(stats: ImportStatsGroups): Unit = {
      var rest = stats
      while (rest.nonEmpty) {
        processConsecutive(rest.head)
        rest = rest.tail
      }
    }

    /** If `removing`, drops the importees that others among them make
      * redundant.
      */
    private def filterImportees(importees: Clause): Clause =
      if (!removing || importees.lengthCompare(1) <= 0) importees
      else {
        val wildcard = importees.findOrNull(isWildcard)
        val givenAll = importees.findOrNull(isGivenAll)
        val seen = mutable.HashSet.empty[ImporteeKey]
        // keep the last duplicate; keeping the first could change the output
        importees.reverse.filter {
          case t: Importee.Wildcard => t eq wildcard
          case t: Importee.GivenAll => t eq givenAll
          case t: Importee.Name =>
            (mayKeepNamesImportedByWildcard || (wildcard eq null) ||
              importees.hides(t.name)) && seen.add(new ImporteeKey(t))
          case t: Importee.Given => (givenAll eq null) &&
            seen.add(new ImporteeKey(t))
          case _ => true
        }.reverse
      }

    private def processConsecutive(stats: ImportStats): Unit = {
      val seen =
        if (stats.length > 1) mutable.HashSet.empty[StatementKey] else null
      val sb = new StringBuilder()
      val newTexts = new mutable.ArrayBuffer[String]
      val commentsAbove = new mutable.ArrayBuffer[T]

      var idx = 0
      while (idx < stats.length) {
        val t = stats(idx)
        idx += 1
        val head = TreeOps.headTokenOrNull(t)
        val key = List.newBuilder[(String, ClauseKey)]
        newTexts.clear()
        commentsAbove.clear()
        var changed = false
        var importers = t.importers
        while (importers.nonEmpty) {
          val importer = importers.head
          importers = importers.tail
          val selectors = getSelectors(filterImportees(importer.importees))
          import selectors.{commentsAfter, commentsBefore}
          // leave the comments outside the importer in place
          if (
            commentsBefore.nonEmpty &&
            commentsBefore.head.start >= importer.begOffset
          ) commentsAbove ++= commentsBefore
          if (seen ne null) key +=
            getRefAndDotToCompare(importer) -> new ClauseKey(selectors.importees)
          sb.clear()
          sb.append(getRefAndDotAsInSource(importer)).append(selectors.padding)
            .append(selectors.pretty)
          if (
            commentsAfter.nonEmpty &&
            commentsAfter.head.end < importer.endOffset
          )
            if (endsLine(TreeOps.lastTokenOrNull(importer))) sb
              .appendCommentsAfter(commentsAfter)
            else commentsAbove ++= commentsAfter
          val newText = sb.result()
          changed ||= newText != importer.text
          newTexts += newText
        }
        if ((seen ne null) && !seen.add((head.text, key.result()))) removeStat(t)
        else if (changed) {
          implicit val patchBuilder = Seq.newBuilder[TokenPatch]
          val iter = newTexts.iterator
          importers = t.importers
          while (importers.nonEmpty) {
            val importer = importers.head
            importers = importers.tail
            val tokens = importer.tokens
            val beg = ctx.getIndex(tokens.head)
            // replace the first token
            patchBuilder += TokenPatch.Replace(tokens.head, iter.next())
            // remove all tokens except first
            ctx.removeTokens(beg + 1, beg + tokens.length)
          }
          if (commentsAbove.nonEmpty) {
            val indent = getIndent(head)
            sb.clear()
            commentsAbove.foreach(sb.appendCommentLine(_, indent))
            sb.append(indent)
            patchBuilder += TokenPatch.AddLeft(head, sb.result(), keepTok = true)
          }
          ctx.addPatchSet(patchBuilder.result())
        }
      }
    }
  }

  /** Removes each statement that repeats an earlier one, among consecutive
    * imports. It must not read comments; see `readsComments`.
    */
  private class RemoveRepeated(implicit ctx: RewriteCtx) extends Base {
    override protected def processImports(stats: ImportStatsGroups): Unit = {
      var rest = stats
      while (rest.nonEmpty) {
        val imports = rest.head
        rest = rest.tail
        if (imports.length > 1) {
          val seen = mutable.HashSet.empty[StatementKey]
          var idx = 0
          while (idx < imports.length) {
            val t = imports(idx)
            idx += 1
            val kw = TreeOps.headTokenOrNull(t).text
            val importers = t.importers
              .map(x => getRefAndDotToCompare(x) -> new ClauseKey(x.importees))
            if (!seen.add(kw -> importers)) removeStat(t)
          }
        }
      }
    }
  }

  private def getRefAndDotAsInSource(importer: Importer): String =
    appendDot(importer.ref.text)

  private def appendDot(ref: String): String =
    if (ref.isEmpty) "" else ref + "."

}

abstract class ShouldUseImports extends RewriteFactory {
  override final def create(implicit ctx: RewriteCtx): RewriteSession =
    throw new NotImplementedError("should use Imports")
}

object ExpandImportSelectors extends ShouldUseImports

/** Sort imports with symbols at the beginning, followed by lowercase and
  * finally uppercase
  */
object SortImports extends ShouldUseImports

/** Sort imports using the traditional ASCII sorting
  *
  * See:
  * http://support.ecisolutions.com/doc-ddms/help/reportsmenu/ascii_sort_order_chart.htm
  */
object AsciiSortImports extends ShouldUseImports
