package scala.meta.internal.parsers

import scala.meta.*
import scala.meta.TokenImplicits.*
import scala.meta.inputs.Input
import scala.meta.internal.NullableOps.*
import scala.meta.internal.trees.*
import scala.meta.tokenizers.*
import scala.meta.tokens.*
import scala.meta.tokens.Token.*

import scala.annotation.tailrec

/**
 * The token stream, with the indentation tokens and line ends that the scanner adds. Only this
 * class produces it, and no client changes it.
 */
private[meta] final class ScannerTokens(
    val input: Input,
    val tokens: Tokens,
    val treeType: Class[? <: Tree],
)(implicit val dialect: Dialect) {

  import ScannerTokens.*

  // NOTE: Scala's parser isn't ready to accept whitespace and comment tokens,
  // so we have to filter them out, because otherwise we'll get errors like `expected blah, got whitespace`
  // However, in certain tricky cases some whitespace tokens (namely, newlines) do have to be emitted.
  // This leads to extremely dirty and seriously crazy code.
  implicit class XtensionTokenClass(token: Token) {

    def isClassOrObject = token.isAny[KwClass, KwObject]

    def asString: String =
      s"[${token.getClass.getSimpleName}@${token.end}]${token.syntax.replace("\n", "")}"

  }

  // https://github.com/lampepfl/dotty/blob/4e7ab609/compiler/src/dotty/tools/dotc/parsing/Scanners.scala#L435
  def canBeLeadingInfixArg(argToken: Token, argTokenPos: Int): Boolean =
    isInfixArgIntro(argToken, argTokenPos) &&
      (argToken match {
        case x: Ident => x.value.isUnaryOp || !x.isIdentSymbolicInfixOperator
        case _ => true
      })

  val soft = new SoftKeywords(dialect)

  object TypeIntro extends Function[Token, Boolean] {

    def apply(token: Token): Boolean = token match {
      case _: Ident | _: KwSuper | _: KwThis | _: LeftParen | _: At | _: Underscore | _: Unquote =>
        true
      case _: Literal => dialect.allowLiteralTypes
      case _ => false
    }

    def unapply(token: Token) = apply(token)
  }

  @inline // Also true after a multiline comment
  private def isPrecededByNL(index: Int): Boolean = countIndent(index) >= 0

  @tailrec
  private def isFollowedByNL(index: Int): Boolean = tokens.getOrNull(index + 1) match {
    case _: AtEOLorF => true
    case t: CommentValue if t.pos.hasNewlines => true
    case _: HTrivia => isFollowedByNL(index + 1)
    case _ => false
  }

  @tailrec
  final def isPrecededByDetachedComment(idx: Int, end: Int): Boolean = idx >= end &&
    (tokens(idx) match {
      case _: CommentLike => prevNonHTrivia(idx).is[AtEOLorF]
      case _: Whitespace => isPrecededByDetachedComment(idx - 1, end)
      case _ => false
    })

  @inline
  private def isEndMarkerIdentifier(token: Token) = soft.KwEnd(token)

  private def isEndMarkerSpecifier(token: Token) = token match {
    case _: EndMarkerSpecifier | _: Unquote => true
    case _ => false
  }

  def isEndMarkerIntro(token: Token, fNextIndex: => Int) = isEndMarkerIdentifier(token) && {
    val nextIndex = fNextIndex
    isEndMarkerSpecifier(tokens(nextIndex)) && isFollowedByNL(nextIndex)
  }

  def isEndMarkerIntro(index: Int): Boolean = isEndMarkerIntro(tokens(index), nextNonHTriviaAt(index))

  def isExprIntro(token: Token, fIndex: => Int): Boolean = isExprIntroImpl(token) {
    val index = fIndex
    (getSoftModifier(index) eq null) && !isEndMarkerIntro(index)
  }

  def isIdentOrExprIntro(token: Token): Boolean = isExprIntroImpl(token)(true)

  def isInfixArgIntro(token: Token, fIndex: => Int): Boolean = token match {
    case _: KwDo => false
    case _ => isExprIntro(token, fIndex)
  }

  def isIdentOrInfixArgIntro(token: Token): Boolean = token match {
    case _: KwDo => false
    case _ => isIdentOrExprIntro(token)
  }

  private def isExprIntroImpl(token: Token)(isIdentOK: => Boolean): Boolean = token match {
    case t: Ident => isIdentOK ||
      dialect.allowSpliceAndQuote && t.value.nonEmpty && t.value.charAt(0) == '$'
    case _: ExprBegToken | _: Unquote => true
    case _: LeftBracket => dialect.allowPolymorphicFunctions
    case _ => false
  }

  def getSoftModifier(
      index: Int,
      afterMod: Boolean = false,
      isLocal: Boolean = true, // soft mods are more frequently local
  ): soft.KwModBase = {
    @inline
    def nextIsDclIntroOrModifierOr(f: Token => Boolean): Boolean = {
      val next = nextNonTriviaAt(index)
      isDclIntro(next) || isModifier(next, isLocal) || f(tokens(next))
    }
    @inline
    def nextIsClassOrObjectOrOpaqueType: Boolean = {
      val next = nextNonTriviaAt(index)
      tokens(next) match {
        case _: KwClass | _: KwType | _: KwTrait | _: KwEnum => true
        case _: KwCase => nextNonTrivia(next).is[KwClass]
        case _ => isModifier(next, isLocal)
      }
    }

    tokens(index) match {
      case t: Ident if isAlphaId(t) =>
        val mod = soft.asKwMod(t.value)
        val ok = mod match {
          case soft.KwTransparent => nextIsDclIntroOrModifierOr(_.isAny[KwTrait, KwClass])
          case soft.KwOpaque => nextIsDclIntroOrModifierOr(_ => false)
          case soft.KwInto => nextIsClassOrObjectOrOpaqueType
          case soft.KwInline =>
            nextIsDclIntroOrModifierOr(x => x.is[KwTrait] || matchesAfterInlineMatchMod(x))
          case soft.KwOpen | soft.KwInfix | soft.KwErased | soft.KwTracked =>
            isDefIntro(nextNonTriviaAt(index), isLocal)
          case null if soft.KwEnd.unapply(t.value) && isEndMarkerIntro(index) => false
          case _ => isModifierRun(index, afterMod, isLocal)
        }
        if (!ok) null else if (null ne mod) mod else new soft.KwModUnknown(t.value)
      case _ => null
    }
  }

  /**
   * Whether the alphaids after `index` end at a token that only starts a definition.
   * @param afterMod
   *   true if there's a modifier or an annotation before
   * @param isLocal
   *   within a block or an expression
   */
  @tailrec
  private def isModifierRun(index: Int, afterMod: Boolean, isLocal: Boolean): Boolean = {
    val next = if (afterMod) nextNonTriviaAt(index) else nextAt(index, isHTriviaNoNL)
    tokens(next) match {
      case _: ModifierKeyword | _: DeclBegKeyword | _: TmplBegKeyword => true
      case _: KwCase => isCaseDefnIntro(next, isLocal)
      case t => mightBeNonKeywordModifier(t) && isModifierRun(next, afterMod, isLocal)
    }
  }

  def mightBeNonKeywordModifier(token: Token): Boolean = token match {
    case t: Ident => isAlphaId(t)
    case _: Unquote | _: Ellipsis => true
    case _ => false
  }

  private def isCaseDefnIntro(index: Int, isLocal: Boolean): Boolean = nextNonTrivia(index) match {
    case _: KwClass | _: KwObject => true
    case _: Ident | _: Unquote => !isLocal && dialect.allowEnums
    case _ => false
  }

  def getSoftParamModifier(index: Int): soft.KwModBase = tokens(index) match {
    case t: Ident if isAlphaId(t) =>
      val kwMod = soft.asKwMod(t.value)
      kwMod match {
        case soft.KwInline | soft.KwErased | soft.KwTracked => kwMod
        case null if isParamModifierRun(index, nameColonOK = true) => new soft.KwModUnknown(t.value)
        case _ => null
      }
    case _ => null
  }

  /**
   * Whether the alphaids after `index` are modifiers of the parameter that follows them.
   * @param nameColonOK
   *   whether the parameter's name, rather than a keyword, may follow the modifiers
   */
  final def isParamModifierRun(index: Int, nameColonOK: Boolean): Boolean =
    isParamModifierRunAt(nextNonTriviaAt(index), nameColonOK)

  @tailrec
  private def isParamModifierRunAt(idx: Int, nameColonOK: Boolean): Boolean = tokens(idx) match {
    case _: ModifierKeyword | _: KwVal | _: KwVar => true
    case t =>
      val maybeMod = mightBeNonKeywordModifier(t)
      (maybeMod || nameColonOK && t.is[Ident]) && {
        val next = nextNonTriviaAt(idx)
        nameColonOK && tokens(next).is[Colon] || maybeMod && isParamModifierRunAt(next, nameColonOK)
      }
  }

  /**
   * Whether the identifier is an `alphaid`: alphanumeric and not backquoted, as every modifier is.
   */
  def isAlphaId(t: Ident): Boolean = {
    val value = t.value
    !value.isEmpty && t.input.chars(t.start) != '`' && value.isAlphanumIdentifierNonEmpty
  }

  def matchesAfterInlineMatchMod(token: Token): Boolean = token match {
    case _: LeftParen | _: LeftBrace | _: KwNew | _: Ident | _: Unquote | _: Literal |
        _: Interpolation.Id | _: Xml.Start | _: KwSuper | _: KwThis | _: MacroQuote => true
    case _ => false
  }

  @tailrec
  final def isDefIntro(index: Int, isLocal: Boolean = false): Boolean = tokens(index) match {
    case _: Unquote | _: Ellipsis => isDefIntro(nextNonTriviaAt(index), isLocal)
    case _ => isDclIntro(index) || isTemplateIntro(index, isLocal)
  }

  /**
   * Whether a definition starts the statement at `index`. An unquote there is a modifier only if a
   * definition follows it on the same line, as for a name that is not a soft modifier.
   */
  @tailrec
  final def isStatDefIntro(index: Int, isLocal: Boolean = false): Boolean = tokens(index) match {
    case _: Ellipsis => isStatDefIntro(nextNonTriviaAt(index), isLocal)
    case _: Unquote => isModifier(index, isLocal)
    case _ => isDefIntro(index, isLocal)
  }

  @tailrec
  final def isTemplateIntro(index: Int, isLocal: Boolean = false): Boolean = tokens(index) match {
    case _: At | _: TmplBegKeyword => true
    case _: Unquote | _: Ellipsis => isTemplateIntro(nextNonTriviaAt(index), isLocal)
    case _: KwCase => isCaseDefnIntro(index, isLocal)
    case _ => isModifier(index, isLocal)
  }

  @tailrec
  final def isDclIntro(index: Int): Boolean = tokens(index) match {
    case _: DeclBegKeyword => true
    case _: Unquote => isDclIntro(nextNonTriviaAt(index))
    case _ => isKwExtension(index)
  }

  // Logic taken from the Scala 3 parser
  def isKwExtension(index: Int): Boolean = soft.KwExtension(tokens(index)) && nextNonTrivia(index)
    .isAny[LeftParen, LeftBracket]

  def isModifier(index: Int, isLocal: Boolean = false): Boolean = tokens(index) match {
    case _: ModifierKeyword => true
    case _: Unquote | _: Ellipsis => isModifierRun(index, afterMod = false, isLocal)
    case _ => getSoftModifier(index, isLocal = isLocal) ne null
  }

  def isNonlocalModifier(token: Token): Boolean = token match {
    case _: KwPrivate | _: KwProtected | _: KwOverride | soft.KwOpen() => true
    case _ => false
  }

  object StatSeqEnd extends Function[Token, Boolean] {

    def apply(token: Token): Boolean = token match {
      case _: RightBrace | _: EOF | _: Indentation.Outdent => true
      case _ => false
    }

    def unapply(token: Token) = apply(token)
  }

  def statDelimOrSeqEnd(token: Token): Boolean = token.is[StatDelim] || StatSeqEnd(token)

  def mightStartStat(token: Token, closeDelimOK: Boolean = false): Boolean = token match {
    case _: ContKeyword | _: Comma | _: Dot | _: StatDelim | _: EOF => false
    case _: CloseDelim => closeDelimOK
    case _ => true
  }

  def canEndStat(token: Token): Boolean = token.isAny[StatEndToken, Ellipsis, Unquote]

  object Wildcard {
    def unapply(token: Token): Boolean = token.is[Underscore] || isStar(token)

    def isStar(token: Token): Boolean = dialect.allowStarWildcardImport && token.text == "*"
  }

  /**
   * When token on `tokenPosition` is not a whitespace and is a first non-whitespace character in a
   * current line (or `skipNonTrivia` is set) then a result is a number of whitespace characters
   * counted. Otherwise {{{(-1, -1)}}} is returned.
   *
   * Returns the indentation level and the `LF` token index packed into a single `Long` (high 32
   * bits = indentation, low 32 bits = index), to avoid a per-token `Tuple2` allocation on this hot
   * path. Use [[Tokens.countOf]] / [[Tokens.indexOf]] to unpack.
   */
  def countIndentAndNewlineIndex(tokenPosition: Int, skipNonTrivia: Boolean = false): Long = {
    @tailrec
    def countIndentInternal(pos: Int, acc: Int = 0): Long =
      if (pos < 0) Tokens.pack(acc, pos)
      else {
        val token = tokens(pos)
        token match {
          case _: AtEOL | _: BOF => Tokens.pack(acc, pos)
          case c: CommentValue =>
            val indent = multilineCommentIndent(c)
            if (indent >= 0) Tokens.pack(indent, pos) else countIndentInternal(pos - 1)
          case t: HSpace => countIndentInternal(pos - 1, acc + t.len)
          case t =>
            if (skipNonTrivia || t.isInstanceOf[CommentLike]) countIndentInternal(pos - 1)
            else Tokens.pack(-1, -1)
        }
      }

    if (tokenPosition < 0 || isWhitespace(tokens(tokenPosition))) Tokens.pack(-1, -1)
    else countIndentInternal(tokenPosition - 1)
  }

  def countIndent(tokenPosition: Int, skipNonTrivia: Boolean = false): Int = Tokens
    .countOf(countIndentAndNewlineIndex(tokenPosition, skipNonTrivia = skipNonTrivia))

  /** The opposite of `countIndentAndNewlineIndex`, starts search at EOL. */
  def countIndentAndNonTriviaIndex(eolPosition: Int): Long = {
    // after a comment, the line's indent is fixed: spaces after it do not count
    @tailrec
    def iter(pos: Int, acc: Int = 0, fixed: Boolean = false): Long =
      if (pos >= tokens.length) Tokens.pack(acc, pos)
      else {
        val token = tokens(pos)
        token match {
          case _: AtEOL => iter(pos + 1)
          case c: CommentValue =>
            val indent = multilineCommentIndent(c)
            iter(pos + 1, if (indent < 0) acc else indent, fixed = true)
          case _: CommentLike => iter(pos + 1, acc, fixed = true)
          case t: HSpace => iter(pos + 1, if (fixed) acc else acc + t.len, fixed)
          case _ => Tokens.pack(acc, pos)
        }
      }

    if (eolPosition < 0 || !tokens(eolPosition).is[AtEOL]) Tokens.pack(-1, -1)
    else iter(eolPosition + 1)
  }

  // the newlines at which an indentation region opened, and those at which one closed
  private val indentAt = new scala.collection.mutable.BitSet
  private val outdentAt = new scala.collection.mutable.BitSet
  def isIndentAt(idx: Int): Boolean = indentAt.contains(idx)
  def isOutdentAt(idx: Int): Boolean = outdentAt.contains(idx)

  // the last token, EOF, stops the search
  def nextAt(idx: Int, f: Token => Boolean): Int = {
    val last = tokens.length - 1
    if (idx < last) tokens.skipIf(f, idx + 1, last) else last
  }

  def nextNonHTrivia(idx: Int): Token = tokens.getOrNull(nextNonHTriviaAt(idx))
  def nextNonTrivia(idx: Int): Token = tokens.getOrNull(nextNonTriviaAt(idx))
  def nextNonWhitespace(idx: Int): Token = tokens.getOrNull(nextNonWhitespaceAt(idx))
  def nextNonHTriviaAt(idx: Int): Int = nextAt(idx, isHTrivia)
  def nextNonTriviaAt(idx: Int): Int = nextAt(idx, isTrivia)
  def nextNonWhitespaceAt(idx: Int): Int = nextAt(idx, isWhitespace)

  def prevAt(idx: Int, f: Token => Boolean): Int = tokens.rskipIf(f, idx - 1)
  def prevNonHTrivia(idx: Int): Token = tokens.getOrNull(prevNonHTriviaAt(idx))
  def prevNonTrivia(idx: Int): Token = tokens.getOrNull(prevNonTriviaAt(idx))
  def prevNonWhitespace(idx: Int): Token = tokens.getOrNull(prevNonWhitespaceAt(idx))
  def prevNonHTriviaAt(idx: Int): Int = prevAt(idx, isHTrivia)
  def prevNonTriviaAt(idx: Int): Int = prevAt(idx, isTrivia)
  def prevNonWhitespaceAt(idx: Int): Int = prevAt(idx, isWhitespace)

  // the last token of a statement before a newline
  private val statEolAfter = new scala.collection.mutable.BitSet(tokens.length)
  def isStatEolAfter(idx: Int): Boolean = statEolAfter.contains(idx)
  def unmarkStatEolAfter(idx: Int): Unit = statEolAfter -= idx

  private val topLevelIndent = new RegionTopLevelIndent(0)

  private def addLine(regions: List[SepRegion], indent: Int, next: Token): Unit = {
    val rl = lineHolder(regions, next)
    if (rl ne null) rl.add(indent)
  }

  private def matchesLine(regions: List[SepRegion], indent: Int, next: Token): Boolean = {
    val rl = lineHolder(regions, next)
    (null ne rl) && rl.matches(indent)
  }

  /**
   * Returns the line's indentation region of the reference in `regions`: `topLevelIndent` at the
   * top level, or null if the line has none
   * @param next
   *   the first token of the line
   */
  @tailrec
  private def lineHolder(regions: List[SepRegion], next: Token): RegionLines = regions match {
    case Nil => topLevelIndent
    // spec: after `match` or `catch`, a region opens also for cases at the width of the `match`
    case (_: RegionCaseBody) :: (ri: RegionIndent) :: _ => ri
    // spec: otherwise, a region opens only deeper than the region around it
    case (ri: RegionLines) :: rs =>
      val outer = rs.findOr(_.width >= 0, topLevelIndent)
      if (ri.indent > outer.width) ri else lineHolder(rs, next)
    // spec: an inline body does not open a region, since a region opens only at a line end
    case (_: RegionCatchSameLine | RegionThen | RegionTry) :: rs => lineHolder(rs, next)
    // spec: a header holds no line; its `then`, `do` or `yield` line after `)` or `}` is outside it
    case (r: RegionControl) :: rs =>
      if (r.isTerminatingTokenRequired() || !r.isTerminatingToken(next)) null
      else lineHolder(rs, next)
    // spec: no region holds a line in delimiters, a lambda, a pattern or a guard
    case (_: SepRegionIndented | _: RegionDelimNonIndented | _: RegionCaseExpr) :: _ => null
    case _ :: rs => lineHolder(rs, next)
  }

  def mkIndentToken(pointPos: Int): Token = {
    val token = tokens(pointPos)
    indentAt += pointPos
    new Indentation.Indent(token.input, token.dialect, token.start, token.start)
  }

  def findOutdentPos(prevPos: Int, currPos: Int, outdent: Int, okBlank: Boolean): Int = {
    @tailrec
    def iter(i: Int, pos: Int, indent: Int, numEOL: Int = 0): Int =
      if (i >= currPos) if (pos < currPos) pos else currPos - 1
      else tokens(i) match {
        case t: AtEOL => iter(i + 1, i, 0, numEOL + t.newlines)
        case t: HSpace if indent >= 0 => iter(i + 1, pos, indent + t.len, numEOL)
        case _: Whitespace => iter(i + 1, pos, indent, numEOL)
        case _: HTrivia
            if indent < 0 || outdent < indent || outdent == indent && (okBlank || numEOL < 2) =>
          iter(i + 1, i + 1, -1)
        case _ => pos
      }

    val iterPos = 1 + prevPos
    if (iterPos >= currPos) prevPos
    else if (tokens(prevPos).is[AtEOL]) iter(iterPos, prevPos, 0)
    // put the outdent on the space after the previous token, where trees before it end
    else if (tokens(iterPos).is[HSpace]) iter(iterPos + 1, iterPos, -1)
    else iter(iterPos, prevPos, -1)
  }

  @tailrec
  def isAheadNewLine(currentPosition: Int): Boolean = {
    val nextPos = currentPosition + 1
    nextPos < tokens.length && {
      val nextToken = tokens(nextPos)
      nextToken.is[AtEOL] || isTrivia(nextToken) && isAheadNewLine(nextPos)
    }
  }

  def nextToken(ref: TokenRef): TokenRef = ref.next match {
    case null =>
      val pos = ref.nextPos
      if (ref.token.is[BOF]) topLevelIndent.setIndent(countIndent(nextNonTriviaAt(ref.pos)))
      val next =
        if (pos < tokens.length) nextToken(ref.token, ref.pos, ref.pointPos, pos, ref.regions)
        else {
          val next = TokenRef(Nil, null, pos, pos, pos)
          next.next = next
          next
        }
      ref.next = next
      next
    case nref => nref
  }

  @tailrec
  private def nextToken(
      prevToken: Token,
      prevPos: Int,
      prevPointPos: Int,
      currPos: Int,
      sepRegionsOrig: List[SepRegion],
  ): TokenRef = {
    val prev = if (prevPos >= 0) tokens(prevPos) else null
    val curr = tokens(currPos)
    val currNonTrivial = !isTrivia(curr)
    val nextPos = tokens.indexWhere(!isTrivia(_), currPos + 1)
    val next = if (nextPos >= 0) tokens(nextPos) else null
    // Computed eagerly into an immutable `val` (packed into a Long) on purpose:
    // a `lazy val (nextIndent, indentPos)` tuple pattern is captured by the
    // nested newline/eof closures below, so its LazyRef/LazyInt holder(s) + the
    // Tuple2 would be allocated on *every* token advance (a hot path) even when
    // unused. An eager primitive `val` needs no holder and no boxing when
    // captured, trading those per-token allocations for a short backward scan.
    val packedIndent: Long = countIndentAndNewlineIndex(nextPos)
    def nextIndent: Int = Tokens.countOf(packedIndent)
    def indentPos: Int = Tokens.indexOf(packedIndent)

    // relax requirement that close delim is on separate line
    def isTrailingComma: Boolean = dialect.allowTrailingCommas && curr.is[Comma] &&
      next.is[CloseDelim] // && next.pos.startLine > curr.pos.endLine

    def mkIndent(pos: Int, pointPos: Int, rs: List[SepRegion], next: TokenRef = null): TokenRef =
      TokenRef(rs, mkIndentToken(pointPos), pos, nextPos, pointPos, next)

    def mkOutdentTo(region: SepRegionIndented, regions: List[SepRegion], beforeComment: Boolean) =
      // end the region before a comment line above the keyword
      if (beforeComment) mkOutdentAt(Int.MaxValue, regions, prevPointPos)
      // end the lambda before a comment on a later line
      else if (region.isInstanceOf[RegionColonLambda]) mkOutdentAt(Int.MaxValue, regions)
      // end a same-line catch handler before the comments above a deeper line
      else if (isCatchSameLine(region) && nextIndent > region.indent)
        mkOutdentAt(Int.MaxValue, regions)
      else mkOutdentAt(region.indent, regions)

    def mkOutdentAt(outdent: Int, regions: List[SepRegion], fromPos: Int = prevPos) = {
      val maxPointPos = if (nextPos < 0 || currNonTrivial) currPos else nextPos
      val pointPos = findOutdentPos(fromPos, maxPointPos, outdent, isIndented(regions, outdent))
      val isPointAhead = pointPos > currPos
      val nextPrevPos = if (isPointAhead) currPos else prevPos
      val nextCurrPos = if (isPointAhead) pointPos else currPos
      val tok = tokens(pointPos)
      val start = if (tok.is[Whitespace]) tok.start else tok.end
      outdentAt += pointPos
      val outdentToken = new Indentation.Outdent(tok.input, tok.dialect, start, start)
      TokenRef(regions, outdentToken, nextPrevPos, nextCurrPos, pointPos)
    }

    @tailrec
    def mkOutdentsOpt(
        xs: List[SepRegion],
        wasDone: Boolean = false,
        head: TokenRef = null,
        last: TokenRef = null,
        multiEOL: Boolean,
        beforeComment: Boolean,
    )(implicit f: List[SepRegion] => OutdentInfo): Either[List[SepRegion], (TokenRef, TokenRef)] =
      if (!wasDone) f(xs) match {
        case null => mkOutdentsOpt(xs, true, head, last, multiEOL, beforeComment)
        case OutdentInfo(outdent, rs, done) =>
          val isDone = done || (rs eq xs)
          if (outdent eq null) mkOutdentsOpt(rs, isDone, head, last, multiEOL, beforeComment)
          else {
            val tr = mkOutdentTo(outdent, rs, beforeComment)
            val newHead =
              if (head eq null) tr
              else {
                last.next = tr
                head
              }
            mkOutdentsOpt(rs, isDone, newHead, tr, multiEOL, beforeComment)
          }
      }
      else if (head eq null) Left(xs)
      else {
        if (currNonTrivial) last.next = currRef(xs)
        else if (multiEOL && mightStartStat(next) && canProduceLF(xs)) {
          setBraceWidth(xs, prev, nextIndent) // as at a single EOL
          last.next = eolRefAt(xs, last.pointPos, multiEOL = true)
        }
        Right((head, last))
      }

    def mkOutdentsT[A](
        xs: List[SepRegion],
        multiEOL: Boolean = false,
        beforeComment: Boolean = false,
    )(lt: List[SepRegion] => A)(rt: (TokenRef, TokenRef) => A)(implicit
        f: List[SepRegion] => OutdentInfo,
    ): A = mkOutdentsOpt(xs, multiEOL = multiEOL, beforeComment = beforeComment).fold(lt, rt.tupled)

    def mkOutdents(xs: List[SepRegion], multiEOL: Boolean = false, beforeComment: Boolean = false)(
        implicit f: List[SepRegion] => OutdentInfo,
    ): TokenRef = mkOutdentsT(xs, multiEOL, beforeComment)(currRef)((x, _) => x)

    def currRef(regions: List[SepRegion]): TokenRef = currAndNextRef(regions, null)
    def currAndNextRef(regions: List[SepRegion], next: TokenRef): TokenRef =
      TokenRef(regions, curr, currPos, next)

    def eolRefFor(rs: List[SepRegion], out: Token, eolPos: Int) =
      TokenRef(rs, out, eolPos, nextPos, eolPos, null)
    def eolRefAt(rs: List[SepRegion], eolPos: Int, multiEOL: Boolean): TokenRef = {
      val token = tokens(eolPos)
      statEolAfter += prevPos
      val out = token match {
        case _: MultiEOL => token
        case _ if multiEOL => LFLF(token.input, token.dialect, token.start, tokens(indentPos).end)
        case c: CommentValue => LF(token.input, token.dialect, getEOLOffsetIn(c))
        case _ => token
      }
      eolRefFor(rs, out, eolPos)
    }

    def getCaseIntro(sepRegions: List[SepRegion]) = {
      def markRegions() = RegionCaseMark :: sepRegions
      next match {
        /* Several facts:
         * - cases can be at the same level as catch/match; therefore, a non-case token
         *   starting a line at the same level as case can terminate the entire match
         * - however, the compiler seems to allow (although produces a warning) exactly
         *   one line of a case body which follows `catch case` (both on one line) to be
         *   at the same level
         *
         * To handle both cases, we need to insert an indent before the first case so that it
         * can be removed on the first line which matches this indent, without potentially
         * removing the indent around the match statement.
         *
         * If case is on a different line after catch/match, we will insert an indent when
         * handling newlines below; therefore, when there's no newline, we should explicitly
         * insert an indent here, relative to outer region. */
        case _: KwCase // case follows catch on same line
            if dialect.allowSignificantIndentation && curr.pos.endLine == next.pos.startLine =>
          val regions = markRegions()
          // Scala 3 sub-cases: a `match` in a case guard yields a single sub-case that
          // must collapse at the enclosing level (no same-level body-line leniency),
          // unlike the catch/match-body single-liner; use a deeper indent for it. The
          // guard region may sit under `RegionIf`s from a chain of boolean `if` guards.
          @tailrec
          def getExtraIndent(rs: List[SepRegion]): Int = rs match {
            case (_: RegionCaseGuard) :: _ => 1
            case (_: RegionIf | RegionThen | _: RegionLine) :: tail => getExtraIndent(tail)
            case _ => 0
          }
          val indent = findIndent(sepRegions) + getExtraIndent(sepRegions)
          val region =
            if (curr.is[KwCatch]) new RegionCatchSameLine(indent) else new RegionIndent(indent)
          currAndNextRef(regions, mkIndent(currPos, nextPos, region :: regions))
        case _: KwCase | _: LeftBrace => currRef(markRegions())
        case _ => currRef(sepRegions)
      }
    }

    def regionsAfterArrow(sepRegions: List[SepRegion]) = sepRegions match {
      case (_: RegionCaseExpr) :: rs =>
        // add case region for `match {` to calculate proper indentation
        val bodyIndent = rs match {
          case (ri: SepRegionIndented) :: _ => ri.indent
          case _ => nextIndent
        }
        new RegionCaseBody(bodyIndent, curr) :: rs
      case RegionColonMaybeFewerBraces :: rs => rs
      case _ => sepRegions
    }

    def getTemplateInherit(sepRegions: List[SepRegion]): TokenRef = currRef(sepRegions match {
      case (r: RegionTemplateMark) :: rs => r.inherit :: rs
      case _ => sepRegions
    })

    def isPrevEndMarker(): Boolean = prevPos > 0 && isEndMarkerIdentifier(prev) &&
      isPrecededByNL(prevPos)

    def getAtEof(sepRegions: List[SepRegion]) = mkOutdents(sepRegions) {
      case (r: SepRegionIndented) :: rs => OutdentInfo(r, rs)
      case _ :: rs => OutdentInfo(null, rs)
      case _ => null
    }

    /**
     * Returns the next step of the outdents for the regions nested in `end`. Once the step reaches
     * `end`, the regions that remain are `atEnd`.
     */
    def outdentsUntil(
        regions: List[SepRegion],
        end: List[SepRegion],
        atEnd: List[SepRegion],
    ): OutdentInfo = regions match {
      case _ if regions eq end => OutdentInfo(null, atEnd, done = true)
      case (r: SepRegionIndented) :: xs => OutdentInfo(r, xs)
      case _ :: xs => OutdentInfo(null, xs)
      case _ => null
    }

    def afterControlRef(
        regions: List[SepRegion],
        body: List[SepRegion] => List[SepRegion] = identity,
        beforeComment: Boolean = false,
    ) = {
      val droppedLine = dropRegionLine(regions)
      val droppedCtrl = dropControl(curr, droppedLine)
      if (droppedCtrl.isEmpty) currRef(body(regions))
      else {
        val atEnd = body(droppedCtrl.tail)
        if (droppedCtrl eq droppedLine) currRef(atEnd) // no outdents, only line regions
        else mkOutdents(regions, beforeComment = beforeComment)(outdentsUntil(_, droppedCtrl, atEnd))
      }
    }

    /**
     * Returns the ref of `catch` or `finally`, after any outdents that end the body of its `try`.
     */
    def afterTryRef(regions: List[SepRegion]) = {
      // keep the region of `try` after `catch`, for `finally`
      def ref(rs: List[SepRegion]) = if (curr.is[KwCatch]) getCaseIntro(rs) else currRef(rs.drop(1))
      val droppedLine = dropRegionLine(regions)
      val droppedCtrl = dropControl(curr, droppedLine)
      // a delimiter or a `for` encloses the keyword before any `try`: end no region with an outdent
      if (droppedCtrl.isEmpty) ref(dropWhile(droppedLine)(_ ne RegionTry))
      else if (droppedCtrl eq droppedLine) ref(droppedCtrl)
      else mkOutdentsT(regions, beforeComment = true)(ref) { (head, last) =>
        last.next = ref(droppedCtrl)
        head
      }(outdentsUntil(_, droppedCtrl, droppedCtrl))
    }

    /** spec: whether the colon starts a lambda argument that ends on its line */
    def startsColonLambda(sepRegions: List[SepRegion]): Boolean = dialect.allowFewerBraces &&
      dialect.allowSignificantIndentation && isFewerBracesPrefix(prev) &&
      mightStartColonArg(sepRegions) && !precedesTypedName(prevPos) &&
      isColonLambdaSameLine(nextNonHTriviaAt(currPos)) && !isInTypeDecl(prevPos)

    /** whether a colon in `sepRegions` might start an argument, where no typed name stands */
    def mightStartColonArg(sepRegions: List[SepRegion]): Boolean =
      dropRegionLine(sepRegions) match {
        // an ascription or a type parameter, where a type follows the colon
        case (_: RegionParen | _: RegionBracket) :: _ => false
        // a declaration, a template or a pattern, where a type follows the colon
        case (_: RegionHasParamMark | _: RegionTemplateDecl | _: RegionCaseExpr) :: _ => false
        case Nil => (treeType ne classOf[Term.Param]) && (treeType ne classOf[Type.Param]) &&
          (treeType ne classOf[Pat]) && (treeType ne classOf[Self])
        case _ => true
      }

    /** whether the colon at a line end might type the unquote before it */
    def mightTypeUnquote(sepRegions: List[SepRegion]): Boolean = {
      val pos = nonTriviaBeforePrev
      val regions = dropRegionLine(sepRegions)
      // an ascription is not indented deeper than its name; an arrow ends a self type
      def isTypedOnNextLine = precedesTypedName(pos) &&
        (nextIndent <= countIndent(pos, skipNonTrivia = true) || isSelfTypeAt(nextPos))
      // whether a statement or the whole input in `rs` might start with a typed name
      def startsWithTypedName(rs: List[SepRegion]) = rs match {
        case _ :: (_: RegionFor) :: _ => true
        case _ :: (_: RegionTemplateBody) :: _ => isTypedOnNextLine
        case _ :: Nil => (treeType eq classOf[Template]) && isTypedOnNextLine
        // a lone parameter, type parameter, pattern, self type or enumerator
        case Nil => !mightStartColonArg(rs) || (treeType eq classOf[Enumerator])
        case _ => false
      }
      // whether a typed name may stand at `pos`, after the token at `i` in the regions `rs`
      @tailrec
      def iter(i: Int, rs: List[SepRegion]): Boolean = tokens.getOrNull(i) match {
        case _: CloseDelim => iter(findOpenDelim(i) - 1, rs)
        case _: Comma if inParens(rs) => iter(findOpenDelim(i), rs)
        case _: LeftParen => nextNonTrivia(findCloseDelim(i)) match {
            case _: LeftArrow | _: Equals => true
            // the arrow of a case ends its guard, not a lambda
            case _: FunctionArrow if !rs.drop(1).headOrNull.isInstanceOf[RegionCaseGuard] => true
            case _ => iter(i - 1, dropRegionLine(rs.drop(1)))
          }
        case _: KwCase | _: KwImplicit | _: DeclBegKeyword => true
        case _: KwFor => rs.headOrNull.isInstanceOf[RegionFor]
        // a name and `=` precede a pattern only directly in parentheses
        case _: Equals => (rs eq regions) && rs.headOrNull.isInstanceOf[RegionParen] &&
          iter(i - 1, rs)
        case _: Subtype | _: Supertype => treeType eq classOf[Type.Param]
        case _: FunctionArrow | _: LeftArrow | _: CtrlKeyword | _: KwExtends => false
        case null | _: BOF | _: LeftBrace | _: Semicolon => startsWithTypedName(rs)
        // the next line starts a statement
        case _: AtEOL
            if canProduceLF(rs) && !isInfixOp(prevNonTriviaAt(i)) &&
              !nextNonTrivia(i).isAny[Dot, LeftParen, LeftBracket] => startsWithTypedName(rs)
        case _ => iter(i - 1, rs)
      }
      // no typed name follows a `.`
      !prevNonTrivia(pos).is[Dot] && iter(pos - 1, regions)
    }

    def isFewerBracesColon(sepRegions: List[SepRegion]): Boolean = sepRegions match {
      case (_: RegionBracket | _: RegionHasParamMark | _: RegionCaseExprPat) :: _ => false
      case (_: RegionParen) :: (_: RegionHasParamMark | _: RegionCaseExprPat) :: _ => false
      case _ if tokens(nonTriviaBeforePrev).is[Unquote] =>
        val arrow = colonLambdaArrowAt(nextPos)
        // the arrow opens the region of a lambda with its body on a later line
        (arrow < 0 || hasBodySameLine(arrow)) && !mightTypeUnquote(sepRegions)
      case _ :: (_: RegionTemplateBody) :: _ =>
        val namePos = nonTriviaBeforePrev
        (!precedesTypedName(namePos) || nextIndent > countIndent(namePos, skipNonTrivia = true)) &&
        isFewerBracesPrefixAt(namePos)
      case _ => isFewerBracesPrefixAt(nonTriviaBeforePrev)
    }

    def getLineIndent: Int = // compute if curr is not followed by newline
      if (nextIndent >= 0) -1 else countIndent(currPos, skipNonTrivia = true)

    def nonTrivial(sepRegions: List[SepRegion]) = curr match {
      case _: EOF => getAtEof(sepRegions)
      case _: Comma =>
        if (inParens(sepRegions)) {
          def swapWithOutdents(tokenRef: TokenRef) = {
            @tailrec
            def iter(oref: TokenRef): TokenRef = {
              val nref = nextToken(oref)
              if (nref.token.is[Indentation.Outdent]) iter(nref)
              else if (oref eq tokenRef) tokenRef
              else {
                oref.next = tokenRef
                try tokenRef.next
                finally tokenRef.next = nref
              }
            }
            iter(tokenRef)
          }
          mkOutdentsT(sepRegions)(xs => swapWithOutdents(currRef(xs))) { (head, last) =>
            last.next = swapWithOutdents(last.next)
            head
          } {
            case (r: SepRegionIndented) :: rs => OutdentInfo(r, rs)
            case (_: RegionNonDelimNonIndented) :: rs => OutdentInfo(null, rs)
            // spec: a comma ends a case body only if the case is in a same-line catch handler
            case (_: RegionCaseBody) :: (rs @ (_: RegionCatchSameLine) :: _) => OutdentInfo(null, rs)
            case _ => null
          }
        } else currRef(sepRegions)
      case _: KwEnum => currRef(RegionEnumMark :: sepRegions)
      case _: KwGiven if !prevToken.isAny[Dot, KwCase] =>
        currRef(dropRegionLine(sepRegions) match {
          case rs @ (Nil | (_: RegionBrace | _: RegionDelimIndented) :: _) =>
            new RegionGivenDecl(curr) :: rs
          case _ => sepRegions
        })
      case _: KwWith => currRef(dropRegionLine(sepRegions) match {
          case (_: RegionGivenDecl) :: rs => rs
          case _ => sepRegions
        })
      case _: KwPackage if dialect.allowSignificantIndentation && !next.is[KwObject] =>
        currRef(RegionTemplateMark :: sepRegions)
      case _: KwObject | _: KwClass | _: KwTrait if dialect.allowSignificantIndentation =>
        currRef(RegionTemplateMark :: sepRegions)
      case _: KwNew if dialect.allowSignificantIndentation => currRef(RegionNewMark :: sepRegions)
      case _: KwTry if !isPrevEndMarker() => currRef(RegionTry :: dropRegionLine(sepRegions))
      case _: KwMatch if !isPrevEndMarker() => getCaseIntro(sepRegions)
      case _: KwCatch | _: KwFinally => afterTryRef(sepRegions)
      case _: KwCase if !next.isClassOrObject =>
        def expr() = new RegionCaseExprPat(countIndent(currPos))
        currRef {
          dropRegionLine(sepRegions) match {
            // `case` follows the body of a previous case
            case (_: RegionCaseBody) :: rs => expr() :: rs
            // `case` follows the sub-cases of a previous case
            case (_: RegionCaseGuard) :: rs => expr() :: rs
            // head could be RegionIndent or RegionBrace
            case x :: RegionCaseMark :: rs => expr() :: x :: rs
            // `case` follows `catch` without an indent
            case RegionCaseMark :: rs if prev.is[KwCatch] => expr() :: rs
            case (_: RegionDelim) :: (_: RegionFor | _: RegionTemplateBody) :: _ => sepRegions
            // partial function
            case (_: RegionBrace) :: _ => expr() :: sepRegions
            // partial function in assignment or fewer braces
            case (_: SepRegionIndented) :: rs
                if prevToken.is[Indentation.Indent] &&
                  (prev match {
                    case _: Equals | _: Colon => true
                    case _: RightArrow => rs.headOrNull.isInstanceOf[RegionCaseBody]
                    case _ => false
                  }) => expr() :: sepRegions
            // `case` is at top-level (likely quasiquote)
            case Nil if prevPos == 0 => expr() :: sepRegions
            case _ => sepRegions
          }
        }
      case _: LeftBrace =>
        val lbRegions = sepRegions match {
          case (r: RegionGivenDecl) :: rs if r.kw ne prevToken => RegionTemplateBody :: rs
          case (r: RegionTemplateMark) :: rs => r.body :: rs
          case (r: RegionTemplateInherit) :: rs if !prev.is[KwExtends] => r.body :: rs
          case _ => sepRegions
        }
        currRef(RegionBrace(nextIndent) :: lbRegions)
      case _: RightBrace =>
        // produce outdent for every indented region before RegionBrace|RegionEnum
        mkOutdents(sepRegions) {
          case (r: SepRegionIndented) :: rs => OutdentInfo(r, rs)
          case (_: RegionBrace) :: (_: RegionTemplateBody | RegionCaseMark) :: rs =>
            OutdentInfo(null, rs, true)
          case (_: RegionBrace) :: rs => OutdentInfo(null, rs, true)
          case _ :: rs => OutdentInfo(null, rs)
          case _ => null
        }
      case _: LeftBracket => currRef(RegionBracket(nextIndent) :: sepRegions)
      case _: RightBracket => mkOutdents(sepRegions) {
          case (r: SepRegionIndented) :: rs => OutdentInfo(r, rs)
          case (_: RegionBracket) :: rs => OutdentInfo(null, rs, done = true)
          case _ :: rs => OutdentInfo(null, rs)
          case _ => null
        }
      case _: LeftParen => currRef(RegionParen(nextIndent) :: sepRegions)
      case _: RightParen => mkOutdents(sepRegions) {
          case (r: SepRegionIndented) :: rs => OutdentInfo(r, rs)
          case (_: RegionParen) :: rs => OutdentInfo(null, rs, true)
          case _ :: rs => OutdentInfo(null, rs)
          case _ => null
        }
      case _: RightArrow => dropDeferringRegions(sepRegions) match {
          // spec: an indented region of a guard ends at an arrow directly in it
          case (r: RegionCaseGuardIndent) :: rs
              if !guardContinuesAfterIndent(currPos + 1, r.indent, rs) =>
            mkOutdentTo(r, rs, beforeComment = false)
          case _ => currRef(regionsAfterArrow(sepRegions))
        }
      case _: ContextArrow => currRef(sepRegions match {
          case RegionColonMaybeFewerBraces :: rs => rs
          case _ => sepRegions
        })
      case _: KwFor if !isPrevEndMarker() => currRef(RegionFor(next) :: sepRegions)
      case _: KwWhile if dialect.allowQuietSyntax && !isPrevEndMarker() =>
        currRef(RegionWhile(next, getLineIndent) :: sepRegions)
      case _: KwIf if dialect.allowQuietSyntax && !isPrevEndMarker() =>
        val regions = dropRegionLine(sepRegions) match {
          // spec: as in dotty 3.3, a guard on a line of its own takes the indent of that line
          case (r: RegionCaseExprPat) :: rs =>
            new RegionCaseGuard(math.max(r.indent, countIndent(currPos))) :: rs
          // spec: no indentation tokens inside parentheses, so we do not open a region there
          case rs @ (_: RegionParen) :: (_: RegionFor) :: _ => rs
          // spec: an `if` right after `<-` or `=` starts an expression, so we open its region
          // without significant indentation, that region would drop the condition's LF tokens
          case rs @ ((_: RegionFor) :: _ | (_: RegionDelim) :: (_: RegionFor) :: _) =>
            if (dialect.allowSignificantIndentation && prev.isAny[LeftArrow, Equals]) null else rs
          // a guard after a generator that left a region, such as that of `new` or `try`
          case rs if canEndStat(prev) && (getRegionFor(rs) ne null) => rs
          case _ => null
        }
        currRef(if (null ne regions) regions else RegionIf(next, getLineIndent) :: sepRegions)
      case _: KwThen => afterControlRef(sepRegions, RegionThen :: _)
      case _: KwElse if dialect.allowQuietSyntax => afterControlRef(sepRegions, beforeComment = true)
      case _: KwDo | _: KwYield => afterControlRef(sepRegions)
      case _: KwDef | _: KwVal | _: KwVar
          if dialect.allowSignificantIndentation && !isPrevEndMarker() =>
        currRef(RegionDefMark :: sepRegions)
      case _: Colon => sepRegions match {
          case RegionDefMark :: rs => currRef(RegionDefType :: rs)
          case (_: RegionCaseGuard) :: _ if dialect.allowFewerBraces && isFewerBracesPrefix(prev) =>
            // to distinguish `=>` from lambda and end of case expr
            currRef(RegionColonMaybeFewerBraces :: sepRegions)
          case _ if startsColonLambda(sepRegions) =>
            val nextRegions = new RegionColonLambda(findIndent(sepRegions)) :: sepRegions
            currAndNextRef(sepRegions, mkIndent(currPos, nextPos, nextRegions))
          case _ => currRef(sepRegions)
        }
      case _: Equals => sepRegions match {
          case (_: RegionDefDecl | _: RegionGivenDecl) :: rs => currRef(rs)
          case _ => currRef(sepRegions)
        }
      case _: Semicolon =>
        /* spec: at a `;` before an outer statement, dotty ends a same-line catch handler, and each
         * inline `then`, `try` body and same-line catch handler around it */
        val outer = if (mightStartStat(next)) afterCatchSameLine(sepRegions) else null
        val end =
          if (outer eq null) null
          else if (next.is[KwCase]) enclosingCaseOrEnumBody(outer)
          else if (semicolonEndsStatIn(outer) && canStartStatIn(outer, nextPos)) outer
          else null
        if (end eq null) currRef(sepRegions) else mkOutdents(sepRegions)(outdentsUntil(_, end, end))
      case _: KwExtends => getTemplateInherit(sepRegions)
      case _: Ident => curr.text match {
          case soft.KwDerives() => getTemplateInherit(sepRegions)
          case soft.KwExtension() if (prevToken match {
                case _: BOF | _: Indentation | _: LeftBrace | _: RightArrow | _: StatDelim => next
                    .isAny[LeftParen, LeftBracket]
                case _ => false
              }) => currRef(RegionExtensionMark :: sepRegions)
          case _ => currRef(sepRegions)
        }
      case _ => currRef(sepRegions)
    }

    def nonTriviaBeforePrev: Int = prevNonTriviaAt(prevPos)

    /** whether `curr` continues the class or the template of a `new` expression */
    def continuesNew: Boolean = curr match {
      case _: Ident | _: Unquote | _: KwThis | _: KwSuper => prev match {
          case _: KwNew | _: Dot | _: Hash | _: KwWith | _: At | _: Ellipsis => true
          case _ => false
        }
      case _: Dot => prev match {
          case _: Ident | _: Unquote | _: KwThis | _: KwSuper => true
          case _: RightBracket => // the qualifier of `super[T]` is one name
            val open = prevNonTriviaAt(nonTriviaBeforePrev)
            tokens(open).is[LeftBracket] && prevNonTrivia(open).is[KwSuper]
          case _ => false
        }
      case _: Colon => isAheadNewLine(currPos) // a colon at the line end starts a template body
      // in a quasiquote, `..$a` stands for names, and `..@$a` for annotations
      case _: OpenDelim | _: Hash | _: KwWith | _: At | _: Ellipsis => true
      case _ => false
    }

    def getNonTrivialRegions(regions: List[SepRegion]) = dropRegionLine(regions) match {
      case RegionNewMark :: rs if !continuesNew => rs
      case RegionExtensionMark :: rs => curr match {
          case _: LeftBrace => RegionTemplateBody :: rs
          case _: LeftParen | _: LeftBracket => regions
          case _ => rs
        }
      case (r: RegionControl) :: rs if r.isNotTerminatingTokenIfOptional(curr) =>
        r match {
          case rc: RegionControlMaybeCond if prev.is[RightParen] =>
            if (isCondContinued(rc, currPos)) rc.asCond() :: rs else withBody(rc, rs)
          case RegionForMaybeParens if prev.is[RightParen] =>
            curr match {
              case _: LeftArrow => RegionForOther :: rs
              case _ => rs
            }
          case r: RegionFor if r.isClosingConditionToken(prev) => rs
          case _ =>
            val ends = curr.is[CloseDelim] || // check if expression continues past EOL
              prevToken.is[AtEOL] && !prevToken.is[InfixLF] &&
              !continuesAfterEol(nonTriviaBeforePrev, curr, countIndent(currPos), rs)
            if (ends) rs else regions
        }
      case (r: RegionParen) :: RegionForMaybeParens :: rs if curr.is[LeftArrow] =>
        r :: RegionForParens :: rs
      case _ => regions
    }

    if (nextPos < 0) getAtEof(getNonTrivialRegions(sepRegionsOrig))
    else if (currNonTrivial)
      if (isTrailingComma) nextToken(curr, currPos, currPos, currPos + 1, sepRegionsOrig)
      else nonTrivial(getNonTrivialRegions(sepRegionsOrig))
    else {
      @tailrec
      def findFirstCommentEOL(pos: Int): Int = {
        val tok = tokens(pos)
        if (tok.isInstanceOf[CommentValue] && tok.pos.hasNewlines) pos
        else if (pos < indentPos) findFirstCommentEOL(pos + 1)
        else -1
      }
      @tailrec
      def findFirstEOL(pos: Int): Int =
        if (pos > indentPos) -1
        else if (tokens(pos).is[AtEOL]) pos
        else if (pos == indentPos) findFirstCommentEOL(prevPos + 1)
        else findFirstEOL(pos + 1)
      @tailrec
      def hasBlank(pos: Int, hadEOL: Boolean = false): Boolean = pos <= indentPos &&
        (tokens(pos) match {
          case _: MultiNL => true
          case _: AtEOL => hadEOL || hasBlank(pos + 1, true)
          case _: Whitespace => hasBlank(pos + 1, hadEOL)
          case c: CommentValue if commentHasBlank(c) => true
          case _ => hasBlank(pos + 1)
        })
      def commentHasBlank(c: CommentValue): Boolean =
        // a single-line comment won't have a newline
        c.input.chars(c.start + 1) != '/' && c.value.hasBlankLine
      @tailrec
      def hasCommentBlankBefore(pos: Int): Boolean = pos > prevPos &&
        (tokens(pos) match {
          case c: CommentValue if commentHasBlank(c) => true
          case _ => hasCommentBlankBefore(pos - 1)
        })

      val hasLF = indentPos > prevPos // includes indentPos = -1
      val hasSignificantIndent = hasLF && nextIndent >= 0 && dialect.allowSignificantIndentation
      if (hasSignificantIndent) setBraceWidth(sepRegionsOrig, prev, nextIndent)
      val eolPos = if (hasLF) findFirstEOL(prevPos + 1) else -1
      val multiEOL = eolPos >= 0 && (hasBlank(eolPos) || hasCommentBlankBefore(eolPos - 1))

      def lastWhitespaceToken(rs: List[SepRegion], lineIndent: Int) = {
        val addRegionLine = lineIndent >= 0 && isIndented(rs, lineIndent)
        val regions = if (addRegionLine) RegionLine(lineIndent) :: rs else rs
        eolRefAt(regions, eolPos, multiEOL)
      }

      def stripIfCanProduceLF(regions: List[SepRegion]) = {
        @inline
        def derives(token: Token) = soft.KwDerives(token)
        @inline
        def blankBraceOr(ok: => Boolean): Boolean = if (next.is[LeftBrace]) multiEOL else ok
        def isEndMarker() = isEndMarkerSpecifier(prev) && {
          val prevPrevPos = prevNonHTriviaAt(prevPos)
          isEndMarkerIdentifier(tokens(prevPrevPos)) && isPrecededByNL(prevPrevPos)
        }
        @tailrec
        def strip(rs: List[SepRegion]): List[SepRegion] = rs match {
          // `[`, `=` and `#` are covered by CantStartStat
          // a definition without `=`, such as a procedure or a declaration, ends here
          case (r: RegionDefDecl) :: xs =>
            if ((r eq RegionDefMark) && next.is[LeftParen]) null else strip(xs)
          // `extends` and `with` are covered by canEndStat() and CantStartStat
          case (_: RegionTemplateMark) :: xs =>
            if (blankBraceOr(!derives(next))) strip(xs) else null
          case (_: RegionTemplateInherit) :: xs =>
            if (blankBraceOr(!derives(next) && !derives(prev))) strip(xs) else null
          case (_: RegionGivenDecl) :: xs => strip(xs)
          // a `catch case` body without an indent ends where the enclosing statement ends
          case (_: RegionCaseBody) :: RegionTry :: xs => strip(xs)
          case _ => if (canProduceLF(rs)) rs else null
        }
        val ok = eolPos >= 0 && mightStartStat(next, closeDelimOK = true) &&
          (canEndStat(prev) || isEndMarker())
        if (ok) strip(regions) else null
      }

      def getIfCanProduceLF(regions: List[SepRegion], lineIndent: Int = -1) = {
        val rs = stripIfCanProduceLF(regions)
        if (null eq rs) null else Right(lastWhitespaceToken(rs, lineIndent))
      }

      // https://dotty.epfl.ch/docs/reference/changed-features/operators.html#syntax-change-1
      def isLeadingInfix(regions: List[SepRegion]) = regions match {
        case Nil | (_: CanProduceLF) :: _
            if canEndStat(prev) || prevToken.is[Indentation.Outdent] => canBeLeadingInfix
        case _ => LeadingInfix.No
      }

      lazy val canBeLeadingInfix =
        if (!multiEOL && eolPos >= 0) getLeadingInfix(nextPos, nextIndent) else LeadingInfix.No

      // a deeper line that has ended must not hide an indent after it
      def regionsAfterEol = dropRegionLine(nextIndent + 1, sepRegionsOrig)

      def getInfixLFIfNeeded(regions: List[SepRegion]) = {
        def getInfixLF(invalid: Option[String]) = Right {
          val lf = tokens(indentPos)
          val out = InfixLF(lf.input, lf.dialect, lf.start, lf.end, invalid)
          eolRefFor(regionsAfterEol, out, indentPos)
        }
        isLeadingInfix(regions) match {
          case LeadingInfix.Yes => getInfixLF(None)
          case LeadingInfix.InvalidArg if (sepRegionsOrig match {
                // see in `ieLeadingInfix` above, `x` is guaranteed to be CanProduceLF
                case x :: _ => x.indent >= 0 && x.indent < nextIndent
                case _ => false
              }) => getInfixLF(Some("Invalid indented leading infix operator found"))
          case _ => null
        }
      }

      val result =
        if (!hasLF) null
        else if (!dialect.allowSignificantIndentation) {
          val infixLF = getInfixLFIfNeeded(sepRegionsOrig)
          if (null ne infixLF) infixLF else getIfCanProduceLF(sepRegionsOrig)
        } else {
          def noOutdent(sepRegions: List[SepRegion]): Boolean = {
            val r = sepRegions.findOrNull(_.isIndented)
            (r eq null) || r.indent <= nextIndent
          }

          /* spec: dotty has no region for `try` or an inline `then`, and reads one case after
           * `catch case`, so we close these regions at the end of the body */
          def getOutdentAtBodyEnd(sepRegions: List[SepRegion]): OutdentInfo = {
            // true if a statement ends before `next`, and `next` does not continue it
            def isStatEnd =
              ((sepRegions ne sepRegionsOrig) || prev.is[StatDelim] ||
                canEndStat(prev) && !isInfixOp(prevPos)) && canBeLeadingInfix != LeadingInfix.Yes
            if (next.is[KwCase]) dropDeferringRegions(sepRegions) match {
              case (r: RegionCatchSameLine) :: rs if isStatEnd =>
                if (enclosingCaseOrEnumBody(rs) eq null) null else OutdentInfo(r, rs)
              case _ => null
            }
            else sepRegions match {
              case (RegionTry | RegionThen) :: _ if !next.is[Dot] && isStatEnd =>
                val body = enclosingCaseBody(sepRegions, next)
                if (body eq null) null else getOutdentInfo(body)
              case _ => null
            }
          }

          /**
           * Outdent is needed in following cases:
           *   - If indentation on next line is less than current and previous token can't continue
           *     expr on the next line
           *   - At the end of `match` block even if indentation level is not changed. Example:
           *     ```
           *     x match
           *     case 1 =>
           *     case 2 =>
           *     // <- produce outdent
           *     foo()
           *     ```
           */
          def getOutdentOnIndent(
              r: SepRegionIndented,
              rs: List[SepRegion],
              ctrlOnly: Boolean,
          ): OutdentInfo = dropRegionLine(nextIndent + 1, rs) match {
            case ts @ (x: RegionTry.type) :: xs =>
              if (nextIndent < r.indent && !isLeadingInfixInCond(xs) && !continuesInfix(r, ts) ||
                nextIndent == r.indent && x.isTerminatingToken(next)) {
                // spec: dotty has no region for `try`, so the enclosing region can end here
                val done = noOutdent(xs) && (getOutdentAtBodyEnd(ts) eq null)
                OutdentInfo(r, if (done) rs else xs, done)
              } else null
            case _ if nextIndent >= r.indent => null // we stop here
            case xs if isLeadingInfixInCond(xs) => null
            // a condition continues to its `then` or `do`
            case (_: RegionControlCond) :: _ => OutdentInfo(r, rs)
            // spec: in a `then` body, `r` closes only where the reference inserts an `<outdent>`
            case RegionThen :: _ if canBeLeadingInfix == LeadingInfix.Yes =>
              if (continuesInfix(r, rs)) null else OutdentInfo(r, rs)
            case (rc: RegionControl) :: xs =>
              OutdentInfo(r, if (rc.isTerminatingToken(next)) rs else xs)
            case _ if ctrlOnly => null // we stop here
            case (_: RegionTemplateBody) :: xs => OutdentInfo(r, xs)
            case xs if (prev match {
                  // then  [else]  [do]  catch  [finally]  [yield]  match
                  case _: KwElse | _: KwDo | _: KwFinally | _: KwYield => false
                  // exclude leading infix op
                  case _ => !continuesInfix(r, xs)
                }) => OutdentInfo(r, xs)
            case _ => null
          }

          // true if a leading infix line keeps `r`, the innermost region, open
          def continuesInfix(r: SepRegionIndented, rs: List[SepRegion]): Boolean =
            canBeLeadingInfix == LeadingInfix.Yes && {
              // spec: the enclosing region's earlier lines provide previous widths
              val es = dropRegionLine(nextIndent + 1, rs)
              exceedsWidthOrIndent(es, nextIndent, r.isInstanceOf[RegionArrowIndent]) &&
              !matchesLine(es, nextIndent, next)
            }

          def isLeadingInfixInCond(rs: List[SepRegion]): Boolean = dropDeferringRegions(rs) match {
            case (rc: RegionControlCond) :: xs =>
              // spec: keep `r` open at a leading infix deeper than the region of the condition
              val indent = rc.lineIndent
              indent >= 0 && nextIndent > findCondWidth(indent, xs) &&
              canBeLeadingInfix == LeadingInfix.Yes &&
              // spec: a continuation line does not open a region
              xs.forall(x => x.isInstanceOf[RegionLine] || nextIndent > x.indent)
            case _ => false
          }

          /** dotc: whether a line end inside `region` keeps the lambda open */
          def holdsColonLambda(region: SepRegion): Boolean = region match {
            case _: RegionDelim | _: RegionCaseExpr | _: RegionControlCond | RegionForOther => true
            // keep the lambda open if the case arrow ends the line, as in `getOutdentInfo`
            case r: RegionCaseBody => r.arrow eq prev
            case _ => false
          }

          /** the regions from the innermost lambda that ends at this line end, or null */
          @tailrec
          def closingColonLambda(rs: List[SepRegion]): List[SepRegion] = rs match {
            case (_: RegionColonLambda) :: _ => rs
            case r :: xs if !holdsColonLambda(r) => closingColonLambda(xs)
            case _ => null
          }

          def getCaseBodyOutdent(rc: RegionCaseBody, r: RegionDelimIndented, rs: List[SepRegion]) =
            if (nextIndent > r.indent) null
            else if (next.is[KwFinally]) OutdentInfo(r, rs, noOutdent(rs))
            else if (nextIndent < r.indent && !continuesInfix(r, rs) ||
              // only if outer is at the same indentation level
              findWidth(rs) == nextIndent &&
              // https://docs.scala-lang.org/scala3/reference/other-new-features/indentation.html#special-treatment-of-case-clauses
              (rc.arrow.ne(prev) && !next.is[KwCase] || nextNonTrivia(nextPos).isClassOrObject))
              OutdentInfo(r, dropRegionLine(nextIndent, rs))
            else getOutdentOnIndent(r, rs, ctrlOnly = true)

          def getOutdentInfo(sepRegions: List[SepRegion]) = sepRegions match {
            /* spec: dotty reads a same-line catch handler as one `expr()`, so the handler ends
             * where the enclosing statement ends */
            case (rc: RegionCaseBody) :: (r: RegionCatchSameLine) :: rs
                if !next.is[KwCase] && canEndStat(prev) && canProduceLF(rs) =>
              // if a nested region has ended, so has the expression in it
              val infix = (sepRegions eq dropRegionLine(sepRegionsOrig)) && isInfixOp(prevPos)
              // the expression continues, unless a one-line lambda around the handler ends here
              if (nextIndent >= r.indent &&
                (infix || next.isAny[Dot, KwMatch] || nextIndent > r.indent && next.is[OpenDelim] ||
                  canBeLeadingInfix == LeadingInfix.Yes) && (closingColonLambda(rs) eq null)) null
              else if (infix || !canStartStatIn(rs, nextPos)) getCaseBodyOutdent(rc, r, rs)
              else OutdentInfo(r, rs)
            case (rc: RegionCaseBody) :: (r: RegionDelimIndented) :: rs =>
              getCaseBodyOutdent(rc, r, rs)
            case (_: RegionNonDelimNonIndented) :: rs if (prev match {
                  // [then]  else  do  [catch]  finally  yield  [match]
                  case _: KwThen | _: KwCatch | _: KwMatch => false
                  case _ => !noOutdent(rs)
                }) => OutdentInfo(null, rs)
            case (r: SepRegionIndented) :: rs => getOutdentOnIndent(r, rs, ctrlOnly = false)
            case _ => null
          }

          /**
           * Indent is needed in the following cases:
           *   - Indentation on new line is greater and previous token can start indentation and
           *     token can start indentation
           *   - Indentation on the new line is the same and the next token is the first `case`
           *     clause in match. Example:
           *     ```
           *     x match // <- mk indent
           *     case 1 =>
           *     ```
           *
           * Notice: Indentation after `:` isn't hadled here. It's produced manually on the parser
           * level.
           */
          def getIndentIfNeeded(sepRegions: List[SepRegion]): Either[List[SepRegion], TokenRef] = {
            def exceedsIndent = exceedsWidthOrIndent(sepRegions, nextIndent, prev.is[FunctionArrow])
            def emitIndentWith(ri: SepRegionIndented, rs: List[SepRegion], next: TokenRef) =
              Right(mkIndent(prevPos, indentPos, ri :: rs, next))
            def emitIndent(rs: List[SepRegion], next: TokenRef = null) = {
              val cg = rs.headOrNull.isInstanceOf[RegionCaseGuard]
              val ri =
                if (cg) new RegionCaseGuardIndent(nextIndent)
                else if (prev.is[FunctionArrow]) new RegionArrowIndent(nextIndent)
                else new RegionIndent(nextIndent)
              emitIndentWith(ri, rs, next)
            }
            def emitIndentAndOutdent(regions: List[SepRegion]) =
              emitIndent(regions, mkOutdentAt(nextIndent, regions))
            // !next.is[RightBrace] - braces can sometimes have -1 and we can start indent on }
            prev match {
              case _ if nextIndent < 0 || next.is[RightBrace] => null
              // a deeper line may hold the next enumerator
              case _: KwIf if getRegionFor(sepRegions) eq RegionForOther => null
              case _: KwCatch | _: KwMatch =>
                // always add indent for indented `match` block
                // check the previous token to avoid infinity loop
                val ok = next.is[KwCase] && (sepRegions.headOrNull eq RegionCaseMark)
                if (ok) emitIndent(sepRegions) else null
              /*
               * Colon with NL can appear in several contexts:
               *   - after package/class/etc: handled with RegionColonEol
               *   - after variable and before its type:
               *     - within `def`, `val`, `var` declaration or definition: excluded with
               *       RegionDefMark
               *     - cast within an argument expression: doesn't allow newline as it can then be
               *       confused with a fewer-braces invocation
               *     - within self-type: excluded unless the next line is deeper than the name
               *     - within case pattern: excluded
               *   - after fewer-braces method call: will apply if not handled otherwise
               */
              case _: Colon =>
                def isFewerBraces(indented: Boolean): Boolean = dialect.allowFewerBraces && {
                  if (indented && next.isAny[KwVal, KwDef, KwType, Semicolon]) // refined decl
                    isFewerBracesPrefix(prevNonTrivia(prevPos))
                  else isFewerBracesColon(sepRegions)
                }
                sepRegions match {
                  case (r: RegionTemplateDecl) :: rs =>
                    if (exceedsIndent) emitIndent(r.body :: rs)
                    else if (soft.KwEnd(next)) emitIndentAndOutdent(rs)
                    else Right(lastWhitespaceToken(rs, nextIndent))
                  case (_: RegionDefDecl) :: _ => null
                  case _ if !exceedsIndent =>
                    if (!isFewerBraces(indented = false)) null
                    else Right(lastWhitespaceToken(sepRegions, nextIndent))
                  case (_: RegionGivenDecl) :: rs => emitIndent(RegionTemplateBody :: rs)
                  case RegionColonMaybeFewerBraces :: rs => emitIndent(rs)
                  case _ => if (isFewerBraces(indented = true)) emitIndent(sepRegions) else null
                }
              case _ if !exceedsIndent => null
              case _: RightArrow => dropRegionLine(sepRegions) match {
                  case (_: RegionGivenDecl) :: _ => null
                  case (rc: RegionCaseBody) :: (_: RegionBrace) :: _ if rc.arrow eq prev => null
                  case _ if isEndMarkerIntro(nextPos) => null
                  case _ => emitIndent(sepRegions)
                }
              case _: KwTry => emitIndent(sepRegions)
              case _ => dropRegionLine(sepRegions) match {
                  case (r: RegionFor) :: rs if r.isClosingConditionToken(prev) =>
                    val ko = r.isTerminatingToken(next)
                    if (ko) null else emitIndent(rs)
                  case (r: RegionForMaybeParens.type) :: rs if prev.is[RightParen] =>
                    val ko = next.is[LeftArrow] || r.isTerminatingToken(next)
                    if (ko) null else emitIndent(rs)
                  case (x: RegionControlMaybeCond) :: rs if prev.is[RightParen] =>
                    val ko = next.is[Dot] || !x.isNotTerminatingTokenIfOptional(next) ||
                      canBeLeadingInfix == LeadingInfix.Yes
                    if (ko) null else emitIndent(withBody(x, rs))
                  case (x: RegionControlMaybeCond) :: rs if x.isControlKeyword(prev) =>
                    emitIndent(x.asCond() :: rs)
                  case (_: RegionTemplateDecl) :: _ if next.is[LeftParen] => Left(sepRegions) // skip this newline
                  case RegionExtensionMark :: rs if prev.is[RightParen] && !next.is[LeftParen] =>
                    emitIndent(RegionTemplateBody :: rs)
                  case _ =>
                    val ok = prev match {
                      case _: Equals => !next.is[KwMacro]
                      case _: KwWith => isDefIntro(nextPos) || next.isAny[KwImport, KwExport]
                      case _: LeftArrow | _: ContextArrow => true
                      case t: CtrlKeyword => !t.isInstanceOf[KwNew]
                      case _ => false
                    }
                    if (ok) emitIndent(sepRegions) else null
                }
            }
          }

          /** the outdent of the lambda at the head of `lambda`, if any, or else of `sepRegions` */
          def getOutdentInfoWith(lambda: List[SepRegion], sepRegions: List[SepRegion]) =
            lambda match {
              case (r: RegionColonLambda) :: rs => OutdentInfo(r, rs)
              case _ =>
                val bodyEnd = getOutdentAtBodyEnd(sepRegions)
                if (bodyEnd ne null) bodyEnd else getOutdentInfo(sepRegions)
            }

          val regionsToRes: List[SepRegion] => Either[List[SepRegion], TokenRef] =
            if (prevToken.is[Indentation]) _ => null
            else rs => {
              val lambda = closingColonLambda(rs)
              // if an indent opens here, keep the lambda or the handler open
              val indent =
                if ((lambda eq null) && !isInCatchSameLine(rs)) null else getIndentIfNeeded(rs)
              if (null ne indent) indent
              else mkOutdentsT(rs, multiEOL)(getIndentIfNeeded)((x, _) => Right(x))(xs =>
                getOutdentInfoWith(if (xs eq rs) lambda else closingColonLambda(xs), xs),
              )
            }

          def onlyWithoutLF() = regionsAfterEol match {
            case rs @ (ri: SepRegionIndented) :: _ if ri.indent < nextIndent =>
              Left(RegionLine(nextIndent) :: rs)
            case rs => Left(rs)
          }

          @tailrec
          def iter(regions: List[SepRegion]): Either[List[SepRegion], TokenRef] = {
            val byRegions = regionsToRes(regions)
            val res = if (null ne byRegions) byRegions else getInfixLFIfNeeded(regions)
            if (null eq res) regions match {
              case Nil if prev.is[BOF] => Left(RegionLine(nextIndent) :: Nil)
              case (r: RegionLine) :: rs if r.indent >= nextIndent => iter(rs)
              case (r: RegionControl) :: rs
                  if !next.is[Dot] && !r.isControlKeyword(prev) &&
                    r.isNotTerminatingTokenIfOptional(next) &&
                    !continuesAfterEol(prevPos, next, nextIndent, rs) =>
                r match {
                  case r: RegionControlMaybeCond if prev.is[RightParen] =>
                    r.asBody() match {
                      case x: RegionControl =>
                        val lf = getIfCanProduceLF(x :: rs, nextIndent)
                        if (null ne lf) lf else onlyWithoutLF()
                      case null => iter(rs)
                    }
                  case _ => iter(rs)
                }
              case rs =>
                val xs = stripIfCanProduceLF(rs)
                if (null eq xs) onlyWithoutLF()
                else if (xs eq rs) Right(lastWhitespaceToken(xs, nextIndent))
                else iter(xs)
            }
            else res
          }

          iter(sepRegionsOrig)
        }
      result match {
        case x: Right[?, TokenRef] =>
          if (hasSignificantIndent) {
            val last = lastRef(x.value)
            // skip a line that opens a region; after an outdent, the next read records the line
            if (!last.token.is[Indentation]) addLine(last.regions, nextIndent, next)
          }
          x.value
        case x: Left[List[SepRegion], ?] =>
          if (hasSignificantIndent) addLine(x.value, nextIndent, next)
          nextToken(prevToken, prevPos, prevPointPos, nextPos, x.value)
        case null =>
          if (hasSignificantIndent) addLine(sepRegionsOrig, nextIndent, next)
          nextToken(prevToken, prevPos, prevPointPos, nextPos, sepRegionsOrig)
      }
    }
  }

  /**
   * Returns true if a line end, or an outdent in its place, can end a statement in `regions`
   * @param regions
   *   the regions that enclose the line end, the innermost first
   */
  @tailrec
  def canProduceLF(regions: List[SepRegion]): Boolean = regions match {
    // a condition continues past a line end (see dotty's `InCond`)
    case (_: RegionControlCond) :: _ => false
    // `try` and an inline `then` body defer to the enclosing region
    case (RegionTry | RegionThen) :: rs => canProduceLF(rs)
    // dotty has no region for the case body of a same-line catch handler
    case (_: RegionCaseBody) :: (_: RegionCatchSameLine) :: rs => canProduceLF(rs)
    case Nil | (_: CanProduceLF) :: _ => true
    case _ => false
  }

  /** Returns true if a `;` in `regions` ends a statement, or an enumerator of a `for` in parens */
  private def semicolonEndsStatIn(regions: List[SepRegion]): Boolean = regions match {
    case (_: RegionParen) :: RegionForParens :: _ => true
    case _ => canProduceLF(regions)
  }

  /** Returns true if a statement can start at `pos` after a statement in `regions`. */
  private def canStartStatIn(regions: List[SepRegion], pos: Int): Boolean =
    dialect.allowToplevelTerms || (treeType ne classOf[Source]) || dropDeferringRegions(regions)
      .nonEmpty || isDefIntro(pos) || tokens(pos).isAny[KwImport, KwExport, KwPackage]

  /**
   * Returns true if the parser continues the expression past the line end between `prevPos` and
   * `next`
   * @param nextIndent
   *   the indent of the line of `next`
   * @param regions
   *   the regions that enclose the expression, the innermost first
   */
  private def continuesAfterEol(
      prevPos: Int,
      next: Token,
      nextIndent: Int,
      regions: List[SepRegion],
  ): Boolean =
    next.is[OpenDelim] && canEndStat(tokens(prevPos)) && isDeeperLine(regions, nextIndent) ||
      isInfixOp(prevPos)

  /**
   * Returns true if the parser reads the identifier at `pos`, at a line end, as an infix operator.
   * The expression then continues on the next line.
   */
  private def isInfixOp(pos: Int): Boolean = tokens(pos).isAny[Ident, Unquote] && {
    // as the parser's `prefixExpr`, with or without a space before the operand
    def isPrefixOp(i: Int): Boolean = i < pos && tokens(i).text.isUnaryOp
    // the first identifier of the run that ends at `pos` on its line
    var start = pos
    var beforePos = 0
    while ({
      beforePos = prevNonHTriviaAt(start)
      beforePos >= 0 && tokens(beforePos).isAny[Ident, Unquote]
    }) start = beforePos
    val firstOp = tokens.getOrNull(beforePos) match {
      case null | _: AtEOL | _: BOF => // a leading infix operator, or a prefix one
        isPrefixOp(start) || isLeadingInfixOp(start, countIndent(start)) || isEndMarkerIntro(start)
      case _: Dot | _: Hash => false
      case _: CloseDelim | _: Literal | _: Underscore | _: KwThis | _: Interpolation.End |
          _: Xml.End => isPrefixOp(start) || canEndExpr(beforePos)
      case _ => isPrefixOp(start)
    }
    @tailrec
    def iter(i: Int, op: Boolean): Boolean = {
      val j = nextNonHTriviaAt(i)
      if (j >= pos) !op else iter(j, if (op && isPrefixOp(j)) op else !op)
    }
    if (start == pos) firstOp else iter(start, firstOp)
  }

  private def canEndExpr(pos: Int): Boolean = tokens(pos) match {
    case _: RightParen => // not after cond of `if/while` or `for` enums
      val open = findOpenDelim(pos)
      open <= 0 || !prevNonTrivia(open).isAny[KwIf, KwWhile, KwFor]
    case _: RightBrace => // not after `for` enums
      val open = findOpenDelim(pos)
      open <= 0 || !prevNonTrivia(open).is[KwFor]
    case t => canEndStat(t) && !isInfixOp(pos)
  }

  /** Returns true if `cond` continues past `)` to the token at `pos`, as dotty's `toBeContinued` */
  private def isCondContinued(cond: RegionControlMaybeCond, pos: Int): Boolean = {
    val token = tokens(pos)
    // a token that cannot start a statement continues cond
    !mightStartStat(token) ||
    (token match {
      // might continue cond or start body
      case _: Ident | _: Unquote | _: LeftBrace | _: LeftBracket | _: LeftParen | _: Underscore =>
        dialect.allowQuietSyntax && condEndAt(cond, pos) >= 0
      case _ => false
    })
  }

  /** Returns true if `regions`, those of a `)`, end the condition before the body at `pos` */
  private[parsers] def isAtControlCondEnd(regions: List[SepRegion], pos: Int): Boolean =
    regions match {
      case (rc: RegionControlMaybeCond) :: _ => !isCondContinued(rc, pos)
      case _ => false
    }

  /** the index of the delimiter that closes the one on or before `pos`, or -1 */
  private[parsers] def findCloseDelim(pos: Int): Int = {
    @tailrec
    def iter(i: Int, depth: Int): Int = tokens(i) match {
      case _: OpenDelim => iter(i + 1, depth + 1)
      case _: CloseDelim => if (depth == 0) i else iter(i + 1, depth - 1)
      case _: EOF => -1
      case _ => iter(i + 1, depth)
    }
    iter(pos + 1, 0)
  }

  /** the index of the delimiter that opens the one on or after `pos`, or -1 */
  private def findOpenDelim(pos: Int): Int = {
    @tailrec
    def iter(i: Int, depth: Int): Int =
      if (i < 0) -1
      else tokens(i) match {
        case _: CloseDelim => iter(i - 1, depth + 1)
        case _: OpenDelim => if (depth == 0) i else iter(i - 1, depth - 1)
        case _ => iter(i - 1, depth)
      }
    iter(pos - 1, 0)
  }

  /** dotc: whether a colon after `token` might start a colon argument or a refinement */
  private[parsers] def isFewerBracesPrefix(token: Token): Boolean = token match {
    case t: Ident => t.value.nonEmpty &&
      (t.value.isAlphanumIdentifierNonEmpty || t.text.isBackquotedNonEmpty)
    case _: RightParen | _: RightBracket | _: KwThis | _: KwSuper | _: KwNew | _: Unquote => true
    case _ => false
  }

  private def isFewerBracesPrefixAt(pos: Int): Boolean = isFewerBracesPrefix(tokens.getOrNull(pos))

  /** whether `name: T` after `token` types `name`: a self type, a parameter, a pattern */
  private def precedesTypedName(token: Token): Boolean = token
    .isAny[LeftBrace, Colon, KwImplicit, KwCase]
  private def precedesTypedName(idx: Int): Boolean = precedesTypedName(prevNonTrivia(idx))

  /** whether the line to `pos` declares a type outside delimiters, so a colon is a context bound */
  private def isInTypeDecl(pos: Int): Boolean = {
    @tailrec
    def iter(i: Int): Boolean = i >= 0 &&
      (tokens(i) match {
        case _: CloseDelim => iter(findOpenDelim(i) - 1)
        case _: OpenDelim | _: AtEOLorF | _: Semicolon => false
        case _: KwType => !prevNonTrivia(i).is[Dot]
        case _ => iter(i - 1)
      })
    iter(pos)
  }

  /** the index after the delimiter that closes the one at `pos`, or -1 */
  private def skipDelims(pos: Int): Int = {
    val end = findCloseDelim(pos)
    if (end < 0) end else end + 1
  }

  /** the index of the arrow after the parameters of a lambda at `pos`, or -1 */
  private def colonLambdaArrowAt(pos: Int): Int = {
    val end = tokens(pos) match {
      case _: Ident | _: Unquote | _: Underscore => pos + 1
      case _: LeftParen | _: LeftBracket => skipDelims(pos)
      case _ => -1
    }
    if (end < 0) end
    else {
      val arrow = nextNonHTriviaAt(end - 1)
      if (tokens(arrow).is[FunctionArrow]) arrow else -1
    }
  }

  /** whether an arrow follows the type at `pos`, as after a self type */
  private def isSelfTypeAt(pos: Int): Boolean = {
    def continuesAtEol(eolPos: Int): Boolean = {
      val prev = prevNonTriviaAt(eolPos)
      val next = nextNonTrivia(eolPos)
      !canEndStat(tokens(prev)) || isInfixOp(prev) || !mightStartStat(next) ||
      next.isSymbolicInfixOperator
    }
    @tailrec
    def iter(i: Int): Boolean = tokens(i) match {
      case _: RightArrow => true
      // no type starts with an empty clause, or with type parameters
      case _: LeftParen if nextNonTrivia(i).is[RightParen] => false
      case _: LeftBracket if i == pos => false
      case _: OpenDelim =>
        val end = skipDelims(i)
        end >= 0 && iter(end)
      case _: AtEOL => continuesAtEol(i) && iter(i + 1)
      case TypeIntro() | _: Dot | _: Hash | _: KwWith | _: KwType | _: HTrivia => iter(i + 1)
      case _ => false
    }
    iter(pos)
  }

  /** whether the arrow at `arrow` has its body, or a curried arrow, on its line */
  @tailrec
  private def hasBodySameLine(arrow: Int): Boolean = {
    val body = nextNonHTriviaAt(arrow)
    !tokens(body).is[AtEOLorF] && {
      val nextArrow = colonLambdaArrowAt(body)
      nextArrow < 0 || hasBodySameLine(nextArrow)
    }
  }

  /** whether `pos` starts a `case`, or a lambda that ends on its line */
  private def isColonLambdaSameLine(pos: Int): Boolean = tokens(pos).is[KwCase] || {
    val arrow = colonLambdaArrowAt(pos)
    arrow >= 0 && hasBodySameLine(arrow)
  }

  /**
   * true if a lambda follows `arrow` with its body on a later line. In parentheses, the scanner
   * must also emit an indent before that line, as it must for a lambda with one arrow
   * @param arrow
   *   the index of the arrow of a lambda start
   * @param regions
   *   the regions at `arrow`, the innermost first
   */
  private[parsers] def isCurriedLambdaAfter(arrow: Int, regions: List[SepRegion]): Boolean = {
    val nextArrow = colonLambdaArrowAt(nextNonHTriviaAt(arrow))
    nextArrow >= 0 && !hasBodySameLine(nextArrow) &&
    (regions match {
      // the body is the first token after the line end
      case (_: RegionParen) :: _ =>
        isIndented(regions, Tokens.countOf(countIndentAndNonTriviaIndex(nextAt(nextArrow, isHToken))))
      case _ => true
    })
  }

  /**
   * Returns true if the guard continues past its indented region that holds `pos`, as the first
   * line after the region shows
   * @param indent
   *   the indent of the region
   * @param regions
   *   the regions outside it, the guard's `RegionCaseGuard` first
   */
  @tailrec
  private def guardContinuesAfterIndent(pos: Int, indent: Int, regions: List[SepRegion]): Boolean =
    tokens(pos) match {
      case _: EOF | _: CloseDelim => false
      case _: OpenDelim =>
        val close = findCloseDelim(pos)
        close >= 0 && guardContinuesAfterIndent(close + 1, indent, regions)
      case _: AtEOL =>
        val packed = countIndentAndNonTriviaIndex(pos)
        val linePos = Tokens.indexOf(packed)
        val lineIndent = Tokens.countOf(packed)
        if (lineIndent < 0) true // an unknown indent cannot end the guard
        else if (lineIndent >= indent) guardContinuesAfterIndent(linePos, indent, regions)
        else {
          val cases = regions.drop(1) // the first is RegionCaseGuard
          val tok = tokens(linePos)
          // an enclosing guard ends here if it is deeper, or at this indent unless it continues
          if (tok.is[RightArrow]) findGuardIndent(cases, lineIndent) match {
            case (r: RegionCaseGuardIndent) :: rs => r.indent < lineIndent ||
              r.indent == lineIndent && guardContinuesAfterIndent(linePos + 1, r.indent, rs)
            case _ => true
          }
          else {
            val casesIndent = findIndent(cases)
            lineIndent >= casesIndent && {
              tok.is[Dot] ||
              // as in `getOutdentOnIndent`, a leading infix deeper than the guard stays in the region
              isLeadingInfixOp(linePos, lineIndent) && {
                val guard = regions.head
                (if (guard.indent < 0) lineIndent == casesIndent else lineIndent <= guard.indent) ||
                guardContinuesAfterIndent(linePos, indent, regions)
              }
            }
          }
        }
      case _ => guardContinuesAfterIndent(pos + 1, indent, regions)
    }

  @tailrec // find guard indent if it comes before a region at given indent or less
  private def findGuardIndent(regions: List[SepRegion], indent: Int): List[SepRegion] =
    dropDeferringRegions(regions) match {
      case rs @ r :: tail =>
        if (r.isInstanceOf[RegionCaseGuardIndent]) rs
        else if (r.indent <= indent &&
          (if (r.isIndented) r.indent < indent || findIndent(tail) != indent else r.indent >= 0))
          Nil
        else findGuardIndent(tail, indent)
      case _ => Nil
    }

  /* the index of the token that ends `cond` if the condition continues to it from `pos`, or -1;
   * as dotty's `followedByToken`, the scan stops at a statement outside braces */
  private def condEndAt(cond: RegionControlMaybeCond, pos: Int): Int = {
    @tailrec
    def iter(i: Int, braces: Int): Int = tokens(i) match {
      case _: Trivia => iter(i + 1, braces)
      case _: LeftBrace => iter(i + 1, braces + 1)
      case _: RightBrace => if (braces > 0) iter(i + 1, braces - 1) else -1
      case _: EOF | _: Xml.Start => -1
      case _ if braces > 0 => iter(i + 1, braces)
      case t if cond.isCondTerminatingToken(t) => i
      case _: StatBegKeyword | _: ModifierKeyword | _: CtrlKeyword | _: Semicolon => -1 // dotty's `stopScanTokens`
      case _ => iter(i + 1, braces)
    }
    iter(pos, 0)
  }

  /** Returns the kind of leading infix operator that starts a line at `pos`, if any */
  private def getLeadingInfix(pos: Int, indent: Int): LeadingInfix =
    if (dialect.allowInfixOperatorAfterNL && tokens(pos).isSymbolicInfixOperator)
      isLeadingInfixArg(pos + 1, indent)
    else LeadingInfix.No

  /** Returns true if the first token of a line, at `pos`, is an infix operator with an argument */
  private def isLeadingInfixOp(pos: Int, indent: Int): Boolean =
    (getLeadingInfix(pos, indent) eq LeadingInfix.Yes) && canEndExpr(prevNonTriviaAt(pos))

  private def isLeadingInfixArg(afterOpPos: Int, nextIndent: Int) = {
    // we don't check for pos to be within bounds since we would exit on EOF first
    @tailrec
    def iter(pos: Int, indent: Int, prevNoNL: Boolean): LeadingInfix = tokens(pos) match {
      case _: EOL => if (prevNoNL) iter(pos + 1, 0, false) else LeadingInfix.No
      case t: HSpace => iter(pos + 1, if (prevNoNL) indent else indent + t.len, prevNoNL)
      case c: CommentValue =>
        val commentIndent = multilineCommentIndent(c)
        iter(pos + 1, if (commentIndent < 0) indent else commentIndent, true)
      case _: CommentLike => iter(pos + 1, indent, true)
      case t =>
        if (!canBeLeadingInfixArg(t, pos)) LeadingInfix.No
        else if (indent >= 0 && indent < nextIndent) LeadingInfix.InvalidArg
        else LeadingInfix.Yes
    }
    tokens(afterOpPos) match {
      case _: EOL => iter(afterOpPos + 1, 0, false)
      case _: HSpace => iter(afterOpPos + 1, -1, true)
      case _: HTrivia => LeadingInfix.InvalidArg
      case _ => LeadingInfix.No
    }
  }

}

private[meta] object ScannerTokens {

  private sealed trait LeadingInfix

  private object LeadingInfix {
    object No extends LeadingInfix
    object Yes extends LeadingInfix
    object InvalidArg extends LeadingInfix
  }

  def apply(input: Input, treeType: Class[? <: Tree])(implicit
      dialect: Dialect,
      tokenize: Tokenize,
  ): ScannerTokens = {
    val tokens = tokenize(input, dialect).get
    new ScannerTokens(input, tokens, treeType)(tokens.finalDialect(dialect))
  }

  case class OutdentInfo(outdent: SepRegionIndented, regions: List[SepRegion], done: Boolean = false)

  val isHTriviaNoNL: Token => Boolean = {
    case t: CommentValue => !t.pos.hasNewlines
    case _: HTrivia => true
    case _ => false
  }

  def multilineCommentIndent(t: CommentValue): Int = {
    val str: String = t.value
    @tailrec
    def loop(idx: Int, indent: Int): Int =
      if (idx < 0) -1
      else str.charAt(idx) match {
        case '\n' | '\r' => indent
        case ' ' | '\t' => loop(idx - 1, indent + 1)
        case _ => loop(idx - 1, 0)
      }
    loop(str.length - 1, 0)
  }

  private def getEOLOffsetIn(tok: Token): Int = {
    val chars = tok.input.chars
    @tailrec
    def iter(i: Int): Int =
      if (i >= tok.end) tok.start
      else chars(i) match {
        case '\n' | '\r' => i
        case _ => iter(i + 1)
      }
    iter(tok.start)
  }

  @tailrec
  private def dropWhile(regions: List[SepRegion])(f: SepRegion => Boolean): List[SepRegion] =
    regions match {
      case head :: tail => if (f(head)) dropWhile(tail)(f) else regions
      case _ => Nil
    }

  // a control-region terminating token closes nested regions as well, like a closing delim
  private def dropControl(token: Token, regions: List[SepRegion]): List[SepRegion] = {
    @tailrec
    def iter(rs: List[SepRegion]): List[SepRegion] = rs match {
      case (r: RegionControl) :: _ if r.isTerminatingToken(token) => rs
      case Nil | (_: RegionDelimNonIndented | _: RegionFor) :: _ => Nil
      case _ :: xs => iter(xs)
    }
    iter(regions)
  }

  /** RegionFor (or its delim) if within enumerators, or null */
  @tailrec
  private def getRegionFor(regions: List[SepRegion]): SepRegion = regions match {
    case (r: RegionFor) :: _ => r
    case (r: RegionDelim) :: rs => if (rs.headOrNull.isInstanceOf[RegionFor]) r else null
    case Nil | (_: SepRegionIndented | _: RegionIf | _: RegionCaseExpr) :: _ => null
    case _ :: rs => getRegionFor(rs)
  }

  @tailrec
  private def dropRegionLine(regions: List[SepRegion]): List[SepRegion] = regions match {
    case (_: RegionLine) :: rs => dropRegionLine(rs)
    case _ => regions
  }

  @tailrec
  private def dropRegionLine(indent: Int, regions: List[SepRegion]): List[SepRegion] = regions match {
    case (r: RegionLine) :: rs if r.indent >= indent => dropRegionLine(indent, rs)
    case _ => regions
  }

  /** Returns the last token of a chain that ends with a null `next` */
  @tailrec
  private def lastRef(ref: TokenRef): TokenRef = if (ref.next eq null) ref else lastRef(ref.next)

  /**
   * Returns the regions from the enclosing case body if every region inside it is deferring and
   * `token` does not continue any of their constructs, or null
   */
  @tailrec
  private def enclosingCaseBody(regions: List[SepRegion], token: Token): List[SepRegion] =
    regions match {
      case (_: RegionCaseBody) :: _ => regions
      case (r: RegionDeferring) :: rs => r match {
          case r: RegionControl if r.isTerminatingToken(token) => null
          case _ => enclosingCaseBody(rs, token)
        }
      case _ => null
    }

  @tailrec
  private def enclosingCaseOrEnumBody(regions: List[SepRegion]): List[SepRegion] = regions match {
    case (_: RegionCaseBody) :: _ | (_: RegionDelim) :: RegionEnumBody :: _ => regions
    case (_: RegionDeferring | _: RegionColonLambda) :: rs => enclosingCaseOrEnumBody(rs)
    case _ => null
  }

  /** Returns regions for next statement after same-line catch handler, or null otherwise */
  private def afterCatchSameLine(regions: List[SepRegion]): List[SepRegion] = {
    @tailrec
    def iter(rs: List[SepRegion]): List[SepRegion] = rs match {
      case (RegionThen | RegionTry) :: xs => iter(xs)
      case (_: RegionCaseBody) :: (_: RegionCatchSameLine) :: RegionTry :: xs => iter(xs)
      case _ => rs
    }
    dropDeferringRegions(regions) match {
      case (_: RegionCatchSameLine) :: RegionTry :: rs => iter(rs)
      case _ => null
    }
  }

  @inline
  private def isInCatchSameLine(rs: List[SepRegion]): Boolean =
    isAtCatchSameLine(dropDeferringRegions(rs))

  /** Returns true if regions start with a same-line catch handler */
  @inline
  def isAtCatchSameLine(rs: List[SepRegion]): Boolean = isCatchSameLine(rs.headOrNull)

  @inline
  private def isCatchSameLine(region: SepRegion): Boolean = region.isInstanceOf[RegionCatchSameLine]

  /** Returns `regions` without their innermost deferring regions. */
  @tailrec
  private def dropDeferringRegions(regions: List[SepRegion]): List[SepRegion] = regions match {
    case (_: RegionDeferring) :: rs => dropDeferringRegions(rs)
    case _ => regions
  }

  /**
   * Returns true if a line at `indent` is deeper than the indentation that encloses it. `regions`
   * are the regions at the line's end, without the line's own region.
   */
  @tailrec
  private[parsers] def isDeeperLine(regions: List[SepRegion], indent: Int): Boolean =
    regions match {
      case r :: rs =>
        if (r.width >= 0) r.width < indent
        else r.isInstanceOf[RegionDeferring] && isDeeperLine(rs, indent)
      case Nil => true // at the top level
    }

  private def findIndent(sepRegions: List[SepRegion]): Int = sepRegions.findOrNull(_.indent >= 0)
    .nnFold(0)(_.indent)

  @inline
  private def isIndented(sepRegions: List[SepRegion], curIndent: Int): Boolean =
    findIndent(sepRegions) < curIndent

  private def findWidth(sepRegions: List[SepRegion]): Int = sepRegions.findOrNull(_.width >= 0)
    .nnFold(0)(_.width)

  /**
   * Returns the width that the indent of a leading infix line inside a condition must exceed
   * @param lineIndent
   *   the indent of the condition's first line
   * @param regions
   *   the regions outside the condition
   */
  private def findCondWidth(lineIndent: Int, regions: List[SepRegion]): Int = regions match {
    // spec: a region in parentheses takes the enclosing width, unless `(` ends its line
    // spec: a continuation line does not open a region
    case (r: RegionParen) :: rs if r.indent < 0 =>
      rs.findOrNull(x => x.width >= 0 && !x.isInstanceOf[RegionLine]).nnFold(0)(_.width)
    case _ => lineIndent
  }

  @inline
  private def exceedsWidth(sepRegions: List[SepRegion], curIndent: Int): Boolean =
    findWidth(sepRegions) < curIndent

  @inline
  private def exceedsWidthOrIndent(rs: List[SepRegion], indent: Int, useIndent: Boolean): Boolean =
    if (useIndent) isIndented(rs, indent) else exceedsWidth(rs, indent)

  /** Sets width of the braces around the current statement, if unset */
  @tailrec
  private def setBraceWidth(regions: List[SepRegion], prev: Token, width: Int): Unit = regions match {
    // the block of a keyword at the end of this line starts on the next line
    case (r: RegionControl) :: rs if r.isControlKeyword(prev) => setBraceWidth(rs, prev, width)
    case (r: RegionBrace) :: _ => if (r.widthValue < 0) r.widthValue = width
    case (_: RegionDelimNonIndented | _: RegionControlCond) :: _ => setOuterBracesWidth(regions)
    case (_: SepRegionIndented | _: RegionCaseExpr | RegionForOther) :: _ =>
    case _ :: rs => setBraceWidth(rs, prev, width)
    case Nil =>
  }

  /** Inside delims or cond, the width is borrowed from an outer region (see [[setBraceWidth]]) */
  @tailrec
  private def setOuterBracesWidth(regions: List[SepRegion]): Unit = regions match {
    case (r: RegionBrace) :: rs => if (r.widthValue < 0) {
        r.widthValue = findWidth(rs)
        setOuterBracesWidth(rs)
      }
    case (_: RegionCaseExpr | _: RegionIndent) :: _ | Nil =>
    case _ :: rs => setOuterBracesWidth(rs)
  }

  private def withBody(rc: RegionControlMaybeCond, rs: List[SepRegion]): List[SepRegion] =
    rc.asBody() ?:: rs

  @tailrec
  private def inParens(regions: List[SepRegion]): Boolean = regions.nonEmpty &&
    (regions.head match {
      case r: RegionDelimNonIndented => r.isInstanceOf[RegionParen]
      case _ => inParens(regions.tail)
    })

}
