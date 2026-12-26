package scala.meta
package internal
package parsers

import org.scalameta.*
import org.scalameta.invariants.InvariantFailedException
import scala.meta.TokenImplicits.*
import scala.meta.inputs.*
import scala.meta.internal.NullableOps.*
import scala.meta.internal.parsers.Absolutize.*
import scala.meta.internal.parsers.Location.*
import scala.meta.internal.prettyprinters.TreeSyntacticGroup as TSG
import scala.meta.internal.tokenizers.DedentedString
import scala.meta.internal.trees.*
import scala.meta.parsers.*
import scala.meta.tokens.*
import scala.meta.tokens.Token.*
import scala.meta.trees.Origin

import scala.annotation.{nowarn, tailrec}
import scala.collection.immutable.*
import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import scala.language.implicitConversions
import scala.reflect.{ClassTag, classTag}
import scala.util.{Success, Try}

final class ScalametaParser private (scannerTokens: ScannerTokens, originDialect: Dialect)(implicit
    options: ParserOptions,
) {
  parser =>

  import ScalametaParser.*
  import ScannerTokens.*
  import scannerTokens.*

  /* ------------- NESTED CONTEXT OBJECTS ----------------------------------------- */
  // must all be parser-specific, to avoid sharing state with other parsers
  private object QuotedSpliceContext extends NestedContext
  private object PatternContext extends NestedContext
  private object ReturnTypeContext extends NestedContext
  private object TypeBracketsContext extends NestedContext
  private object PatternTypeContext extends NestedContext
  private object ExtensionSigContext extends NestedContext
  private object GivenSigContext extends NestedContext
  private object TemplateOwnerContext extends NestedContextWithOwner[TemplateOwner](OwnedByObject)

  /* ------------- PARSER ENTRY POINTS -------------------------------------------- */

  private def parseRule[T <: Tree](rule: this.type => T): T = {
    // NOTE: can't require in.tokenPos to be at -1, because TokIterator auto-rewinds when created
    // require(in.tokenPos == -1 && debug(in.tokenPos))
    accept[BOF]
    parseRuleAfterBOF(rule(this))
  }

  private def parseRuleAfterBOF[T <: Tree](rule: => T): T = {
    val start = prevIndex
    val t = rule
    // NOTE: can't have prevTokenPos here
    // because we need to subsume all the trailing trivia
    val end = currIndex
    accept[EOF]
    atPos(start, end)(t)
  }

  // Entry points for Parse[T]
  def parseStat(): Stat = if (dialect.allowUnquotes) quasiquoteStat() else entrypointStat()

  def parseTerm(): Term = if (dialect.allowUnquotes) quasiquoteExpr() else entrypointExpr()

  def parseUnquoteTerm(): Term = unquoteExpr()

  def parseTermParam(): Term.Param =
    if (dialect.allowUnquotes) quasiquoteTermParam() else entrypointTermParam()

  def parseType(): Type = if (dialect.allowUnquotes) quasiquoteType() else entrypointType()

  def parseTypeParam(): Type.Param =
    if (dialect.allowUnquotes) quasiquoteTypeParam() else entrypointTypeParam()

  def parsePat(): Pat = if (dialect.allowUnquotes) quasiquotePattern() else entrypointPattern()

  def parseUnquotePat(): Pat = unquotePattern()

  def parseCase(): Case = if (dialect.allowUnquotes) quasiquoteCase() else entrypointCase()

  def parseCtor(): Ctor = if (dialect.allowUnquotes) quasiquoteCtor() else entrypointCtor()

  def parseInit(): Init = if (dialect.allowUnquotes) quasiquoteInit() else entrypointInit()

  def parseSelf(): Self = if (dialect.allowUnquotes) quasiquoteSelf() else entrypointSelf()

  def parseTemplate(): Template =
    if (dialect.allowUnquotes) quasiquoteTemplate() else entrypointTemplate()

  def parseMod(): Mod = if (dialect.allowUnquotes) quasiquoteModifier() else entrypointModifier()

  def parseEnumerator(): Enumerator =
    if (dialect.allowUnquotes) quasiquoteEnumerator() else entrypointEnumerator()

  def parseImporter(): Importer =
    if (dialect.allowUnquotes) quasiquoteImporter() else entrypointImporter()

  def parseImportee(): Importee =
    if (dialect.allowUnquotes) quasiquoteImportee() else entrypointImportee()

  def parseSource(): Source = parseSourceImpl()

  private def parseSourceImpl(): Source =
    if (dialect.allowUnquotes) quasiquoteSource() else entrypointSource()

  def parseAmmonite(): MultiSource = entryPointAmmonite()

  def entryPointAmmonite(): MultiSource = {
    assert(input.isInstanceOf[Input.Ammonite], s"Expected Input.Ammonite, not ${input.getClass}")
    val builder = List.newBuilder[Source]

    doWhile(builder += parseRuleAfterBOF(parseSourceImpl()))(currToken match {
      case t: EOF if t.end < input.chars.length =>
        in.next()
        accept[At]
        accept[BOF]
        true
      case _ => false
    })
    MultiSource(builder.result())
  }

  /* ------------- TOKEN STREAM HELPERS -------------------------------------------- */

  @inline
  private def nextIfColonIndent(): Boolean = at[Colon] && nextIfIndentAhead()
  @inline
  private def nextIfIndentAhead(): Boolean = tryAhead[Indentation.Indent]

  /* ------------- PARSER-SPECIFIC TOKENS -------------------------------------------- */

  var in: TokenIterator = LazyTokenIterator(scannerTokens)

  @inline
  def currIndex = in.currIndex
  @inline
  def prevIndex = in.prevIndex
  @inline
  def currToken = in.currToken
  @inline
  def prevToken = in.prevToken
  @inline
  def peekIndex = in.peekIndex
  @inline
  def peekToken = in.peekToken

  @inline
  def inRegionParen: Boolean = in.currRegions match {
    case (_: RegionParen) :: _ => true
    case _ => false
  }

  /** whether the scanner opens a lambda argument after the current colon */
  private def isColonLambdaAhead: Boolean = in.peekRegions match {
    case (_: RegionColonLambda) :: _ => true
    case _ => false
  }

  def next() = {
    in.next()
    val regions = if (statIndents eq null) null else in.currRegions
    if (regions ne lastRegions) recordStatIndent(regions)
    currToken match {
      case t: Invalid => reporter.syntaxError(t.error, at = t)
      case _ =>
    }
  }

  def nextTwice() = {
    next()
    next()
  }

  @inline
  private def nextIf(cond: Boolean): Boolean = {
    if (cond) next()
    cond
  }

  /* ------------- PARSER COMMON -------------------------------------------- */

  /**
   * Scoping operator used to temporarily look into the future. Backs up token iterator before
   * evaluating a block and restores it after.
   */
  @inline
  final def ahead[T](body: => T): T = tryParseIf(next(body))(_ => false)

  @inline
  private def tryAhead[T: ClassTag]: Boolean = nextIf(peek[T])
  @inline
  private def tryAhead[A: ClassTag, B: ClassTag]: Boolean = nextIf(peek[A, B])

  @inline
  private def tryAheadNot[T: ClassTag]: Boolean = nextIf(!peek[T])

  private def unreachable(debuggees: Map[String, Any]): Nothing = UnreachableError.raise(debuggees)
  private def unreachable(tok: Token): Nothing = unreachable(Map("token" -> tok))
  private def unreachable: Nothing = unreachable(Map.empty[String, Any])

  private def tryAhead(cond: => Boolean): Boolean = tryParseIf(next(cond))(identity)

  private def tryParseIf[A](bodyFunc: => A)(isOK: A => Boolean): A = {
    val forked = in.fork
    val termStack = TermInfixContext.stack
    val patStack = PatInfixContext.stack
    val typeStack = TypeInfixContext.stack
    var ok = false
    try {
      val body = bodyFunc
      ok = isOK(body)
      body
    } finally if (!ok) {
        in = forked
        TermInfixContext.stack = termStack
        PatInfixContext.stack = patStack
        TypeInfixContext.stack = typeStack
      }
  }

  private def tryParseOpt[A](bodyFunc: => Option[A]): Option[A] = tryParseIf(bodyFunc)(_.isDefined)
  private def tryParse[A >: Null <: AnyRef](bodyFunc: => A): A = tryParseIf(bodyFunc)(_ ne null)
  private def tryParseTry[A >: Null <: AnyRef](bodyFunc: => A): A = tryParse(tryOr(bodyFunc)(null))

  private def tryOr[A](bodyFunc: => A)(orElse: A): A = Try(bodyFunc).getOrElse(orElse)

  private def tryAhead[A >: Null <: AnyRef](bodyFunc: => A): A = tryParse(next(bodyFunc))

  /** evaluate block after shifting next */
  @inline
  private def next[T](body: => T): T = {
    next()
    body
  }

  @inline
  private def nextAfter[T](body: T): T = next(body)

  @inline
  final def inParens[T](body: => T): T = {
    accept[LeftParen]
    inParensAfterOpen(body)
  }

  @inline
  final def inParensOr[T](body: => T)(ifEmpty: => T): T = {
    accept[LeftParen]
    inParensAfterOpenOr(body)(ifEmpty)
  }

  @inline
  private def inParensOnOpen[T](body: => T): T = {
    next()
    inParensAfterOpen(body)
  }

  @inline
  private def inParensOnOpenOr[T](body: => T)(ifEmpty: => T): T = {
    next()
    inParensAfterOpenOr(body)(ifEmpty)
  }

  @inline
  private def inParensAfterOpen[T](body: T): T = {
    acceptAfterOptNL[RightParen]
    body
  }

  @inline
  private def inParensAfterOpenOr[T](body: => T)(ifEmpty: => T): T =
    if (acceptOpt[RightParen]) ifEmpty else inParensAfterOpen(body)

  @inline
  final def inBraces[T](body: => T): T = inBracesOr(body)(syntaxErrorExpected[LeftBrace])

  @inline
  final def inBracesOr[T](body: => T)(ifEmpty: => T): T = {
    newLineOpt()
    if (acceptOpt[LeftBrace]) inBracesAfterOpen(body) else ifEmpty
  }

  @inline
  private def inBracesOnOpen[T](body: => T): T = {
    next()
    inBracesAfterOpen(body)
  }

  @inline
  private def inBracesAfterOpen[T](body: T): T = {
    acceptAfterOptNL[RightBrace]
    body
  }

  @inline
  final def indented[T](body: => T): T = {
    accept[Indentation.Indent]
    indentedAfterOpen(body)
  }

  @inline
  private def indentedOnOpen[T](body: => T): T = {
    next()
    indentedAfterOpen(body)
  }

  @inline
  private def indentedAfterOpen[T](body: T): T = {
    acceptAfterOptNL[Indentation.Outdent]
    body
  }

  private def indentedOr[T](body: => T)(orElse: => T): T =
    if (acceptOpt[Indentation.Indent]) indentedAfterOpen(body) else orElse
  @inline
  private def maybeIndented[T](body: => T): T = indentedOr(body)(body)

  @inline
  final def inBracesOrNil[T](body: => List[T]): List[T] = inBracesOr(body)(Nil)
  @inline
  final def dropAnyBraces[T](body: => T): T = inBracesOr(body)(body)

  @inline
  final def inBrackets[T](body: => T): T = {
    accept[LeftBracket]
    inBracketsAfterOpen(body)
  }

  @inline
  private def inBracketsOnOpen[T](body: => T): T = {
    next()
    inBracketsAfterOpen(body)
  }

  @inline
  private def inBracketsAfterOpen[T](body: T): T = {
    accept[RightBracket]
    body
  }

  private def typeClauseInBrackets[A <: Tree: AstInfo: ClassTag, B <: Tree: AstInfo](
      part: => A,
      f: List[A] => B,
  ): B = TypeBracketsContext.within(autoPos(inBrackets(commaSeparated(part).reduceWith(f))))

  /* ------------- POSITION HANDLING ------------------------------------------- */

  case object AutoPos extends Pos {
    def begIndex = currEmptyIndex
    def endIndex = prevIndex
  }

  // a body without a delimiter starts right after the token before it
  case object AfterPrevPos extends StartPos {
    def begIndex = prevIndex + 1
  }

  implicit def optionTreeToPos(tree: Option[Tree]): Pos = tree.fold[Pos](AutoPos)(treeToTreePos)
  implicit def modsToPos(mods: List[Mod]): Pos =
    if (mods.isEmpty) AutoPos else treeToTreePos(mods.head)

  def atPos[T <: Tree](start: StartPos, end: EndPos)(body: => T): T =
    atPos(start.begIndex, end)(body)
  def atPosIf[T >: Null <: Tree](start: StartPos, end: EndPos)(body: => T): T =
    atPosIf[T](start.begIndex, end)(body)
  def atPosOpt[T <: Tree](start: StartPos, end: EndPos)(body: => T): T =
    atPosOpt(start.begIndex, end)(body)

  @inline
  def atPos[T <: Tree](start: Int, end: EndPos)(body: T): T =
    atPosWithBody(start, body, end.endIndex)

  def atPosIf[T >: Null <: Tree](start: Int, end: EndPos)(body: T): T =
    if (body eq null) null else atPos(start, end)(body)

  def atPosOpt[T <: Tree](start: Int, end: EndPos)(body: T): T = body.origin match {
    case o: Origin.Parsed if o.source eq originSource => body
    case _ => atPos(start, end)(body)
  }

  def atPos[T <: Tree](pos: Int)(body: => T): T = atPosWithBody(pos, body, pos)
  def atCurPos[T <: Tree](body: => T): T = atPos(currIndex)(body)
  def atCurPosNext[T <: Tree](body: => T): T = nextAfter(atCurPos(body))

  def atPosEmpty[T <: Tree](pos: Int)(body: => T): T = atPosWithBody(pos, body, pos - 1)
  def atPosEmpty[T <: Tree](pos: StartPos)(body: => T): T = atPosEmpty(pos.begIndex)(body)
  def atCurPosEmpty[T <: Tree](body: => T): T = atPosEmpty(currEmptyIndex)(body)
  def atCurPosEmptyNext[T <: Tree](body: => T): T = nextAfter(atCurPosEmpty(body))

  /** Returns the index to insert a possibly empty tree after the previous tree. */
  private def currEmptyIndex: Int = currToken match {
    case _: Indentation.Outdent =>
      val end =
        if (prevIsOutdent()) prevIndex + 1 // the previous region ends at its outdent
        else nextNonHTriviaAt(prevIndex) // skip attached comments
      prevNonWhitespaceAt(end) + 1
    case _ => currIndex
  }

  // the caller's dialect; a client compares it with its own to reuse the text and the tokens
  private val originSource = Origin.ParsedSource(input, tokens)(originDialect)

  private def asOrigin(beg: Int, end: Int): Origin = Origin.Parsed(originSource, beg, end)
  private def asOrigin(idx: Int): Origin = asOrigin(idx, idx + 1)

  private def asString(token: Token, origin: Origin): Lit.String = Lit.String._ctor(
    origin = origin,
    value = if (dialect.allowUnquotes) token.text.replace("$$", "$") else token.text,
  )

  /** Returns the quasi at the unquote's position, by which the macro finds the quasi's value. */
  private def unquoteAsString(token: CommentUnquote): Lit.String = unquoteAt[Lit.String](-1, token)

  private def asComment(parts: List[Lit.String], origin: Origin, lastIdx: Int): Tree.Comment = {
    val newlinesAfter = Tokens.countOf(tokens.newlinesAfter(lastIdx))
    Tree.Comment._ctor(origin = origin, parts = parts, newlinesAfter = newlinesAfter)
  }

  private def asComment(token: Token, idx: Int): Tree.Comment = {
    val origin = asOrigin(idx)
    val parts = token match {
      case t: CommentWithUnquotes => t.tokens.map {
          case u: CommentUnquote => unquoteAsString(u)
          case p => asString(p, origin)
        }
      case _ => asString(token, origin) :: Nil
    }
    asComment(parts, origin, idx)
  }

  private def concatComments(one: Tree.Comments, two: Tree.Comments): Tree.Comments =
    if (null eq one) two
    else if (null eq two) one
    else {
      val origin = asOrigin(one.begTokenIdx, two.endTokenIdx)
      val values = one.values ::: two.values
      Tree.Comments._ctor(origin = origin, values = values, newlinesBefore = one.newlinesBefore)
    }

  private def prependBegComment(tree: Tree, tc: Tree.Comments): Unit = if (tc ne null) {
    val own = tree.begCommentOrNull
    if (own ne tc) tree.privateSetBegComment(Some(concatComments(tc, own)))
  }

  private def prependBegCommentFrom(tree: Tree, other: Tree): Unit = other.begComment match {
    case tcOpt @ Some(tc) =>
      val own = tree.begCommentOrNull
      if (own ne tc) tree
        .privateSetBegComment(if (own eq null) tcOpt else Some(concatComments(tc, own)))
    case _ =>
  }

  private def appendEndComment(tree: Tree, tc: Tree.Comments): Unit = if (tc ne null) {
    val own = tree.endCommentOrNull
    if (own ne tc) tree.privateSetEndComment(Some(concatComments(own, tc)))
  }

  private def appendEndCommentFrom(tree: Tree, other: Tree): Unit = other.endComment match {
    case tcOpt @ Some(tc) =>
      val own = tree.endCommentOrNull
      if (own ne tc) tree
        .privateSetEndComment(if (own eq null) tcOpt else Some(concatComments(own, tc)))
    case _ =>
  }

  private def asComments(values: collection.Seq[Tree.Comment]): Tree.Comments =
    if ((values eq null) || values.isEmpty) null
    else {
      val beg = values.head.begTokenIdx
      val origin = asOrigin(beg, values.last.endTokenIdx)
      val newlinesBefore = Tokens.countOf(tokens.newlinesBefore(beg))
      Tree.Comments._ctor(origin = origin, values = values.toList, newlinesBefore = newlinesBefore)
    }

  def atPosWithBody[T <: Tree](startPos: Int, body: T, endPos: Int): T = {
    var start = startPos
    var endExcl = startPos
    if (endPos >= startPos) {
      // only the tree of the whole input, which starts at BOF, ends at EOF
      val lastIdx = if (tokens(endPos).is[EOF] && !tokens(startPos).is[BOF]) endPos - 1 else endPos
      val nonSpaceEnd = tokens.rskipIf(isWhitespace, lastIdx, startPos - 1)
      if (nonSpaceEnd < startPos) endExcl = if (lastIdx == startPos) lastIdx else lastIdx + 1
      else {
        val firstNonTrivia = tokens.skipIf(isTrivia, startPos, lastIdx + 1)
        if (firstNonTrivia > lastIdx) endExcl = nonSpaceEnd + 1
        else {
          start = firstNonTrivia
          endExcl =
            if (!tokens(nonSpaceEnd).is[CommentLike]) nonSpaceEnd + 1
            else {
              val end = tokens.rskipIf(isHTrivia, nonSpaceEnd - 1, firstNonTrivia)
              (if (tokens(end).is[AtEOLorF]) nonSpaceEnd else end) + 1
            }
        }
      }
    }
    // the tree already spans these tokens, so its comments are in place too
    body.origin match {
      case o: Origin.Parsed
          if (o.source eq originSource) && o.begTokenIdx == start && o.endTokenIdx == endExcl =>
        return body
      case _ =>
    }
    val origin = asOrigin(start, endExcl)

    // the tree's comments, kept when unchanged; without capture, the tree has none
    var begCommentSource = if (options.captureComments) body.begComment else None
    var endCommentSource = if (options.captureComments) body.endComment else None

    var begComment: Tree.Comments = begCommentSource.orNull
    var endComment: Tree.Comments = endCommentSource.orNull
    if (options.captureComments && !body.hasComments && (endExcl > start || body.is[Source])) { // an empty tree has no comment beside it
      val bodyBegToken = tokens(start)
      val bodyEndToken = tokens(endExcl - 1)

      // we don't use comments attributed to a child
      // a child that starts before the tree, such as a clause's `implicit`, keeps its own
      childSpan.reset(start)
      body.foreachChild(childSpan)
      val minChild = childSpan.minChild
      val minChildBeg = childSpan.minChildBeg
      val maxChild = childSpan.maxChild
      val maxChildEnd = childSpan.maxChildEnd

      val bodyIsBlock = body.is[Tree.Block]

      begComment =
        if (bodyBegToken.start < minChildBeg) leadingComments(body, start)
        else if (!bodyIsBlock) {
          begCommentSource = minChild.begComment
          begCommentSource.orNull
        }
        // braceless: the scan starts at the token that opens it, or before its first child's comments
        else leadingComments(body, prevNonTriviaAt(start - 1) + 1, minChild)

      endComment =
        if (bodyEndToken.end > maxChildEnd) body match {
          case b: Case if b.body eq maxChild => // body in parens, or before a `;`
            // skip the comments already attached to the body's last descendants
            appendTrailingComments(maxChild, endExcl.max(endOfComments(maxChild)), detached = false)
            null // printer may drop parens, so move comments to case body
          case _ => trailingComments(endExcl)
        }
        else if (bodyIsBlock || body.is[Case]) null // let the child own it
        else maxChild.endComment match {
          // the child keeps the comments inside its delimiters, and the ones after them trail us
          case Some(c) if c.endTokenIdx < maxChild.endTokenIdx => trailingComments(endExcl)
          case x =>
            endCommentSource = x
            x.orNull
        }

      body match {
        case _: Quasi => // an unquoted tree has no parts to read
        // a modifier takes the comments after it that the next one leaves
        case _: Stat.WithMods | _: Member.Param | _: Ctor.Primary | _: Term.MatchLike =>
          var after: Tree = null // right after the modifiers, it takes the comments it leads
          var mods = body match {
            case b: Stat.WithMods => b.mods
            case b: Member.Param =>
              after = b.name
              b.mods.dropWhile(_.begTokenIdx < start) // the clause's `implicit` or `using`
            case b: Ctor.Primary =>
              after = b.paramClauses.headOrNull
              b.mods
            case b: Term.MatchLike =>
              after = b.expr
              b.mods
          }
          while (mods.nonEmpty) {
            val bound = mods.tail match {
              case next :: _ => begOfComments(next)
              case Nil => if (after eq null) Int.MaxValue else begOfComments(after)
            }
            val mod = mods.head
            if (!mod.is[Quasi]) appendTrailingComments(mod, bound = bound, pastBlank = true)
            // an unquoted modifier is replaced, so the comments after the last one lead the tree
            else if (mods.tail.isEmpty) {
              val from = endOfComments(mod)
              val tc = trailingComments(from, detached = true, pastBlank = true)
              begComment = concatComments(begComment, tc)
            }
            mods = mods.tail
          }
        case b: Pat.Bind => appendTrailingComments(b.lhs, pastBlank = true)
        case b: Pat.Alternative => appendTrailingComments(b.lhs, pastBlank = true)
        // the comments between a quote or a splice and what follows it lead the whole macro
        case _: Term.QuotedMacroLike | _: Term.SplicedMacroLike
            if bodyBegToken.start < minChildBeg =>
          val next = nextNonTriviaAt(start)
          begComment = concatComments(begComment, commentsAmong(start + 1, next))
          if (minChild.begTokenIdx == next) minChild.privateSetBegComment(None)
        case _ =>
      }

      // parents and enum cases have no enclosure: the next one leads the comments after a blank
      body match {
        case b: Template =>
          leadNextElems(b.inits)
          leadNextElems(b.derives)
        case b: Defn.RepeatedEnumCase => leadNextElems(b.cases)
        case b: Defn.EnumCase => leadNextElems(b.inits)
        case b: Type.Bounds => leadNextElems(b.context)
        case _ =>
      }

      // an enclosure with elements: a block, a clause, a tuple
      val bodyElems = body match {
        case _: Quasi => Nil
        case b: Term.QuotedMacroType => b.tpe match {
            case tpe: Type.Block => tpe.allElems
            case tpe => tpe :: Nil
          }
        case b: Tree.Block => b.allElems
        case b: Member.Tuple => b.args
        case b: Member.SyntaxValuesClause => b.values
        case _ => Nil
      }
      if (bodyElems.nonEmpty) {
        /* - First element: include all comments before it.
         * - Between elements: add detached comments before blank line to first, rest to second.
         * - Last element: include all comments after it. */
        var prev: Tree = null
        var elems = bodyElems
        while (elems.nonEmpty) {
          val next = elems.head
          val bound = begOfComments(next)
          // an empty enclosure holds the comments inside it, so the next element takes those after it
          val afterEmpty = (prev ne null) &&
            (prev.endComment match {
              case Some(c) => c.endTokenIdx < prev.endTokenIdx
              case _ => false
            })
          def from =
            if (prev ne null) appendTrailingComments(prev, pastParens(endOfComments(prev)), bound)
            // the element took the comments before our opening delimiter
            else if (bound < start && bodyBegToken.is[OpenDelim]) bound
            else {
              val prevIdx = tokens.rskipIf(isTrivia, bound - 1, prevNonTriviaAt(start - 1))
              // the scan starts at BOF, which counts as the start of a line
              val end = if (tokens.getOrNull(prevIdx).isInstanceOf[BOF]) prevIdx - 1 else prevIdx
              // skip the comments that the trailing scan of the tree before took
              if (endsTree(end, next)) trailingCommentsEnd(end + 1) else end + 1
            }
          prependBegComment(
            next,
            if (afterEmpty) commentsAmong(prev.endTokenIdx, bound)
            else trailingComments(from, bound, detached = true, pastBlank = true),
          )
          prev = next
          elems = elems.tail
        }
        val lastBound = if (bodyEndToken.is[CloseDelim]) endExcl - 1 else endPos + 1
        appendTrailingComments(prev, pastParens(endOfComments(prev)), lastBound, pastBlank = true)
      }

      if (maxChild eq null) {
        if ((bodyIsBlock || body.isAny[Member.SyntaxValuesClause, Lit.Unit]) &&
          bodyBegToken.is[OpenDelim]) {
          /* an empty enclosure in parens or braces keeps the comments inside its delimiters,
           * over the ones after them: those go to a parent that ends there, and are lost
           * without one */
          val inside = commentsAfter(start)
          if (inside ne null) endComment = inside
        } else if (!bodyIsBlock && endExcl - start > 1) // a literal with its unary operator, `_*`
          endComment = concatComments(commentsAfter(start), endComment)
        else if (bodyIsBlock && (endComment eq null)) // an empty braceless block
          endComment = trailingComments(start, endExcl, detached = true, pastBlank = true)
      }
      // no child takes a comment among the tokens that end the tree, such as `.type` or `: _*`
      else if (bodyElems.isEmpty && bodyEndToken.end > maxChildEnd)
        endComment = concatComments(commentsAmong(endOfComments(maxChild), endExcl - 1), endComment)
    }

    body.privateSetOrigin(
      origin = origin,
      begComment =
        if (begComment eq begCommentSource.orNull) begCommentSource else Option(begComment),
      endComment =
        if (endComment eq endCommentSource.orNull) endCommentSource else Option(endComment),
    )
    body
  }

  private val childSpan = new ScalametaParser.ChildSpan

  // the comments among the tokens in [from, until)
  private def commentsAmong(from: Int, until: Int): Tree.Comments = {
    trailingBuf.clear()
    var idx = from
    while (idx < until) {
      appendComment(trailingBuf, idx)
      idx += 1
    }
    asComments(trailingBuf)
  }

  // the comments after the token at `idx`, attached and detached
  private def commentsAfter(idx: Int): Tree.Comments = {
    val inner = trailingComments(idx + 1)
    val from = if (inner eq null) idx + 1 else inner.endTokenIdx
    concatComments(inner, trailingComments(from, detached = true, pastBlank = true))
  }

  /** Sets `group` on the last descendants of the tree that hold `old`. */
  private def shareEndComment(tree: Tree, old: Tree.Comments, group: Option[Tree.Comments]): Unit =
    if (!tree.is[Quasi]) {
      val end = tree.endTokenIdx
      val endsWithTree: Tree => Boolean = t => t.endTokenIdx == end && t.begTokenIdx < end
      var child = tree.findChild(endsWithTree)
      while ((null ne child) && !child.is[Quasi] && (child.endCommentOrNull eq old)) {
        child.privateSetEndComment(group)
        child = child.findChild(endsWithTree)
      }
    }

  /**
   * Returns the end comments of the tree after the paren at `rpPos`, and removes them from the tree
   * and from its last descendants.
   */
  private def getEndCommentsAfterParen(tree: Tree, rpPos: Int): Tree.Comments =
    tree.endComment match {
      case Some(c) if c.values.last.begTokenIdx > rpPos =>
        val (inner, after) = c.values.span(_.begTokenIdx <= rpPos)
        val group = Option(asComments(inner))
        shareEndComment(tree, c, group)
        tree.privateSetEndComment(group)
        asComments(after)
      case _ => null
    }

  private def begOfComments(tree: Tree): Int = tree.begComment.getOrElse(tree).begTokenIdx
  // the token after the tree and the end comments of its last descendants
  private def endOfComments(tree: Tree): Int = endOfCommentsFinder.compute(tree)
  private val endOfCommentsFinder = new ScalametaParser.EndOfComments(tokens)

  /** the index past the parens outside the tree that ends at `idx` */
  @tailrec
  private def pastParens(idx: Int): Int = {
    val next = tokens.skipIf(isWhitespace, idx)
    if (tokens.getOrNull(next).isInstanceOf[RightParen]) pastParens(next + 1) else idx
  }

  // the tree takes the detached comments after it, up to `bound`
  private def appendTrailingComments(
      tree: Tree,
      from: Int = -1,
      bound: Int = Int.MaxValue,
      detached: Boolean = true,
      pastBlank: Boolean = false,
  ): Int = {
    val start = if (from < 0) endOfComments(tree) else from
    val tc = trailingComments(start, bound, detached = detached, pastBlank = pastBlank)
    if (tc eq null) start
    else {
      appendEndComment(tree, tc)
      tc.endTokenIdx
    }
  }

  // the tree takes the comments before it, past the delimiter at `openPos`
  private def prependLeadingComments(tree: Tree, openPos: Int): Unit =
    prependBegComment(tree, leadingComments(tree, openPos, tree))

  // the comments before `refPos`, or before the comments that lead `refTree` if those start earlier
  private def leadingComments(tree: Tree, refPos: Int, refTree: Tree): Tree.Comments = {
    val c = refTree.begCommentOrNull
    leadingComments(tree, if (c eq null) refPos else refPos.min(c.begTokenIdx))
  }

  // the comments before the tree that starts at `start`, back to the statement before it
  private def leadingComments(body: Tree, start: Int): Tree.Comments = {
    // lazily allocated only if a comment is actually found (the scan runs
    // for most nodes but finds a leading comment only rarely)
    var begBuf: ListBuffer[Tree.Comment] = null
    var idx = start - 1
    var inRegion = false // the scan crossed the newline that opened a region
    var continued = false // the scan crossed a token that continues the tree before it
    // an outdent ends the comments of the tree before this one
    while ((!isOutdentAt(idx) || isIndentAt(idx)) &&
      (tokens.getOrNull(idx) match {
        case t @ (_: Comment | _: CommentWithUnquotes) =>
          if (begBuf eq null) begBuf = new ListBuffer[Tree.Comment]
          begBuf.prepend(asComment(t, idx))
          true
        // a blank line ends the comments of the tree before this one
        case _: AtEOL =>
          val wasIndent = isIndentAt(idx)
          (continued || !tokens.findNotOrNull(_.is[HSpace], idx + 1).isInstanceOf[AtEOL] || {
            val prev = prevNonTriviaAt(idx)
            // a token that can end a statement ends the tree only where the statement ends
            !endsTree(prev, body) || canEndStat(tokens(prev)) && !isStatEolAfter(prev)
          }) && {
            if (wasIndent) inRegion = true
            true
          }
        case _: HSpace => true
        case null | _: BOF | _: EOF => false
        // the parenthesis of a condition: the comments before it lead the condition
        case _: LeftParen =>
          val kw = prevNonTriviaAt(idx)
          noTreeBeg.contains(kw) || tokens(kw).isAny[KwIf, KwWhile]
        // the bracket of an access qualifier: the comments before it lead the qualifier
        case _: LeftBracket => prevNonTrivia(idx).isAny[KwPrivate, KwProtected]
        // after a newline or a delimiter, a token that continues the tree lets the comments through
        case t if !inRegion && continuesTree(t, idx) && {
              prevNonHTrivia(idx) match {
                case _: StatDelim | _: Comma => true
                case _: Dot => t.is[KwMatch] // `.match`: the dot starts the line
                case _ => false
              }
            } =>
          continued = true
          true
        case t => t.isEmpty // cannot separate a leading comment from the tree
      })) idx -= 1
    // exclude the comments that the trailing scan of the tree before took
    if (begBuf ne null) {
      val prev = prevNonTriviaAt(begBuf.head.begTokenIdx)
      if (endsTree(prev, body)) {
        val treeEnd = if (tokens(prev).isAny[Comma, Semicolon]) prevNonTriviaAt(prev) else prev
        val taken = trailingCommentsEnd(treeEnd + 1)
        if (taken > treeEnd + 1) {
          val kept = begBuf.indexWhere(_.begTokenIdx >= taken)
          begBuf.remove(0, if (kept < 0) begBuf.length else kept)
        }
      }
    }
    asComments(begBuf)
  }

  // the comments between two elements: the first trails, the next leads what is left
  private def leadNextElems(elems: List[Tree]): Unit = if (elems.nonEmpty) {
    var prev = elems.head
    var rest = elems.tail
    while (rest.nonEmpty) {
      val next = rest.head
      val bound = begOfComments(next)
      val from = appendTrailingComments(prev, bound = bound)
      val tc = trailingComments(from, bound, detached = true, pastBlank = true)
      if (tc ne null) {
        // the first child that starts with the element shares its comments, as when parsed
        val old = next.begCommentOrNull
        val group = Some(concatComments(tc, old))
        val beg = next.begTokenIdx
        val startsWithNext: Tree => Boolean = t => t.begTokenIdx == beg && beg < t.endTokenIdx
        var tree = next
        while ({
          tree.privateSetBegComment(group)
          tree = tree.findChild(startsWithNext)
          (null ne tree) && (tree.begCommentOrNull eq old)
        }) {}
      }
      prev = next
      rest = rest.tail
    }
  }

  private val selfArrows = new collection.mutable.BitSet
  private def markSelfArrow(idx: Int): Unit = if (options.captureComments) selfArrows += idx

  private def commentsTrail(token: Token): Boolean = token match {
    case t: SymbolicKeyword => t.is[ContKeyword]
    case _: Comma | _: Semicolon | _: RightParen => true
    case _ => false
  }

  // a token that could end a tree (canEndStat), but no tree ends at it
  private val noTreeEnd = new collection.mutable.BitSet
  private def markNoTreeEnd(idx: Int): Unit = if (options.captureComments) noTreeEnd += idx

  // a token that could not end a statement (canEndStat), but a modifier tree ends at it
  private val treeEnd = new collection.mutable.BitSet
  private def markTreeEnd(idx: Int): Unit = if (options.captureComments) treeEnd += idx

  // a token that could start a tree (mightStartStat), but no tree begins at it
  private val noTreeBeg = new collection.mutable.BitSet
  private def markNoTreeBeg(idx: Int): Unit = if (options.captureComments) noTreeBeg += idx

  private def continuesTree(t: Token, idx: Int): Boolean = t.is[KwThen] ||
    noTreeBeg.contains(idx) || !mightStartStat(t, closeDelimOK = true)

  // check if `idx` follows a detached comment that is not indented deeper
  private def isAfterDetachedComment(idx: Int): Boolean = options.captureComments && {
    val packed = countIndentAndNewlineIndex(idx)
    val indent = Tokens.countOf(packed)
    if (indent < 0) return false

    val nlIdx = Tokens.indexOf(packed) // non-negative if indent is non-negative
    if (nextNonWhitespace(nlIdx).isInstanceOf[CommentLike]) return true
    val prevNonWS = prevNonWhitespaceAt(nlIdx + 1)
    if (!tokens.getOrNull(prevNonWS).isInstanceOf[CommentLike]) return false

    val commentIndent = countIndent(prevNonWS)
    commentIndent >= 0 && commentIndent <= indent
  }

  /* whether a tree ends at `idx`, so that its trailing scan takes the comments after it; after a
   * comma or a semicolon, whether a tree ends before it */
  @tailrec
  private def endsTree(idx: Int, arrowEnds: Boolean): Boolean = tokens.getOrNull(idx) match {
    case null => false
    case _: Comma | _: Semicolon => idx > 0 && endsTree(prevNonTriviaAt(idx), arrowEnds)
    case _: RightArrow => arrowEnds || selfArrows.contains(idx) // a case without a body, or a self
    // a modifier before a clause, unless its qualifier follows
    case _: ModifierKeyword => !nextNonTrivia(idx).is[LeftBracket]
    case t => if (canEndStat(t)) !noTreeEnd.contains(idx) else treeEnd.contains(idx)
  }

  private def endsTree(idx: Int, body: Tree): Boolean = endsTree(idx, arrowEnds = body.is[Case])

  // reused by each trailing scan: `asComments` copies what it holds
  private val trailingBuf = new ListBuffer[Tree.Comment]

  private var lastRegions: List[SepRegion] = null

  /** where `statIndentAfter` changes: the new column, packed with the index of the token */
  private var statIndents: Array[Long] = if (options.captureComments) new Array[Long](16) else null
  private var statIndentsSize = 0

  /* Trailing comments from `from` on, up to `bound`. Attached ones only, unless `detached`: then
   * the detached ones on the lines that follow, to a blank line unless `pastBlank`. After the
   * attached ones of a tree that ends at `from`, also the detached ones that stay with it. */
  private def trailingComments(
      from: Int,
      bound: Int = Int.MaxValue,
      detached: Boolean = false,
      pastBlank: Boolean = false,
  ): Tree.Comments = {
    trailingBuf.clear()
    trailingCommentsEnd(from, trailingBuf, bound, detached = detached, pastBlank = pastBlank)
    asComments(trailingBuf)
  }

  // collects into `buf` unless null; returns the end of the last comment taken, or `from`
  private def trailingCommentsEnd(
      from: Int,
      buf: ListBuffer[Tree.Comment] = null,
      bound: Int = Int.MaxValue,
      detached: Boolean = false,
      pastBlank: Boolean = false,
  ): Int = {
    val size = if (buf eq null) 0 else buf.length
    var end = from
    val beforeFrom = from - 1
    // start at a comma or a semicolon right before `from`, so the loop decides whether to cross it
    var idx =
      if (!detached && tokens.getOrNull(beforeFrom).isAny[Comma, Semicolon]) beforeFrom else from
    var newlines = 0
    // a detached comment needs a newline before it, or a comment taken before it
    while (idx < bound &&
      (tokens.getOrNull(idx) match {
        case _: HSpace => true
        case _: HTrivia =>
          if (!detached || newlines > 0 || end > from) {
            newlines = 0
            if (buf ne null) appendComment(buf, idx)
            end = idx + 1
          }
          true
        case _: BOF => // the input starts a line
          newlines += 1
          true
        case t: AtEOL =>
          if (detached) {
            newlines += t.newlines
            pastBlank || newlines < 2
          } else {
            // the region that opens here owns them, unless a self opens it
            if (isIndentAt(idx) && end > from && !selfArrows.contains(beforeFrom)) {
              if (buf ne null) buf.remove(size, buf.length - size)
              end = from
            }
            false
          }
        case _: Comma | _: Semicolon =>
          if (detached) idx == from else nextNonHTrivia(idx).isAny[StatDelim, CloseDelim]
        case null | _: EOF => false
        case t => isSeparator(t) // cannot separate the tree from a trailing comment
      })) idx += 1
    // only where the leading scan of the next tree excludes them
    if (detached || !tokens.getOrNull(idx).isInstanceOf[AtEOL] || isIndentAt(idx)) return end
    val nextNonWS = nextNonWhitespaceAt(idx)
    if (!tokens.getOrNull(nextNonWS).isInstanceOf[HTrivia] || !endsTree(beforeFrom, arrowEnds = true))
      return end

    // also take the comments indented deeper than next line but not less than the surrounding block
    val next = nextNonTriviaAt(nextNonWS)
    val tokenAtNext = tokens.getOrNull(next)
    val stay =
      // the tree after a colon at the end of its line takes the comments before the colon
      if (tokenAtNext.is[Colon]) if (nextNonHTrivia(next).isInstanceOf[AtEOLorF]) idx else next
      // the element after a comma takes the comments on lines of their own before it
      else if (tokenAtNext.is[Comma]) idx
      else if (commentsTrail(tokenAtNext)) next
      else {
        val indent = tokens.lineIndent(next) + 1
        val prev = prevNonTriviaAt(idx)
        val outdentPos = findOutdentPos(prev, next, indent, okBlank = true)
        if (outdentPos <= idx) outdentPos
        else {
          val statColumn = statIndentAfter(beforeFrom)
          val newIndent =
            if (statColumn < indent) indent
            else {
              val groupIndent = groupLineIndent(beforeFrom)
              if (groupIndent > statColumn) statColumn + 1 else indent.max(groupIndent)
            }
          if (newIndent == indent) outdentPos
          else findOutdentPos(prev, next, newIndent, okBlank = true)
        }
      }
    if (stay > idx) {
      val more = trailingCommentsEnd(idx, buf, stay, detached = true, pastBlank = true)
      if (more > idx) end = more
    }

    end
  }

  // append the comment that starts at `idx`
  private def appendComment(buf: ListBuffer[Tree.Comment], idx: Int): Unit = tokens(idx) match {
    case t @ (_: Comment | _: CommentWithUnquotes) => buf.append(asComment(t, idx))
    case _ =>
  }

  /**
   * The indentation of the line of `idx`. If that line closes a group at or before `idx`, the
   * indentation of the line where the earliest of them opens.
   */
  private def groupLineIndent(idx: Int): Int = {
    var i = idx
    var depth = 0
    while (i > 0 && {
        tokens(i) match {
          case _: CloseDelim =>
            depth += 1
            true
          case _: OpenDelim =>
            depth -= 1
            true
          case _: AtEOL => depth > 0
          case _ => true
        }
      }) i -= 1
    tokens.lineIndent(i + 1)
  }

  /**
   * The column of the statements of the innermost region with an indent after the token at `idx`.
   * Int.MaxValue if `idx` precedes every token that the parser read.
   */
  private def statIndentAfter(idx: Int): Int = {
    var lo = 0
    var hi = statIndentsSize
    while (lo < hi) {
      val mid = lo + hi >>> 1
      if (Tokens.indexOf(statIndents(mid)) <= idx) lo = mid + 1 else hi = mid
    }
    if (lo == 0) Int.MaxValue else Tokens.countOf(statIndents(lo - 1))
  }

  /**
   * Records the column after the current token, if it changes there. After a backtrack, the parser
   * reads the same tokens again, so only a token past the last entry counts.
   */
  private def recordStatIndent(regions: List[SepRegion]): Unit = {
    val idx = currIndex
    // an indent or an outdent may share the index of the token before it
    if (currToken ne tokens.getOrNull(idx)) return
    lastRegions = regions
    val size = statIndentsSize
    val last = if (size > 0) statIndents(size - 1) else -1L
    if (size > 0 && idx <= Tokens.indexOf(last)) return
    val indent = statIndent(regions)
    if (size > 0 && indent == Tokens.countOf(last)) return
    if (size == statIndents.length) statIndents = java.util.Arrays.copyOf(statIndents, size * 2)
    statIndents(size) = Tokens.pack(indent, idx)
    statIndentsSize = size + 1
  }

  @tailrec
  private def statIndent(regions: List[SepRegion]): Int = regions match {
    case head :: tail =>
      val indent = if (head.isInstanceOf[RegionLine]) -1 else head.indent
      if (indent >= 0) indent else statIndent(tail)
    case _ => 0
  }

  def atPosTry[T <: Tree](start: StartPos, end: EndPos)(body: => Try[T]): Try[T] = {
    val startTokenPos = start.begIndex
    body.map(atPos(startTokenPos, end))
  }

  def atPosTryOpt[T <: Tree](start: StartPos, end: EndPos)(body: => Try[T]): Try[T] = {
    val startTokenPos = start.begIndex
    body.map(atPosOpt(startTokenPos, end))
  }

  def autoPos[T <: Tree](body: => T): T = atPos(start = AutoPos, end = AutoPos)(body)
  def autoPosIf[T >: Null <: Tree](body: => T): T = atPosIf[T](start = AutoPos, end = AutoPos)(body)
  def autoPosOpt[T <: Tree](body: => T): T = atPosOpt(start = AutoPos, end = AutoPos)(body)
  @inline
  def autoEndPos[T <: Tree](start: Int)(body: => T): T = atPos(start = start, end = AutoPos)(body)

  @inline
  def autoEndPosOpt[T <: Tree](start: Int)(body: => T): T =
    atPosOpt(start = start, end = AutoPos)(body)

  @inline
  def autoEndPos[T <: Tree](start: StartPos)(body: => T): T = autoEndPos(start.begIndex)(body)
  @inline
  def autoEndPosOpt[T <: Tree](start: StartPos)(body: => T): T = autoEndPosOpt(start.begIndex)(body)
  @inline
  def autoPrevPos[T <: Tree](body: => T) = autoEndPos(prevIndex)(body)

  def autoPosTry[T <: Tree](body: => Try[T]): Try[T] = atPosTry(start = AutoPos, end = AutoPos)(body)

  /* ------------- ERROR HANDLING ------------------------------------------- */

  final lazy val reporter = Reporter()
  import this.reporter.*

  @inline
  private def at[T: ClassTag]: Boolean = currToken.is[T]
  @inline
  private def at[A: ClassTag, B: ClassTag]: Boolean = currToken.isAny[A, B]
  @inline
  private def at[A: ClassTag, B: ClassTag, C: ClassTag]: Boolean = currToken.isAny[A, B, C]
  @inline
  private def peek[T: ClassTag]: Boolean = peekToken.is[T]
  @inline
  private def peek[A: ClassTag, B: ClassTag]: Boolean = peekToken.isAny[A, B]
  @inline
  private def prev[T: ClassTag]: Boolean = prevToken.is[T]

  private def syntaxErrorExpected[T <: Token: ClassTag]: Nothing = syntaxErrorExpected[T](currToken)
  private def syntaxErrorExpected[T <: Token: ClassTag](tok: Token): Nothing =
    syntaxError(syntaxExpectedMessage[T](tok), at = tok)

  private def expectAt[T <: Token: ClassTag](
      tok: Token,
      exists: Boolean,
  )(msg: => String, prefix: => String): Unit = if (tok.is[T] != exists)
    syntaxError(prefix.nnIf(_.nonEmpty).nnFold(msg)(p => s"$p: $msg"), at = tok)

  @inline
  private def expectAt[T <: Token: ClassTag](tok: Token, prefix: => String = ""): Unit =
    expectAt[T](tok, exists = true)(msg = syntaxExpectedMessage[T](tok), prefix = prefix)

  @inline
  private def expect[T <: Token: ClassTag]: Unit = expectAt[T](currToken)

  @inline
  private def expect[T <: Token: ClassTag](prefix: => String): Unit =
    expectAt[T](currToken, prefix = prefix)

  @inline
  private def expectNotAt[T <: Token: ClassTag](tok: Token, prefix: => String = ""): Unit =
    expectAt[T](tok, exists = false)(msg = syntaxNotExpectedMessage[T], prefix = prefix)

  @inline
  private def expectNot[T <: Token: ClassTag]: Unit = expectNotAt[T](currToken)

  @inline
  private def expectNot[T <: Token: ClassTag](prefix: => String): Unit =
    expectNotAt[T](currToken, prefix = prefix)

  /** Consume one token of the specified type, or signal an error if it is not there. */
  def accept[T <: Token: ClassTag]: Unit = {
    expect[T]
    if (!at[EOF]) next()
  }

  /** If current token is T consume it. */
  @inline
  private def acceptOpt[T: ClassTag]: Boolean = nextIf(at[T])

  /** If current token is T consume it. */
  @inline
  private def acceptIf(unapply: Token => Boolean): Boolean = nextIf(unapply(currToken))

  private def acceptIfAfterOpt(unapplyA: Token => Boolean, unapplyB: Token => Boolean): Boolean =
    if (unapplyA(currToken)) {
      next()
      true
    } else if (unapplyB(currToken) && unapplyA(peekToken)) {
      nextTwice()
      true
    } else false

  private def acceptIfAfterOpt[A <: Token: ClassTag](unapply: Token => Boolean): Boolean =
    acceptIfAfterOpt(_.is[A], unapply)

  private def acceptIfAfterOpt[A <: Token: ClassTag, B <: Token: ClassTag]: Boolean =
    acceptIfAfterOpt[A](_.is[B])

  @inline
  private def acceptIfAfterOptNL[T <: Token: ClassTag]: Boolean = acceptIfAfterOpt[T, AtEOL]

  @inline
  private def acceptAfterOpt[A <: Token: ClassTag, B <: Token: ClassTag]: Unit = {
    if (at[B]) next()
    accept[A]
  }

  @inline
  private def acceptAfterOptNL[T <: Token: ClassTag]: Unit = acceptAfterOpt[T, AtEOL]

  def isAtEndMarker(): Boolean = isEndMarkerIntro(currToken, peekIndex)

  @inline
  def acceptIfStatSep(): Boolean = acceptOpt[StatDelim]

  @inline
  def prevIsOutdent(): Boolean = prev[Indentation.Outdent]

  @inline
  def isImplicitStatSep(): Boolean = prevIsOutdent()

  def acceptIfExtendedStatSep(): Boolean = acceptIfStatSep() || isAtEndMarker() ||
    isImplicitStatSep() && !at[Indentation.Outdent]

  def acceptExtendedStatSep(): Unit = if (!acceptIfExtendedStatSep()) syntaxErrorExpected[Semicolon]

  def acceptExtendedStatSepOpt(): Boolean = {
    val ok = !StatSeqEnd(currToken)
    if (ok) acceptExtendedStatSep()
    ok
  }

  def skipAllStatSep(): Boolean = {
    val ok = acceptIfStatSep()
    while (acceptIfStatSep()) {}
    ok
  }

  /* -------------- TOKEN CLASSES ------------------------------------------- */

  @inline
  def isStar: Boolean = isStar(currToken)
  def isStar(tok: Token): Boolean = Keywords.Star(tok)

  private object MacroSplicedIdent {

    final def unapply(tok: Ident): Option[Term] =
      if (dialect.allowSpliceAndQuote) {
        val value = tok.value
        if (value.isEmpty || value.charAt(0) != '$' || tok.isBackquoted) None
        else if (value.length > 1)
          if (QuotedSpliceContext.isInside()) Some(autoPos(Term.SplicedMacroExpr {
            val ident = value.substring(1)
            if (ident == "this") anonThis() else termName(ident)
          }))
          else None
        else peekToken match {
          case _: LeftBrace => Some(autoPos {
              next()
              if (PatternContext.isInside()) Term.SplicedMacroPat(autoPos(inBracesOnOpen(pattern())))
              else Term.SplicedMacroExpr(autoPos(inBracesOnOpen(blockRaw())))
            })
          case t: Ident if t.value.nonEmpty && QuotedSpliceContext.isInside() =>
            Some(autoPos(next(Term.SplicedMacroExpr(termName(t)))))
          case _: Unquote if QuotedSpliceContext.isInside() =>
            Some(autoPos(next(Term.SplicedMacroExpr(termName()))))
          case _: KwThis if QuotedSpliceContext.isInside() =>
            Some(autoPos(next(Term.SplicedMacroExpr(anonThis()))))
          case _ => None
        }
      } else None

  }

  private object MacroQuoted {

    private def get: Term.QuotedMacroLike = QuotedSpliceContext.within {
      next()
      currToken match {
        case _: LeftBrace => Term.QuotedMacroExpr(autoPos(inBracesOnOpen(blockRaw())))
        case _: LeftBracket => Term.QuotedMacroType(inBracketsOnOpen(typeBlock()))
        case _: Ident | _: Unquote => Term.QuotedMacroExpr(termName())
        case _: KwThis => Term.QuotedMacroExpr(anonThis())
        case t => syntaxError("Macro quote must be followed by id, brace or bracket", at = t)
      }
    }

    @nowarn("msg=never used|unused") // an extractor takes its scrutinee
    final def unapply(tok: MacroQuote): Some[Term] = Some(autoPos(get))
  }

  private object InfixTypeIdent {

    def unapply(tok: Ident): Boolean = tok.text match {
      case soft.KwPureFunctionLikeArrow() => false
      case "*" => // we assume that this is a type specification for a vararg parameter
        peekToken match {
          case _: RightParen | _: Comma | _: Equals | _: RightBrace | _: EOF => false
          case _ => true
        }
      case _ => true
    }

  }

  /* ---------- TREE CONSTRUCTION ------------------------------------------- */

  private def listBy[T](f: ListBuffer[T] => Unit): List[T] = {
    val buf = new ListBuffer[T]
    f(buf)
    buf.toList
  }

  def ellipsis[T <: Tree: AstInfo: ClassTag](ell: Ellipsis, rank: Int, extraSkip: => Unit = {}): T = {
    if (ell.rank != rank) syntaxError(Messages.QuasiquoteRankMismatch(ell.rank, rank), at = ell)
    ellipsis(ell, extraSkip)
  }

  def ellipsis[T <: Tree: AstInfo: ClassTag](ell: Ellipsis): T = ellipsis(ell, {})

  def ellipsis[T <: Tree: AstInfo: ClassTag](ell: Ellipsis, extraSkip: => Unit): T = autoPos {
    if (!dialect.allowUnquotes) syntaxError(s"$dialect doesn't support ellipses", at = ell)
    next()
    extraSkip
    // unquote returns a rank=0 quasi tree
    val tree = currToken match {
      case _: LeftParen => inParensOnOpen(unquote[T])
      case _: LeftBrace => inBracesOnOpen(unquote[T])
      case t: Unquote => unquote[T](t)
      case t => syntaxError(s"$$, ( or { expected but ${t.name} found", at = t)
    }
    // NOTE: In the case of an unquote nested directly under ellipsis, we get a bit of a mixup.
    // Unquote's pt may not be directly equal unwrapped ellipsis's pt, but be its refinement instead.
    // For example, in `new { ..$stats }`, ellipsis's pt is List[Stat], but quasi's pt is Term.
    // This is an artifact of the current implementation, so we just need to keep it mind and work around it.
    assert(
      classTag[T].runtimeClass.isAssignableFrom(tree.asInstanceOf[Quasi].pt),
      s"ellipsis: $ell,\ntree: $tree,\nstructure: ${tree.structure}",
    )
    quasi[T](ell.rank, tree)
  }

  private def unquoteAt[T <: Tree: AstInfo](idx: Int, unquote: Token): T = {
    assert(unquote.input.chars(unquote.start + 1) != '$', "Expected unquote to start with $")
    val unquoteDialect = dialect.unquoteParentDialect
    if (null eq unquoteDialect) syntaxError(s"$dialect doesn't support unquotes", at = unquote)
    // NOTE: I considered having Input.Slice produce absolute positions from the get-go,
    // but then such positions wouldn't be usable with Input.Slice.chars.
    def parseUnquote(treeType: Class[? <: Tree], rule: ScalametaParser => Tree): Tree = {
      implicit val dialect: Dialect = unquoteDialect
      try parse(Input.Slice(input, unquote.start + 1, unquote.end), treeType, rule)
      catch { case ex: Exception => throw ex.absolutize }
    }
    val parsed =
      if (dialect.allowTermUnquotes) parseUnquote(classOf[Term], _.parseUnquoteTerm())
      else if (dialect.allowPatUnquotes) parseUnquote(classOf[Pat], _.parseUnquotePat())
      else unreachable
    // set only the origin, as the unquote's own parser already attached the comments
    if (idx >= 0) parsed.privateSetOrigin(asOrigin(idx))
    copyPos(parsed)(quasi[T](0, parsed))
  }

  private def unquote[T <: Tree: AstInfo](unquote: Token): T = {
    next()
    unquoteAt[T](prevIndex, unquote)
  }

  def unquote[T <: Tree: AstInfo]: T = currToken match {
    case t: Unquote => unquote[T](t)
    case t => unreachable(t)
  }

  def unquoteOpt[T >: Null <: Tree: AstInfo]: T = currToken match {
    case t: Unquote => unquote[T](t)
    case _ => null
  }

  def unquoteOpt[T >: Null <: Tree: AstInfo](pred: => Boolean): T = currToken match {
    case t: Unquote if pred => unquote[T](t)
    case _ => null
  }

  final def tokenSeparated[Sep: ClassTag, T <: Tree: AstInfo: ClassTag](
      sepFirst: Boolean,
      part: Int => T,
  ): List[T] = listBy[T] { ts =>
    @tailrec
    def iter(sep: Boolean): Unit = currToken match {
      case t: Ellipsis =>
        ts += ellipsis[T](t, 1)
        iter(false)
      case _ if sep =>
        ts += part(ts.length)
        iter(false)
      case _ if acceptOpt[Sep] => iter(true)
      case _ =>
    }
    iter(!sepFirst)
  }

  @inline
  final def commaSeparated[T <: Tree: AstInfo: ClassTag](part: => T): List[T] =
    commaSeparatedWithIndex(_ => part)

  @inline
  final def commaSeparatedWithIndex[T <: Tree: AstInfo: ClassTag](part: Int => T): List[T] =
    tokenSeparated[Comma, T](sepFirst = false, part)

  private def makeTuple[A <: Tree](
      lpPos: Int,
      body: List[A],
      zero: => A,
      tuple: List[A] => A,
      rpPos: Int = prevIndex,
  )(single: A => Either[List[A], A]): A = body match {
    case Nil => atPos(lpPos, rpPos)(zero)
    case (q: Quasi) :: Nil if q.rank == 1 => copyPos(q)(tuple(body))
    case t :: Nil => single(t) match {
        case Right(x) =>
          if (options.captureComments) { // we are dropping parens: let's find comments outside them
            prependLeadingComments(x, lpPos)
            if (tokens(rpPos).is[RightParen]) {
              val old = x.endCommentOrNull
              appendTrailingComments(x, rpPos + 1, detached = false)
              // give the comments to the last descendants too, as in a parse of the reprint
              if (x.endCommentOrNull ne old) shareEndComment(x, old, x.endComment)
            }
          }
          x
        case Left(x) => atPos(lpPos, rpPos)(tuple(x))
      }
    case _ => atPos(lpPos, rpPos)(tuple(body))
  }

  private def getTupleSingleTerm(
      single: Term,
      needParens: Boolean = false,
  ): Either[List[Term], Term] = {
    val force = needParens ||
      (single match {
        // https://dotty.epfl.ch/docs/reference/other-new-features/named-tuples.html#source-incompatibilities
        case _: Term.Assign => dialect.allowNamedTuples
        case _ => false
      })
    if (force) Left(single :: Nil) else Right(single)
  }

  private val tupleSingle: Term => Either[List[Term], Term] = getTupleSingleTerm(_)

  private def makeTupleTerm(lpPos: Int, body: List[Term], rpPos: Int = prevIndex): Term =
    makeTupleTermWith(lpPos, body, rpPos)(tupleSingle)

  private def makeTupleTermWith(lpPos: Int, body: List[Term], rpPos: Int = prevIndex)(
      single: Term => Either[List[Term], Term],
  ): Term = makeTuple(lpPos, body, Lit.Unit(), Term.Tuple.apply, rpPos)(single)

  private def keepTupleType(single: Type): Boolean = single match {
    case _: Type.TypedParam => dialect.allowNamedTuples
    case _ => false
  }

  private def makeTupleType(lpPos: Int, body: List[Type], zero: => Type): Type =
    makeTuple(lpPos, body, zero, Type.Tuple.apply) { x =>
      val single = maybeAnonymousLambda(x)
      if (keepTupleType(single)) Left(single :: Nil) else Right(single)
    }

  private def makeTupleType(lpPos: Int, body: List[Type]): Type = {
    def invalidLiteralUnitType =
      syntaxError("illegal literal type (), use Unit instead", at = currToken.pos)
    makeTupleType(lpPos, body, invalidLiteralUnitType)
  }

  private def inParensOrTupleOrUnitExpr(allowRepeated: Boolean = false): Term = makeTupleTerm(
    currIndex,
    exprsInParensOnOpen(expr(location = PostfixStat, allowRepeated = allowRepeated)),
  )

  /** the elements, each one a function if it has placeholders to bind */
  private def exprsInParensOnOpen(part: => Term): List[Term] = inParensOnOpenOr(
    commaSeparated(part match {
      // in a named tuple, `a = _` is not an expression; an enclosing one binds `_`
      case t: Term.Assign if dialect.allowNamedTuples && t.lhs.is[Term.Name] => t
      case t => maybeAnonymousFunction(t)
    }),
  )(Nil)

  /* -------- IDENTIFIERS AND LITERALS ------------------------------------------- */

  private trait AllowedName[T] {
    def ctor(ident: String): T
  }

  private object AllowedName {

    implicit object AllowedTermName extends AllowedName[Term.Name] {
      def ctor(ident: String): Term.Name = Term.Name(ident)
    }

    implicit object AllowedTypeName extends AllowedName[Type.Name] {
      def ctor(ident: String): Type.Name = Type.Name(ident)
    }

  }

  /**
   * Methods which implicitly propagate the context in which they were called: either in a pattern
   * context or not. Formerly, this was threaded through numerous methods as boolean isPattern.
   */
  trait PatternContextSensitive {

    /** whether this object parses types in the pattern of a type case */
    def isInTypeCasePat: Boolean = false

    private def tupleInfixType(typeLoc: TypeLocation = TypeLocation.Other): Type = autoPosOpt {
      // NOTE: This is a really hardcore disambiguation caused by introduction of Type.Method.
      // We need to accept `(T, U) => W`, `(x: T): x.U` and also support unquoting.
      var hasImplicits = false
      val allowFunctionType = typeLoc ne TypeLocation.MatchCase

      def modOrType(modsBuf: mutable.Builder[Mod, List[Mod]]): Type = currToken match {
        case _: KwImplicit if !hasImplicits && allowFunctionType =>
          next()
          hasImplicits = true
          null
        case soft.KwErased() if allowFunctionType =>
          modsBuf += atCurPosNext(Mod.Erased())
          null
        case _ =>
          val mods = modsBuf.result()
          val tpe = maybeParamType(allowFunctionType)
          if (mods.isEmpty) tpe else autoEndPos(mods.head)(Type.FunctionArg(mods, tpe))
      }

      @tailrec
      def paramOrType(modsBuf: mutable.Builder[Mod, List[Mod]]): Type = {
        val res = namedTypeOpt(modsBuf.result(), allowFunctionType = allowFunctionType)
        if (res ne null) res
        else {
          val x = modOrType(modsBuf)
          if (x ne null) x else paramOrType(modsBuf)
        }
      }

      val openParenPos = currIndex
      // NOTE: can't have this, because otherwise we run into #312
      // newLineOptWhenFollowedBy[LeftParen]

      def makeTuple(ts: List[Type]) = makeTupleType(openParenPos, ts)

      val ts = {
        val ts = inParensOr(commaSeparated(paramOrType(List.newBuilder[Mod])))(Nil)

        var hasTypes = false
        var hasParams = false
        ts.foreach {
          case _: Quasi =>
          case _: Type.TypedParam => hasParams = true
          case _ => hasTypes = true
        }
        if (hasTypes && hasParams)
          syntaxError("can't mix function type and dependent function type syntaxes", at = currToken)
        if (hasParams && !dialect.allowDependentFunctionTypes)
          syntaxError("dependent function types are not supported", at = currToken)
        if (!hasTypes && !hasImplicits && at[LeftParen]) {
          val message = "can't have multiple parameter lists in function types"
          syntaxError(message, at = currToken)
        }

        withTypeCapturesOpt(openParenPos, needCaret = true)(makeTuple(ts)) match {
          case null => ts
          case x => x :: Nil
        }
      }

      def maybeFunc = getAfterOptNewLine(typeFuncOnArrowOpt(openParenPos, ts))
      val res = if (allowFunctionType) maybeFunc else null
      if (res ne null) res
      else {
        val simple = simpleTypeRest(makeTuple(ts), openParenPos)
        val compound = compoundTypeRest(annotTypeRest(simple, openParenPos), openParenPos)
        infixTypeRest(compound, typeLoc) match {
          case `compound` => compound
          case t => autoEndPos(openParenPos)(t)
        }
      }
    }

    private def typeLambdaOrPoly(): Type = {
      val quants = typeParamClauseOpt()
      newLineOpt()
      currToken match {
        case _: TypeLambdaArrow =>
          next()
          Type.Lambda(quants, typeIndentedOpt())
        case t @ (_: RightArrow | soft.KwPureFunctionArrow()) =>
          next()
          typeIndentedOpt() match {
            case tpe: Type.ParamFunctionType => Type.PolyFunction(quants, tpe)
            case tpe @ Type.Capturing(_: Type.PureFunctionType, _: Type.CapturesSet) => Type
                .PolyFunction(quants, tpe)
            case _ => syntaxError("polymorphic function types must have a value parameter", at = t)
          }
        case t => syntaxError("expected =>> or =>", at = t)
      }
    }

    def typeIndentedOpt(): Type = maybeIndented(typ())

    def typ(inParam: Boolean = false, typeLoc: TypeLocation = TypeLocation.Other): Type = autoPosOpt {
      val startPos = currIndex
      val t: Type =
        if (at[LeftBracket] && dialect.allowTypeLambdas) typeLambdaOrPoly()
        else infixTypeOrTuple(typeLoc)

      val res = getAfterOptNewLine(currToken match {
        case _: KwForsome => existentialTypeOnForSome(t)
        case _: KwMatch if dialect.allowTypeMatch =>
          next()
          Type.Match(t, typeCaseClauses())
        case _ => typeFuncOnArrowOpt(startPos, t :: Nil, inParam = inParam)
      })
      if (res ne null) res else t
    }

    private def paramValueType(allowRepeated: Boolean = false): Type = {
      val startPos = currIndex
      def withRepeated(t: Type) =
        if (allowRepeated && isStar) {
          next()
          autoEndPos(startPos)(Type.Repeated(t))
        } else t
      withRepeated(typ(inParam = true))
    }

    def paramType(): Type = {
      def byNameParamValueType =
        paramValueType(allowRepeated = dialect.allowByNameRepeatedParameters)
      currToken match {
        case _: RightArrow => autoPos {
            next()
            Type.ByName(maybeIndented(byNameParamValueType)) // the type may start a deeper line
          }
        case soft.KwPureFunctionArrow() =>
          val startPos = currIndex
          next()
          withTypeCaptures(startPos)(autoEndPos(startPos)(Type.PureByName(byNameParamValueType)))
        case _ => paramValueType(allowRepeated = true)
      }
    }

    private def maybeParamType(allowFunctionType: Boolean): Type =
      if (allowFunctionType) paramType() else typ()

    private def namedTypeOpt(fmods: => List[Mod], allowFunctionType: Boolean): Type.TypedParam =
      currToken match {
        case _: Ident | _: Unquote if peek[Colon] =>
          val startPos = currIndex
          val name = typeName()
          next() // skip colon
          val mods = fmods
          val modPos = if (mods.isEmpty) startPos else mods.head.begIndex
          val tpe = maybeParamType(allowFunctionType)
          autoEndPos(modPos)(Type.TypedParam(name, tpe, mods))
        case _ => null
      }

    def typeBlock(): Type =
      // TypeBlock, https://dotty.epfl.ch/docs/internals/syntax.html#expressions-3
      if (dialect.allowQuotedTypeVariables && at[KwType]) autoPos {
        val typeDefs = listBy[Stat.TypeDef](buf =>
          doWhile(buf += typeDefOrDcl(Nil))(acceptIfStatSep() && at[KwType]),
        )
        Type.Block(typeDefs, typ())
      }
      else typ()

    private def typeCaptures(needCaret: Boolean, allowCaptures: Boolean): Type.Captures =
      if (allowCaptures && dialect.allowCaptureChecking) {
        def nextIfCaret(): Boolean = nextIf(currToken match {
          case t: Ident => t.text == "^"
          case _ => false
        })
        def captureRef(): Term = {
          val startPos = currIndex
          path() match {
            case x: Term.Name if nextIfCaret() => autoEndPos(startPos)(Term.CapSetName(x.value))
            case x => simpleExprRest(x, canApply = false, startPos = startPos)(Location.NoStat)
          }
        }
        def capturesOnBrace(): Type.Captures =
          if (!acceptOpt[LeftBrace]) null
          else autoEndPos(prevIndex)(Type.CapturesSet(
            if (acceptOpt[RightBrace]) Nil else inBracesAfterOpen(commaSeparated(captureRef())),
          ))
        if (!needCaret) capturesOnBrace()
        else if (nextIfCaret()) capturesOnBrace() match {
          case null => atCurPosEmpty(Type.CapturesAny())
          case x => x
        }
        else null
      } else null

    private def withTypeCapturesOpt(startPos: Int, needCaret: Boolean, allowCaptures: Boolean = true)(
        capturedType: => Type,
    ): Type = typeCaptures(needCaret = needCaret, allowCaptures = allowCaptures) match {
      case null => null
      case captures => autoEndPos(startPos)(Type.Capturing(capturedType, captures))
    }

    private def withTypeCaptures(
        startPos: Int,
        needCaret: Boolean = false,
        allowCaptures: Boolean = true,
    )(capturedType: => Type): Type =
      withTypeCapturesOpt(startPos, needCaret = needCaret, allowCaptures = allowCaptures)(
        capturedType,
      ) match {
        case null => capturedType
        case x => x
      }

    private def typeFuncOnArrow(
        paramPos: Int,
        params: List[Type],
        allowCaptures: Boolean,
        inParam: Boolean,
    )(ctor: (Type.FuncParamClause, Type) => Type): Type = {
      val funcParams =
        autoEndPos(paramPos)(params.map(typeVar).reduceWith(Type.FuncParamClause.apply))
      next()
      withTypeCaptures(paramPos, allowCaptures = allowCaptures)(autoEndPos(paramPos)(
        ctor(funcParams, maybeIndented(if (inParam) paramValueType() else typ())),
      ))
    }

    private def typeFuncOnArrowOpt(
        paramPos: Int,
        params: List[Type],
        inParam: Boolean = false,
    ): Type = {
      def func(caps: Boolean = true)(ctor: (Type.FuncParamClause, Type) => Type): Type =
        typeFuncOnArrow(paramPos, params, inParam = inParam, allowCaptures = caps)(ctor)
      currToken match {
        case _: RightArrow => func(caps = false)(Type.Function(_, _))
        case _: ContextArrow => func(caps = false)(Type.ContextFunction(_, _))
        case t: Ident => t.text match {
            case soft.KwPureFunctionArrow() => func()(Type.PureFunction(_, _))
            case soft.KwPureContextFunctionArrow() => func()(Type.PureContextFunction(_, _))
            case _ => null
          }
        case _ => null
      }
    }

    private def typeCaseClauses(): Type.CasesBlock = autoEndPos(AfterPrevPos) {
      def cases() = listBy[TypeCase](allCases =>
        while (at[KwCase]) {
          allCases += autoPos {
            next()
            val pat =
              if (at[Underscore] && peek[RightArrow]) atCurPosNext(Type.PatWildcard())
              else inTypeCasePat.infixTypeOrTuple(TypeLocation.MatchCase)
            accept[RightArrow]
            TypeCase(pat, outPattern.typeIndentedOpt())
          }
          newLinesOpt()
        },
      )
      (if (at[Indentation.Indent]) indentedOnOpen(cases()) else inBraces(cases()))
        .reduceWith(Type.CasesBlock.apply)
    }

    def quasiquoteType(): Type = entrypointType()

    def entrypointType(): Type = paramType()

    private def typeArg(): Type = currToken match {
      case _: Ident | _: Unquote if peek[Equals] =>
        val startPos = currIndex
        val name = typeName()
        next() // skip equals
        autoEndPos(startPos)(Type.Assign(name, typ()))
      case t => typeVar(typ(), t.text)
    }

    def typeArgsInBrackets(): Type.ArgClause = typeClauseInBrackets(typeArg(), Type.ArgClause.apply)

    def infixTypeOrTuple(typeLoc: TypeLocation): Type =
      if (!at[LeftParen]) infixType(typeLoc) else tupleInfixType(typeLoc)

    @inline
    final def infixType(typeLoc: TypeLocation): Type =
      maybeAnonymousLambda(infixTypeRest(compoundType(typeLoc), typeLoc))

    @inline
    final def infixTypeRest(t: Type, typeLoc: TypeLocation = TypeLocation.Other): Type =
      if (dialect.useInfixTypePrecedence) infixTypeRestWithPrecedence(t, typeLoc)
      else infixTypeRestImpl(t, identity, typeLoc)

    @tailrec
    private final def infixTypeRestImpl(t: Type, f: Type => Type, typeLoc: TypeLocation): Type = {
      val ok = currToken match {
        case _: Unquote | InfixTypeIdent() => true
        case _ => false
      }
      if (ok) {
        val op = typeName()
        newLineOptWhenFollowedBy(TypeIntro)
        val rhs = compoundType(typeLoc)
        if (op.isLeftAssoc) infixTypeRestImpl(mkOp(t, op)(rhs), f, typeLoc)
        else infixTypeRestImpl(rhs, f.compose(mkOp(t, op)), typeLoc)
      } else f(t)
    }

    // a local method of a trait is private in bytecode, so `infixTypeRest` would not inline
    private[parsers] def mkOp(t: Type, op: Type.Name)(t1: Type) =
      atPos(t, t1)(Type.ApplyInfix(t, op, t1))

    private final def infixTypeRestWithPrecedence(t: Type, typeLoc: TypeLocation): Type = {
      import TypeInfixContext.*
      val base = stack
      def getNextRhs(rhs: Typ)(op: Op): Typ = {
        newLineOptWhenFollowedBy(TypeIntro)
        reduceAndPush(base, rhs, op)(UnfinishedInfix.apply)
        compoundType(typeLoc)
      }
      @tailrec
      def loop(rhs: Typ): Typ = (currToken match {
        case lf: InfixLF => getLeadingInfix[Type.Name, Typ](lf)(getNextRhs(rhs))
        case op: Ident if (typeLoc eq TypeLocation.ContextBound) && soft.KwAs(op) => null
        case _: Unquote | InfixTypeIdent() => getNextRhs(rhs)(typeName())
        case _ => null
      }) match {
        case null => drainStack(base, rhs, rhs)
        case x => loop(x)
      }
      loop(t)
    }

    def compoundType(typeLoc: TypeLocation = TypeLocation.Other): Type =
      refinement(innerType = null) match {
        case null =>
          val startPos = currIndex
          val annot = annotType(startPos, typeLoc)
          if (typeLoc eq TypeLocation.GivenSig) annot else compoundTypeRest(annot, startPos)
        case x => x
      }

    def compoundTypeRest(tpe: Type, startPos: Int): Type = {
      @tailrec
      def gatherWithTypes(previousType: Type): Type = refinement(previousType) match {
        /* Indentation means a refinement and we cannot join
         * refinements this way so stop looping.
         */
        case `previousType` =>
          if (acceptOpt[KwWith]) {
            val rhs = maybeIndented(annotType())
            val t = autoEndPos(startPos)(Type.With(previousType, rhs))
            gatherWithTypes(t)
          } else previousType
        case t => t
      }

      gatherWithTypes(tpe)
    }

    def annotType(): Type = annotType(currIndex, TypeLocation.Other)

    private def annotType(startPos: Int, typeLoc: TypeLocation): Type =
      annotTypeRest(simpleType(typeLoc), startPos)

    def annotTypeRest(t: Type, startPos: Int): Type = {
      val annots = ScalametaParser.this.annots(skipNewLines = false)
      if (annots.isEmpty) t else autoEndPos(startPos)(Type.Annotate(t, annots))
    }

    private def bound[T: ClassTag]: Option[Type] = if (acceptOpt[T]) Some(typ()) else None

    def typeBounds(): Type.Bounds = autoPos {
      val loBound = bound[Supertype]
      val hiBound = bound[Subtype]
      val vbounds = listBy[Type](buf =>
        while (acceptOpt[Viewbound]) buf += contextBoundOrAlias(allowAlias = false),
      )
      val cbounds =
        if (acceptOpt[Colon]) listBy[Type] { buf =>
          def addContextBounds[T: ClassTag]: Unit = doWhile(
            buf += contextBoundOrAlias(allowAlias = dialect.allowImprovedTypeClassesSyntax),
          )(acceptOpt[T])
          if (acceptOpt[LeftBrace]) inBracesAfterOpen(addContextBounds[Comma])
          else addContextBounds[Colon]
        }
        else Nil
      Type.Bounds(lo = loBound, hi = hiBound, context = cbounds, view = vbounds)
    }

    def simpleType(typeLoc: TypeLocation = TypeLocation.Other): Type = {
      val startPos = currIndex
      def wildcardType(): Type = {
        markNoTreeEnd(startPos) // the comments after it lead the bounds
        next()
        val bounds = typeBounds()
        if (prevIndex == startPos) noTreeEnd -= startPos
        Type.Wildcard(bounds)
      }
      def anonymousParamWithVariant(modOpt: Option[Mod.Variant]): Type = Type
        .AnonymousParam(modOpt.map(v => atPos(startPos)(v)))
      def pathSimpleType(): Type = {
        val ref = path()
        if (acceptOpt[Dot]) {
          accept[KwType]
          Type.Singleton(ref.become[Term.Ref])
        } else ref match {
          case q: Quasi => q.become[Type]
          case Term.Select(qual: Term.Quasi, name) =>
            val newQual = qual.become[Term.Ref]
            val newName = nameAsTypeName(name)
            Type.Select(newQual, newName)
          case Term.Select(qual: Term.Ref, name) =>
            val newName = nameAsTypeName(name)
            Type.Select(qual, newName)
          case name: Term.Name => Type.Name(name.value)
          case _ => syntaxError("identifier expected", at = ref)
        }
      }
      val res = currToken match {
        case _: Ident if peek[Dot] => pathSimpleType()
        case _: LeftParen => makeTupleType(startPos, typesInParens())
        case MacroSplicedIdent(term) => Type.Macro(term)
        case _: Underscore if isInTypeCasePat => wildcardType()
        case _: Underscore
            if dialect.allowUnderscoreAsTypePlaceholder ||
              dialect.allowTypeLambdas && !PatternTypeContext.isInside() &&
              TypeBracketsContext.isDeeper(1) && !peek[Supertype, Subtype] =>
          next()
          Type.AnonymousParam(None)
        case _: Underscore => wildcardType()
        case _: Literal => literal()
        case Unary(unary) if tryAhead[Literal] => literal(unary)
        case t: Ident => t.text match {
            case soft.QuestionMarkAsTypeWildcard() => wildcardType()
            case _ if typeLoc eq TypeLocation.MatchCase => pathSimpleType()
            case soft.StarAsTypePlaceholder(value) =>
              next()
              anonymousParamWithVariant(value)
            case value @ TParamVariantStr(mod)
                if (dialect.allowPlusMinusUnderscoreAsIdent ||
                  dialect.allowUnderscoreAsTypePlaceholder) && tryAhead[Underscore] =>
              next() // Ident and Underscore
              if (dialect.allowUnderscoreAsTypePlaceholder) anonymousParamWithVariant(Some(mod))
              else Type.Name(s"${value}_")
            case _ => pathSimpleType()
          }
        case _ => pathSimpleType()
      }
      val rest = simpleTypeRest(autoEndPosOpt(startPos)(res), startPos)
      withTypeCaptures(startPos, needCaret = true)(rest)
    }

    @tailrec
    private final def simpleTypeRest(t: Type, startPos: Int): Type = {
      def onLeftBracket() = autoEndPos(startPos)(Type.Apply(t, typeArgsInBrackets()))
      currToken match {
        case _: Hash =>
          next()
          simpleTypeRest(autoEndPos(startPos)(Type.Project(t, typeName())), startPos)
        case _: LeftBracket => simpleTypeRest(onLeftBracket(), startPos)
        case _: AtEOL if isIndentingOrEOL(nonOptBracesOK = true) && tryAhead[LeftBracket] =>
          simpleTypeRest(onLeftBracket(), startPos)
        case _ => t
      }
    }

    def typesInParens(): List[Type] = inParensOnOpen(commaSeparated {
      val res = namedTypeOpt(Nil, allowFunctionType = false)
      if (res ne null) res else typ()
    })

    private def infixPatternTypeImpl(): Type = {
      val t = if (at[LeftParen]) tupleInfixType() else compoundType()
      currToken match {
        case _: KwForsome => existentialTypeOnForSome(t)
        case _: Unquote | Keywords.NotPatAlt() => infixTypeRest(t)
        case _ => t
      }
    }

    def patternTyp(allowInfix: Boolean): Type = PatternTypeContext
      .within(if (allowInfix) infixPatternTypeImpl() else compoundType())

    def patternTypeArgs() = PatternTypeContext.within(
      typeClauseInBrackets(typeVar(infixPatternTypeImpl(), prevToken.text), Type.ArgClause.apply),
    )

    private def typeVar(t: Type, text: => String): Type = t match {
      case _: Quasi => t
      case t: Type.Name
          if PatternTypeContext.isInside() && TypeBracketsContext.isInside() && text.isPatVar =>
        copyPos(t)(Type.Var(t))
      case _ => t
    }

    private def typeVar(t: Type): Type = typeVar(t, t.text)

  }

  private def identName[T <: Tree](ident: String)(implicit allowedName: AllowedName[T]): T =
    atCurPosNext(allowedName.ctor(ident))

  private def name[T <: Tree: AllowedName: AstInfo](): T = {
    val res = name[T](currIndex, currToken)
    next()
    res
  }

  private def name[T <: Tree: AstInfo](pos: Int, t: Token)(implicit
      allowedName: AllowedName[T],
  ): T = t match {
    case t: Ident => atPos(pos)(allowedName.ctor(t.value))
    case t: Unquote => unquoteAt[T](pos, t)
    case _ => syntaxErrorExpected[Ident](t)
  }

  private def nameAs[T <: Name: AstInfo](t: Name)(implicit allowedName: AllowedName[T]): T = t
    .becomeOr[T](x => copyPos(x)(allowedName.ctor(x.value)))

  def termName(): Term.Name = name[Term.Name]()
  def typeName(): Type.Name = name[Type.Name]()
  def termName(pos: Int, t: Token): Term.Name = name[Term.Name](pos, t)
  def typeName(pos: Int, t: Token): Type.Name = name[Type.Name](pos, t)

  private def nameAsTypeName(t: Name): Type.Name = nameAs[Type.Name](t)
  private def nameAsType(t: Name): Type = t.becomeOr[Type](nameAsTypeName)
  private def termName(ident: String): Term.Name = identName[Term.Name](ident)
  private def termName(t: Ident): Term.Name = termName(t.value)
  private def typeName(t: Ident): Type.Name = identName[Type.Name](t.value)
  @inline
  private def anonNameRaw(): Name.Anonymous = Name.Anonymous()
  @inline
  private def anonName(): Name.Anonymous = atCurPosEmpty(anonNameRaw())
  @inline
  private def anonNameAt(pos: StartPos): Name.Anonymous = atPosEmpty(pos)(anonNameRaw())
  @inline
  private def nameThis(): Name.This = atCurPosNext(Name.This())
  @inline
  private def namePlaceholder(): Name.Placeholder = atCurPosNext(Name.Placeholder())
  private def anonThis(): Term.This = atCurPosNext(Term.This(anonName()))

  def path(thisOK: Boolean = true): Term.Ref = {
    val startsAtBof = prev[BOF]
    def afterDot[A <: Term.Ref](ref: A)(f: PartialFunction[Token, A => Term.Ref]): Term.Ref =
      if (!at[Dot]) ref
      else f.applyOrElse(peekToken, (_: Token) => null) match {
        case null => ref
        case f =>
          next()
          f(ref)
      }
    @inline
    def maybeSelectors(ref: Term.Ref): Term.Ref = afterDot(ref) { case _: Ident | _: Unquote =>
      selectors
    }
    def getThis(name: Name): Term.Ref = {
      val thisp = autoEndPos(name)(Term.This(name))
      if (thisOK) maybeSelectors(thisp)
      else {
        accept[Dot]
        selectors(thisp)
      }
    }
    def getSuper(name: Name): Term.Ref = {
      val superp = autoEndPos(name)(Term.Super(name, mixinQualifier()))
      if (startsAtBof && dialect.allowUnquotes && at[EOF]) superp
      else {
        accept[Dot]
        maybeSelectors(autoEndPos(name)(Term.Select(superp, termName())))
      }
    }
    def getAnonQual(): Name = nextAfter(anonName())
    def getQual(name: Term.Name): Name = {
      next()
      name.becomeOr[Name](x => copyPos(x)(Name.Indeterminate(x.value)))
    }
    currToken match {
      case _: KwThis => getThis(getAnonQual())
      case _: KwSuper => getSuper(getAnonQual())
      case _ => afterDot(termName()) {
          case _: KwThis => x => getThis(getQual(x))
          case _: KwSuper => x => getSuper(getQual(x))
          case _: Ident | _: Unquote => x => selectors(x.become[Term])
        }
    }
  }

  def selector(t: Term, startPos: Int): Term.Select = autoEndPos(startPos)(Term.Select(t, termName()))

  @tailrec
  private final def selectors(t: Term, startPos: Int): Term.Ref = {
    val t1 = selector(t, startPos)
    if (at[Dot] && tryAhead[Ident, Unquote]) selectors(t1, startPos) else t1
  }

  private final def selectors(t: Term): Term.Ref = selectors(t, t.begIndex)

  def mixinQualifier(): Name =
    if (at[LeftBracket]) {
      markNoTreeEnd(prevIndex) // `super`: the comments after it lead the qualifier
      val lbPos = currIndex
      next()
      val x =
        inBracketsAfterOpen(typeName().becomeOr[Name](x => copyPos(x)(Name.Indeterminate(x.value))))
      // the brackets make no tree: the comments before them lead the name inside
      if (options.captureComments) prependLeadingComments(x, lbPos)
      x
    } else {
      markTreeEnd(prevIndex) // `super` ends the tree
      anonName()
    }

  def stableId(): Term.Ref = path(thisOK = false)

  def qualId(): Term.Ref = {
    val name = termName().become[Term.Ref]
    if (acceptOpt[Dot]) selectors(name) else name
  }

  private def rawNumericLiteral(unary: Unary.Numeric)(token: Token): Either[Lit, Lit] = {
    def withUnary(lit: Lit) = Either.cond(unary ne Unary.Noop, lit, lit)
    def getBigDecimal(tok: NumericConstant[BigDecimal], f: String => Lit) = unary(tok.value) match {
      case Some(x) => withUnary(f(x.toString()))
      case _ => Left(f(tok.value.toString()))
    }
    token match {
      case tok: Constant.Int => withUnary(Lit.Int(unary(tok.value).intValue))
      case tok: Constant.Long => withUnary(Lit.Long(unary(tok.value).longValue))
      case tok: Constant.IntXL => withUnary(Lit.IntXL(unary(tok.value)))
      case tok: Constant.Float => getBigDecimal(tok, Lit.Float.apply)
      case tok: Constant.Double => getBigDecimal(tok, Lit.Double.apply)
      case tok => unreachable(tok)
    }
  }

  private def literal(unary: Unary = Unary.Noop): Lit =
    nextAfter(literal(unary, prevIndex, currToken, currIndex))

  private def literal(unary: Unary, unaryPos: Int, token: Token, tokenPos: Int): Lit =
    (token match {
      case t: Constant.FloatXL => Left(Lit.FloatXL(t.value))
      case _: NumericConstant[?] => rawNumericLiteral(unary match {
          case unary: Unary.Numeric => unary
          case _ => Unary.Noop
        })(token)
      case Constant.Char(value) => Left(Lit.Char(value))
      case Constant.String(value) => Left(Lit.String(value))
      case t: Constant.Symbol => Left(Lit.Symbol(t.value))
      case x: BooleanConstant => unary match {
          case unary: Unary.Logical => Right(Lit.Boolean(unary(x.value)))
          case _ => Left(Lit.Boolean(x.value))
        }
      case _: KwNull => Left(Lit.Null())
      case t => unreachable(t)
    }) match {
      case Right(arg) => atPos(unaryPos, tokenPos)(arg)
      case Left(arg) =>
        val lit = atPos(tokenPos)(arg)
        if (unary eq Unary.Noop) lit
        else atPos(unaryPos, tokenPos)(Lit.WithUnary(atPos(unaryPos)(Term.Name(unary.op)), lit))
    }

  private def interpolateWith[Ctx, Ret <: Tree](
      arg: => Ctx,
      result: (Term.Name, List[Lit], List[Ctx]) => Ret,
  ): Ret = autoPos {
    val partsBuf = new ListBuffer[Lit]
    val argsBuf = new ListBuffer[Ctx]
    @tailrec
    def loop(): Unit = currToken match {
      case Interpolation.Part(value) =>
        partsBuf += atCurPos(Lit.String(value))
        next()
        loop()
      case _: Interpolation.SpliceStart =>
        next()
        argsBuf += arg
        accept[Interpolation.SpliceEnd]
        loop()
      case _ =>
    }
    // trim dedented (quote-delimited) parts, once the last one provides the indent
    def dedentedParts(): List[Lit] = {
      val last = partsBuf.last
      val indent = last match {
        case p: Lit.String => DedentedString.closingIndent(p.value)
        case _ => ""
      }
      val res = new ListBuffer[Lit]
      for (part <- partsBuf) res +=
        (part match {
          case p: Lit.String =>
            val trimmed = DedentedString
              .trimPart(p.value, indent, isFirst = res.isEmpty, isLast = part eq last)
            copyPos(p)(Lit.String(trimmed))
          case p => p
        })
      res.toList
    }
    val interpolator = atCurPosNext(currToken match {
      case Interpolation.Id(value) => Term.Name(value)
      case _ => syntaxErrorExpected[Interpolation.Id]
    })
    val isDedented = currToken.text.startsWith("'")
    accept[Interpolation.Start]
    loop()
    accept[Interpolation.End]
    val parts = if (isDedented && partsBuf.nonEmpty) dedentedParts() else partsBuf.toList
    result(interpolator, parts, argsBuf.toList)
  }

  private def xmlWith[Ctx, Ret <: Tree](arg: => Ctx, result: (List[Lit], List[Ctx]) => Ret): Ret =
    autoPos {
      val partsBuf = new ListBuffer[Lit]
      val argsBuf = new ListBuffer[Ctx]
      @tailrec
      def loop(): Unit = currToken match {
        case Xml.Part(value) =>
          partsBuf += atCurPos(Lit.String(value))
          next()
          loop()
        case _: Xml.SpliceStart =>
          next()
          argsBuf += arg
          accept[Xml.SpliceEnd]
          loop()
        case _ =>
      }
      accept[Xml.Start]
      loop()
      accept[Xml.End]
      result(partsBuf.toList, argsBuf.toList)
    }

  def interpolateTerm(): Term.Interpolate = interpolateWith(unquoteExpr(), Term.Interpolate.apply)

  def xmlTerm(): Term.Xml = xmlWith(unquoteExpr(), Term.Xml.apply)

  def interpolatePat(): Pat.Interpolate = interpolateWith(unquotePattern(), Pat.Interpolate.apply)

  def xmlPat(): Pat.Xml = xmlWith(unquoteSeqPattern(), Pat.Xml.apply)

  /* ------------- NEW LINES ------------------------------------------------- */

  @inline
  def newLineOpt(): Unit = if (at[EOL]) next()

  @inline
  def newLinesOpt(): Unit = if (at[AtEOL]) {
    unmarkStatEolAfter(prevIndex) // the statement goes on past it
    next()
  }

  def nextIfPair[A: ClassTag, B: ClassTag]: Boolean = at[A] && tryAhead[B]
  def nextIfPair[A: ClassTag](pred: Token => Boolean): Boolean = at[A] && tryAhead(pred(currToken))

  def newLineOptWhenFollowedBy(pred: Token => Boolean): Boolean = nextIfPair[EOL](pred)
  def newLineOptWhenFollowedBy[T: ClassTag]: Boolean = nextIfPair[EOL, T]

  def isIndentingOrEOL(nonOptBracesOK: Boolean): Boolean =
    if (dialect.allowSignificantIndentation) in.indenting else nonOptBracesOK && at[EOL]

  def isAfterOpt[A: ClassTag, B: ClassTag]: Boolean = if (at[B]) tryAhead[A] else at[A]
  def isAfterOptNewLine[T: ClassTag]: Boolean = isAfterOpt[T, EOL]

  def atOrPeekAfterEOL(body: Token => Boolean): Boolean =
    if (at[EOL]) nextIf(body(peekToken)) else body(currToken)

  def getAfterOptNewLine[A >: Null <: AnyRef](body: => A): A = if (at[EOL]) tryAhead(body) else body

  /* ------------- TYPES ---------------------------------------------------- */

  def typedOpt(): Option[Type] =
    if (acceptOpt[Colon]) Some(
      if (at[At] && peek[Ident, Unquote]) {
        val startPos = currIndex
        outPattern.annotTypeRest(autoEndPos(startPos)(Type.AnonymousName()), startPos)
      } else typ(),
    )
    else None

  private def getDeclTpeOpt(fullTypeOK: Boolean): Option[Type] =
    if (acceptOpt[Colon]) Some(typeOrInfixType(fullTypeOK)) else None

  private def typeOrInfixType(fullTypeOK: Boolean): Type = if (fullTypeOK) typ() else startInfixType()

  @inline
  private def typeOrInfixType(location: Location): Type = typeOrInfixType(location.fullTypeOK)

  /* ----------- EXPRESSIONS ------------------------------------------------ */

  def condExpr(): Term = inParens(expr())

  // the `)` that closes a condition ends no tree: a comment after it leads the body
  private def markCondClose(): Unit = {
    val idx = prevNonTriviaAt(currIndex)
    if (tokens(idx).is[RightParen]) markNoTreeEnd(idx)
  }

  private def exprAfterCond(): Term = {
    markCondClose()
    expr()
  }

  def expr(): Term = expr(location = NoStat, allowRepeated = false)

  def quasiquoteExpr(): Term = expr(location = NoStat, allowRepeated = true)

  def entrypointExpr(): Term = expr(location = NoStat, allowRepeated = false)

  def unquoteExpr(): Term = currToken match {
    case t: Ident => termName(t)
    case _: LeftBrace => expr(location = UnquoteStat, allowRepeated = true)
    case _: KwThis => anonThis()
    case _ => syntaxError(
        "error in interpolated string: identifier, `this' or block expected",
        at = currToken,
      )
  }

  /**
   * Deals with Scala 3 concept of {{{inline x match { ...}}}. Since matches can also be chained in
   * Scala 3 we need to create the Match first and only then add the the inline modifier.
   */
  def inlineMatchClause(inlineMod: Mod) = postfixExpr(allowRepeated = false) match {
    case t: Term.Match =>
      val res = t.fullCopy(mods = List(inlineMod))
      res.privateSetOrigin(asOrigin(inlineMod.begTokenIdx, t.endTokenIdx))
      prependBegCommentFrom(res, inlineMod)
      res
    case other => syntaxError("`inline` must be followed by an `if` or a `match`", at = other.pos)
  }

  private def matchClause(t: Term, startPos: Int, isSelect: Boolean = false) = {
    val cases = autoEndPos(AfterPrevPos)(
      if (at[Indentation.Indent]) indentedOnOpen(casesBlock()) else inBraces(casesBlock()),
    )
    autoEndPos(startPos)(if (isSelect) Term.SelectMatch(t, cases) else Term.Match(t, cases))
  }

  def ifClause(mods: List[Mod] = Nil) = autoEndPos(mods) {
    accept[KwIf]
    val ifIdx = prevIndex
    def getMaybeIndented(fthen: Term => Term)(felse: => Term): Term =
      if (at[Indentation.Indent]) {
        val kwIdx = prevIndex
        val partialRaw = blockExprMaybePartialRaw()
        val termInitRaw =
          if (partialRaw ne null) partialRaw
          else next(blockMaybeRaw(keepBlock = kwIdx > ifIdx && isAfterDetachedComment(kwIdx)))
        val outdented = acceptOpt[Indentation.Outdent]
        val init = autoEndPosOpt(kwIdx + 1)(termInitRaw)
        val term = exprAfterSimpleInit(init, kwIdx + 1)
        try fthen(term)
        finally if (!outdented) accept[Indentation.Outdent]
      } else felse
    def getWithCondAndThenp(cond: Term, thenp: Term) = {
      val elsep = if (acceptIfAfterOpt[KwElse, StatDelim]) expr() else atCurPosEmpty(Lit.Unit())
      Term.If(cond, thenp, elsep, mods)
    }
    def getWithCond(cond: Term) =
      getMaybeIndented(getWithCondAndThenp(cond, _))(getWithCondAndThenp(cond, exprAfterCond()))

    getMaybeIndented { cond =>
      acceptAfterOptNL[KwThen]
      getWithCond(cond)
    } {
      val (cond, thenpOpt) = condExprWithOptionalBody[KwThen]
      if (thenpOpt eq null) getWithCond(cond) else getWithCondAndThenp(cond, thenpOpt)
    }
  }

  private def condExprWithOptionalBody[T <: Token: ClassTag]: (Term, Term) =
    if (!dialect.allowQuietSyntax) {
      val cond = condExpr()
      markCondClose()
      newLinesOpt()
      (cond, null)
    } else if (!at[LeftParen]) {
      val cond = expr()
      acceptAfterOptNL[T]
      (cond, null)
    } else {
      val startPos = currIndex
      // without the keyword, a body may follow the parentheses: the comments between lead it
      val simpleExpr = inParensOrTupleOrUnitExpr()
      val rpPos = prevIndex
      if (acceptIfAfterOptNL[T]) (simpleExpr, null)
      else {
        // let's consider case when something can continue cond or start body
        val argPos = currIndex
        val isBody = isAtControlCondEnd(in.prevRegions, argPos) // scanner can still tell
        val argsOrInitBody = currToken match {
          case _: LeftParen => inParensOrTupleOrUnitExpr()
          case _: LeftBrace => blockExprOnBrace()
          case _ => null
        }
        val argsRpPos = prevIndex
        def longerCond() = tryParseTry {
          val simpleExprWithArgs =
            if (argsOrInitBody eq null) simpleExpr
            else {
              val args = copyPos(argsOrInitBody)(TermInfixContext.toArgClause(argsOrInitBody))
              autoEndPos(startPos)(Term.Apply(simpleExpr, args))
            }
          val x = exprAfterSimpleInit(simpleExprWithArgs, startPos = startPos, canApply = true)
          if (acceptIfAfterOptNL[T]) {
            // the parens belong to the arg clause; only the clause holds the comments after them
            if ((argsOrInitBody ne null) && argsOrInitBody.endTokenIdx <= argsRpPos)
              getEndCommentsAfterParen(argsOrInitBody, argsRpPos)
            x
          } else null
        }
        val complexExpr = if (isBody) null else longerCond()
        complexExpr match {
          case null =>
            // a body follows the parentheses: the comments after them lead it
            markNoTreeEnd(rpPos)
            val after = getEndCommentsAfterParen(simpleExpr, rpPos)
            if (argsOrInitBody ne null) // otherwise, the body will find own comments
              prependBegComment(argsOrInitBody, after)
            simpleExpr -> {
              if (argsOrInitBody ne null)
                maybeAnonymousFunction(exprAfterSimpleInit(argsOrInitBody, argPos, canApply = true))
              else {
                newLinesOpt()
                null
              }
            }
          case x => (x, null)
        }
      }
    }

  private def condExprWithBody[T <: Token: ClassTag]: (Term, Term) = {
    val (cond, bodyOpt) = condExprWithOptionalBody[T]
    if (prev[KwDo]) markNoTreeBeg(prevIndex)
    val body = if (bodyOpt eq null) exprAfterCond() else bodyOpt
    (cond, body)
  }

  // FIXME: when parsing `(2 + 3)`, do we want the ApplyInfix's position to include parentheses?
  // if yes, then nothing has to change here
  // if no, we need eschew autoPos here, because it forces those parentheses on the result of calling prefixExpr
  // see https://github.com/scalameta/scalameta/issues/1083 and https://github.com/scalameta/scalameta/issues/1223
  def expr(location: Location, allowRepeated: Boolean): Term = {
    def inlineMod() = autoPos {
      accept[Ident]
      Mod.Inline()
    }
    val res = autoPosOpt {
      currToken match {
        case _: KwIf => ifClause()
        case _: KwTry =>
          next()
          val body: Term = currToken match {
            case _ if dialect.allowTryWithAnyExpr => expr()
            case _: LeftParen => inParensOnOpen(expr())
            case _: LeftBrace => blockOnBrace()
            case _: Indentation.Indent => blockOnIndent()
            case _ => expr()
          }

          def finallyopt = if (acceptIfAfterOptNL[KwFinally]) Some(expr()) else None

          def tryWithCases(cases: Option[Term.CasesBlock]) = Term.Try(body, cases, finallyopt)
          def tryWithHandler(handler: Term) = Term.TryWithHandler(body, handler, finallyopt)
          def tryInDelims(
              catchPos: Int,
              f: (=> Either[Term, Term.CasesBlock]) => Either[Term, Term.CasesBlock],
              catchSameLine: Boolean = false,
          ): Term = f(casesBlockIfAny(catchSameLine) match {
            case null => Left(blockRaw())
            case x => Right(x)
          }).fold(
            x => tryWithHandler(autoEndPos(catchPos)(x)),
            x => tryWithCases(Some(autoEndPos(catchPos)(x))),
          )

          if (acceptIfAfterOptNL[KwCatch]) currToken match {
            case _: KwCase => tryWithCases(Some(autoPos {
                next()
                toCasesBlock(caseClause(forceSingleExpr = true, catchSameLine = true) :: Nil)
              }))
            case _: Indentation.Indent =>
              tryInDelims(AfterPrevPos.begIndex, indentedOnOpen, isAtCatchSameLine(in.currRegions))
            case _: LeftBrace => tryInDelims(currIndex, inBracesOnOpen)
            case _ => tryWithHandler(expr())
          }
          else tryWithCases(None)

        case _: KwWhile =>
          next()
          val (cond, body) = condExprWithBody[KwDo]
          Term.While(cond, body)
        case _: KwDo =>
          next()
          val body = expr()
          skipAllStatSep()
          accept[KwWhile]
          markNoTreeBeg(prevIndex)
          val cond = condExpr()
          Term.Do(body, cond)
        case _: KwFor =>
          next()
          def enumList =
            if (acceptOpt[LeftBrace]) inBracesAfterOpen(enumerators())
            else if (at[LeftParen]) {
              def parseInParens() = inParensOnOpen(enumerators())
              if (dialect.allowQuietSyntax)
                // Dotty retry in case of `for (a,b) <- list1.zip(list2) yield (a, b)`
                tryParseTry(parseInParens()) match {
                  case null => enumerators()
                  case x => x
                }
              else parseInParens()
            } else maybeIndented(enumerators())
          val enums = autoEndPos(AfterPrevPos)(enumList.reduceWith(Term.EnumeratorsBlock.apply))

          newLinesOpt()
          if (acceptOpt[KwDo]) {
            markNoTreeBeg(prevIndex)
            Term.For(enums, expr())
          } else if (acceptOpt[KwYield]) Term.ForYield(enums, expr())
          else Term.For(enums, expr())
        case _: KwReturn =>
          next()
          if (isExprIntro(currToken, currIndex)) {
            markNoTreeEnd(prevIndex) // `return` with an expression
            Term.Return(expr())
          } else Term.Return(atCurPosEmpty(Lit.Unit()))
        case _: KwThrow =>
          next()
          Term.Throw(expr())
        case _: KwImplicit =>
          next()
          implicitClosure(location)
        case _: LeftBracket if dialect.allowPolymorphicFunctions =>
          val quants = typeParamClauseOpt()
          accept[RightArrow]
          Term.PolyFunction(quants, expr(location, allowRepeated))
        case tok =>
          val isInline = soft.KwInline(tok)
          if (isInline && peek[KwIf]) ifClause(List(inlineMod()))
          else if (isInline && matchesAfterInlineMatchMod(nextNonTrivia(currIndex)))
            inlineMatchClause(inlineMod())
          else {
            val startPos = currIndex
            val t: Term = postfixExpr(startPos, allowRepeated)(location)
            exprOtherRest(t, startPos, allowRepeated)(location)
          }
      }
    }
    maybeAnonymousFunction(res, location)
  }

  private def exprOtherRest(prefix: Term, startPos: Int, allowRepeated: Boolean)(implicit
      location: Location,
  ): Term = {
    @inline
    def addPos[T <: Tree](body: T) = autoEndPos(startPos)(body)
    def repeatedTerm(t: Term, nextTokens: () => Unit): Term = addPos {
      nextTokens()
      Term.Repeated(maybeAnonymousFunction(t, location, includeArg = true))
    }
    @tailrec
    def iter(t: Term): Term = currToken match {
      case _: Equals => t match {
          case _: Term.Ref | _: Term.Apply | _: Quasi =>
            next()
            addPos(Term.Assign(t, expr(location = NoStat, allowRepeated = true)))
          // the last argument clause belongs to `update`
          case t: Term.New if !t.init.is[Quasi] && t.init.argClauses.lengthCompare(1) > 0 =>
            val init = t.init
            val argss = init.argClauses
            val ctorArgss = argss.init
            val ctorEnd = ctorArgss.last.endIndex
            val ctor = atPos(init, ctorEnd)(Init(init.tpe, init.name, ctorArgss))
            iter(copyPos(t)(Term.Apply(atPos(t, ctorEnd)(Term.New(ctor)), argss.last)))
          case _ => t
        }
      case _: Colon => getFewerBracesApplyOnColon(t, startPos) match {
          case null =>
            next()
            if (at[At] || at[Ellipsis] && peek[At])
              iter(addPos(Term.Annotate(t, annots(skipNewLines = false))))
            else if (at[Underscore] && isStar(peekToken)) repeatedTerm(t, nextTwice)
            else
              // this does not necessarily correspond to syntax, but is necessary to accept lambdas
              // check out the `if (token.is[RightArrow]) { ... }` block below
              iter(addPos(Term.Ascribe(t, typeOrInfixType(location))))
          case x => x
        }
      case soft.StarSplice() if allowRepeated && peek[RightParen, Comma] => repeatedTerm(t, next)
      case _: KwMatch =>
        next()
        matchClause(t, startPos)
      case _ => t
    }

    val res: Term = iter(prefix)

    // Now check for a possible arrow and then parse it as lambda.
    //
    // This is a tricky one. In order to parse lambdas, we need to recognize token sequences
    // like `(...) => ...`, `id | _ => ...` and `implicit id | _ => ...`.
    //
    // If we exclude Implicit (which is parsed elsewhere anyway), then we can see that
    // these sequences are non-trivially ambiguous with tuples and self-type annotations
    // (i.e. are not resolvable with static lookahead).
    //
    // Therefore, when we encounter RightArrow, the part in parentheses is already parsed into a Term,
    // and we need to figure out whether that term represents what we expect from a lambda's param list
    // in order to disambiguate. The term that we have at hand might wildly differ from the param list that one would expect.
    // For example, when parsing `() => x`, we arrive at RightArrow having `Lit.Unit` as the parsed term.
    // That's why we later need `convertToParams` to make sense of what the parser has produced.
    //
    // Rules:
    // 1. `() => ...` means lambda
    // 2. `x => ...` means self-type annotation, but only in template position
    // 3. `(x) => ...` means self-type annotation, but only in template position
    // 4a. `x: Int => ...` means self-type annotation in template position
    // 4b. `x: Int => ...` means lambda in block position
    // 4c. `x: Int => ...` means ascription, i.e. `x: (Int => ...)`, in expression position
    // 5a.  `(x: Int) => ...` means lambda
    // 5b. `(using x: Int) => ...` means lambda for dotty
    // 6. `(x, y) => ...` or `(x: Int, y: Int) => ...` or with more entries means lambda
    //
    // A funny thing is that scalac's parser tries to disambiguate between self-type annotations and lambdas
    // even if it's not parsing the first statement in the template. E.g. `class C { foo; x => x }` will be
    // a parse error, because `x => x` will be deemed a self-type annotation, which ends up being inapplicable there.

    // if couldn't convert to params:
    // do nothing, which will either allow self-type annotation parsing to kick in
    // or will trigger an unexpected token error down the line

    def allowName = location != TemplateStat
    def allowParam(hasType: Boolean) = location.funcParamOK && // scala3 requires typed in parens
      !(hasType && dialect.allowFewerBraces) || tokens(startPos).is[LeftParen] && prev[RightParen]

    /* parens around the term before an arrow enclose the lambda's params, or the input is
     * invalid; only the term keeps the comments after them, for the param that copies it */
    if (at[FunctionArrow] && prev[RightParen] && tokens(startPos).is[LeftParen] &&
      res.begTokenIdx > startPos && res.endTokenIdx <= prevIndex) {
      val c = res.endComment
      if (getEndCommentsAfterParen(res, prevIndex) ne null) res.privateSetEndComment(c)
    }
    val funcParamClauseOpt = res match {
      case _ if !at[FunctionArrow] => null
      case _: Lit.Unit => Nil
      case q: Quasi => q.rank match {
          case 0 if allowName => q.become[Term.Param] :: Nil
          case 1 if allowParam(hasType = false) => q.become[Term.Param] :: Nil
          case _ => null
        }
      case t: Term.Tuple =>
        val params = new ListBuffer[Term.Param]
        @tailrec
        def iter(ts: List[Term]): List[Term.Param] = ts match {
          case Nil => params.toList
          case head :: tail => convertToParam(head) match {
              case null => null
              case p =>
                params += p
                iter(tail)
            }
        }
        iter(t.args)
      case t => convertToParam(t) match {
          case null => null
          case p =>
            val ok =
              if (p.decltpe.nonEmpty) allowParam(hasType = true)
              else if (p.mods.nonEmpty) allowParam(hasType = false)
              else allowName
            if (ok) p :: Nil else null
        }
    }

    if (funcParamClauseOpt eq null) res
    else {
      val contextFunction = at[ContextArrow]
      val pc = addPos(funcParamClauseOpt.reduceWith(toParamClause(None)))
      val trm = next(termFunctionBody(location))
      addPos(if (contextFunction) Term.ContextFunction(pc, trm) else Term.Function(pc, trm))
    }
  }

  private def termFunctionBody(location: Location): Term =
    if (location != BlockStat) expr()
    else (currToken match {
      case _: LeftBrace => blockExprOnBrace(isOptional = true)
      case _: Indentation.Indent => blockExprOnIndent()
      case _ => blockOnOther()
    }) match {
      case t: Term.PartialFunction => getDeclTpeOpt(fullTypeOK = false)
          .fold[Term](t)(tpe => autoEndPos(t)(Term.Ascribe(t, tpe)))
      case t => t
    }

  private def convertToParam(tree: Tree): Term.Param = {
    def getModFromName(name: Name): Mod = name.value match {
      case soft.KwUsing() => copyPos(name)(Mod.Using())
      case soft.KwErased() => copyPos(name)(Mod.Erased())
      case _ => null
    }
    @tailrec
    def getMod(t: Tree, mods: List[Mod] = Nil): List[Mod] = t match {
      case t: Term.Name => getModFromName(t) match {
          case null => null
          case mod => mod :: mods
        }
      case t: Term.SelectPostfix => getModFromName(t.name) match {
          case null => null
          case mod => getMod(t.qual, mod :: mods)
        }
      case t: Term.ApplyInfix => t.argClause.values match {
          case (n: Name) :: Nil if t.targClause.isEmpty =>
            val m1 = getModFromName(t.op)
            if (m1 eq null) return null
            val m2 = getModFromName(n)
            if (m2 eq null) return null
            getMod(t.lhs, m1 :: m2 :: mods)
          case _ => null
        }
      case _ => null
    }
    def getNameAndMod(t: Tree): (Name, List[Mod]) = t match {
      case t: Name => (t, Nil)
      case t: Quasi => (t.become[Term.Name], Nil)
      case t: Term.SelectPostfix => getMod(t.qual) match {
          case null => null
          case mods => (t.name, mods)
        }
      case t: Term.ApplyInfix => t.argClause.values match {
          case arg :: Nil if t.targClause.isEmpty =>
            val mod = getModFromName(t.op)
            if (mod eq null) return null
            val name = arg match {
              case n: Term.Placeholder => copyPos(n)(Name.Placeholder())
              case n: Name => n
              case n: Quasi => n.become[Term.Name]
              case _ => return null
            }
            val mods = getMod(t.lhs, mod :: Nil)
            if (mods eq null) return null
            (name, mods)
          case _ => null
        }
      case t: Term.Placeholder => (copyPos(t)(Name.Placeholder()), Nil)
      case t: Term.Eta => getMod(t.expr) match {
          case null => null
          case mods => (atPos(t.endIndex)(Name.Placeholder()), mods)
        }
      case _ => null
    }
    def getType(t: Term): Type = t.becomeOr[Type] {
      case t: Term.Name => copyPos(t)(Type.Name(t.value))
      case t: Term.Function => getTypeFunction(t)
      case t: Term.ApplyType => getType(t.fun) match {
          case null => null
          case fun => copyPos(t)(Type.Apply(fun, t.targClause))
        }
      case _ => null
    }
    def getTypeFunction(t: Term.Function): Type.Function = t.becomeOr[Type.Function](t =>
      getType(t.body) match {
        case null => null
        case tpe =>
          val pc = t.paramClause.becomeOr[Type.FuncParamClause](pc =>
            copyPos(pc)(Type.FuncParamClause(pc.values.map(convertTermParamToType))),
          )
          copyPos(t)(Type.Function(pc, tpe))
      },
    )

    tree.becomeOr[Term.Param] {
      case _: Lit.Unit => null
      // we took the `_` of a parameter for a placeholder before we saw the arrow
      case t: Term.AnonymousFunction => convertToParam(t.body)
      case t: Term.Ascribe => getNameAndMod(t.expr) match {
          case null => null
          case (name, mod) => copyPos(t)(Term.Param(mod, name, Some(t.tpe), None))
        }
      case t => getNameAndMod(t) match {
          case null => null
          case (name, mod) => copyPos(t)(Term.Param(mod, name, None, None))
        }
    }
  }

  private def exprAfterSimple(term: Term, startPos: Int, allowRepeated: Boolean)(implicit
      location: Location,
  ): Term = {
    val postfix = postfixExpr(term, startPos, allowRepeated = allowRepeated)
    exprOtherRest(postfix, startPos, allowRepeated = allowRepeated)
  }

  private def exprAfterSimpleInit(
      term: Term,
      startPos: Int,
      location: Location = NoStat,
      canApply: Boolean = false,
      allowRepeated: Boolean = false,
  ): Term = {
    val simple = simpleExprRest(term, canApply = canApply, startPos = startPos)(location)
    exprAfterSimple(simple, startPos, allowRepeated = allowRepeated)(location)
  }

  private def implicitClosure(location: Location): Term.Function = {
    val implicitPos = prevIndex
    val paramName = if (at[Underscore]) namePlaceholder() else termName()
    val paramTpt = getDeclTpeOpt(fullTypeOK = false)
    val mod = atPos(implicitPos)(Mod.Implicit())
    val param = autoEndPos(implicitPos)(Term.Param(mod :: Nil, paramName, paramTpt, None))
    val params = copyPos(param)(Term.ParamClause(param :: Nil, Some(mod)))
    accept[RightArrow]
    autoEndPos(implicitPos)(Term.Function(params, termFunctionBody(location)))
  }

  // Infix syntax in terms is borderline crazy.
  //
  // For example, did you know that `a * b + (c, d) * (f, g: _*)` means:
  // a.$times(b).$plus(scala.Tuple2(c, d).$times(f, g: _*))?!
  //
  // Actually there's even crazier stuff in scala-compiler.jar.
  // Apparently you can parse and typecheck `a + (bs: _*) * c`,
  // however I'm going to error out on this.
  object TermInfixContext extends InfixContext {
    type Typ = Term
    type Op = Term.Name
    type Unfinished = UnfinishedInfixTerm

    def toArgClause(rhs: Typ): Term.ArgClause = copyPos(rhs)(
      (rhs match {
        case _: Lit.Unit if dialect.allowEmptyInfixArgs => Nil
        // https://dotty.epfl.ch/docs/reference/other-new-features/named-tuples.html#source-incompatibilities
        case Term.Tuple(args) if (args match {
              case (_: Term.Assign) :: Nil => !dialect.allowNamedTuples
              case _ => true
            }) => args
        case _ => rhs :: Nil
      }).reduceWith(Term.ArgClause(_)),
    )

    protected def finishInfixExpr(unf: Unfinished, rhs: Typ, rhsEnd: EndPos): Typ = {
      val lhs = unf.lhs match {
        // https://dotty.epfl.ch/docs/reference/other-new-features/named-tuples.html#source-incompatibilities
        case t @ Term.Tuple(arg :: Nil) if !dialect.allowNamedTuples || !arg.is[Term.Assign] =>
          // the parentheses make no tree: their comments go to the term inside, unless it has them
          prependBegCommentFrom(arg, t)
          appendEndCommentFrom(arg, t)
          arg
        case x => x
      }
      atPos(unf.lhs, rhsEnd)(Term.ApplyInfix(lhs, unf.op, unf.targs, toArgClause(rhs)))
    }

  }

  // In comparison with terms, patterns are trivial.
  implicit object PatInfixContext extends InfixContext {
    type Typ = Pat
    type Op = Term.Name
    type Unfinished = UnfinishedInfix[Typ, Op]

    protected def finishInfixExpr(unf: Unfinished, rhs: Typ, rhsEnd: EndPos): Typ = {
      val lhs = unf.lhs match {
        // https://dotty.epfl.ch/docs/reference/other-new-features/named-tuples.html#source-incompatibilities
        case t @ Pat.Tuple(arg :: Nil) if !dialect.allowNamedTuples || !arg.is[Pat.Assign] =>
          // the parentheses make no tree: their comments go to the pattern inside, unless it has them
          prependBegCommentFrom(arg, t)
          appendEndCommentFrom(arg, t)
          arg
        case x => x
      }
      val args = copyPos(rhs)(
        (rhs match {
          case _: Lit.Unit if dialect.allowEmptyInfixArgs => Nil
          // https://dotty.epfl.ch/docs/reference/other-new-features/named-tuples.html#source-incompatibilities
          case Pat.Tuple(args) if (args match {
                case (_: Pat.Assign) :: Nil => !dialect.allowNamedTuples
                case _ => true
              }) => args
          case _ => rhs :: Nil
        }).reduceWith(Pat.ArgClause.apply),
      )
      atPos(unf.lhs, rhsEnd)(Pat.ExtractInfix(lhs, unf.op, args))
    }

  }

  private object TypeInfixContext extends InfixContext {
    type Typ = Type
    type Op = Type.Name
    type Unfinished = UnfinishedInfix[Typ, Op]

    protected def finishInfixExpr(unf: Unfinished, rhs: Typ, rhsEnd: EndPos): Typ =
      atPos(unf.lhs, rhsEnd)(Type.ApplyInfix(unf.lhs, unf.op, rhs))
  }

  private def getLeadingInfix[A <: Name, B >: Null <: AnyRef](
      lf: InfixLF,
  )(g: A => B)(implicit allowedName: AllowedName[A]): B = peekToken match {
    case op: Ident =>
      def res = g(atCurPos {
        next()
        newLineOpt()
        allowedName.ctor(op.value)
      })
      tryAhead(if (peek[Indentation]) null else lf.invalid.fold(res)(syntaxError(_, at = op)))
    case _ => null
  }

  def postfixExpr(allowRepeated: Boolean): Term = postfixExpr(currIndex, allowRepeated)(NoStat)

  def postfixExpr(startPos: Int, allowRepeated: Boolean)(implicit location: Location): Term = {
    // Start the infix chain.
    // We'll use `a + b` as our running example.
    val rhs0 = prefixExpr(allowRepeated)

    postfixExpr(rhs0, startPos, allowRepeated)
  }

  private def postfixExpr(rhs0: Term, startPos: Int, allowRepeated: Boolean)(implicit
      location: Location,
  ): Term = {
    import TermInfixContext.*
    val base = stack

    def getLhsStartPos(lhs: Typ): Int = if (lhs eq rhs0) startPos else lhs.begIndex

    // Skip to later in the `postfixExpr` method to start mental debugging.
    // rhsStartK/rhsEndK may be bigger than then extent of rhsK,
    // so we really have to track them separately.
    @tailrec
    def loop(rhsK: Typ): Typ = {
      val rhsEndK = prevIndex

      def getPrevLhs(op: Term.Name): Term = reduceStack(base, rhsK, rhsEndK, op)

      def getNextRhs(targs: => Type.ArgClause)(op: Term.Name) =
        getNextRhsWith(op, targs, argumentExprsOrPrefixExpr())

      def getNextRhsWith(op: Term.Name, targs: Type.ArgClause, rhs: Term) = {
        val lhs = getPrevLhs(op)
        val wrap = (lhs eq rhs0) && lhs.begIndex != startPos
        val lhsExt = if (wrap) atPosWithBody(startPos, Term.Tuple(lhs :: Nil), rhsEndK) else lhs
        push(UnfinishedInfixTerm(lhsExt, op, targs))
        Right(rhs)
      }

      def getPostfix(op: Term.Name, targs: Type.ArgClause) = {
        // Infix chain has ended with a postfix expression.
        // This never happens in the running example.
        if (targs.nonEmpty)
          syntaxError("type application is not allowed for postfix operators", at = targs)
        val finQual = getPrevLhs(op)
        val term: Term = atPos(getLhsStartPos(finQual), op)(Term.SelectPostfix(finQual, op))
        Left(term)
      }

      def emptyTypeArgs = atCurPosEmpty(Type.ArgClause(Nil))

      def getPostfixOrNextRhs(op: Term.Name): Either[Term, Term] = {
        // Infix chain continues.
        // In the running example, we're at `a [+] b`.
        val hasTypeArgs = at[LeftBracket] ||
          isIndentingOrEOL(nonOptBracesOK = true) && tryAhead[LeftBracket]
        val targs = if (hasTypeArgs) exprTypeArgs() else emptyTypeArgs

        // Check whether we're still infix or already postfix by testing the current token.
        // In the running example, we're at `a + [b]` (infix).
        // If we were parsing `val c = a b`, then we'd be at `val c = a b[]` (postfix).
        if (if (at[EOL]) nextIf(isInfixArgIntro(peekToken, peekIndex))
          else isIdentOrInfixArgIntro(currToken))
          // Infix chain continues, so we need to reduce the stack.
          // In the running example, base = List(), rhsK = [a].
          getNextRhs(targs)(op) // [a]
        // afterwards, stack = List([a +])
        else {
          val argPos = currIndex
          (currToken match {
            // dotc: a colon after an operator never types a lambda parameter
            case _: Colon => getFewerBracesArgOnColon()
            case _ => null
          }) match {
            case null => getPostfix(op, targs)
            case x => getNextRhsWith(op, targs, autoEndPos(argPos)(Term.Tuple(x :: Nil)))
          }
        }
      }

      val resOpt = currToken match {
        case lf: InfixLF =>
          getLeadingInfix[Term.Name, Either[Term, Term]](lf)(getNextRhs(emptyTypeArgs))
        case _: KwMatch if dialect.allowMatchAsOperator =>
          val op = termName("match")
          val lhs = getPrevLhs(op)
          Right(matchClause(lhs, getLhsStartPos(lhs)))
        case _ if prevIsOutdent() && canProduceLF(in.currRegions) => null
        case t: Unquote =>
          val op = unquote[Term.Name](t)
          getPostfixOrNextRhs(op)
        case t: Ident if !(allowRepeated && soft.StarSplice(t) && peek[RightParen, Comma]) =>
          val op = termName(t)
          getPostfixOrNextRhs(op)
        case _ => null
      }
      resOpt match {
        case Left(x) => x
        case Right(x) =>
          // Try to continue the infix chain.
          loop(x)
        case null =>
          // Infix chain has ended.
          // In the running example, we're at `a + b[]`
          // with base = List([a +]), rhsK = List([b]).
          rhsK
      }
    }

    // Iteratively read the infix chain via `loop`.
    // rhs0 is now [a]
    // If the next token is not an ident or an unquote, the infix chain ends immediately,
    // and `postfixExpr` becomes a fallthrough.
    val rhsN = loop(rhs0)

    // Infix chain has ended.
    // base contains pending UnfinishedInfix parts and rhsN is the final rhs.
    // For our running example, this'll be List([a +]) and [b].
    // Afterwards, lhsResult will be List([a + b]).
    if (rhs0 == rhsN && isDone(base)) rhs0
    else {
      val endPos = prevIndex
      atPosWithBody(startPos, drainStack(base, rhsN, endPos), endPos)
    }
  }

  def prefixExpr(allowRepeated: Boolean)(implicit location: Location): Term = currToken match {
    case Unary(unary) =>
      val startPos = currIndex
      next()
      val res = simpleExpr0(allowRepeated = true, unary = unary)
      if (res ne null) res
      else simpleExprRest(atPos(startPos)(Term.Name(unary.op)), canApply = true, startPos)
    case _ => simpleExpr(allowRepeated)
  }

  def simpleExpr(allowRepeated: Boolean)(implicit location: Location): Term = {
    val res = simpleExpr0(allowRepeated)
    if (res ne null) res
    else throw ParseException(currToken.pos, "illegal start of simple expression")
  }

  // null if the current token cannot start a simple expression
  private def simpleExpr0(allowRepeated: Boolean, unary: Unary = Unary.Noop)(implicit
      location: Location,
  ): Term = {
    var canApply = true
    val startPos = currIndex
    val unaryPos = prevIndex
    val startToken = currToken
    val init = startToken match {
      // the language makes a minus part of the number after it
      case _: NumericConstant[?] if unary eq Unary.Minus =>
        next()
        val lit = literal(unary, unaryPos, startToken, startPos)
        return simpleExprRest(lit, canApply = canApply, startPos = unaryPos)

      case MacroQuoted(term) => term
      case MacroSplicedIdent(term) => term
      case _: Literal => literal()
      case _: Interpolation.Id => interpolateTerm()
      case _: Xml.Start => xmlTerm()
      case _: Ident | _: KwThis | _: KwSuper | _: Unquote => path().become[Term]
      case _: Underscore => atCurPosNext(Term.Placeholder())
      case _: LeftParen => inParensOrTupleOrUnitExpr(allowRepeated = allowRepeated)
      case _: LeftBrace =>
        canApply = false
        blockExprOnBrace()
      case _: Indentation.Indent =>
        canApply = false
        blockExprOnIndent()
      case _: KwNew =>
        canApply = false
        autoPos {
          next()
          val tpl = TemplateOwnerContext.within(OwnedByTrait)(template())
          tpl.inits match {
            case init :: Nil if !prev[RightBrace] && tpl.earlyClause.isEmpty && tpl.body.isEmpty =>
              Term.New(init)
            case _ => Term.NewAnonymous(tpl)
          }
        }
      case _ => return null
    }

    val res = simpleExprRest(init, canApply = canApply, startPos = startPos)
    if (unary eq Unary.Noop) res
    // any other operator folds only into a literal that nothing follows
    else if ((res eq init) && startToken.is[Literal]) literal(unary, unaryPos, startToken, startPos)
    else autoEndPos(unaryPos)(Term.ApplyUnary(atPos(unaryPos)(Term.Name(unary.op)), res))
  }

  @tailrec
  private def simpleExprRest(t: Term, canApply: Boolean, startPos: Int)(implicit
      location: Location,
  ): Term = {
    @inline
    def addPos(body: Term): Term = autoEndPos(startPos)(body)
    currToken match {
      case _: AtEOL if (peekToken match {
            case _: Dot => true
            case t: OpenDelim if canApply => isIndentingOrEOL(t.is[LeftBrace])
            case _ => false
          }) =>
        next()
        simpleExprRest(t, canApply, startPos)
      case _: Dot =>
        next()
        val isMatch = dialect.allowMatchAsOperator && acceptOpt[KwMatch]
        val clause =
          if (isMatch) matchClause(t, startPos, isSelect = true) else selector(t, startPos)
        simpleExprRest(clause, canApply = !isMatch, startPos = startPos)
      case _: LeftBracket =>
        @tailrec
        def isOk(tree: Tree): Boolean = tree match {
          case _: Quasi | _: Term.Name | _: Term.Select | _: Term.Apply | _: Term.ApplyInfix |
              _: Term.ApplyUnary | _: Term.New | _: Term.Placeholder | _: Term.Interpolate |
              _: Term.SplicedMacroExpr | _: Term.PolyFunction => true
          case Term.Block(t :: Nil) => isOk(t)
          case _ => false
        }
        if (isOk(t)) {
          var app: Term = t
          doWhile { app = addPos(Term.ApplyType(app, exprTypeArgs())) }(at[LeftBracket])
          simpleExprRest(app, canApply = true, startPos = startPos)
        } else t
      case tok @ (_: LeftParen | _: LeftBrace) if canApply =>
        def argClause = if (tok.is[LeftBrace]) getArgClauseOnBrace() else getArgClauseOnParen()
        val arguments = addPos(Term.Apply(t, argClause))
        simpleExprRest(arguments, canApply = true, startPos = startPos)
      case _: Colon =>
        val res = getFewerBracesApplyOnColon(t, startPos, okSingleLineLambda = true)
        if (res ne null) res else t
      case _: Underscore if canApply =>
        next()
        addPos(Term.Eta(t))
      case _ => t
    }
  }

  private def getFewerBracesArgOnColon(
      okSingleLineLambda: Boolean = false,
      location: Location = NoStat,
  ): Term =
    if (!dialect.allowFewerBraces) null
    else {
      val colonPos = currIndex
      def addPos(term: Term) = autoEndPos(colonPos)(term)
      def tryGetArgAsLambdaBlock(postCheck: => Boolean) = {
        val arg = tryGetArgAsLambda(okSingleLineLambda)
        if ((arg ne null) && postCheck) addPos(toBlockRaw(arg :: Nil)) else null
      }
      peekToken match {
        case _: Indentation.Indent =>
          next()
          val res = tryAhead(tryGetArgAsLambdaBlock(acceptIfAfterOptNL[Indentation.Outdent]))
          if (res ne null) res else addPos(blockExprOnIndent(keepBlock = true))
        case _: Indentation => syntaxError("expected fewer-braces method body", currToken)
        case _: AtEOL =>
          val colon = currToken
          nextTwice()
          val argOpt = tryGetArgAsLambdaBlock(true)
          if (argOpt eq null) syntaxError("expected fewer-braces method body", colon)
          argOpt
        // spec: fewer-braces lambda arg might start only after certain tokens
        case _ if !isFewerBracesPrefix(prevToken) => null
        // dotc: a colon in a parenthesized expression before `) =>` types a parameter
        case _ if (location eq PostfixStat) && inRegionParen && {
              val end = findCloseDelim(currIndex)
              end >= 0 && tokens(nextNonTriviaAt(end)).is[FunctionArrow]
            } => null
        case _ => tryAhead(tryGetArgAsLambdaBlock(true))
      }
    }

  private def tryGetArgAsLambda(okSingleLine: Boolean): Term.FunctionLike = Try {
    val paramPos = currIndex
    def getFunctionTerm(params: Term.ParamClause): Term.FunctionTerm = {
      def impl(f: (Term.ParamClause, Term) => Term.FunctionTerm) = {
        val bodyOpt =
          if (nextIfIndentAhead()) blockExprOnIndent()
          else if (okSingleLine && !inRegionParen || isCurriedLambdaAfter(currIndex, in.currRegions))
            next(expr())
          else null
        if (bodyOpt eq null) null else autoEndPos(paramPos)(f(params, bodyOpt))
      }
      currToken match {
        case _: RightArrow => impl(Term.Function.apply)
        case _: ContextArrow => impl(Term.ContextFunction.apply)
        case _ => null
      }
    }
    def getPolyFunction(params: Type.ParamClause): Term.PolyFunction =
      if (at[RightArrow]) {
        // spec: more lambda starts may follow `[T] =>`, before the indented body
        val bodyOpt =
          if (nextIfIndentAhead()) blockExprOnIndent() else tryAhead(tryGetArgAsLambda(okSingleLine))
        if (bodyOpt eq null) null else autoEndPos(paramPos)(Term.PolyFunction(params, bodyOpt))
      } else null

    /**
     * We need to handle param and then open indented region, otherwise only the block will be
     * handles and any `.` will be accepted into the block:
     * ```
     * .map: a =>
     * a+1
     * .filter: x =>
     * x > 2
     * ```
     * Without manual handling here, filter would be included for `(a+1).filter`
     */
    def getParamAsFunction(pt: Option[Mod.ParamsType]) = {
      val param = getParamWithPos(pt.toList, fullTypeOK = false)
      getFunctionTerm(copyPos(param)(reduceAs(param :: Nil, toParamClause(pt))))
    }
    def getParamWithPos(mods: List[Mod], fullTypeOK: Boolean) = autoPos(getParam(mods, fullTypeOK))
    @tailrec
    def getParam(mods: List[Mod], fullTypeOK: Boolean): Term.Param = {
      def afterName(name: Name) = {
        val tpe = if (fullTypeOK || mods.nonEmpty) getDeclTpeOpt(fullTypeOK = fullTypeOK) else None
        Term.Param(mods, name, tpe, None)
      }
      currToken match {
        case t: Ellipsis => ellipsis[Term.Param](t, 1)
        case t: Ident =>
          val mod =
            if (peek[Ident, Unquote]) t.text match {
              case soft.KwErased() => atCurPosNext(Mod.Erased())
              case soft.KwUsing() => atCurPosNext(Mod.Using())
              case _ => null
            }
            else null
          if (mod eq null) afterName(termName(t)) else getParam(mod :: mods, fullTypeOK)
        case t: Unquote =>
          val isParamName = mods.nonEmpty || fullTypeOK && peek[Colon]
          if (isParamName) afterName(termName()) else unquote[Term.Param](t)
        case _: Underscore => afterName(namePlaceholder())
        case _ => syntaxErrorExpected[Ident]
      }
    }

    currToken match {
      case _: LeftParen => getFunctionTerm(autoPos(
          inParensOnOpenOr {
            val pt = if (at[KwImplicit]) Some(atCurPosNext(Mod.Implicit())) else None
            val mods = pt.toList
            commaSeparated(getParamWithPos(mods, fullTypeOK = true)).reduceWith(toParamClause(pt))
          }(Term.ParamClause(Nil)),
        ))
      case _: LeftBracket => getPolyFunction(typeParamClauseOnBracket())
      case t: Ellipsis if t.rank == 2 => getFunctionTerm(ellipsis[Term.ParamClause](t))
      case _: Ident | _: Unquote | _: Underscore | _: Ellipsis => getParamAsFunction(None)
      case _: KwImplicit => getParamAsFunction(Some(atCurPosNext(Mod.Implicit())))
      case _ => null
    }
  }.getOrElse(null)

  private def getFewerBracesApplyOnColon(
      fun: Term,
      startPos: Int,
      okSingleLineLambda: Boolean = false,
  )(implicit location: Location): Term = {
    val colonPos = currIndex
    val arg = getFewerBracesArgOnColon(okSingleLineLambda, location)
    if (arg eq null) null else getApplyOnColonArg(fun, startPos, colonPos, arg)
  }

  /** only with a colon argument, `(a)` becomes `a`, with the comments around its parentheses */
  private def getFewerBracesApplyOnOperandColon(lpPos: Int, args: List[Term])(implicit
      location: Location,
  ): Term = {
    val rpPos = prevIndex
    val colonPos = currIndex
    val arg = getFewerBracesArgOnColon(okSingleLineLambda = true, location)
    if (arg eq null) null
    else getApplyOnColonArg(makeTupleTerm(lpPos, args, rpPos), lpPos, colonPos, arg)
  }

  private def getApplyOnColonArg(fun: Term, startPos: Int, colonPos: Int, arg: Term)(implicit
      location: Location,
  ): Term = {
    val endPos = AutoPos.endIndex
    val argClause = atPos(colonPos, endPos)(Term.ArgClause(arg :: Nil))
    val arguments = atPos(startPos, endPos)(Term.Apply(fun, argClause))
    simpleExprRest(arguments, canApply = true, startPos = startPos)
  }

  private def argumentExprsOrPrefixExpr()(implicit location: Location): Term = {
    val isBrace = at[LeftBrace]
    if (!isBrace && !at[LeftParen]) prefixExpr(allowRepeated = false)
    else {
      val lpPos = currIndex
      val args =
        if (isBrace) checkNoTripleDot(blockExprOnBrace(allowRepeated = true)) :: Nil
        else exprsInParensOnOpen(argumentExpr(PostfixStat))
      def getRest() = simpleExprRest(makeTupleTerm(lpPos, args), canApply = true, startPos = lpPos)
      currToken match {
        case _: Dot | _: OpenDelim | _: Underscore => getRest()
        // see ArgumentExprs in:
        // https://scala-lang.org/files/archive/spec/2.13/13-syntax-summary.html#context-free-syntax
        case _: EOL if !isBrace && !dialect.allowSignificantIndentation && tryAhead[LeftBrace] =>
          getRest()
        case tok =>
          // spec: a colon argument applies to the expression in parentheses
          val app = if (tok.is[Colon]) getFewerBracesApplyOnOperandColon(lpPos, args) else null
          if (app ne null) app
          else makeTupleTermWith(lpPos, args) { arg =>
            val res = arg match {
              case _: Term.PartialFunction => arg // leave `_` in `{ case … }` to the caller
              case _ => if (isBrace) maybeAnonymousFunction(arg) else arg
            }
            getTupleSingleTerm(res, !isBrace)
          }
      }
    }
  }

  private def argumentExpr(location: Location): Term = currToken match {
    case t @ Ellipsis(2) => syntaxError(Messages.QuasiquoteRankMismatch(2, 1), at = t)
    case _ => expr(location = location, allowRepeated = true)
  }

  private def getArgClauseOnBrace(): Term.ArgClause = autoPos {
    val arg = blockExprOnBrace(allowRepeated = true)
    Term.ArgClause(arg :: Nil)
  }

  private def getArgClauseOnParen(location: Location = NoStat): Term.ArgClause = autoPos(
    inParensOnOpenOr(currToken match {
      case t @ Ellipsis(2) => (ellipsis[Term](t) :: Nil).reduceWith(Term.ArgClause(_))
      case x =>
        val using = x.text == soft.KwUsing.name && mightStartStat(peekToken)
        val mod = if (using) Some(atCurPosNext(Mod.Using())) else None
        argumentExprsInParens(location).reduceWith(Term.ArgClause(_, mod))
    })(Term.ArgClause(Nil)),
  )

  private def argumentExprsInParens(location: Location): List[Term] =
    commaSeparated(argumentExpr(location))

  private def checkNoTripleDot[T <: Tree](tree: T): T = tree match {
    case q: Quasi if q.rank == 2 => syntaxError(Messages.QuasiquoteRankMismatch(q.rank, 1), at = q)
    case t => t
  }

  private def isCaseIntro(): Boolean = at[KwCase] && isCaseIntroOnKwCase()

  // call it only if token is KwCase
  private def isCaseIntroOnKwCase(): Boolean = !peekToken.isClassOrObject

  private def blockExprPartial[T <: Token: ClassTag](orElse: => Term): Term = {
    val startPos = currIndex
    val term = blockExprMaybePartialRaw()
    if (term eq null) orElse
    else {
      acceptAfterOptNL[T]
      autoEndPos(startPos)(term)
    }
  }

  private def blockExprMaybePartialRaw(): Term = {
    val isPartial = peekToken match {
      case _: KwCase => ahead(isCaseIntroOnKwCase())
      case _: Ellipsis => ahead(peek[KwCase])
      case _ => false
    }
    if (isPartial) next(Term.PartialFunction(caseClauses())) else null
  }

  private def blockRaw(allowRepeated: Boolean = false): Term.Block =
    toBlockRaw(blockStatSeq(allowRepeated = allowRepeated))

  private def blockMaybeRaw(allowRepeated: Boolean = false, keepBlock: Boolean): Term =
    blockStatSeq(allowRepeated = allowRepeated) match {
      case (t: Term) :: Nil if !(keepBlock || hasDetachedCommentAfter(t)) => t
      case stats => toBlockRaw(stats)
    }

  private def hasDetachedCommentBefore(t: Tree): Boolean =
    isPrecededByDetachedComment(t.begTokenIdx - 1, 0)

  private def hasDetachedCommentAfter(t: Tree): Boolean =
    isPrecededByDetachedComment(currIndex, t.endTokenIdx)

  private def isTreeWithDetachedComments(t: Tree): Boolean = hasDetachedCommentBefore(t) ||
    hasDetachedCommentAfter(t)

  private def blockOnIndent(keepBlock: Boolean = false): Term = {
    val keep = keepBlock || !prevToken.is[Colon] && !commentsTrail(
      prevToken,
    ) && continuesTree(prevToken, prevIndex) && isAfterDetachedComment(prevIndex)
    autoEndPosOpt(AfterPrevPos)(indentedOnOpen(blockMaybeRaw(keepBlock = keep)))
  }

  private def blockExprOnIndent(keepBlock: Boolean = false): Term =
    blockExprPartial[Indentation.Outdent](blockOnIndent(keepBlock))

  private def blockOnBrace(fstats: => List[Stat]): Term = autoPos(toBlockRaw(inBracesOnOpen(fstats)))
  private def blockOnBrace(allowRepeated: Boolean = false): Term =
    blockOnBrace(blockStatSeq(allowRepeated = allowRepeated))

  private def blockExprOnBrace(allowRepeated: Boolean = false, isOptional: Boolean = false): Term =
    blockExprPartial[RightBrace](
      if (isOptional) blockOnOther(allowRepeated) else blockOnBrace(allowRepeated),
    )

  private def blockOnOther(allowRepeated: Boolean = false): Term = {
    val start = currEmptyIndex
    val afterPrev = AfterPrevPos.begIndex // the first statement takes the comments from there
    blockStatSeq(allowRepeated = allowRepeated) match {
      case (term: Term) :: Nil => term
      case (q: Quasi) :: Nil => q.become[Term]
      case Nil => autoEndPos(start)(toBlockRaw(Nil))
      case stats => autoEndPos(afterPrev)(toBlockRaw(stats))
    }
  }

  /**
   * @param catchSameLine
   *   whether the case is in a same-line catch handler. If so, a `case` after the arrow starts a
   *   partial function.
   */
  def caseClause(forceSingleExpr: Boolean = false, catchSameLine: Boolean = false): Case = {
    expectNot[KwCase]
    autoEndPos(prevIndex) {
      def caseBody() = {
        accept[RightArrow]
        if (at[Indentation.Indent]) {
          val body = blockExprOnIndent()
          // spec: a leading infix line after the block continues the body
          if (!at[InfixLF]) body
          else exprAfterSimple(body, body.begIndex, allowRepeated = false)(BlockStat)
        } else if (catchSameLine && isCaseIntro()) autoPos(Term.PartialFunction(caseClauses()))
        else if (forceSingleExpr) expr(location = BlockStat, allowRepeated = false)
        else blockOnOther()
      }
      val pat = pattern()
      if (!at[KwIf]) Case(pat, None, caseBody())
      else {
        // Scala 3 sub-cases: the guard is parsed normally (a trailing `match` becomes a
        // match-as-operator expression), then disambiguated by what follows -- a second
        // `if`, or the absence of `=>`, marks the guard `match` as a sub-match. A guard
        // followed by `=>` stays an ordinary boolean guard (which may itself be a match).
        def asSubMatch(t: Term.Match) = copyPos(t)(Term.SubMatch(t.expr, t.casesBlock, t.mods))
        markNoTreeBeg(currIndex)
        val firstGuard = guardOnIf()
        if (at[KwIf]) guardOnIf() match {
          case t: Term.Match => Case(pat, Some(firstGuard), asSubMatch(t))
          case t => syntaxError("`match` expected", at = t)
        }
        else firstGuard match {
          case t: Term.Match if !at[RightArrow] => Case(pat, None, asSubMatch(t))
          case _ => Case(pat, Some(firstGuard), caseBody())
        }
      }
    }
  }

  def quasiquoteCase(): Case = entrypointCase()

  def entrypointCase(): Case = {
    accept[KwCase]
    caseClause()
  }

  def toCasesBlock(cases: List[Case]): Term.CasesBlock = cases.reduceWith(Term.CasesBlock.apply)
  def casesBlock(): Term.CasesBlock = toCasesBlock(caseClauses())

  def casesBlockIfAny(catchSameLine: Boolean = false): Term.CasesBlock =
    caseClausesIfAny(catchSameLine) match {
      case null => null
      case x => toCasesBlock(x)
    }

  def caseClauses(): List[Case] = caseClausesIfAny() match {
    case null => syntaxErrorExpected[KwCase]
    case x => x
  }

  def caseClausesIfAny(catchSameLine: Boolean = false): List[Case] = {
    val cases = new ListBuffer[Case]
    @tailrec
    def iter(): Unit = currToken match {
      case t: Ellipsis =>
        cases += ellipsis[Case](t, 1, accept[KwCase])
        skipAllStatSep()
        iter()
      case _: KwCase if isCaseIntroOnKwCase() =>
        next()
        val quasiCase =
          unquoteOpt[Case](!(peek[RightArrow, KwIf] || continuesPatternAfterUnquote(peekToken)))
        cases += (if (quasiCase eq null) caseClause(catchSameLine = catchSameLine) else quasiCase)
        if (quasiCase ne null) skipAllStatSep()
        else if (currToken.is[StatDelim]) tryAhead(isCaseIntro())
        iter()
      case _ =>
    }
    iter()
    if (cases.isEmpty) null else cases.toList
  }

  private def continuesPatternAfterUnquote(token: Token): Boolean = token match {
    case _: Dot | _: LeftParen | _: LeftBracket | _: Colon | _: At | _: Ident | _: Unquote => true
    case _ => false
  }

  private def guardOnIf(): Term = {
    next()
    postfixExpr(allowRepeated = false)
  }

  private def enumeratorGuardOnIf() = autoPos(Enumerator.Guard(guardOnIf()))

  def enumerators(): List[Enumerator] = listBy[Enumerator] { enums =>
    def notEnumsEnd(token: Token): Boolean = token match {
      case _: Indentation.Outdent | _: CloseDelim | _: KwDo | _: KwYield => false
      case _ => true
    }
    doWhile {
      enums += enumerator(isFirst = enums.isEmpty)
      while (at[KwIf]) enums += enumeratorGuardOnIf()
    }(
      if (currToken.is[StatDelim]) nextIf(notEnumsEnd(peekToken))
      else isImplicitStatSep() && notEnumsEnd(currToken),
    )
  }

  private def enumerator(isFirst: Boolean = false): Enumerator = currToken match {
    case _: KwIf if !isFirst => enumeratorGuardOnIf()
    case t: Ellipsis => ellipsis[Enumerator](t, 1)
    case t: Unquote if !(peek[Equals, LeftArrow] || continuesPatternAfterUnquote(peekToken)) =>
      unquote[Enumerator](t) // support for q"for ($enum1; ..$enums; $enum2)"
    case _ => generator()
  }

  def quasiquoteEnumerator(): Enumerator = entrypointEnumerator()

  def entrypointEnumerator(): Enumerator = enumerator()

  private def generator(): Enumerator = autoPos {
    if (acceptOpt[KwVal])
      deprecationWarning("val keyword in for comprehension is deprecated", at = prevToken)
    val isCase = acceptOpt[KwCase]

    val pat = noSeq.pattern1(isForComprehension = true)
    val hasEq = acceptOpt[Equals]
    if (!hasEq) accept[LeftArrow]
    val rhs = if (at[Indentation.Indent]) blockOnIndent() else expr()

    if (hasEq) Enumerator.Val(pat, rhs)
    else if (isCase) Enumerator.CaseGenerator(pat, rhs)
    else Enumerator.Generator(pat, rhs)
  }

  /* -------- PATTERNS ------------------------------------------- */

  /**
   * Methods which implicitly propagate whether the initial call took place in a context where
   * sequences are allowed. Formerly, this was threaded through methods as boolean seqOK.
   */
  trait SeqContextSensitive extends PatternContextSensitive {

    // is a sequence pattern _* allowed?
    def isSequenceOK: Boolean
    def isNamedTupleOk: Boolean = false

    def patterns(): List[Pat] = commaSeparated(pattern())

    def pattern(): Pat = patternAlternatives(Nil, Nil)

    // `begs` holds where each of `pats` starts, at the parens around it if any
    @tailrec
    private def patternAlternatives(pats: List[Pat], begs: List[Int]): Pat = {
      val begPos = currIndex
      val pat = pattern1()
      checkNoTripleDot(pat)
      if (Keywords.PatAlt(currToken)) {
        markNoTreeEnd(currIndex)
        next()
        patternAlternatives(pat :: pats, begPos :: begs)
      } else if (pats.isEmpty) pat
      else {
        val endPos = prevIndex
        @tailrec
        def loop(rtAll: Pat, pats: List[Pat], begs: List[Int]): Pat = pats match {
          case ltOne :: rest =>
            loop(atPos(begs.head, endPos)(Pat.Alternative(ltOne, rtAll)), rest, begs.tail)
          case _ => rtAll
        }
        loop(pat, pats, begs)
      }
    }

    def quasiquotePattern(): Pat = {
      // NOTE: As per quasiquotes.md
      // * p"x" => Pat.Var (ok)
      // * p"X" => Pat.Var (needs postprocessing, parsed as Term.Name)
      // * p"`x`" => Term.Name (ok)
      // * p"`X`" => Term.Name (ok)
      val nonbqIdent = at[Ident] && !currToken.isBackquoted
      argumentPattern() match {
        case pat: Term.Name if nonbqIdent => copyPos(pat)(Pat.Var(pat))
        case pat => pat
      }
    }

    def entrypointPattern(): Pat = pattern()

    def unquotePattern(): Pat = dropAnyBraces(pattern())

    private def getSeqWildcard(isEnabled: Boolean, elseF: => Pat, mapF: Pat => Pat = identity) =
      if (isEnabled && at[Underscore]) autoPosIf(getSeqWildcardAtUnderscore()) match {
        case null => elseF
        case x => mapF(x)
      }
      else elseF

    private def getSeqWildcardAtUnderscore() =
      if (isSequenceOK && isStar(peekToken)) tryParse {
        nextTwice() // skip underscore and star
        newLinesOpt()
        val isArgListEnd = at[RightParen, RightBrace, EOF]
        if (isArgListEnd) Pat.SeqWildcard() else null
      }
      else null

    def pattern1(isForComprehension: Boolean = false): Pat = {
      val startPos = currIndex
      val p = pattern2(isForComprehension)
      @inline
      def typed() = Pat.Typed(p, super.patternTyp(allowInfix = false))
      val pat = p match {
        case _ if !at[Colon] => p
        case _: Quasi | _: Pat.Var =>
          next()
          getSeqWildcard(dialect.allowColonForExtractorVarargs, typed(), Pat.Bind(p, _))
        case _: Pat.Wildcard =>
          next()
          getSeqWildcard(dialect.allowColonForExtractorVarargs, typed())
        case _: Pat if dialect.allowAllTypedPatterns =>
          next()
          typed()
        case _: Pat => p
      }
      if (pat eq p) p else autoEndPos(startPos)(pat)
    }

    def pattern2(isForComprehension: Boolean = false): Pat = {
      val startPos = currIndex
      val p = pattern3(isForComprehension)
      val pat = p match {
        case _ if !at[At] => p
        case _: Quasi =>
          next()
          Pat.Bind(p, pattern3())
        case _: Term.Name =>
          syntaxError("Pattern variables must start with a lower-case letter. (SLS 8.1.1.)", at = p)
        case p: Pat.Var =>
          next()
          Pat.Bind(p, getSeqWildcard(dialect.allowAtForExtractorVarargs, pattern3()))
        case _: Pat.Wildcard =>
          val pEnd = prevIndex
          next()
          val rhs = getSeqWildcard(dialect.allowAtForExtractorVarargs, pattern3())
          // `_ @` makes no tree to hold the comments before `@`
          if (options.captureComments) prependBegComment(rhs, commentsAfter(pEnd))
          rhs
        case p => p
      }
      if (pat eq p) p else autoEndPos(startPos)(pat)
    }

    def pattern3(isForComprehension: Boolean = false): Pat = {
      import PatInfixContext.*
      val startPos = currIndex
      val lhs = simplePattern(badPattern3, isForComprehension = isForComprehension)
      val base = stack
      @tailrec
      def loop(rhs: Typ): Typ = currToken match {
        case _: Unquote | Keywords.NotPatAlt() =>
          // keep the parens around the first operand, where the infix starts
          val wrap = (rhs eq lhs) && lhs.begIndex != startPos
          val lhsExt = if (wrap) atPosWithBody(startPos, Pat.Tuple(lhs :: Nil), prevIndex) else rhs
          val op = termName()
          expectNot[LeftBracket]("infix patterns cannot have type arguments")
          reduceAndPush(base, lhsExt, op)(UnfinishedInfix.apply)
          loop(simplePattern(badPattern3, isRhs = true))
        case _ => drainStack(base, rhs, rhs)
      }
      loop(lhs)
    }

    def badPattern3(tok: Token): Nothing = {
      import PatInfixContext.*
      def isComma = tok.is[Comma]
      def isDelimiter = tok.isAny[RightParen, RightBrace]
      def isCommaOrDelimiter = isComma || isDelimiter
      val (isUnderscore, isStar) = stack match {
        case UnfinishedInfix(lhs, Term.Name("*")) :: _ => (lhs.is[Pat.Wildcard], true)
        case _ => (false, false)
      }
      val preamble = "bad simple pattern:"
      val subtext = (isUnderscore, isStar, isSequenceOK) match {
        case (true, true, true) if isComma =>
          "bad use of _* (a sequence pattern must be the last pattern)"
        case (true, true, true) if isDelimiter => "bad brace or paren after _*"
        case (true, true, false) if isDelimiter => "bad use of _* (sequence pattern not allowed)"
        case (false, true, true) if isDelimiter => "use _* to match a sequence"
        case (false, true, _) if isCommaOrDelimiter => "trailing * is not a valid pattern"
        case _ => null
      }
      val msg = if (subtext != null) s"$preamble $subtext" else "illegal start of simple pattern"
      syntaxError(msg, at = tok)
    }

    def simplePattern(
        onError: Token => Nothing,
        isRhs: Boolean = false,
        isForComprehension: Boolean = false,
    ): Pat = PatternContext.within {
      val startPos = currIndex
      autoEndPosOpt(startPos) {
        currToken match {
          case Unary(unary) if tryAhead[Literal] => literal(unary)
          case sidToken @ (_: Ident | _: KwThis | _: Unquote) =>
            val sid = stableId()
            val targs = if (at[LeftBracket]) super.patternTypeArgs() else null
            if (at[LeftParen]) {
              val ref = sid.become[Term]
              Pat.Extract(
                if (targs eq null) ref else autoEndPos(sid)(Term.ApplyType(ref, targs)),
                autoPos(argumentPatterns().reduceWith(Pat.ArgClause.apply)),
              )
            } else {
              if (targs ne null)
                syntaxError(s"pattern must be a value or have parens: $sid$targs", at = currToken)
              sid match {
                case name: Term.Name if isNamedTupleOk && acceptOpt[Equals] =>
                  Pat.Assign(name, noSeqWithNamed.pattern())
                case name: Term.Name if soft.StarSplice(currToken) && tryAhead[RightParen, Comma] =>
                  Pat.Repeated(name)
                case name: Term.Name.Quasi => name.become[Pat]
                case name: Term.Name =>
                  if (if (!isForComprehension && sidToken.isBackquoted) at[Colon, At]
                    else {
                      val first = name.value.head
                      first == '_' || Character.getType(first) == Character.LOWERCASE_LETTER ||
                      dialect.allowUpperCasePatternVarBinding && at[At]
                    }) Pat.Var(name)
                  else name
                case select: Term.Select => select
                case _ => unreachable(Map(
                    "token" -> currToken,
                    "tokenStructure" -> currToken.structure,
                    "sid" -> sid,
                    "sidStructure" -> sid.structure,
                  ))
              }
            }
          case _: Underscore => getSeqWildcardAtUnderscore() match {
              case null => next(Pat.Wildcard())
              case x => x
            }
          case MacroQuoted(term) => Pat.Macro(term)
          case _: Literal => literal()
          case _: Interpolation.Id => interpolatePat()
          case _: Xml.Start => xmlPat()
          case _: LeftParen =>
            val patterns = inParensOnOpenOr(noSeqWithNamed.patterns())(Nil)
            makeTuple(startPos, patterns, Lit.Unit(), Pat.Tuple.apply) {
              case t: Pat.Assign if dialect.allowNamedTuples => Left(t :: Nil)
              case t if !isRhs => Right(t)
              case t @ Pat.Tuple(_ :: Nil) => Right(t)
              case t => Left(t :: Nil)
            }
          case _: KwGiven =>
            markNoTreeEnd(currIndex)
            next()
            Pat.Given(super.patternTyp(allowInfix = false))
          case t => onError(t)
        }
      }
    }

  }

  /** The implementation of the context sensitive methods for parsing outside of patterns. */
  object outPattern extends PatternContextSensitive {}

  /** The implementation for parsing types in the pattern of a type case. */
  object inTypeCasePat extends PatternContextSensitive {
    override def isInTypeCasePat: Boolean = true
  }

  /** The implementation for parsing inside of patterns at points where sequences are allowed. */
  object seqOK extends SeqContextSensitive {
    val isSequenceOK = true
  }

  /** The implementation for parsing inside of patterns at points where sequences are disallowed. */
  object noSeq extends SeqContextSensitive {
    val isSequenceOK = false
  }

  /* In addition to above named tuple patterns are allowed*/
  object seqOKWithNamed extends SeqContextSensitive {
    val isSequenceOK = true
    override val isNamedTupleOk: Boolean = true
  }

  object noSeqWithNamed extends SeqContextSensitive {
    val isSequenceOK = false
    override def isNamedTupleOk: Boolean = true
  }

  /**
   * These are default entry points into the pattern context sensitive methods: they are all
   * initiated from non-pattern context.
   */
  def typ(inParam: Boolean = false, typeLoc: TypeLocation = TypeLocation.Other) = outPattern
    .typ(inParam = inParam, typeLoc = typeLoc)
  def paramType() = outPattern.paramType()
  private def typeBlock() = outPattern.typeBlock()
  def typeIndentedOpt() = outPattern.typeIndentedOpt()
  def quasiquoteType() = outPattern.quasiquoteType()
  def entrypointType() = outPattern.entrypointType()
  def startInfixType(typeLoc: TypeLocation = TypeLocation.Other) = outPattern.infixType(typeLoc)
  def startModType() = outPattern.annotType()
  def exprTypeArgs() = outPattern.typeArgsInBrackets()
  def exprSimpleType() = outPattern.simpleType()
  def typeBounds() = outPattern.typeBounds()

  /** Default entry points into some pattern contexts. */
  def pattern(): Pat = noSeq.pattern()
  def quasiquotePattern(): Pat = seqOK.quasiquotePattern()
  def entrypointPattern(): Pat = seqOK.entrypointPattern()
  def unquotePattern(): Pat = noSeq.unquotePattern()
  def unquoteSeqPattern(): Pat = seqOK.unquotePattern()
  def seqPatterns(): List[Pat] = seqOKWithNamed.patterns()
  def argumentPattern(): Pat = seqOK.pattern()
  def argumentPatterns(): List[Pat] = inParens(if (at[RightParen]) Nil else seqPatterns())
  def xmlLiteralPattern(): Pat = syntaxError("XML literals are not supported", at = currToken)
  def patternTyp() = noSeq.patternTyp(allowInfix = true)
  def patternTypeArgs() = noSeq.patternTypeArgs()

  /* -------- MODIFIERS and ANNOTATIONS ------------------------------------------- */

  private def privateModifier(): Mod = accessModifier(Mod.Private(_))

  private def protectedModifier(): Mod = accessModifier(Mod.Protected(_))

  private def accessModifier(mod: Ref => Mod): Mod = autoPos {
    next()
    if (!acceptOpt[LeftBracket]) mod(anonName())
    else {
      val result = mod(
        if (at[KwThis]) anonThis()
        else termName().becomeOr[Ref](x => copyPos(x)(Name.Indeterminate(x.value))),
      )
      accept[RightBracket]
      result
    }
  }

  private def badModifier(tok: Token, isLocal: Boolean): Nothing = {
    val local = if (isLocal) "local " else ""
    syntaxError(s"${local}modifier expected but ${tok.text} found", at = tok)
  }

  private def modifier(tok: ModifierKeyword, isLocal: Boolean): Mod = tok match {
    case _: KwAbstract => atCurPosNext(Mod.Abstract())
    case _: KwFinal => atCurPosNext(Mod.Final())
    case _: KwSealed => atCurPosNext(Mod.Sealed())
    case _: KwImplicit => atCurPosNext(Mod.Implicit())
    case _: KwLazy => atCurPosNext(Mod.Lazy())
    case _: KwOverride if !isLocal => atCurPosNext(Mod.Override())
    case _: KwPrivate if !isLocal => privateModifier()
    case _: KwProtected if !isLocal => protectedModifier()
    case _ => badModifier(tok, isLocal)
  }

  def quasiquoteModifier(): Mod = entrypointModifier()

  def entrypointModifier(): Mod = {
    def fail(t: Token, what: String = "modifier"): Nothing =
      syntaxError(s"$what expected but ${t.name} found", at = t)
    val mod = currToken match {
      case t: Unquote => unquote[Mod](t)
      case _: At => annots(skipNewLines = true) match {
          case Nil => unreachable
          case annot :: Nil => annot
          case _ => fail(currToken, "end of file")
        }
      case t: ModifierKeyword => modifier(t, isLocal = false)
      case _: KwCase => atCurPosNext(Mod.Case())
      case _: KwVal if !dialect.allowUnquotes =>
        markTreeEnd(currIndex)
        atCurPosNext(Mod.ValParam())
      case _: KwVar if !dialect.allowUnquotes =>
        markTreeEnd(currIndex)
        atCurPosNext(Mod.VarParam())
      case t: Ident =>
        val id = t.text
        def modUnknown(): Mod.SoftUnknown = atCurPosNext(Mod.SoftUnknown(t.value))
        id match {
          case "+" => atCurPosNext(Mod.Covariant())
          case "-" => atCurPosNext(Mod.Contravariant())
          case "valparam" => if (dialect.allowUnquotes) atCurPosNext(Mod.ValParam()) else modUnknown()
          case "varparam" => if (dialect.allowUnquotes) atCurPosNext(Mod.VarParam()) else modUnknown()
          case _ if isAlphaId(t) =>
            val kwMod = soft.asKwMod(id)
            if (null eq kwMod) modUnknown() else atCurPosNext(kwMod.mod())
          case _ => fail(t)
        }
      case t => fail(t)
    }
    newLinesOpt()
    mod
  }

  private def ctorModifiers(buf: ListBuffer[Mod]): Unit = currToken match {
    case t: Unquote => if (peek[LeftParen]) buf += unquote[Mod](t)
    case t: Ellipsis => buf += ellipsis[Mod](t, 1)
    case _: KwPrivate => buf += privateModifier()
    case _: KwProtected => buf += protectedModifier()
    case _ =>
  }

  private def tparamModifiers(buf: ListBuffer[Mod]): Unit = currToken match {
    case t: Unquote => if (peek[Ident, Unquote]) buf += unquote[Mod](t)
    case t: Ellipsis => buf += ellipsis[Mod](t, 1)
    case TParamVariant(mod) => buf += atCurPosNext(mod)
    case _ =>
  }

  def modifiersBuf(
      buf: ListBuffer[Mod],
      isLocal: Boolean = false,
      isParams: Boolean = false,
  ): Unit = {
    def append(mod: Mod): Unit = {
      buf += mod
      newLinesOpt()
    }
    // the only things that can come after $mod or $mods are either keywords or names; the former is easy,
    // but in the case of the latter, we need to take care to not hastily parse those names as modifiers
    def isNameOrType = {
      typ(inParam = true) // start at the unquote, as in `$a => B`
      currToken match {
        case _: Colon | _: Equals | _: Comma | _: RightParen | _: EOF => true
        case _ => isStar // a repeated type
      }
    }
    @tailrec
    def loop: Unit = currToken match {
      case _: AtEOL if !isLocal =>
        next()
        loop
      case t: Unquote =>
        val unquoteIsMod =
          if (isParams) isParamModifierRun(currIndex, nameColonOK = true) ||
          !tryOr(tryParseIf(isNameOrType)(_ => false))(false)
          else isDefIntro(currIndex, isLocal)
        if (unquoteIsMod) {
          append(unquote[Mod](t))
          loop
        }
      case t: Ellipsis =>
        append(ellipsis[Mod](t, 1))
        loop
      case _: KwCase if peek[KwObject, KwClass] => buf += atCurPosNext(Mod.Case())
      case t: ModifierKeyword =>
        append(modifier(t, isLocal))
        loop
      case t: Ident =>
        val mod =
          if (isParams)
            if (peek[Colon]) null
            else {
              val kwMod = getSoftParamModifier(currIndex)
              if (null ne kwMod) kwMod.mod() else null
            }
          else getSoftModifier(currIndex, afterMod = buf.nonEmpty, isLocal = isLocal) match {
            case null => null
            case soft.KwOpen if isLocal => badModifier(t, isLocal = true)
            case kwMod => kwMod.mod()
          }
        if (null ne mod) {
          append(atCurPosNext(mod))
          loop
        }
      case _ =>
    }
    loop
  }

  def annots(skipNewLines: Boolean): List[Mod.Annot] = listBy[Mod.Annot](annotsBuf(_, skipNewLines))

  def annotsBuf[T >: Mod.Annot](
      annots: ListBuffer[T],
      skipNewLines: Boolean,
      insidePrimaryCtorAnnot: Boolean = false,
      allowArgss: Boolean = true,
  ): Unit = while (currToken match {
      case _: At =>
        next()
        annots +=
          (unquoteOpt[Mod.Annot](peekToken match {
            case _: LeftParen => insidePrimaryCtorAnnot // the parameters of the constructor
            case t => !continuesTypeAfterUnquote(t)
          }) match {
            case null => autoEndPos(prevIndex)(
                Mod.Annot(initRest(exprSimpleType(), allowArgss, insidePrimaryCtorAnnot)),
              )
            case x => x
          })
        true
      case t: Ellipsis if peek[At] =>
        annots += ellipsis[Mod.Annot](t, 1, next())
        true
      case _ => false
    }) if (skipNewLines) newLineOpt()

  /* -------- PARAMETERS ------------------------------------------- */

  private def memberParamClauseGroupOnParen(): Member.ParamClauseGroup = {
    val tparams = emptyTypeParams
    autoPos(termParamClausesOnParen(ellipsisMaxRank = 3) match {
      case (x: Quasi) :: Nil if x.rank == 2 => reellipsis[Member.ParamClauseGroup](x, 1)
      case x => Member.ParamClauseGroup(tparams, x)
    })
  }

  private def memberParamClauseGroupOnBracket(): Member.ParamClauseGroup = autoPos {
    val tparamClause = typeParamClauseOnBracket()
    val paramClauses = termParamClauses()
    Member.ParamClauseGroup(tparamClause, paramClauses)
  }

  def memberParamClauseGroup(isFirst: Boolean): Member.ParamClauseGroup = {
    def onFirstParen = memberParamClauseGroupOnParen()
    def onBracket = memberParamClauseGroupOnBracket()
    currToken match {
      case _: LeftParen if isFirst => onFirstParen
      case _: LeftBracket => onBracket
      case _: EOL => peekToken match {
          case _: LeftParen if isFirst =>
            next()
            onFirstParen
          case _: LeftBracket =>
            next()
            onBracket
          case _ => null
        }
      case _ => null
    }
  }

  def memberParamClauseGroups(): List[Member.ParamClauseGroup] = listBy[Member.ParamClauseGroup](
    buf =>
      while ({
        val pcg = memberParamClauseGroup(isFirst = buf.isEmpty)
        (pcg ne null) && {
          buf += pcg
          // can't have consecutive type clauses (so params must be present)
          // also, only the very last param may contain implicit
          pcg.is[Quasi] ||
          pcg.paramClauses.lastOrNull.nnHas(pc => pc.is[Quasi] || !pc.mod.is[Mod.Implicit])
        }
      }) {},
  )

  def termParamClauses(): List[Term.ParamClause] =
    if (!isAfterOptNewLine[LeftParen]) Nil else termParamClausesOnParen()

  private def termParamClausesOnParen(ellipsisMaxRank: Int = 2): List[Term.ParamClause] =
    listBy[Term.ParamClause](paramss =>
      while ({
        paramss += termParamClauseOnParen(ellipsisMaxRank = ellipsisMaxRank)
        isAfterOptNewLine[LeftParen]
      }) {},
    )

  private def termParamClauseOnParen(ellipsisMaxRank: Int = 2): Term.ParamClause = autoPos {
    def reduceParams(params: List[Term.Param], mod: Option[Mod.ParamsType] = None) = params
      .reduceWith(toParamClause(mod))
    def parseParams(mod: Option[Mod.ParamsType] = None) = {
      val params = commaSeparatedWithIndex(termParam(mod = mod))
      reduceParams(params, mod)
    }
    inParensOnOpenOr(currToken match {
      case t @ Ellipsis(rank) if rank >= 2 && rank <= ellipsisMaxRank =>
        reduceParams(List(ellipsis[Term.Param](t)))
      case _: KwImplicit => parseParams(Some(atCurPosNext(Mod.Implicit())))
      case t: Ident if !peek[Colon] =>
        t.text match {
          case soft.KwUsing() => parseParams(mod = Some(atCurPosNext(Mod.Using())))
          case _ => parseParams()
        }
      case _ => parseParams()
    })(Term.ParamClause(Nil))
  }

  @nowarn("msg=never used|unused") // commaSeparatedWithIndex passes the index
  def termParam(mod: Option[Mod.ParamsType] = None)(paramIdx: Int): Term.Param = autoPos {
    val mods = new ListBuffer[Mod]
    annotsBuf(mods, skipNewLines = false)
    val numAnnots = mods.length
    modifiersBuf(mods, isParams = true)
    val hasExplicitMods = mods.view.drop(numAnnots).exists {
      case _: Mod.Quasi | _: Mod.Erased | _: Mod.Inline | _: Mod.SoftUnknown => false
      case m: Mod.Private => m.within.is[Name.Anonymous]
      case m: Mod.Protected => m.within.is[Name.Anonymous]
      case _ => true
    }

    mod.foreach { mod =>
      val clazz = mod.getClass
      if (mods.forall(_.getClass ne clazz)) mods.prepend(mod)
    }

    currToken match {
      case _: KwVal =>
        markTreeEnd(currIndex)
        mods += atCurPosNext(Mod.ValParam())
      case _: KwVar =>
        markTreeEnd(currIndex)
        mods += atCurPosNext(Mod.VarParam())
      case _ => if (hasExplicitMods) syntaxErrorExpected[KwVal]
    }

    def endParamQuasi = at[RightParen, Comma]
    def getParamType: Type = paramType()
    def getParam(name: Name, tpt: Option[Type]) = {
      val default = if (acceptOpt[Equals]) Some(expr()) else None
      Term.Param(mods.toList, name, tpt, default)
    }

    mods.headOption.collect { case q: Mod.Quasi if endParamQuasi => q.become[Term.Param] }.getOrElse {
      currToken match {
        case t: Ellipsis => ellipsis[Term.Param](t, 1)
        case t: Unquote if mods.isEmpty && peek[RightParen, Comma] => unquote[Term.Param](t)
        case t: Unquote if peek[Colon, Equals] =>
          val name = unquote[Name](t)
          getParam(name, if (acceptOpt[Colon]) Some(getParamType) else None)
        case _ if !peek[Colon] => getParam(anonName(), Some(getParamType))
        case t: Ident =>
          val name = termName(t)
          accept[Colon]
          getParam(name, Some(getParamType))
        case _ => syntaxErrorExpected[Ident]
      }
    }
  }

  def quasiquoteTermParam(): Term.Param = entrypointTermParam()

  def entrypointTermParam(): Term.Param = termParam()(-1)

  private def emptyTypeParamsRaw: Type.ParamClause = Type.ParamClause(Nil)
  private def emptyTypeParams: Type.ParamClause = atCurPosEmpty(emptyTypeParamsRaw)

  private def typeParamClauseOpt(): Type.ParamClause =
    if (!isAfterOptNewLine[LeftBracket]) emptyTypeParams else typeParamClauseOnBracket()

  private def typeParamClauseOnBracket(): Type.ParamClause =
    typeClauseInBrackets(typeParam(), Type.ParamClause.apply)

  def typeParam(): Type.Param = autoPos {
    val mods: List[Mod] = listBy[Mod] { buf =>
      annotsBuf(buf, skipNewLines = false)
      tparamModifiers(buf)
    }
    def endTparamQuasi = at[RightBracket, Comma]
    mods match {
      case (q: Mod.Quasi) :: _ if endTparamQuasi => q.become[Type.Param]
      case _ =>
        val name = currToken match {
          case t: Ident => peekToken match {
              case p: Ident if dialect.allowCaptureChecking && p.text == "^" =>
                autoPos {
                  nextTwice()
                  Type.CapSetName(t.value)
                }
              case _ => typeName(t)
            }
          case t: Unquote => unquote[Name](t)
          case _: Underscore => namePlaceholder()
          case _ => syntaxError("identifier expected", at = currToken)
        }
        name match {
          case q: Quasi if endTparamQuasi => q.become[Type.Param]
          case _ =>
            val tparams = typeParamClauseOpt()
            val bounds = typeBounds()
            Type.Param(mods, name, tparams, bounds)
        }
    }
  }

  def contextBoundOrAlias(allowAlias: Boolean) = currToken match {
    case t: Ellipsis => ellipsis[Type](t, 1)
    case _ =>
      val startPos = currIndex
      val tpe = typ(typeLoc = if (allowAlias) TypeLocation.ContextBound else TypeLocation.Other)
      if (allowAlias && acceptIf(soft.KwAs)) {
        markNoTreeEnd(prevIndex) // `as`: the comments after it lead the name
        autoEndPos(startPos)(Type.BoundsAlias(typeName(), tpe))
      } else tpe
  }

  def quasiquoteTypeParam(): Type.Param = entrypointTypeParam()

  def entrypointTypeParam(): Type.Param = typeParam()

  /* -------- DEFS ------------------------------------------- */

  def exportStmt(): Stat = autoPos {
    accept[KwExport]
    Export(commaSeparated(importer()))
  }

  def importStmt(): Import = autoPos {
    accept[KwImport]
    Import(commaSeparated(importer()))
  }

  def importer(): Importer = autoPos {
    def name(tn: Term.Name) = tn.becomeOr[Name](x => copyPos(x)(Name.Indeterminate(x.value)))
    (stableId() match {
      case q: Quasi if !soft.KwAs(currToken) => q.become[Term.Ref]
      case sid @ Term.Select(q: Quasi, name) => copyPos(sid)(Term.Select(q.become[Term.Ref], name))
      case path => path
    }) match {
      case Term.Select(ref: Term.Ref, tn: Term.Name) if !at[Dot] && ref.isPath =>
        val clause =
          if (acceptIf(soft.KwAs)) importeeRename(name(tn))
          else copyPos(tn)(
            if (Wildcard.isStar(tn.tokens.head)) Importee.Wildcard()
            else if (dialect.allowGivenImports && dialect.allowInfixOperatorAfterNL && // 2.13
              tn.text == "given") Importee.GivenAll()
            else Importee.Name(name(tn)),
          )
        Importer(ref, clause)
      case tn: Term.Name if acceptIf(soft.KwAs) =>
        Importer(atCurPosEmpty(Term.Anonymous()), importeeRename(name(tn)))
      case sid =>
        accept[Dot]
        Importer(sid, importees())
    }
  }

  def quasiquoteImporter(): Importer = entrypointImporter()

  def entrypointImporter(): Importer = importer()

  def importees(): Importee.ClauseLike =
    if (!at[LeftBrace]) importWildcardOrName()
    else autoPos {
      next()
      val importees = inBracesAfterOpen(commaSeparated(importee()))
      val checkGivens = dialect.allowGivenImports && {
        dialect.allowInfixOperatorAfterNL || importees.exists(_.isInstanceOf[Importee.Wildcard])
      }
      Importee.Clause(
        if (checkGivens) importees.map {
          case Importee.Name(nm) if nm.text == "given" => copyPos(nm)(Importee.GivenAll())
          case i => i
        }
        else importees,
      )
    }

  def importWildcardOrName(): Importee = {
    val startPos = currIndex
    autoEndPos(startPos)(currToken match {
      case Wildcard() =>
        next()
        Importee.Wildcard()
      case _: KwGiven =>
        next()
        if (at[Ident, Unquote]) {
          markNoTreeEnd(prevIndex)
          Importee.Given(typ())
        } else Importee.GivenAll()
      case t: Unquote => Importee.Name(unquote[Name.Quasi](t))
      case t: Ident =>
        next()
        Importee.Name(atPos(startPos)(Name.Indeterminate(t.value)))
      case _ => syntaxErrorExpected[Ident]
    })
  }

  def importeeRename(from: Name) = {
    markNoTreeEnd(prevIndex) // `as` or `=>`: the comments after it lead the new name
    val to = maybeIndented(importWildcardOrName()) // after `=>`, it may start a deeper line
    atPos(from, to)(to match {
      case to: Importee.Name => Importee.Rename(from, to.name)
      case _: Importee.Wildcard => Importee.Unimport(from)
      case other => unreachable(Map("importees" -> other, "importeesStructure" -> other.structure))
    })
  }

  def importee(): Importee = autoPos(importWildcardOrName() match {
    case from: Importee.Name if at[RightArrow] || soft.KwAs(currToken) =>
      next()
      importeeRename(from.name)
    // NOTE: this is completely nuts
    case from: Importee.Wildcard
        if (at[RightArrow] || soft.KwAs(currToken)) && nextIf(Wildcard.unapply(peekToken)) =>
      next()
      from
    case other => other
  })

  def quasiquoteImportee(): Importee = entrypointImportee()

  def entrypointImportee(): Importee = importee()

  def nonLocalDefOrDcl(): Stat = {
    val mods = listBy[Mod] { buf =>
      annotsBuf(buf, skipNewLines = true)
      modifiersBuf(buf)
    }
    defOrDclOrSecondaryCtor(mods)
  }

  def defOrDclOrSecondaryCtor(mods: List[Mod]): Stat = {
    def onlyInline() = mods match {
      case (_: Mod.Inline) :: Nil => true
      case _ => false
    }
    currToken match {
      case _: KwVal | _: KwVar => patDefOrDcl(mods)
      case _: KwGiven => givenDecl(mods)
      case t: KwDef => autoEndPos(mods) {
          next() // skip KwDef
          if (!at[KwThis]) funDefRestAfterKwDef(mods)
          else if (TemplateOwnerContext.owner.isSecondaryCtorAllowed) peekToken match {
            case _: LeftParen => secondaryCtorRest(mods, nameThis(), termParamClausesOnParen())
            case t => syntaxError("secondary constructor needs explicit parameter list", at = t)
          }
          else syntaxError("Illegal secondary constructor", at = t)
        }
      case _: KwType => typeDefOrDcl(mods)
      case _: KwCase if dialect.allowEnums && peek[Ident, Unquote] =>
        autoEndPos(mods) {
          next() // skip KwCase, now at Ident
          if (peek[Comma]) enumRepeatedCaseDef(mods) else enumSingleCaseDef(mods)
        }
      case _: KwIf if onlyInline() => ifClause(mods)
      case _ if isExprIntro(currToken, currIndex) && onlyInline() => inlineMatchClause(mods.head)
      case _ if isKwExtension(currIndex) => extensionGroupDecl(mods)
      case _ => tmplDef(mods, okTopLevel = false)
    }
  }

  def endMarker(): Stat = autoPos {
    assert(currToken.text == "end")
    markNoTreeEnd(currIndex)
    next()
    markTreeEnd(currIndex) // the name can be a keyword, such as `if`
    Term.EndMarker(currToken match {
      case _: Ident | _: Unquote => termName()
      case t => termName(t.text)
    })
  }

  def patDefOrDcl(mods: List[Mod]): Stat = autoEndPos(mods) {
    val isVal = at[KwVal]
    next()
    val lhs: List[Pat] = commaSeparated(noSeq.pattern2()).map {
      case name: Term.Name => copyPos(name)(Pat.Var(name))
      case pat => pat
    }
    val tpOpt: Option[Type] = typedOpt()

    if (acceptOpt[Equals]) {
      val rhs = expr()
      if (isVal) Defn.Val(mods, lhs, tpOpt, rhs) else Defn.Var(mods, lhs, tpOpt, rhs)
    } else tpOpt.fold(syntaxError("declaration requires a type", at = currToken))(tp =>
      if (isVal) Decl.Val(mods, lhs, tp) else Decl.Var(mods, lhs, tp),
    )
  }

  /**
   * @param oldOrNewSyntax
   *   new only if positive, old only if negative, either if zero
   *
   * ```scala
   * Given             ::= 'given' (GivenDef | OldGivenDef)
   * GivenDef          ::=  [id ':'] GivenSig
   * GivenSig          ::=  GivenImpl
   *                     |  '(' ')' '=>' GivenImpl
   *                     |  GivenConditional '=>' GivenSig
   * GivenImpl         ::=  GivenType ([‘=’ Expr] | TemplateBody)
   *                     |  ConstrApps TemplateBody
   * GivenConditional  ::=  DefTypeParamClause
   *                     |  DefTermParamClause
   *                     |  '(' FunArgTypes ')'
   *                     |  GivenType
   * GivenType         ::=  AnnotType1 {id [nl] AnnotType1}
   *
   * -- syntax up to Scala 3.5, to be deprecated in the future
   * OldGivenDef       ::=  [OldGivenSig] (AnnotType [‘=’ Expr] | StructuralInstance)
   *   -- one of `id`, `DefTypeParamClause`, `UsingParamClause` must be present
   * OldGivenSig       ::=  [id] [DefTypeParamClause] {UsingParamClause} ‘:’
   * StructuralInstance ::=  ConstrApp {‘with’ ConstrApp} [‘with’ WithTemplateBody]
   *
   * -- for reference
   * ConstrApps        ::=  ConstrApp ({‘,’ ConstrApp} | {‘with’ ConstrApp})
   * ConstrApp         ::=  SimpleType {Annotation} {ParArgumentExprs}
   * TemplateBody      ::=  :<<< [SelfType] TemplateStat {semi TemplateStat} >>>
   * WithTemplateBody  ::=  <<< [SelfType] TemplateStat {semi TemplateStat} >>>
   * ```
   */
  private def givenDecl(mods: List[Mod]): Stat = autoEndPos(mods) {
    markNoTreeEnd(currIndex)
    accept[KwGiven]
    val sig = givenSig()

    val newSyntaxOK = dialect.allowImprovedTypeClassesSyntax
    val usedNewSyntax = newSyntaxOK && !prev[Colon]
    val initPos =
      if (sig.declPos >= 0) sig.declPos
      else if (sig.declType eq null) currIndex
      else sig.declType.begIndex
    val decltype =
      if (sig.declType ne null) sig.declType
      else refinement(null) match {
        case null => startModType()
        case x => x
      }

    def getDefnGiven() = TemplateOwnerContext.within(OwnedByGiven) {
      val headInit =
        if (!at[LeftParen]) initImpl(initPos, decltype)(Nil)
        else initRestAt(initPos, decltype)(allowArgss = true)
      val inits = templateParentsWithFirst(allowComma = newSyntaxOK, allowWithBody = true)(headInit)
      val body =
        if (acceptOpt[KwWith])
          if (isAfterOptNewLine[LeftBrace]) templateBodyOnLeftBrace()
          else if (at[Indentation.Indent]) autoEndPos(AfterPrevPos)(templateBodyOnIndentRaw())
          else syntaxError("expected '{' or indentation", at = currToken)
        else if (usedNewSyntax) templateBodyOpt()
        else if (inits.lengthCompare(1) > 0) syntaxError("expected 'with' <body>", at = prevToken)
        else emptyTemplateBody()
      val rhs = autoEndPos(initPos)(Template(None, inits, body, Nil))
      Defn.Given(mods, sig.name, sig.pcg, rhs)
    }
    currToken match {
      case _: Equals =>
        next()
        Defn.GivenAlias(mods, sig.name, sig.pcg, decltype, expr())
      case _: KwWith | _: LeftParen => getDefnGiven()
      case _: Comma | _: LeftBrace | _: Colon if newSyntaxOK => getDefnGiven()
      case _ => sig.name match {
          case n: Term.Name => Decl.Given(mods, n, sig.pcg, decltype)
          case n: Name.Anonymous if dialect.allowImprovedTypeClassesSyntax =>
            Decl.GivenAnonymous(mods, n, sig.pcg, decltype)
          case n => syntaxError("abstract givens cannot be anonymous", at = n)
        }
    }
  }

  /**
   * We are first trying to parse non-anonymous given, which
   *   - requires `:` for type, if none is found it means it's anonymous
   *   - might fail in cases that anonymous type looks like type param
   *     {{{given Conversion[AppliedName, Expr.Apply[Id]] = ???}}}
   *
   * This will fail because type params cannot have `.`
   */
  private def givenSig(): GivenSig = tryParse {
    GivenSigContext.within {
      val token = currToken
      def newSyntax = dialect.allowImprovedTypeClassesSyntax
      if (token.isAny[Ident, Unquote]) { // possibly named typeclass
        val identPos = currIndex
        def name = termName(identPos, token)
        def anon = anonNameAt(identPos)
        if (tryAhead[Colon])
          if (!tryAheadNot[Indentation.Indent]) null
          else if (newSyntax) givenSigAfterColon(name)
          else GivenSig(name)
        else if (tryAhead[LeftBracket]) givenSigOnBracket(name)
        else if (tryAhead[LeftParen]) givenSigOnParen(name) // only with old syntax
        else if (tryAhead[EOL])
          if (tryAhead[LeftBracket]) givenSigOnBracket(name)
          else if (tryAhead[LeftParen]) givenSigOnParen(name) // only with old syntax
          else null
        else if (newSyntax)
          if (!tryAhead[RightArrow]) givenSigOther(anon) // only with old syntax
          else givenSigOnArrow(anon, nameAsType(name))
        else null
      } else // anonymous typeclass or start of decltype
      if (isAfterOptNewLine[LeftBracket]) givenSigOnBracket(anonName())
      else if (isAfterOptNewLine[LeftParen]) tryOr(givenSigOnParen(anonName()))(null)
      else null
    }
  } match {
    case null => GivenSig(anonName())
    case x => x
  }

  private def givenOldSyntaxColon(): Boolean = at[Colon] && tryAheadNot[Indentation.Indent]

  private def givenTypeParamClause(): Type.ParamClause = typeParamClauseOnBracket()

  private def givenTermParamClause(): Term.ParamClause = termParamClauseOnParen()

  private def givenSigOnBracket(name: Name): GivenSig = Try(memberParamClauseGroupOnBracket()) match {
    case Success(pcg) =>
      if (givenOldSyntaxColon()) GivenSig(name, pcg :: Nil)
      else if (pcg.paramClauses.nonEmpty) null // too hard to convert to init, re-parse
      else if (!name.isAnonymous) {
        val tpeInit = convertNameTypeParamClauseToType(nameAsType(name), pcg.tparamClause)
        val tpe = outPattern.infixTypeRest(tpeInit, TypeLocation.GivenSig)
        val anon = anonNameAt(name)
        if (dialect.allowImprovedTypeClassesSyntax && acceptOpt[RightArrow])
          givenSigAfterArrow(anon, convertTypeToTermParamClause(tpe))
        // re-parse as a type, where `?` is a wildcard
        else if ((tpe eq tpeInit) && name.is[Quasi]) null
        else GivenSig(anon, declType = tpe)
      } else if (dialect.allowImprovedTypeClassesSyntax && acceptOpt[RightArrow])
        givenSigAfterArrow(name, pcg.tparamClause)
      else null
    case _ => null
  }

  private def givenSigOnParen(name: Name): GivenSig = {
    // under the new syntax, this is possible only with anonymous name
    val useNewSyntax = dialect.allowImprovedTypeClassesSyntax && name.isAnonymous
    if (!useNewSyntax && !soft.KwUsing(peekToken)) null
    else {
      val pcg = memberParamClauseGroupOnParen()
      if (givenOldSyntaxColon()) GivenSig(name, pcg :: Nil)
      else pcg.paramClauses match {
        case Seq(pc) if useNewSyntax && acceptOpt[RightArrow] =>
          givenSigAfterArrow(name, pcg.tparamClause, pc)
        case _ => null // too hard to convert to init, re-parse
      }
    }
  }

  private def givenSigAfterColon(name: Name): GivenSig =
    if (isAfterOptNewLine[LeftParen]) {
      val pc = givenTermParamClause()
      if (acceptOpt[RightArrow]) givenSigAfterArrow(name, pc)
      else GivenSig(name, declType = convertTermParamClauseToType(pc))
    } else if (isAfterOptNewLine[LeftBracket]) {
      val tpc = givenTypeParamClause()
      accept[RightArrow]
      givenSigAfterArrow(name, tpc)
    } else givenSigOther(name)

  // with old syntax deprecated, fold into `givenSigAfterColon`
  private def givenSigOther(name: => Name): GivenSig = {
    val startPos = currIndex
    val tpe = startInfixType(TypeLocation.GivenSig)
    if (at[RightArrow]) givenSigOnArrow(name, tpe)
    else GivenSig(name, declType = tpe, declPos = startPos)
  }

  private def givenSigOnArrow(name: Name, tpe: Type): GivenSig = {
    next()
    givenSigAfterArrow(name, convertTypeToTermParamClause(tpe))
  }

  private def givenSigAfterArrow(name: Name, pc: Term.ParamClause): GivenSig =
    givenSigAfterArrow(name, atPosEmpty(pc)(emptyTypeParamsRaw), pc)

  private def givenSigAfterArrow(
      name: Name,
      tpc: Type.ParamClause,
      pc: Term.ParamClause = null,
  ): GivenSig = {
    val pcbuf = new ListBuffer[Term.ParamClause]
    if (pc ne null) pcbuf += pc
    implicit val pcgbuf = new ListBuffer[Member.ParamClauseGroup]
    givenSigAfterArrow(name, tpc, pcbuf)
  }

  @tailrec
  private def givenSigAfterArrow(
      name: Name,
      tpc: Type.ParamClause,
      pcbuf: ListBuffer[Term.ParamClause],
  )(implicit pcgbuf: ListBuffer[Member.ParamClauseGroup]): GivenSig = {
    val arrowPos = prevIndex
    def flushPcBuf(): Unit = {
      val ok = pcbuf.nonEmpty || tpc.is[Quasi] || tpc.nonEmpty
      if (ok) pcgbuf += atPos(tpc, arrowPos)(Member.ParamClauseGroup(tpc, pcbuf.toList))
      pcbuf.clear()
    }
    if (pcbuf.nonEmpty && !pcbuf.last.nonEmpty) { // empty clause ends `GivenConditional`
      flushPcBuf()
      GivenSig(name, pcgbuf.toList)
    } else if (isAfterOptNewLine[LeftParen]) {
      val pc = givenTermParamClause()
      if (acceptOpt[RightArrow]) {
        pcbuf += pc
        givenSigAfterArrow(name, tpc, pcbuf)
      } else {
        flushPcBuf()
        GivenSig(name, pcgbuf.toList, convertTermParamClauseToType(pc))
      }
    } else if (isAfterOptNewLine[LeftBracket]) {
      flushPcBuf()
      val tpc = givenTypeParamClause()
      accept[RightArrow]
      givenSigAfterArrow(name, tpc, pcbuf)
    } else {
      val startPos = currIndex
      val tpe = startInfixType(TypeLocation.GivenSig)
      if (acceptOpt[RightArrow]) {
        pcbuf += convertTypeToTermParamClause(tpe)
        givenSigAfterArrow(name, tpc, pcbuf)
      } else {
        flushPcBuf()
        GivenSig(name, pcgbuf.toList, declType = tpe, declPos = startPos)
      }
    }
  }

  private def convertTypeParamToType(param: Type.Param): Type = param.becomeOr[Type] { x =>
    val tpe = convertNameTypeParamClauseToType(nameAsType(x.name), param.tparamClause)
    // the type replaces the parameter, so it takes the comments the parameter held
    if (tpe.begComment.isEmpty) tpe.privateSetBegComment(x.begComment)
    if (tpe.endComment.isEmpty) tpe.privateSetEndComment(x.endComment)
    tpe
  }

  private def convertNameTypeParamClauseToType(name: Type, tpc: Type.ParamClause) = tpc match {
    case q: Quasi => atPos(name, q)(Type.Apply(name, q.become[Type.ArgClause]))
    case x if x.nonEmpty =>
      val args = x.values.map(tp => convertTypeParamToType(tp))
      atPos(name, x)(Type.Apply(name, copyPos(x)(Type.ArgClause(args))))
    case _ => name
  }

  private def convertTermParamToType(param: Term.Param): Type = param.becomeOr[Type] { x =>
    def name = nameAsType(x.name)
    x.decltpe.fold[Type](name)(tpe =>
      if (x.mods.isEmpty && x.name.isAnonymous) tpe
      else copyPos(x)(Type.TypedParam(nameAsTypeName(x.name), tpe, x.mods)),
    )
  }

  private def convertTermParamClauseToType(pc: Term.ParamClause) = pc.becomeOr[Type](x =>
    x.values.map(convertTermParamToType) match {
      case Nil => copyPos(x)(Lit.Unit())
      case v :: Nil if !keepTupleType(v) => v
      case vs => copyPos(x)(Type.Tuple(vs))
    },
  )

  private def convertTypeToTermParamClause(tpe: Type) = copyPos(tpe)(
    Term.ParamClause(copyPos(tpe)(Term.Param(Nil, anonNameAt(tpe), Some(tpe), None)) :: Nil),
  )

  // TmplDef           ::= ‘extension’ [DefTypeParamClause] ‘(’ DefParam ‘)’ {UsingParamClause} ExtMethods
  // ExtMethods        ::=  ExtMethod | [nl] ‘{’ ExtMethod {semi ExtMethod ‘}’
  // ExtMethod         ::=  {Annotation [nl]} {Modifier} ‘def’ DefDef
  def extensionGroupDecl(mods: List[Mod]): Defn.ExtensionGroup = autoEndPos(mods) {
    next() // 'extension'
    markNoTreeEnd(prevIndex) // the comments after it lead the clauses

    val pcg = ExtensionSigContext.within(memberParamClauseGroup(isFirst = true))

    newLinesOpt()

    def getStats() = statSeq(templateStat)
    val body: Stat = currToken match {
      case _: LeftBrace => blockOnBrace(getStats())
      case _: Indentation.Indent => autoEndPosOpt(AfterPrevPos)(indentedOnOpen(getStats() match {
          case t :: Nil if t.is[Term.Block] || !isTreeWithDetachedComments(t) => t
          case stats => toBlockRaw(stats)
        }))
      case _ if isDefIntro(currIndex) => nonLocalDefOrDcl()
      case _ => syntaxError("Extension without extension method", currToken)
    }
    Defn.ExtensionGroup(Option(pcg), body)
  }

  private def funDefRestAfterKwDef(mods: List[Mod]): Stat = {
    val name = termName()

    def procedureSyntaxDeclType: Type = {
      val hint = s"Convert procedure `$name` to method by adding `: Unit =`."
      deprecationWarning(s"Procedure syntax is deprecated. $hint", at = name)
      atCurPosEmpty(Type.Name("Unit"))
    }

    val paramClauses: List[Member.ParamClauseGroup] =
      if (dialect.allowParamClauseInterleaving) memberParamClauseGroups()
      else memberParamClauseGroup(isFirst = true) match {
        case null => Nil
        case pcg => pcg :: Nil
      }

    def defn(declType: Option[Type]) = Defn.Def(mods, name, paramClauses, declType, expr())

    val restype = ReturnTypeContext.within(typedOpt())
    if (acceptOpt[Equals])
      if (!at[KwMacro]) defn(restype)
      else {
        val eqIdx = prevIndex
        val macroIdx = currIndex
        next()
        val body = expr()
        // no tree holds the keyword: the comments before it lead the body after it
        prependBegComment(body, commentsAmong(eqIdx + 1, macroIdx))
        Defn.Macro(mods, name, paramClauses, restype, body)
      }
    else if (statDelimOrSeqEnd(currToken)) Decl
      .Def(mods, name, paramClauses, restype.getOrElse(procedureSyntaxDeclType))
    else if (restype.isEmpty && isAfterOptNewLine[LeftBrace]) defn(Some(procedureSyntaxDeclType))
    else syntaxErrorExpected[Equals]
  }

  def typeDefOrDcl(mods: List[Mod]): Stat.TypeDef = autoEndPos(mods) {
    markNoTreeEnd(currIndex)
    accept[KwType]
    newLinesOpt()
    val name = typeName()
    val tparams = typeParamClauseOpt()
    val bounds = typeBounds()
    if (acceptOpt[Equals]) Defn.Type(mods, name, tparams, typeIndentedOpt(), bounds)
    else Decl.Type(mods, name, tparams, bounds)
  }

  /** Hook for IDE, for top-level classes/objects. */
  def topLevelTmplDef: Stat = tmplDef(listBy[Mod] { buf =>
    annotsBuf(buf, skipNewLines = true)
    modifiersBuf(buf)
  })

  private def tmplDef(mods: List[Mod], okTopLevel: Boolean = true): Stat = autoEndPosOpt(mods) {
    currToken match {
      case _: KwTrait => traitDef(mods)
      case _: KwEnum => enumDef(mods)
      case _: KwClass => classDef(mods)
      case _: KwObject => objectDef(mods)
      case _: At => syntaxError("Annotations must precede keyword modifiers", at = currToken)
      case _ if okTopLevel && dialect.allowToplevelStatements && isDefIntro(currIndex) =>
        defOrDclOrSecondaryCtor(mods)
      case _ => syntaxError(s"expected start of definition", at = currToken)
    }
  }

  private def traitDef(mods: List[Mod]): Defn.Trait = {
    next()
    val traitName = typeName()
    TemplateOwnerContext.within(OwnedByTrait)(
      Defn.Trait(mods, traitName, typeParamClauseOpt(), primaryCtor(), templateOpt()),
    )
  }

  def classDef(mods: List[Mod]): Defn.Class = {
    next()

    val className = typeName()
    val typeParams = typeParamClauseOpt()
    val modCase = mods.has[Mod.Case]

    TemplateOwnerContext.within(if (modCase) OwnedByCaseClass else OwnedByClass)(
      Defn.Class(mods, className, typeParams, primaryCtor(), templateOpt()),
    )
  }

  // EnumDef           ::=  id ClassConstr InheritClauses EnumBody
  private def enumDef(mods: List[Mod]): Defn.Enum = TemplateOwnerContext.within(OwnedByEnum) {
    next()
    val enumName = typeName()
    val typeParams = typeParamClauseOpt()
    val ctor = primaryCtor()
    val tmpl = templateOpt()
    Defn.Enum(mods, enumName, typeParams, ctor, tmpl)
  }

  // EnumCase          ::=  ‘case’ (id ClassConstr [‘extends’ ConstrApps]] | ids)
  // ids               ::=  id {‘,’ id}
  // ClassConstr       ::=  [ClsTypeParamClause] [ConstrMods] ClsParamClauses

  def enumRepeatedCaseDef(mods: List[Mod]): Defn.RepeatedEnumCase = {
    val values = commaSeparated(termName())
    Defn.RepeatedEnumCase(mods, values)
  }

  def enumSingleCaseDef(mods: List[Mod]): Defn.EnumCase = TemplateOwnerContext.within(OwnedByEnum) {
    val name = termName()
    val tparams = typeParamClauseOpt()
    val ctor = primaryCtor()
    val inits = if (acceptOpt[KwExtends]) templateParents(afterExtend = true) else List()
    Defn.EnumCase(mods, name, tparams, ctor, inits)
  }

  def objectDef(mods: List[Mod]): Defn.Object = {
    next()
    val objectName = termName()
    TemplateOwnerContext.within(OwnedByObject)(Defn.Object(mods, objectName, templateOpt()))
  }

  /* -------- CONSTRUCTORS ------------------------------------------- */

  def primaryCtor(): Ctor.Primary = {
    def nextPartStart: Int = currToken match {
      // as in templateBodyOpt and derivesClasses, a template may start on the next line
      case _: EOL if peek[LeftBrace] || soft.KwDerives(peekToken) => peekIndex
      // the statement ends here, and the next token is past it
      case t if statDelimOrSeqEnd(t) => AfterPrevPos.begIndex
      case _ => currIndex
    }
    val ctorStart = nextPartStart
    autoEndPos(ctorStart) {
      val noCtor = !TemplateOwnerContext.owner.isPrimaryCtorAllowed
      val mods =
        if (noCtor) Nil
        else listBy[Mod] { buf =>
          annotsBuf(buf, skipNewLines = false, allowArgss = false, insidePrimaryCtorAnnot = true)
          ctorModifiers(buf)
        }
      val name = anonNameAt(if (mods.isEmpty) ctorStart else nextPartStart)
      val paramss = if (noCtor) Nil else termParamClauses()
      Ctor.Primary(mods, name, paramss)
    }
  }

  def quasiquoteCtor(): Ctor = autoPos {
    val mods = listBy[Mod] { buf =>
      annotsBuf(buf, skipNewLines = true)
      modifiersBuf(buf)
    }
    accept[KwDef]
    val thisPos = currIndex
    accept[KwThis]
    val paramss = termParamClauses()
    newLineOptWhenFollowedBy[LeftBrace]
    if (at[EOF]) Ctor.Primary(mods, anonNameAt(thisPos), paramss)
    else secondaryCtorRest(mods, atPos(thisPos)(Name.This()), paramss)
  }

  def entrypointCtor(): Ctor = ???

  def secondaryCtorRest(
      mods: List[Mod],
      name: Name.This,
      paramss: Seq[Term.ParamClause],
  ): Ctor.Secondary = {
    val hasLeftBrace = isAfterOptNewLine[LeftBrace] || {
      accept[Equals]
      at[LeftBrace]
    }
    val body = autoEndPos(AfterPrevPos)(
      if (hasLeftBrace) inBracesOnOpen(constrInternal())
      else indentedOr(constrInternal())(Ctor.Block(initInsideConstructor(), Nil)),
    )
    Ctor.Secondary(mods, name, paramss, body)
  }

  def constrInternal(): Ctor.Block = {
    val init = initInsideConstructor()
    val stats = if (acceptIfStatSep()) blockStatSeq() else Nil
    Ctor.Block(init, stats)
  }

  def initInsideConstructor(): Init = {
    def tpe = {
      expect[KwThis]
      val t = anonThis()
      copyPos(t)(Type.Singleton(t))
    }
    initRest(tpe, allowArgss = true, allowBraces = true)
  }

  def initInsideTemplate(): Init = initRest(startModType(), allowArgss = true)

  def quasiquoteInit(): Init = entrypointInit()

  def entrypointInit(): Init = currToken match {
    case _: KwThis => initInsideConstructor()
    case _ => initInsideTemplate()
  }

  private def initImpl(startPos: StartPos, tpe: Type)(argss: => List[Term.ArgClause]): Init =
    try autoEndPos(startPos) {
        val args = argss
        // put name at arguments or right after the type otherwise
        val name = anonNameAt(if (args.isEmpty) AfterPrevPos else treeToTreePos(args.head))
        Init(tpe, name, args)
      }
    catch {
      case _: InvariantFailedException =>
        syntaxError(s"class type required but $tpe found", at = tpe)
    }

  def initRestAt(startPos: StartPos, tpe: Type)(
      allowArgss: Boolean,
      insidePrimaryCtorAnnot: Boolean = false,
      allowBraces: Boolean = false,
  ): Init = {
    def getArgss = listBy[Term.ArgClause] { argss =>
      def allowParens: Boolean = peekToken match {
        case _ if !insidePrimaryCtorAnnot => true
        // explained here:
        // https://github.com/lampepfl/dotty/blob/675ae0c6440d5527150d650ad45d20fda5e03e69/compiler/src/dotty/tools/dotc/parsing/Parsers.scala#L2581
        case _: RightParen => argss.isEmpty
        case t @ (_: Ident | _: Unquote) => !ahead(peek[Colon]) &&
          !(mightBeNonKeywordModifier(t) && isParamModifierRun(peekIndex, nameColonOK = false))
        case _: At | _: KwVal | _: KwVar => false
        case _ => !isModifier(peekIndex)
      }
      def maybeBody() = {
        if (at[AtEOL]) nextIf(peekToken match {
          case _: LeftParen => isIndentingOrEOL(false)
          case _: LeftBrace => isIndentingOrEOL(allowBraces)
          case _ => false
        })
        currToken match {
          case _: LeftParen if allowParens =>
            argss += getArgClauseOnParen()
            true
          case _: LeftBrace if allowBraces =>
            argss += getArgClauseOnBrace()
            true
          case _ => false
        }
      }
      if (maybeBody() && allowArgss) while (maybeBody()) {}
    }
    initImpl(startPos, tpe)(getArgss)
  }

  private def continuesTypeAfterUnquote(token: Token): Boolean = token.isAny[Dot, Hash, LeftBracket]

  def initRest(
      typeParser: => Type,
      allowArgss: Boolean,
      insidePrimaryCtorAnnot: Boolean = false,
      allowBraces: Boolean = false,
  ): Init = unquoteOpt[Init](peekToken match {
    case _: LeftParen | _: At => false
    case _: LeftBrace => !allowBraces
    case t => !continuesTypeAfterUnquote(t)
  }) match {
    case null => initRestAt(currIndex, typeParser)(
        allowArgss = allowArgss,
        insidePrimaryCtorAnnot = insidePrimaryCtorAnnot,
        allowBraces = allowBraces,
      )
    case x => x
  }

  /* ---------- SELFS --------------------------------------------- */

  def quasiquoteSelf(): Self = self(quasiquote = true)

  def entrypointSelf(): Self = self(quasiquote = false)

  private def self(quasiquote: Boolean): Self = selfEither(quasiquote) match {
    case Right(self) => self
    case Left(msg) => syntaxError(msg, at = currToken)
  }

  private def selfEither(quasiquote: Boolean = false): Either[String, Self] = {
    val startPos = currIndex
    def withSelf(self: => Self) = {
      val hasArrow = acceptOpt[RightArrow]
      if (hasArrow) markSelfArrow(prevIndex) // before the self's own trailing scan
      Either.cond(hasArrow || quasiquote && at[EOF], self, "expected `=>`")
    }
    def withDeclTpe(name: Name)(declTpe: Option[Type]) =
      if (declTpe eq null) Left("missing type after self")
      else withSelf(autoEndPos(startPos)(Self(name, declTpe)))
    def withName(name: Name) = withDeclTpe(name)(peekToken match {
      case _: Indentation | _: EOL => if (at[Colon]) null else None // possible fewer braces
      case _: At if at[Colon] => null // possible ascription, not a type
      case _ => getDeclTpeOpt(fullTypeOK = false)
    })
    currToken match {
      case t: Ident => withName(termName(t))
      case _: KwThis => withName(nameThis())
      case _: Underscore => withName(namePlaceholder())
      case t: Unquote =>
        val self = unquote[Self](t)
        if (at[Colon]) withName(self.asInstanceOf[Quasi].become[Name]) else withSelf(self)
      case _ => Left("expected identifier, `this' or unquote")
    }
  }

  /* -------- TEMPLATES ------------------------------------------- */

  sealed trait TemplateOwner {
    def isPrimaryCtorAllowed(implicit dialect: Dialect): Boolean
    def isSecondaryCtorAllowed: Boolean
  }

  object OwnedByTrait extends TemplateOwner {
    override final def isPrimaryCtorAllowed(implicit dialect: Dialect): Boolean =
      dialect.allowTraitParameters
    override final def isSecondaryCtorAllowed: Boolean = false
  }

  object OwnedByCaseClass extends TemplateOwner {
    override final def isPrimaryCtorAllowed(implicit dialect: Dialect): Boolean = true
    override final def isSecondaryCtorAllowed: Boolean = true
  }

  object OwnedByClass extends TemplateOwner {
    override final def isPrimaryCtorAllowed(implicit dialect: Dialect): Boolean = true
    override final def isSecondaryCtorAllowed: Boolean = true
  }

  object OwnedByEnum extends TemplateOwner {
    override final def isPrimaryCtorAllowed(implicit dialect: Dialect): Boolean = true
    override final def isSecondaryCtorAllowed: Boolean = true
  }

  object OwnedByObject extends TemplateOwner {
    override final def isPrimaryCtorAllowed(implicit dialect: Dialect): Boolean = false
    override final def isSecondaryCtorAllowed: Boolean = false
  }

  object OwnedByGiven extends TemplateOwner {
    override final def isPrimaryCtorAllowed(implicit dialect: Dialect): Boolean = false
    override final def isSecondaryCtorAllowed: Boolean = false
  }

  def init() = currToken match {
    case t: Ellipsis => ellipsis[Init](t, 1)
    case _ => initInsideTemplate()
  }

  def templateParentsWithFirst(allowComma: Boolean, allowWithBody: Boolean = false)(
      first: Init,
  ): List[Init] = {
    def impl(isSeparator: => Boolean)(orElse: => List[Init]) =
      if (!isSeparator) orElse
      else listBy[Init] { x =>
        x += first
        doWhile {
          next()
          x += init()
        }(isSeparator)
      }
    def onComma =
      if (allowComma && dialect.allowCommaSeparatedExtend) impl(at[Comma])(first :: Nil)
      else first :: Nil
    // whitespace includes Indent and AtEOL
    if (allowWithBody) impl(at[KwWith] && !peek[Whitespace, LeftBrace])(onComma)
    else impl(at[KwWith])(onComma)
  }

  def templateParents(afterExtend: Boolean = false): List[Init] =
    templateParentsWithFirst(allowComma = afterExtend)(init())

  def derivesClasses(): List[Type] =
    if (atOrPeekAfterEOL(soft.KwDerives(_))) {
      markNoTreeEnd(currIndex)
      markNoTreeBeg(currIndex)
      next()
      newLineOpt()
      val deriving = ListBuffer[Type]()
      doWhile(currToken match {
        case t: Ellipsis => deriving += ellipsis[Type](t, 1)
        case _ => deriving += startModType()
      })(acceptOpt[Comma])
      deriving.toList
    } else Nil

  private def templateAfterExtends(
      parents: List[Init] = Nil,
      edefs: Option[Stat.Block] = None,
  ): Template = {
    val derived = derivesClasses()
    val body = templateBodyOpt()
    Template(edefs, parents, body, derived)
  }

  def template(afterExtend: Boolean = false): Template = autoPos {
    if (isAfterOptNewLine[LeftBrace]) {
      // @S: pre template body cannot stub like post body can!
      val body = templateBodyOnLeftBrace()
      if (at[KwWith] && body.selfOpt.isEmpty) {
        val edefs = body.stats
        next()
        val parents = templateParents(afterExtend)
        val early = copyPos(body)(toStatsBlockRaw(edefs))
        templateAfterExtends(parents, Some(early))
      } else Template(None, Nil, body, Nil)
    } else {
      val parents = if (at[Colon]) Nil else templateParents(afterExtend)
      templateAfterExtends(parents)
    }
  }

  def quasiquoteTemplate(): Template = entrypointTemplate()

  def entrypointTemplate(): Template = TemplateOwnerContext.within(OwnedByClass)(autoPos(template()))

  def templateOpt(): Template = autoPos {
    unquoteOpt[Template](peekToken match {
      case _: Dot | _: Hash | _: At | _: Ellipsis | _: LeftParen | _: LeftBracket | _: LeftBrace |
          _: KwWith => false
      case _ => true
    }) match {
      case null =>
        val onExtends =
          acceptOpt[KwExtends] || (TemplateOwnerContext.owner eq OwnedByTrait) && acceptOpt[Subtype]
        if (onExtends) template(afterExtend = true) else templateAfterExtends()
      case x => x
    }
  }

  @inline
  private def emptyTemplateBody(): Template.Body = atCurPosEmpty(Template.Body(None, Nil))

  @inline
  private def templateBodyOnLeftBrace(): Template.Body = autoPos(inBracesOnOpen(templateStatSeq()))

  @inline
  private def templateBodyOnIndentRaw(): Template.Body = indentedOnOpen(templateStatSeq())

  def templateBodyOpt(): Template.Body =
    if (isAfterOptNewLine[LeftBrace]) templateBodyOnLeftBrace()
    else if (at[Colon] && peek[Indentation, EOL] && !isColonLambdaAhead) autoPos {
      next()
      expect[Indentation.Indent]("template body")
      templateBodyOnIndentRaw()
    }
    else if (at[LeftParen]) {
      val owner = TemplateOwnerContext.owner
      if (owner.isPrimaryCtorAllowed) syntaxError("unexpected opening parenthesis", at = currToken)
      else {
        val what = owner.getClass.getSimpleName.stripPrefix("OwnedBy")
        syntaxError(s"$what may not have parameters", at = currToken)
      }
    } else emptyTemplateBody()

  private def toStatsBlockRaw(stats: List[Stat]): Stat.Block = stats.reduceWith(Stat.Block.apply)
  private def toStatsBlock(startPos: Int)(stats: List[Stat]): Stat.Block =
    autoEndPos(startPos)(toStatsBlockRaw(stats))

  private def refineWith(innerType: Type, statsPos: Int, stats: => List[Stat]) = {
    val innerTypeOpt = Option(innerType)
    autoEndPos(innerTypeOpt)(Type.Refine(innerTypeOpt, toStatsBlock(statsPos)(stats)))
  }

  private def refinement(innerType: Type): Type = {
    def maybeRefineIndented(startPos: => Int) =
      if (!tryAhead[Indentation.Indent]) innerType
      else refineWith(innerType, startPos, indented(refineStatSeq()))
    // the scanner looks for a definition past the unquotes, so it can find one outside the region
    def isTypeIndented = peek[Indentation.Indent] && ahead {
      doWhile(next())(at[Unquote, StatDelim])
      at[Indentation.Outdent]
    }
    currToken match {
      case _ if !dialect.allowSignificantIndentation => refinementInBraces(innerType, -1)
      case _: Colon => maybeRefineIndented(prevIndex)
      case _: KwWith => if (isTypeIndented) innerType else maybeRefineIndented(AfterPrevPos.begIndex)
      case _ => refinementInBraces(innerType, in.previousIndentation + 1)
    }
  }

  @tailrec
  private def refinementInBraces(innerType: Type, minIndent: Int): Type = {
    val notRefined = currToken match {
      case t: LeftBrace => minIndent > 0 && t.pos.startColumn < minIndent &&
        prevToken.pos.endLine < t.pos.endLine
      case _: EOL => minIndent > 0 && peekToken.pos.startColumn < minIndent || !tryAhead[LeftBrace]
      case _ => true
    }
    if (notRefined) innerType
    else refinementInBraces(refineWith(innerType, currIndex, inBraces(refineStatSeq())), minIndent)
  }

  private def existentialTypeOnForSome(t: Type): Type.Existential = {
    next()
    val statsClause = toStatsBlock(currIndex)(inBraces(refineStatSeq()))
    atPos(t, statsClause)(Type.Existential(t, statsClause))
  }

  /* -------- STATSEQS ------------------------------------------- */

  private val consumeStat: PartialFunction[Token, Stat] = {
    case _: KwImport => importStmt()
    case _: KwExport => exportStmt()
    case _: KwPackage =>
      packageOrPackageObjectDef(if (dialect.allowToplevelTerms) consumeStat else topStat)
    case _ if isStatDefIntro(currIndex) =>
      TemplateOwnerContext.within(OwnedByClass)(nonLocalDefOrDcl())
    case _ if isAtEndMarker() => endMarker()
    case _ if isIdentOrExprIntro(currToken) => stat(expr(location = NoStat, allowRepeated = true))
    case t: Ellipsis => ellipsis[Stat](t, 1)
  }

  def quasiquoteStat(): Stat = {
    def failEmpty() = syntaxError("unexpected end of input", at = currToken)
    def failMix(advice: String) = {
      val message = "these statements can't be mixed together"
      val addendum = advice.nnFold("")(", " + _)
      syntaxError(message + addendum, at = tokens.head)
    }
    statSeq(consumeStat) match {
      case Nil => failEmpty()
      case (stat @ Stat.Quasi(1, _)) :: Nil => toBlockRaw(List(stat))
      case stat :: Nil => stat
      case stats if stats.forall(_.isBlockStat) => toBlockRaw(stats)
      case stats if stats.forall(_.isTopLevelStat) => failMix("try source\"...\" instead")
      case _ => failMix(null)
    }
  }

  def entrypointStat(): Stat = {
    val stat = consumeStat
      .applyOrElse(currToken, (t: Token) => syntaxError("unexpected start of statement", at = t))
    skipAllStatSep()
    expect[EOF]
    stat
  }

  def stat(body: => Stat): Stat = body.become[Stat]

  def statSeq[T <: Tree](
      statpf: PartialFunction[Token, T],
      errorMsg: String = "illegal start of definition",
  ): List[T] = listBy[T](statSeqBuf(_, statpf, errorMsg))

  def statSeqBuf[T <: Tree](
      stats: ListBuffer[T],
      statpf: PartialFunction[Token, T],
      errorMsg: String = "illegal start of definition",
  ): Boolean = {
    val isIndented = acceptOpt[Indentation.Indent]
    val statpfAdd = statpf.runWith(stats += _)

    while (!StatSeqEnd(currToken))
      if (statpfAdd(currToken)) acceptExtendedStatSepOpt()
      else if (!acceptIfStatSep()) syntaxError(errorMsg + s" `${currToken.name}`", at = currToken)

    if (isIndented) accept[Indentation.Outdent]
    isIndented
  }

  val topStat: PartialFunction[Token, Stat] = {
    case t: Ellipsis if !isStatDefIntro(currIndex) => ellipsis[Stat](t, 1)
    case t: Unquote if statDelimOrSeqEnd(peekToken) => unquote[Stat](t)
    case _: KwPackage => packageOrPackageObjectDef(topStat)
    case _: KwImport => importStmt()
    case _: KwExport => exportStmt()
    case _ if isTemplateIntro(currIndex) => topLevelTmplDef
    case _ if isAtEndMarker() => endMarker()
    case _ if dialect.allowToplevelStatements && isDefIntro(currIndex) => nonLocalDefOrDcl()
  }

  private def templateStatSeq(): Template.Body = {
    val selfTreeOpt = tryParseOpt(selfEither() match {
      case Right(self) => Some(self)
      case _ => None
    })
    val stats = listBy[Stat] { buf =>
      def getStats() = statSeqBuf(buf, templateStat)
      val wasIndented = getStats() // some stats could be indented relative to self-type
      if (wasIndented && selfTreeOpt.isDefined) getStats() // and the rest might not be
    }
    Template.Body(selfTreeOpt, stats)
  }

  val templateStat: PartialFunction[Token, Stat] = {
    case _: KwImport => importStmt()
    case _: KwExport => exportStmt()
    case _ if isStatDefIntro(currIndex) => nonLocalDefOrDcl()
    case t: Ellipsis => ellipsis[Stat](t, 1)
    case _ if isAtEndMarker() => endMarker()
    case _ if isIdentOrExprIntro(currToken) =>
      stat(expr(location = TemplateStat, allowRepeated = false))
  }

  private def refineStatSeq(): List[Stat] = listBy[Stat] { stats =>
    def cond(tok: Token): Boolean = !StatSeqEnd(tok) && {
      def fail(err: String) = syntaxError(err, at = tok)
      if (tok.is[Ellipsis]) stats += ellipsis[Stat](tok.asInstanceOf[Ellipsis], 1)
      else if (tok.is[Unquote] && statDelimOrSeqEnd(peekToken)) stats += unquote[Stat](tok)
      else if (isDclIntro(currIndex)) stats += defOrDclOrSecondaryCtor(Nil)
      else if (ReturnTypeContext.isInside()) fail(
        "illegal start of declaration (possible cause: missing `=' in front of current method body)",
      )
      else fail("illegal start of declaration")
      acceptExtendedStatSepOpt()
    }
    doWhile(skipAllStatSep())(cond(currToken))
  }

  def localDef(implicitMod: Mod.Implicit): Stat = {
    val mods = listBy[Mod] { buf =>
      annotsBuf(buf, skipNewLines = true)
      if (implicitMod ne null) buf += implicitMod
      modifiersBuf(buf, isLocal = true)
    }
    if (mods.forall {
        case _: Mod.Implicit | _: Mod.Lazy | _: Mod.Inline | _: Mod.Infix | _: Mod.Annot |
            _: Mod.SoftUnknown | _: Mod.Quasi => true
        case _ => false
      }) defOrDclOrSecondaryCtor(mods)
    else tmplDef(mods)
  }

  def blockStatSeq(allowRepeated: Boolean = false): List[Stat] = listBy[Stat] { stats =>
    def getStat(): Stat = currToken match {
      case _: Indentation.Outdent => null
      case _: KwCase if isCaseIntroOnKwCase() => null
      case _: Ellipsis if peek[KwCase] => null
      case _: KwExport => exportStmt()
      case _: KwImport => importStmt()
      case _: KwImplicit =>
        val implicitPos = currIndex
        next()
        val isClosure = currToken match {
          case _: Underscore => true
          case _: Ident => getSoftModifier(currIndex, afterMod = true) eq null
          case _: Unquote => !isDefIntro(currIndex, isLocal = true)
          case _ => false
        }
        if (isClosure) implicitClosure(BlockStat) else localDef(atPos(implicitPos)(Mod.Implicit()))
      case t if !isNonlocalModifier(t) && isStatDefIntro(currIndex, isLocal = true) => localDef(null)
      case _ if isAtEndMarker() => endMarker()
      case _ if isIdentOrExprIntro(currToken) =>
        stat(expr(location = BlockStat, allowRepeated = allowRepeated))
      case t: Ellipsis => ellipsis[Stat](t, 1)
      case t if !mightStartStat(t) => null
      case t => syntaxError("illegal start of statement", at = t)
    }

    while ({
      skipAllStatSep()
      val stat = getStat()
      (null ne stat) && {
        stats += stat
        acceptIfExtendedStatSep()
      }
    }) {}
  }

  private def toPkgBody(startPos: Int, endPos: EndPos = AutoPos)(stats: List[Stat]): Pkg.Body =
    atPos(startPos, endPos)(stats.reduceWith(Pkg.Body.apply))

  private def packageOrPackageObjectDef(statpf: PartialFunction[Token, Stat]): Stat = autoPos {
    next()
    if (acceptOpt[KwObject]) TemplateOwnerContext
      .within(OwnedByObject)(Pkg.Object(Nil, termName(), templateOpt()))
    else {
      def packageBody = toPkgBody(currIndex)(
        if (nextIfColonIndent()) indentedOnOpen(statSeq(statpf)) else inBracesOrNil(statSeq(statpf)),
      )
      Pkg(qualId(), packageBody)
    }
  }

  def source(): Source = autoPos {
    acceptOpt[Shebang]
    val statpf = if (dialect.allowToplevelTerms) consumeStat else topStat

    @tailrec
    def bracelessPackageStats(f: List[Stat] => Source): Source = {
      skipAllStatSep()
      if (at[KwPackage] && tryAheadNot[KwObject]) {
        val startPos = prevIndex
        val qid = qualId()
        def getPackage(pkgDelimPos: Int, endPos: EndPos = AutoPos)(stats: => List[Stat]) =
          atPos(startPos, endPos)(Pkg(qid, toPkgBody(pkgDelimPos, endPos)(stats)))
        def inPackageOnOpen[T <: Token: ClassTag](pkgDelimPos: Int) = f(listBy[Stat] { buf =>
          val pkg = getPackage(pkgDelimPos) {
            next()
            statSeqBuf(buf, statpf)
            acceptAfterOptNL[T]
            buf.toList
          }
          buf.clear()
          buf += pkg
          if (!at[EOF]) {
            acceptExtendedStatSep()
            statSeqBuf(buf, statpf)
          }
        })
        if (nextIfColonIndent()) inPackageOnOpen[Indentation.Outdent](prevIndex)
        else if (isAfterOptNewLine[LeftBrace]) inPackageOnOpen[RightBrace](currIndex)
        else {
          // the region starts after the ref: the body owns the comments before its first statement
          val inPkgPos = AfterPrevPos.begIndex
          // the region ends with the input, so the last statement owns the comments after it
          bracelessPackageStats { stats =>
            val endPos: EndPos = if (options.captureComments) currIndex - 1 else AutoPos
            f(getPackage(inPkgPos, endPos)(stats) :: Nil)
          }
        }
      } else f(statSeq(statpf))
    }

    bracelessPackageStats(Source.apply)
  }

  def entrypointSource(): Source = source()

  def quasiquoteSource(): Source = entrypointSource()

}

object ScalametaParser {

  def parse[T <: Tree](input: Input, treeType: Class[? <: Tree], rule: ScalametaParser => T)(
      implicit
      dialect: Dialect,
      options: ParserOptions,
  ): T = new ScalametaParser(ScannerTokens(input, treeType), dialect).parseRule(rule)

  implicit def intToIndexPos(index: Int): Pos = new IndexPos(index)
  implicit def treeToTreePos(tree: Tree): Pos = new TreePos(tree)

  // the tokens that a trailing scan may cross before a comment
  private val isSeparator: Token => Boolean =
    t => t.isAny[Whitespace, Comma, Semicolon] || t.isEmpty

  private val isWhitespaceOrRightParen: Token => Boolean = _.isAny[Whitespace, RightParen]

  // the first and the last child, with their comments; reused, as every tree computes them
  private final class ChildSpan extends (Tree => Unit) {
    private var from = 0
    var minChild: Tree = null
    var minChildBeg = Int.MaxValue
    var maxChild: Tree = null
    var maxChildEnd = -1

    def reset(from: Int): Unit = {
      this.from = from
      minChild = null
      minChildBeg = Int.MaxValue
      maxChild = null
      maxChildEnd = -1
    }

    def apply(x: Tree): Unit = if (x.begTokenIdx >= from) {
      /* use start/end offsets directly instead of forcing x.pos, which would
       * allocate a Position.Range per child just to read these two ints */
      val beg = x.begComment.getOrElse(x).begOffset
      val end = x.endComment.getOrElse(x).endOffset
      if (beg < end) {
        if (beg < minChildBeg) {
          minChild = x
          minChildBeg = beg
        }
        if (end > maxChildEnd) {
          maxChild = x
          maxChildEnd = end
        }
      }
    }

  }

  // reused as its own visitor, so `endOfComments` allocates nothing per step
  private final class EndOfComments(tokens: Tokens) extends (Tree => Unit) {
    private var end = 0
    private var endsAtParen = false
    private var cur: Tree = null

    def compute(tree: Tree): Int = {
      end = tree.endTokenIdx
      // skip the walk unless a comment follows the tree: we would find nothing
      if (tree.endComment.isEmpty &&
        !tokens.getOrNull(tokens.skipIf(isSeparator, end)).isInstanceOf[HTrivia]) return end

      endsAtParen = tokens.getOrNull(end - 1).isInstanceOf[RightParen]
      cur = tree
      while (cur.endComment match {
          // the comments inside an empty enclosure end before it does
          case Some(c) => return c.endTokenIdx.max(end)
          case None => !cur.isInstanceOf[Quasi] && { // the unquote's own parser owns the rest
              val last = cur
              last.foreachChild(this)
              cur ne last
            }
        }) {}
      end
    }

    // an empty child holds no comment, and would hide a sibling that ends at the same token
    def apply(x: Tree): Unit = {
      val xEnd = x.endTokenIdx
      // parens outside a child may end the tree
      if ((xEnd == end ||
          endsAtParen && tokens.skipIf(isWhitespaceOrRightParen, xEnd, end) == end) &&
        x.begTokenIdx < xEnd) cur = x
    }

  }

  def doWhile(body: => Unit)(cond: => Boolean): Unit = {
    body
    while (cond) body
  }

  @inline
  private def toBlockRaw(stats: List[Stat]): Term.Block = Term.Block(stats)

  private def maybeAnonymousFunction(
      t: Term,
      location: Location = NoStat,
      includeArg: => Boolean = false,
  ): Term = {
    val ok = location.anonFuncOK && PlaceholderChecks.hasPlaceholder(t, includeArg = includeArg)
    if (ok) copyPos(t)(Term.AnonymousFunction(t)) else t
  }

  private def maybeAnonymousLambda(t: Type)(implicit dialect: Dialect): Type = {
    val ok = dialect.allowTypeLambdas && PlaceholderChecks.hasAnonymousParam(t, includeArg = false)
    if (ok) copyPos(t)(Type.AnonymousLambda(t)) else t
  }

  private def toParamClause(mod: Option[Mod.ParamsType]): List[Term.Param] => Term.ParamClause =
    if (mod.isDefined) Term.ParamClause(_, mod)
    else { v => Term.ParamClause(v, Term.ParamClause.getMod(v)) }

  private implicit class ImplicitTree[T <: Tree](private val tree: T) extends AnyVal {

    def become[A >: T <: Tree: AstInfo]: A = tree match {
      case q: Quasi => q.become[A]
      case _ => tree
    }

    def becomeOr[A <: Tree: AstInfo](f: T => A): A = tree match {
      case q: Quasi => q.become[A]
      case _ => f(tree)
    }

  }

  private def copyPos[T <: Tree](tree: Tree)(body: T): T = {
    body.privateSetOrigin(tree)
    body
  }

  @inline
  private def quasi[T <: Tree](rank: Int, tree: Tree)(implicit astInfo: AstInfo[T]): T = astInfo
    .quasi(rank, tree)

  private def reellipsis[T <: Tree: AstInfo](q: Quasi, rank: Int): T = q.become[T] match {
    case became: Quasi if became.rank != rank => copyPos(became)(quasi[T](rank, became.tree))
    case became => became
  }

  private implicit class XtensionList[A <: Tree](private val list: List[A]) extends AnyVal {
    def reduceWith[B <: Tree: AstInfo](f: List[A] => B, reduceRank: Int = 1): B = ScalametaParser
      .reduceAs[A, B, B](list, f, reduceRank)
  }

  private def reduceAs[A <: Tree, B <: Tree, C <: B: AstInfo](
      list: List[A],
      f: List[A] => B,
      reduceRank: Int = 1,
  ): B = list match {
    case (t: Quasi) :: Nil if t.rank >= reduceRank => reellipsis[C](t, t.rank - reduceRank)
    case v => f(v)
  }

  private def getTokenName[T <: Token](implicit ctag: ClassTag[T]): String = {
    val name = ctag.runtimeClass.getName
    val simplerName = name.substring(name.lastIndexOf('.') + 1)
    simplerName.stripPrefix("Token$").replace('$', '.') match {
      case "Semicolon" => ";"
      case "Hash" => "#"
      case "Colon" => ":"
      case "Viewbound" => "<%"
      case "LeftArrow" => "<-"
      case "Subtype" => "<:"
      case "Equals" => "="
      case "RightArrow" => "=>"
      case "Supertype" => ">:"
      case "At" => "@"
      case "Underscore" => "_"
      case "TypeLambdaArrow" => "=>>"
      case "ContextArrow" => "?=>"
      case "MacroQuote" => "'"
      case "LeftParen" => "("
      case "RightParen" => ")"
      case "Comma" => ","
      case "Dot" => "."
      case "LeftBracket" => "["
      case "RightBracket" => "]"
      case "LeftBrace" => "{"
      case "RightBrace" => "}"
      case "Ident" => "identifier"
      case "EOF" => "end of file"
      case "BOF" => "beginning of file"
      case other =>
        val kw = other.stripPrefix("Kw").stripPrefix("Indentation.")
        if (kw eq other) kw else kw.toLowerCase
    }
  }

  private def syntaxExpectedMessage[T <: Token: ClassTag](tok: Token): String =
    s"`${getTokenName[T]}` expected but `${tok.name}` found"
  private def syntaxNotExpectedMessage[T <: Token: ClassTag]: String =
    s"not expected `${getTokenName[T]}`"

  private object TParamVariantStr {

    def unapply(ident: String): Option[Mod.Variant] = ident match {
      case "+" => Some(Mod.Covariant())
      case "-" => Some(Mod.Contravariant())
      case _ => None
    }

  }

  private object TParamVariant {
    def unapply(ident: Ident): Option[Mod.Variant] = TParamVariantStr.unapply(ident.text)
  }

  private case class GivenSig(
      name: Name,
      pcg: List[Member.ParamClauseGroup] = Nil,
      declType: Type = null,
      declPos: Int = -1,
  )

  implicit class XtensionToken(private val tok: Token) extends AnyVal {
    def is[T](implicit ctag: ClassTag[T]) = ctag.runtimeClass.isInstance(tok)
    def as[T <: AnyRef: ClassTag]: T = (if (is[T]) tok else null).asInstanceOf[T]

    def isAny[A: ClassTag, B: ClassTag] = is[A] || is[B]
    def isAny[A: ClassTag, B: ClassTag, C: ClassTag] = is[A] || is[B] || is[C]
  }

  // Represents an unfinished infix expression, e.g. [a * b +] in `a * b + c`.
  private[parsers] trait UnfinishedInfixLike[TreeType <: Tree, NameType <: Name] {
    def lhs: TreeType
    def op: NameType
  }

  private[parsers] case class UnfinishedInfix[TreeType <: Tree, NameType <: Name](
      lhs: TreeType,
      op: NameType,
  ) extends UnfinishedInfixLike[TreeType, NameType] {
    override def toString = s"[$lhs $op]"
  }

  // We need to carry lhsStart/lhsEnd separately from lhs.pos
  // because their extent may be bigger than lhs because of parentheses or whatnot.
  private[parsers] case class UnfinishedInfixTerm(lhs: Term, op: Term.Name, targs: Type.ArgClause)
      extends UnfinishedInfixLike[Term, Term.Name] {
    override def toString = s"[$lhs $op$targs]"
  }

  /** where an infix type is, if its syntax differs there */
  private[parsers] sealed trait TypeLocation

  private[parsers] object TypeLocation {
    case object Other extends TypeLocation
    case object MatchCase extends TypeLocation
    case object GivenSig extends TypeLocation
    case object ContextBound extends TypeLocation
  }

  // Encapsulates state and behavior of parsing infix syntax.
  // See `postfixExpr` for an involved usage example.
  // Another, much less involved usage, lives in `pattern3`.
  sealed abstract class InfixContext {

    // (Lhs, op and targs form UnfinishedInfix).
    // FinishedInfix is the type of an infix expression.
    // The conversions are necessary to push the output of finishInfixExpr on stack.
    type Typ <: Tree
    type Op <: Name
    type Unfinished <: UnfinishedInfixLike[Typ, Op]

    // The stack of unfinished infix expressions, e.g. Stack([a + ]) in `a + b [*] c`.
    // `push` takes `b`, reads `*`, checks for type arguments and adds [b *] on the top of the stack.
    // Other methods working on the stack are self-explanatory.
    var stack: List[Unfinished] = Nil
    @inline
    def isDone(base: List[Unfinished]): Boolean = this.stack == base
    def push(unfinishedInfix: Unfinished): Unit = stack ::= unfinishedInfix
    def reduceAndPush(base: List[Unfinished], rhs: Typ, op: Op)(f: (Typ, Op) => Unfinished): Unit =
      push(f(reduceStack(base, rhs, rhs, op), op))

    def drainStack(base: List[Unfinished], curr: Typ, currEnd: EndPos): Typ = {
      @tailrec
      def loop(rhs: Typ): Typ = stack match {
        case lhs :: rest if !isDone(base) =>
          stack = rest
          loop(finishInfixExpr(lhs, rhs, currEnd))
        case _ => rhs
      }
      loop(curr)
    }

    def reduceStack(base: List[Unfinished], curr: Typ, currEnd: EndPos, op: Op): Typ =
      if (isDone(base)) curr
      else {
        val opPrecedence = op.precedence
        val ifSamePrecedence = !op.isLeftAssoc // see comment below

        // Pop off an unfinished infix expression off the stack and finish it with the rhs.
        // Then convert the result, so that it can become someone else's rhs.
        // Repeat while precedence and associativity allow.
        @tailrec
        def loop(rhs: Typ): Typ = {
          val lhs = stack.head
          /* if op were to become the outer infix, would lhs.op need parens?
           * if yes, op binds tighter than lhs.op, so we can't continue reducing.
           * if op and lhs.op were of same precedence, then associativity is the
           * tie-breaker, and right-associative needs to keep going right. Keep
           * in mind that scala forbids mixed-associativity at the same level of
           * precedence, so we have to assume that in that case op and lhs.op are
           * of the same associativity.
           */
          if (TSG.opNeedsParens(opPrecedence, lhs.op.precedence, ifSamePrecedence)) rhs
          else {
            stack = stack.tail
            val fin = finishInfixExpr(lhs, rhs, currEnd)
            if (isDone(base)) fin else loop(fin)
          }
        }

        loop(curr)
      }

    // Takes the unfinished infix expression, e.g. `[x +]`,
    // then takes the right-hand side (which can have multiple args), e.g. ` (y, z)`,
    // and creates `x + (y, z)`.
    // We need to carry endPos explicitly because its extent may be bigger than rhs because of parent of whatnot.
    protected def finishInfixExpr(unf: Unfinished, rhs: Typ, rhsEnd: EndPos): Typ

  }

}

class Location private (
    val value: Int,
    val anonFuncOK: Boolean = true,
    val funcParamOK: Boolean = false,
    val fullTypeOK: Boolean = false,
)

object Location {
  val NoStat = new Location(0, funcParamOK = true, fullTypeOK = true)
  val BlockStat = new Location(1, funcParamOK = true)
  val TemplateStat = new Location(2)
  val PostfixStat = new Location(3, anonFuncOK = false, fullTypeOK = true)
  val UnquoteStat = new Location(4, anonFuncOK = false)
}

object InfixMode extends Enumeration {
  val FirstOp, LeftOp, RightOp = Value
}
