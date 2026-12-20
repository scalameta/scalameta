package scala.meta
package internal
package tokenizers

import org.scalameta.internal.ScalaCompat.EOL
import scala.meta.inputs.*
import scala.meta.internal.tokens.Chars.*

import scala.annotation.{switch, tailrec}
import scala.collection.mutable

private[meta] final class LegacyScanner(input: Input, initialDialect: Dialect) {

  import LegacyToken.*

  private[tokenizers] val chars = input.chars

  private val unquoteDialect = initialDialect.unquoteParentDialect

  private val curr: LegacyTokenData = new LegacyTokenData
  private val next: LegacyTokenData = new LegacyTokenData
  private var prev: LegacyTokenData = curr

  private val reader: CharArrayReader = new CharArrayReader(chars, initialDialect)

  import curr.*
  import reader.*

  private[tokenizers] var dialect: Dialect = initialDialect

  private[tokenizers] var openComments = -1

  @tailrec
  private def skipLineComment(): Unit = ch match {
    case SU | CR | LF => if (token != COMMENT) token = COMMENT_END
    case '$' if isUnquoteNextNoDollar() => if (token == COMMENT) token = COMMENT_START
    case _ =>
      nextCommentChar()
      skipLineComment()
  }

  @tailrec
  private final def skipNestedComments(): Unit = ch match {
    case '/' =>
      nextCommentChar()
      if (ch == '*') {
        nextCommentChar()
        openComments += 1
      }
      skipNestedComments()
    case '*' =>
      nextCommentChar()
      val stillOpen = ch != '/' || {
        openComments -= 1
        if (openComments == 0) {
          nextChar()
          if (token != COMMENT) token = COMMENT_END
          false
        } else {
          nextCommentChar()
          true
        }
      }
      if (stillOpen) skipNestedComments()
    case SU =>
      if (token != COMMENT) token = COMMENT_END
      setInvalidToken(next)("unclosed comment")
    case '$' if isUnquoteNextNoDollar() => if (token == COMMENT) token = COMMENT_START
    case _ =>
      nextCommentChar()
      skipNestedComments()
  }

  /**
   * A character buffer for literals
   */
  private val cbuf = new java.lang.StringBuilder

  /**
   * append Unicode character to "cbuf" buffer
   */
  private def putChar(c: Int): Unit = cbuf.appendCodePoint(c)

  private def putCharAndNext(c: Int): Unit = {
    putChar(c)
    nextChar()
  }

  @inline
  private def putCharAndNext(): Unit = putCharAndNext(ch)

  private def putCharAndNextRaw(): Unit = {
    putChar(ch)
    nextRawChar()
  }

  /** Clear buffer and set name and token */
  private def finishNamed(isBackquoted: Boolean = false): Unit = curr
    .setIdentifier(getAndResetCBuf(), dialect, check = !isBackquoted) { _ => }

  /* much like endOffset, end is inclusive */
  private def finishComposite(token: LegacyToken, endExclusive: Offset): Unit = {
    val start = offset
    curr.token = token
    curr.strVal = new String(chars, start, endExclusive - start)
    curr.endOffset = endExclusive
    reader.nextCharFrom(endExclusive)
  }

  /** Clear buffer and set string */
  private def setStrVal(): Unit = strVal = getAndResetCBuf()

  private def setTokStrVal(tokenValue: Int): Unit = {
    setStrVal()
    token = tokenValue
  }

  private def resetCBuf(): Unit = cbuf.setLength(0)

  private def getAndResetCBuf(): String =
    try cbuf.toString
    finally resetCBuf()

  /**
   * a stack of tokens which indicates whether line-ends can be statement separators also used for
   * keeping track of nesting levels. We keep track of the closing symbol of a region. This can be
   *   - RPAREN if region starts with '('
   *   - RBRACKET if region starts with '['
   *   - RBRACE if region starts with '{'
   *   - ARROW if region starts with `case`
   *   - STRINGLIT if region is a string interpolation expression starting with '${' (the STRINGLIT
   *     appears twice in succession on the stack iff the expression is a multiline string literal).
   */
  // A primitive int stack. LegacyToken is Int, so a List[LegacyToken] boxed on
  // every push/pop/match -- ~20% of tokenize CPU was BoxesRunTime.boxToInteger
  // from here. Top of stack is at index `sepRegionsDepth - 1`.
  private var sepRegions: Array[Int] = new Array[Int](32)
  private var sepRegionsDepth: Int = 0

  private def pushSepRegions(sr: LegacyToken): Unit = {
    if (sepRegionsDepth == sepRegions.length)
      sepRegions = java.util.Arrays.copyOf(sepRegions, sepRegions.length * 2)
    sepRegions(sepRegionsDepth) = sr
    sepRegionsDepth += 1
  }

  private def isSepRegionAt(token: LegacyToken, depth: Int): Boolean = sepRegionsDepth >= depth &&
    sepRegions(sepRegionsDepth - depth) == token

  private def popSepRegionsIf(token: LegacyToken): Boolean = isSepRegionAt(token, 1) && {
    sepRegionsDepth -= 1
    true
  }

  private def popSepRegionsUntil(token: LegacyToken): Boolean = {
    while (sepRegionsDepth > 0) {
      sepRegionsDepth -= 1
      if (sepRegions(sepRegionsDepth) == token) return true
    }
    false
  }

  /* delimiter of each open string interpolation: quote char in the low 16
   * bits, run length above; pushed and popped alongside the STRINGLIT
   * sepRegions */
  private var interpDelims: Array[Int] = new Array[Int](8)
  private var interpDelimsDepth: Int = 0

  private def pushMultilineInterpStringLit(quote: Char, count: Int): Unit = {
    offset = begCharOffset
    getStringPart(quote, count)
    pushSepRegions(STRINGPART) // indicate string part
    pushSepRegions(STRINGLIT) // once more to indicate multi line string part
    if (interpDelimsDepth == interpDelims.length)
      interpDelims = java.util.Arrays.copyOf(interpDelims, interpDelims.length * 2)
    interpDelims(interpDelimsDepth) = count << 16 | quote
    interpDelimsDepth += 1
  }

  private def getMultilineInterpStringPart(): Unit = {
    val delim = interpDelims(interpDelimsDepth - 1)
    getStringPart((delim & 0xffff).toChar, delim >>> 16)
  }

  private def popMultilineInterpStringLit(): Unit =
    if (popSepRegionsIf(STRINGLIT) && popSepRegionsIf(STRINGPART)) interpDelimsDepth -= 1

  /**
   * A map of upcoming xml literal parts that are left to be returned in nextToken().
   *
   * The keys are offset start positions of an xml literal and the values are the respective offset
   * end positions and a boolean indicating if the part is the last part.
   */
  // LongMap (primitive Long keys) avoids boxing the Int offset keys.
  private val upcomingXmlLiteralParts = mutable.LongMap.empty[(Offset, Boolean)]

// Get next token ------------------------------------------------------------

  def initialize(bof: Boolean = false): Unit = if (endCharOffset == 0) {
    nextChar()
    if (bof && '#' == ch && !wasMultiChar && buf(endCharOffset) == '!') {
      next.offset = begCharOffset
      while ({
        putCharAndNext()
        ch != CR && ch != LF && ch != FF && ch != SU
      }) {}
      next.strVal = getAndResetCBuf()
      next.endOffset = begCharOffset
      next.token = SHEBANG
    }
  }

  @inline
  def nextTokenOrEof(): LegacyTokenData = nextToken(throwOnEof = false)

  /**
   * Produce next token, filling curr TokenData fields of Scanner.
   */
  def nextToken(): LegacyTokenData = nextToken(throwOnEof = true)

  // `throwOnEof` rather than a by-name `onEof: => Unit`: the latter allocated a
  // Function0 thunk on *every* token (it captures `prev`), even though it only
  // runs at EOF -- ~25% of tokenize allocation.
  private def nextToken(throwOnEof: Boolean): LegacyTokenData = {
    val lastToken = prev.token
    // Adapt sepRegions according to last token
    (lastToken: @switch) match {
      case EOF | PASTEOF =>
        if (throwOnEof) throw new UnexpectedInputEndException(prev) else prev.token = PASTEOF
        return prev
      case LPAREN => pushSepRegions(RPAREN)
      case LBRACKET => pushSepRegions(RBRACKET)
      case LBRACE => pushSepRegions(RBRACE)
      case CASE => pushSepRegions(ARROW)
      case RBRACE => popSepRegionsUntil(RBRACE)
      case RBRACKET | RPAREN | ARROW => popSepRegionsIf(lastToken)
      case STRINGLIT => popMultilineInterpStringLit()
      case _ =>
    }

    // Read a token or copy it from `next` tokenData
    if (prev eq next) next.token = EMPTY
    if (next.token == EMPTY) {
      resetCBuf()
      offset = begCharOffset
      endOffset = -1
      fetchToken()
      def setEnd(tok: LegacyTokenData): Boolean = {
        if (tok.endOffset >= tok.offset) return false
        tok.endOffset = if (endCharOffset >= buf.length && ch == SU) buf.length else begCharOffset
        true
      }
      setEnd(curr) || next.token == EMPTY || setEnd(next)
      prev = curr
    } else prev = next
    prev
  }

  /**
   * read next token, filling TokenData fields of Scanner.
   */
  private final def fetchToken(): Unit = {
    // STRINGPART follows STRINGLIT in multiline interpolation
    if (isSepRegionAt(STRINGLIT, 1)) {
      if (token == STRINGPART) getStringSplice()
      else if (!isSepRegionAt(STRINGPART, 2)) getStringPart('"', 1)
      else getMultilineInterpStringPart()
      return
    }
    if (fetchXmlPart()) return
    if (prev.token == COMMENT_UNQUOTE) {
      token = COMMENT_PART
      if (openComments > 0) skipNestedComments() else skipLineComment()
      return
    }

    def noQuasiDoubleQuote(error: String): Unit = // only triple quote
      if (!dialect.allowMultilinePrograms) setInvalidToken(next)(error)
    @inline
    def noQuasiDoubleQuoteNL(): Unit =
      noQuasiDoubleQuote("line breaks are not allowed in single-line quasiquotes")
    @inline
    def noQuasiDoubleQuoteDQ(): Unit =
      noQuasiDoubleQuote("double quotes are not allowed in single-line quasiquotes")
    def getIdentRestCheckInterpolation() = {
      getIdentRest()
      if (token == IDENTIFIER)
        if (ch == '"') {
          token = INTERPOLATIONID
          noQuasiDoubleQuoteDQ()
        } else if (ch == '\'' && atDedentedStringQuotes) {
          token = INTERPOLATIONID
          noQuasiDoubleQuoteNL()
        }
    }

    @inline
    def reportIllegalCharacter(): Unit = curr
      .setInvalidToken("illegal unicode codepoint: 0x" + ch.toHexString)

    (ch: @switch) match {
      case ' ' =>
        nextChar()
        strVal = " "
        token = WHITESPACE_SPC
      case '\t' =>
        nextChar()
        strVal = "\t"
        token = WHITESPACE_TAB
      case FF =>
        noQuasiDoubleQuoteNL()
        nextChar()
        strVal = "\f"
        token = WHITESPACE_FF
      case LF =>
        noQuasiDoubleQuoteNL()
        nextChar()
        strVal = "\n"
        token = WHITESPACE_LF
      case CR =>
        nextChar()
        if (ch != LF) {
          strVal = "\r"
          token = WHITESPACE_CR
        } else {
          if (wasMultiChar) {
            strVal = "\n"
            token = WHITESPACE_LF
          } else {
            strVal = "\r\n"
            token = WHITESPACE_CRLF
          }
          noQuasiDoubleQuoteNL()
          nextChar()
        }
      // nextToken()
      case
          // uppercase alpha
          'A' | 'B' | 'C' | 'D' | 'E' | 'F' | 'G' | 'H' | 'I' | 'J' | 'K' | 'L' | 'M' | 'N' | 'O' |
          'P' | 'Q' | 'R' | 'S' | 'T' | 'U' | 'V' | 'W' | 'X' | 'Y' | 'Z' |
          // lowercase alpha
          'a' | 'b' | 'c' | 'd' | 'e' | 'f' | 'g' | 'h' | 'i' | 'j' | 'k' | 'l' | 'm' | 'n' | 'o' |
          'p' | 'q' | 'r' | 's' | 't' | 'u' | 'v' | 'w' | 'x' | 'y' | 'z' |
          // other ident chars
          '_' =>
        putCharAndNext()
        getIdentRestCheckInterpolation()
      case '$' =>
        if (isUnquoteNextNoDollar()) getUnquote()
        else {
          putCharAndNext()
          getIdentRestCheckInterpolation()
        }
      case '<' => // is XMLSTART?
        def fetchLT() = {
          val last = if (endCharOffset >= 2) buf(endCharOffset - 2) else ' '
          nextChar()
          last match {
            case ' ' | '\t' | '\n' | '{' | '(' | '>' if isNameStart(ch) || ch == '!' || ch == '?' =>
              if (dialect.allowXmlLiterals) getXml()
              else curr.setInvalidToken("xml literals are not supported")
            case _ =>
              putChar('<')
              getOperatorRest()
          }
        }
        fetchLT()
      case '~' | '!' | '@' | '#' | '%' | '^' | '*' | '+' | '-' | /*'<' | */
          '>' | '?' | ':' | '=' | '&' | '|' | '\\' =>
        putCharAndNext()
        getOperatorRest()
      case '/' =>
        nextChar()
        ch match {
          case '/' =>
            token = COMMENT
            openComments = -1
            nextCommentChar()
            skipLineComment()
          case '*' =>
            token = COMMENT
            openComments = 1
            nextCommentChar()
            skipNestedComments()
          case _ =>
            putChar('/')
            getOperatorRest()
        }
      case '0' =>
        def fetchZero() = {
          nextChar()
          if (ch == 'x' || ch == 'X') {
            nextChar()
            getNumber(16)
          } else if (dialect.allowBinaryLiterals && (ch == 'b' || ch == 'B')) {
            nextChar()
            getNumber(2)
          } else
            // since we didn't store '0', might need to do it later if there are no more digits
            getNumber(hadLeadingZero = true)
        }
        fetchZero()
      case '1' | '2' | '3' | '4' | '5' | '6' | '7' | '8' | '9' => getNumber()
      case '`' => getBackquotedIdent()
      case '"' =>
        def fetchDoubleQuote(): Unit =
          if (token == INTERPOLATIONID) {
            val allowUnicodeEscape = strVal == "s" || strVal == "f"
            withAllowUnicodeEscape(nextRawChar())(allow = allowUnicodeEscape)
            offset = begCharOffset
            if (ch == '"' && !wasEscapedMultiChar) {
              nextChar()
              if (ch == '"' && !wasEscapedMultiChar) {
                nextRawChar()
                pushMultilineInterpStringLit('"', 3)
              } else {
                token = STRINGLIT
                endOffset = offset
                strVal = ""
              }
            } else {
              withAllowUnicodeEscape(getStringPart('"', 1))(allow = allowUnicodeEscape)
              pushSepRegions(STRINGLIT) // indicate single line string part
            }
          } else {
            noQuasiDoubleQuoteDQ()
            withAllowUnicodeEscape(nextChar())(allow = true)
            if (ch == '"' && !wasEscapedMultiChar) {
              nextChar()
              if (ch == '"' && !wasEscapedMultiChar) {
                nextRawChar()
                getMultilineStringLit('"', 3)
              } else {
                token = STRINGLIT
                strVal = ""
              }
            } else withAllowUnicodeEscape(getStringLit())(allow = true)
          }
        fetchDoubleQuote()
      case '\'' =>
        def unclosed(): Unit = setInvalidToken(curr)("unclosed character literal")
        def unsupported(): Unit = setInvalidToken(curr)(
          if (dialect.allowSpliceAndQuote) "Macro quote must be followed by brace or bracket"
          else "Symbol literals are no longer allowed",
        )
        def symLitOr(getRest: => Unit)(orElse: => Unit): Unit =
          if (dialect.allowSymbolLiterals) {
            putCharAndNext()
            getRest
            token = SYMBOLLIT
          } else orElse
        def fetchSingleQuote() = {
          withAllowUnicodeEscape(nextRawChar())(allow = true)
          if (!dialect.allowSpliceAndQuote && isUnquoteDollar()) {
            setInvalidToken(next)("can't unquote into character literals")
            nextRawChar()
          }
          if (ch == LF && !wasMultiChar)
            setInvalidToken(curr)("can't use unescaped LF in character literals")
          else if (isEscapeChar || wasEscapedMultiChar || peekRawChar.ch == '\'') {
            getLitChar()
            if (ch == '\'' && !wasEscapedMultiChar) {
              nextChar()
              setTokStrVal(CHARLIT)
            } else unclosed()
          } else if (isIdentifierStart(ch)) symLitOr(getIdentRest())(
            if (dialect.allowSpliceAndQuote) setTokStrVal(MACROQUOTE) else unsupported(),
          )
          else if (isOperatorPart(ch)) symLitOr(getOperatorRest())(unsupported())
          else if (dialect.allowSpliceAndQuote) setTokStrVal(MACROQUOTE)
          else unclosed()
        }
        if (atDedentedStringQuotes) {
          noQuasiDoubleQuoteNL()
          var count = 0
          while (ch == '\'' && !wasEscapedMultiChar) {
            count += 1
            nextRawChar()
          }
          if (token == INTERPOLATIONID) pushMultilineInterpStringLit('\'', count)
          else {
            // only the last advance can land on a line end
            reader.checkRawChar()
            getMultilineStringLit('\'', count)
            strVal = DedentedString.trim(strVal)
          }
        } else fetchSingleQuote()
      case '.' =>
        nextChar()
        if (isDigit()) setFractionOnDot()
        else if (unquoteDialect != null && ch == '.') {
          base = 1
          while ({
            nextChar()
            ch == '.'
          }) base += 1
          token = ELLIPSIS
        } else token = DOT
      case ';' =>
        nextChar()
        token = SEMI
      case ',' =>
        nextChar()
        token = COMMA
      case '(' =>
        nextChar()
        token = LPAREN
      case '{' =>
        nextChar()
        token = LBRACE
      case ')' =>
        nextChar()
        token = RPAREN
      case '}' =>
        nextChar()
        token = RBRACE
      case '[' =>
        nextChar()
        token = LBRACKET
      case ']' =>
        nextChar()
        token = RBRACKET
      case SU =>
        if (endCharOffset >= buf.length) {
          // NOTE: sometimes EOF's offset is `input.chars.length - 1`, and that might mess things up
          offset = chars.length
          token = EOF
        } else {
          reportIllegalCharacter()
          nextChar()
        }
      case '\u21D2' =>
        nextChar()
        token = ARROW
      case '\u2190' =>
        nextChar()
        token = LARROW
      case _ =>
        def fetchOther() =
          if (Character.isUnicodeIdentifierStart(ch)) {
            putCharAndNext()
            getIdentRest()
          } else if (isSpecial(ch)) {
            putCharAndNext()
            getOperatorRest()
          } else {
            reportIllegalCharacter()
            nextChar()
          }
        fetchOther()
    }
  }

// Identifiers ---------------------------------------------------------------

  @tailrec
  private def getBackquotedIdent(): Unit = {
    val ok = withAllowUnicodeEscape {
      nextChar()
      getLitChars('`')
    }(allow = true)
    if (ok) {
      nextChar()
      finishNamed(isBackquoted = true)
      if (strVal.isEmpty) curr.setInvalidToken("empty quoted identifier")
    } else if (ch == '$') {
      setInvalidToken(next)("can't unquote into quoted identifiers")
      getBackquotedIdent()
    } else curr.setInvalidToken("unclosed quoted identifier")
  }

  @tailrec
  private final def getIdentRest(): Unit =
    if (ch == '_') {
      putCharAndNext()
      if (isIdentifierPart(ch)) getIdentRest() else getOperatorRest()
    } else if (if (ch == '$') !isUnquoteNextNoDollar() else isUnicodeIdentifierPart(ch)) {
      putCharAndNext()
      getIdentRest()
    } else finishNamed()

  @tailrec
  private def getOperatorRest(): Unit = (ch: @switch) match {
    case '~' | '!' | '@' | '#' | '%' | '^' | '*' | '+' | '-' | '<' | '>' | '?' | ':' | '=' | '&' |
        '|' | '\\' =>
      putCharAndNext()
      getOperatorRest()
    case '/' =>
      val nch = peekRawChar
      nch.ch match {
        case '/' | '*' => finishNamed()
        case _ =>
          putChar(ch)
          setNextRawCharAndCheck(nch)
          getOperatorRest()
      }
    case _ =>
      if (isSpecial(ch)) {
        putCharAndNext()
        getOperatorRest()
      } else finishNamed()
  }

  // True means that we need to switch into unquote reading mode.
  private def isUnquoteNextNoDollar(): Boolean = unquoteDialect != null && {
    // Skip the first dollar and move on to whatever we've been doing:
    // starting or continuing tokenization of an identifier,
    // or continuing reading a string literal, or whatever.
    val nch = peekRawChar
    val skip = nch.ch == '$'
    if (skip) setNextRawChar(nch)
    !skip
  }

  @inline
  private def isUnquoteDollar(): Boolean = ch == '$' && isUnquoteNextNoDollar()

  // ch is a single quote; do two more follow, opening a dedented string?
  private def atDedentedStringQuotes: Boolean = dialect.allowDedentedStringLiterals &&
    endCharOffset + 1 < buf.length && buf(endCharOffset) == '\'' && buf(endCharOffset + 1) == '\''

// Literals -----------------------------------------------------------------

  @tailrec
  private def getStringLit(): Unit =
    if (getLitChars('"')) {
      nextChar()
      finishStringLit()
    } else if (ch == '$') {
      setInvalidToken(next)("can't unquote into string literals")
      nextChar()
      getStringLit()
    } else {
      finishStringLit()
      setInvalidToken(next, offset)("unclosed string literal")
    }

  @tailrec
  private def getMultilineStringLit(quote: Char, cnt: Int): Unit =
    if (ch == quote) { if (moreMultilineStringLit(quote, cnt)) getMultilineStringLit(quote, cnt) }
    else if (ch == SU) {
      setInvalidToken(next)("unclosed multi-line string literal")
      finishStringLit()
    } else if (isUnquoteDollar()) {
      setInvalidToken(next)("can't unquote into multi-line string literals")
      nextRawChar()
      getMultilineStringLit(quote, cnt)
    } else {
      putCharAndNextRaw()
      getMultilineStringLit(quote, cnt)
    }

  private def finishStringLit() = setTokStrVal(STRINGLIT)

  private def getStringPart(quote: Char, count: Int): Unit = {
    val multiLine = count >= 3
    def unclosedLiteralError(): Boolean = {
      finishStringLit()
      val what = if (multiLine) "multi" else "single"
      setInvalidToken(next)(s"unclosed $what-line string interpolation")
      false
    }

    def keepGoing(): Boolean = {
      putCharAndNextRaw()
      true
    }

    def readSingleChar: Boolean = (ch: @switch) match {
      case '"' | '\'' => // a guard on the case would keep @switch from applying
        if (ch != quote) keepGoing()
        else if (multiLine) moreMultilineStringLit(quote, count, endBeforeQuotes = true)
        else {
          endOffset = begCharOffset
          nextChar()
          finishStringLit()
          false
        }
      case '\\' =>
        putCharAndNextRaw()
        if (!multiLine) if (ch == '"' || ch == '\\') putCharAndNextRaw()
        true
      case '$' =>
        val dollarOffset = begCharOffset
        val isUnquote = isUnquoteNextNoDollar()
        if (isUnquote) setInvalidToken(next)("can't unquote into string interpolations")
        nextRawChar()
        val done = isUnquote ||
          ((ch: @switch) match {
            case '$' => false
            case '"' => quote != '"' || !dialect.allowInterpolationDolarQuoteEscape
            case '\'' => quote != '\''
            case _ => true
          })
        if (done) {
          setTokStrVal(STRINGPART)
          endOffset = dollarOffset
          false
        } else keepGoing()
      case SU => unclosedLiteralError()
      case CR | LF => if (multiLine) keepGoing() else unclosedLiteralError()
      case _ => keepGoing()
    }

    while (if (wasMultiChar) keepGoing() else readSingleChar) {}
  }

  private def getStringSplice(): Unit = {
    def identifier() = {
      while ({
        putCharAndNextRaw()
        isUnicodeIdentifierPart(ch)
      }) {}
      curr.setIdentifier(getAndResetCBuf(), dialect)(x =>
        if (x.token != IDENTIFIER && x.token != THIS) {
          val message = "invalid unquote: `$'ident, `$'BlockExpr, `$'this or `$'_ expected"
          setInvalidToken(next, offset)(message)
        },
      )
    }

    (ch: @switch) match {
      case '{' =>
        nextRawChar()
        token = LBRACE
      case '_' if dialect.allowSpliceUnderscores =>
        nextRawChar()
        if (Character.isUnicodeIdentifierStart(ch)) {
          putChar('_')
          identifier()
        } else token = USCORE
      case _ if Character.isUnicodeIdentifierStart(ch) => identifier()
      case _ =>
        var supportedCombos = List("`$$'", "`$'ident", "`$'this", "`$'BlockExpr")
        if (dialect.allowSpliceUnderscores) supportedCombos = "`$'_" :: supportedCombos
        setInvalidToken(curr)(supportedCombos.mkString("Not one of: ", ", ", ""))
    }
  }

  // Called per token; the map is empty for all non-XML code. The `nonEmpty` guard
  // (a size check) is ~1.7% faster on tokenize than letting LongMap.remove do a
  // hash + probe + Option per token. LongMap (primitive keys) additionally avoids
  // boxing the Int offset on the XML path.
  private def fetchXmlPart(): Boolean = upcomingXmlLiteralParts.nonEmpty && {
    // Clean up map, should be empty at EOF.
    upcomingXmlLiteralParts.remove(offset) match {
      case Some((end, isLastPart)) =>
        finishComposite(XMLLIT, end)
        if (isLastPart) {
          next.endOffset = end
          next.token = XMLLITEND
        }
        true
      case _ => false
    }
  }

  // offsets of the last `count` quotes of a possible closing run; reused
  private var quoteRunOffsets = new Array[Int](3)

  private def moreMultilineStringLit(
      quote: Char,
      cnt: Int,
      endBeforeQuotes: Boolean = false,
  ): Boolean = {
    if (quoteRunOffsets.length < cnt) quoteRunOffsets = new Array[Int](cnt)

    var seen = 0
    while ({
      quoteRunOffsets(seen) = begCharOffset
      seen += 1
      seen < cnt
    }) {
      nextRawChar()
      if (ch != quote) {
        while (seen > 0) {
          putChar(quote)
          seen -= 1
        }
        return true
      }
    }

    nextChar()
    var oldest = 0 // beyond `count` quotes, the run's leading quotes are content
    while (ch == quote) {
      quoteRunOffsets(oldest) = begCharOffset
      oldest += 1
      if (oldest == cnt) oldest = 0
      putCharAndNext()
    }

    if (endBeforeQuotes) endOffset = quoteRunOffsets(oldest)
    finishStringLit()
    false
  }

  private def isEscapeChar: Boolean = ch == '\\' && !wasMultiChar

  /**
   * copy current character into cbuf, interpreting any escape sequences, and advance to next
   * character.
   */
  protected def getLitChar(): Unit =
    if (isEscapeChar) {
      nextChar()
      if ('0' <= ch && ch <= '7') {
        val leadch = ch
        var oct: Int = digit2int(ch, 8)
        nextChar()
        if ('0' <= ch && ch <= '7') {
          oct = oct * 8 + digit2int(ch, 8)
          nextChar()
          if (leadch <= '3' && '0' <= ch && ch <= '7') {
            oct = oct * 8 + digit2int(ch, 8)
            nextChar()
          }
        }
        putChar(oct)
      } else putCharAndNext(ch match {
        case 'b' => '\b'
        case 't' => '\t'
        case 'n' => '\n'
        case 'f' => '\f'
        case 'r' => '\r'
        case '\"' => '\"'
        case '\'' => '\''
        case '\\' => '\\'
        case _ =>
          putChar('\\')
          ch
      })
    } else if (isUnquoteDollar()) {} // bail and let the caller handle this
    else putCharAndNext()

  @tailrec
  private def getLitChars(delimiter: Char): Boolean = ch == delimiter && !wasEscapedMultiChar ||
    (ch != SU && ch != CR && ch != LF || wasMultiChar) && {
      val offset = endCharOffset
      getLitChar()
      offset != endCharOffset && getLitChars(delimiter)
    }

  @tailrec
  private def readDigits(base: Int, prevSeparatorOffset: Int = -1): Unit =
    if (digit2int(ch, base) >= 0) {
      putCharAndNext()
      readDigits(base)
    } else looksLikeNumberSeparator() match {
      case Some(true) =>
        val offset = begCharOffset
        nextChar()
        readDigits(base, offset)
      case Some(false) => setInvalidToken(next)("numeric separators are not allowed")
      case _ if prevSeparatorOffset < 0 =>
      case _ => setInvalidToken(next, prevSeparatorOffset)("trailing number separator")
    }

  /**
   * read fractional part and exponent of floating point number if one is present.
   */
  private def setFractionOnDot(): Unit = {
    putChar('.')
    readDigits(10)
    token = DECIMALLIT
    setFractionExponentAndTypeSuffix()
  }

  private def setFractionExponentAndTypeSuffix(): Boolean = {
    // token is either DOUBLELIT if we have seen a dot, or INTLIT if only digits
    decimalExponent = ""
    if (ch == 'e' || ch == 'E') {
      setStrVal()
      nextChar()
      if (ch == '+' || ch == '-') putCharAndNext()
      token = DECIMALLIT
      if (isDigit()) {
        readDigits(10)
        decimalExponent = getAndResetCBuf()
      } else {
        resetCBuf()
        setInvalidToken(next) {
          val isLeadingSeparator = isNumberSeparator() && {
            nextChar()
            isDigit()
          }
          if (isLeadingSeparator) "leading number separator"
          else s"Invalid literal floating-point number, exponent not followed by integer"
        }
      }
    }
    ch match {
      case 'd' | 'D' =>
        token = DOUBLELIT
        nextChar()
      case 'f' | 'F' =>
        token = FLOATLIT
        nextChar()
      case _ =>
    }
    token != INTLIT && {
      checkNoLetter()
      if (cbuf.length() != 0) setStrVal()
      true
    }
  }

  private def checkNoLetter(): Unit = if (isIdentifierPart(ch) && ch >= ' ' && !isNumberSeparator())
    setInvalidToken(next)("Invalid literal number, followed by identifier character")

  /**
   * Read a number into strVal and set base
   */
  private def getNumber(base: Int = 10, hadLeadingZero: Boolean = false): Unit = {
    curr.base = base
    token = INTLIT
    readDigits(base)
    val noMoreDigits = cbuf.length() == 0
    if (hadLeadingZero && noMoreDigits) putChar('0')

    def setNumberInt() = {
      if (hadLeadingZero && !noMoreDigits) { // octal deprecated in 2.10, removed in 2.11
        val message = "Non-zero integral values may not have a leading zero."
        setInvalidToken(next, offset)(message)
      }
      setStrVal()
    }

    def setNumberInteger() = {
      if (ch == 'l' || ch == 'L') {
        nextChar()
        token = LONGLIT
      } else checkNoLetter()
      setNumberInt()
    }

    if (base != 10) setNumberInteger()
    else if (!setFractionExponentAndTypeSuffix())
      if (ch == '.') {
        val nch = peekRawChar
        if (CharArrayReader.isDigit(nch.ch)) {
          setNextRawChar(nch)
          setFractionOnDot()
        } else setNumberInt()
      } else setNumberInteger()
  }

  private def getXml(): Boolean = {
    // 1. Collect positions of scala expressions inside this xml literal.
    val start = offset
    val xmlParser = new XmlParser(dialect)
    val parsed = fastparse.parse(input.text, xmlParser.XmlExpr(using _), startIndex = start)
    val result: Int = parsed match {
      case x: fastparse.Parsed.Success[?] => x.index
      case x: fastparse.Parsed.Failure =>
        val err = "malformed xml literal, expected:" + EOL + x.extra.trace().terminalsMsg
        setInvalidToken(curr, x.index)(err)
        return false
    }

    // 2. Populate upcomingXmlLiteralParts with xml literal part positions.
    val lastFrom = xmlParser.splicePositions.foldLeft(start) { (lastFrom, pos) =>
      // pos contains the start and end positions of a scala expression.
      // We want the range of the xml literal part which starts at lastFrom
      // and ends at pos.from.
      val to = pos.from - 1
      upcomingXmlLiteralParts(lastFrom) = (to, false)
      pos.to + 1
    }
    // The final xml literal part is not followed by any embedded scala expr.
    upcomingXmlLiteralParts(lastFrom) = (result, true)

    // 3. Return only the first xml part.
    fetchXmlPart()
  }

// Unquotes -----------------------------------------------------------------

  private def getUnquote(): Unit = {
    val start = endCharOffset
    val exploratoryInput = Input.Slice(input, start, chars.length)
    val exploratoryScanner = new LegacyScanner(exploratoryInput, unquoteDialect)
    exploratoryScanner.initialize()
    val ltd = exploratoryScanner.nextToken()
    val ltdEnd = ltd.token match {
      case LBRACE =>
        @tailrec
        def loop(balance: Int): LegacyTokenData = {
          val ltd = exploratoryScanner.nextToken()
          ltd.token match {
            case LBRACE => loop(balance + 1)
            case RBRACE => if (balance > 0) loop(balance - 1) else ltd
            case _ => loop(balance)
          }
        }
        loop(0)
      case IDENTIFIER | THIS | USCORE =>
        // do nothing, this is the end of the unquote
        ltd
      case t =>
        if (t == INVALID) setInvalidToken(curr, start + ltd.offset)(ltd.strVal)
        else {
          val message = "invalid unquote: `$'ident, `$'BlockExpr, `$'this or `$'_ expected"
          setInvalidToken(curr, start)(message)
        }
        return reader.nextCharFrom(start + ltd.endOffset)
    }
    val nexttoken =
      if (token == COMMENT_START || token == COMMENT_PART) COMMENT_UNQUOTE else UNQUOTE
    val end = start + ltdEnd.endOffset
    // end the name at its first `$`, where the splice ends
    finishComposite(nexttoken, if (ltdEnd.token == IDENTIFIER) dollarOrEnd(start, end) else end)
  }

  private def dollarOrEnd(beg: Int, end: Int): Int = {
    var idx = beg
    while (idx < end && chars(idx) != '$') idx += 1
    idx
  }

// Errors -----------------------------------------------------------------

  private def setInvalidToken(tok: LegacyTokenData, offset: Int)(message: String): Unit =
    if (tok.token != INVALID) {
      tok.setInvalidToken(message)
      tok.offset = offset
      tok.endOffset = offset
    }

  @inline
  private def setInvalidToken(tok: LegacyTokenData)(message: => String): Unit =
    setInvalidToken(tok, begCharOffset)(message)

  override def toString = token.toString

}
