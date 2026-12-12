package scala.meta
package internal
package tokenizers

import scala.meta.inputs.*
import scala.meta.tokenizers.*
import scala.meta.tokens.*

import java.util as ju

import scala.annotation.tailrec

import org.portablescala.reflect.annotation.EnableReflectiveInstantiation

class ScalametaTokenizer(input: Input, initialDialect: Dialect)(implicit
    options: TokenizerOptions,
) {

  import LegacyToken.*

  private val scanner = new LegacyScanner(input, initialDialect)
  private val chars = scanner.chars
  // the dialect of the next token; it can widen along the input
  private def dialect: Dialect = scanner.dialect
  // off for a quasiquote: a widened dialect loses its unquotes
  private val featureReader = if (initialDialect.allowUnquotes) null else new DialectFeatureReader

  def tokenize(): Tokens = {
    scanner.initialize(bof = true)

    // Presize to avoid repeated ArrayList growth/copy: observed ~2.9 chars/token,
    // so chars.length / 2 safely exceeds the token count without gross over-alloc.
    implicit val tokens = new ju.ArrayList[Token](chars.length / 2)
    val whitespaceTokenizer: WhitespaceTokenizer = WhitespaceTokenizer(tokens)

    @inline
    def pushToken(token: Token): Unit = {
      tokens.add(token)
      if (featureReader ne null) scanner.dialect = featureReader.next(token, dialect)
    }
    pushToken(new Token.BOF(input, dialect))

    def nextToken(): LegacyTokenData = {
      val nt = scanner.nextToken()
      if (nt.token == INVALID) {
        pushToken(getToken(nt))
        scanner.nextToken()
      } else nt
    }

    def getNextToken(): Token = getToken(nextToken())

    def isAtLineStart: Boolean = lastEmittedToken.isInstanceOf[Token.AtEOLorF]

    @tailrec
    def emitTokenWhitespace(token: Token.Whitespace): Token = {
      val next = nextToken() // might output INVALID token for current whitespace
      token match {
        case t: Token.HSpace => whitespaceTokenizer.pushHS(t)
        case t: Token.EOL => whitespaceTokenizer.pushVS(t)
        case _ =>
      }
      getToken(next) match {
        case nt: Token.Whitespace => emitTokenWhitespace(nt)
        case nt =>
          whitespaceTokenizer.flush()
          nt
      }
    }
    def emitTokenInterpolation(token: Token.Interpolation.Id) = {
      def pushPart(curr: LegacyTokenData) =
        pushToken(Token.Interpolation.Part(input, dialect, curr.offset, curr.endOffset, curr.strVal))
      @tailrec
      def emitContents(beg: LegacyTokenData): LegacyTokenData =
        if (beg.token == STRINGPART) {
          val dollarOffset = beg.endOffset
          pushPart(beg)
          pushToken(Token.Interpolation.SpliceStart(input, dialect, dollarOffset, dollarOffset + 1))
          val splice = nextToken()
          val end =
            if (splice.token == STRINGPART) splice
            else {
              pushToken(getToken(splice))
              if (splice.token == LBRACE) loop(braceBalance = 1)
              nextToken()
            }
          pushToken(Token.Interpolation.SpliceEnd(input, dialect, end.offset, end.offset))
          emitContents(end)
        } else beg

      // NOTE: before emitStart, curr is the first token that follows INTERPOLATIONID
      // i.e. STRINGLIT (if the interpolation is empty) or STRINGPART (if it's not)
      // NOTE: before emitEnd, curr is the first token that follows the concluding STRINGLIT of the interpolation
      // for example, EOF in the case of `q""` or `q"$foobar"`
      pushToken(token)
      val beg = nextToken()

      pushToken(Token.Interpolation.Start(input, dialect, token.end, beg.offset))
      val end = emitContents(beg)

      val endEndPos = end.endOffset
      pushPart(end)

      val next = nextToken()
      pushToken(Token.Interpolation.End(input, dialect, endEndPos, next.offset))

      getToken(next)
    }
    def emitTokenXml(token: Token.Xml.Part) = {
      @tailrec
      def emitContents(beg: LegacyTokenData): Unit = beg.token match {
        case XMLLIT =>
          pushToken(getXmlPart(beg))
          emitContents(nextToken())

        case LBRACE =>
          // We are at the start of an embedded scala expression
          pushToken(Token.Xml.SpliceStart(input, dialect, beg.offset, beg.offset))
          pushToken(getToken(beg))
          loop(braceBalance = 1)
          val end = nextToken()
          pushToken(Token.Xml.SpliceEnd(input, dialect, end.offset, end.offset))
          emitContents(end)

        case XMLLITEND =>
          // We have reached the final xml part
          val xmlEndIndex = beg.endOffset
          pushToken(Token.Xml.End(input, dialect, xmlEndIndex, xmlEndIndex))
      }

      pushToken(Token.Xml.Start(input, dialect, token.start, token.start))
      pushToken(token)
      emitContents(nextToken())
    }
    def emitTokenComment(token: Token.CommentStart): Token = {
      val res = List.newBuilder[Token.CommentLike]
      def push(end: Int, valueEnd: Int): Unit = pushToken {
        val value = getPart(token.start + 2, valueEnd) // skip `/*` or `//`
        Token.CommentWithUnquotes(input, dialect, token.start, end, value, res.result())
      }
      @tailrec
      def iter(curr: Token.CommentLike): Token = {
        res += curr
        curr match {
          case tok: Token.CommentEnd =>
            push(tok.end, tok.start + tok.value.length)
            getNextToken()
          case _ => getNextToken() match {
              case next: Token.CommentLike => iter(next)
              case next =>
                push(curr.end, curr.end)
                next
            }
        }
      }
      iter(token)
    }
    @tailrec
    def emitToken(token: Token): Unit = token match {
      case _: Token.At if input.isInstanceOf[Input.Ammonite] && isAtLineStart =>
        getNextToken() match {
          case t: Token.Whitespace =>
            pushToken(Token.EOF(input, dialect, token.start))
            pushToken(token)
            pushToken(Token.BOF(input, dialect, token.end))
            emitToken(emitTokenWhitespace(t))
          case t =>
            pushToken(token)
            emitToken(t)
        }
      case t: Token.Whitespace => emitToken(emitTokenWhitespace(t))
      case t: Token.Interpolation.Id => emitToken(emitTokenInterpolation(t))
      case t: Token.Xml.Part => emitTokenXml(t)
      case t: Token.CommentStart => emitToken(emitTokenComment(t))
      case _ => pushToken(token)
    }

    def loop(braceBalance: Int = 0): LegacyTokenData = {
      val curr = scanner.nextTokenOrEof()
      if (curr.ok) {
        emitToken(getToken(curr))
        lastEmittedToken match {
          case _: Token.RightBrace if braceBalance == 1 => curr // done
          case _: Token.RightBrace if braceBalance > 1 => loop(braceBalance - 1)
          case _: Token.LeftBrace if braceBalance > 0 => loop(braceBalance + 1)
          case _ => loop(braceBalance)
        }
      } else curr
    }

    try loop()
    catch {
      // ignore when token not correctly closed at the end
      case _: UnexpectedInputEndException => ()
    }
    val underlying = new Array[Token](tokens.size())
    tokens.toArray(underlying)
    Tokens(underlying, 0, underlying.length)
  }

  private def getPart(start: Int, end: Int): String = new String(chars, start, end - start)

  private def getXmlPart(curr: LegacyTokenData): Token = {
    val beg = curr.offset
    val end = curr.endOffset
    val part = getPart(beg, end)
    Token.Xml.Part(input, dialect, beg, end, part)
  }

  private def getToken(curr: LegacyTokenData)(implicit tokens: ju.ArrayList[Token]): Token = {
    (curr.token: @scala.annotation.switch) match {
      case IDENTIFIER => Token.Ident(input, dialect, curr.offset, curr.endOffset, curr.strVal)
      case INTLIT => curr.intVal(lastEmittedToken).fold(
          getInvalid(curr, _),
          _.fold(
            Token.Constant.IntXL(input, dialect, curr.offset, curr.endOffset, _),
            Token.Constant.Int(input, dialect, curr.offset, curr.endOffset, _),
          ),
        )
      case LONGLIT => curr.longVal(lastEmittedToken).fold(
          getInvalid(curr, _),
          Token.Constant.Long(input, dialect, curr.offset, curr.endOffset, _),
        )
      case FLOATLIT => curr.floatVal.fold(
          getInvalid(curr, _),
          Token.Constant.Float(input, dialect, curr.offset, curr.endOffset, _),
        )
      case DOUBLELIT => curr.doubleVal.fold(
          getInvalid(curr, _),
          Token.Constant.Double(input, dialect, curr.offset, curr.endOffset, _),
        )
      case DECIMALLIT => curr.doubleOrDecimalVal.fold(
          Token.Constant.FloatXL(input, dialect, curr.offset, curr.endOffset, _),
          Token.Constant.Double(input, dialect, curr.offset, curr.endOffset, _),
        )
      case CHARLIT => Token.Constant.Char(input, dialect, curr.offset, curr.endOffset, curr.charVal)
      case SYMBOLLIT => Token.Constant
          .Symbol(input, dialect, curr.offset, curr.endOffset, scala.Symbol(curr.strVal))
      case STRINGLIT => Token.Constant
          .String(input, dialect, curr.offset, curr.endOffset, curr.strVal)
      case TRUE => Token.KwTrue(input, dialect, curr.offset)
      case FALSE => Token.KwFalse(input, dialect, curr.offset)
      case NULL => Token.KwNull(input, dialect, curr.offset)

      case INTERPOLATIONID => Token.Interpolation
          .Id(input, dialect, curr.offset, curr.endOffset, curr.strVal)
      case XMLLIT => getXmlPart(curr)

      case NEW => Token.KwNew(input, dialect, curr.offset)
      case THIS => Token.KwThis(input, dialect, curr.offset)
      case SUPER => Token.KwSuper(input, dialect, curr.offset)

      case IMPLICIT => Token.KwImplicit(input, dialect, curr.offset)
      case OVERRIDE => Token.KwOverride(input, dialect, curr.offset)
      case PROTECTED => Token.KwProtected(input, dialect, curr.offset)
      case PRIVATE => Token.KwPrivate(input, dialect, curr.offset)
      case ABSTRACT => Token.KwAbstract(input, dialect, curr.offset)
      case FINAL => Token.KwFinal(input, dialect, curr.offset)
      case SEALED => Token.KwSealed(input, dialect, curr.offset)
      case LAZY => Token.KwLazy(input, dialect, curr.offset)
      case MACRO => Token.KwMacro(input, dialect, curr.offset)

      case PACKAGE => Token.KwPackage(input, dialect, curr.offset)
      case IMPORT => Token.KwImport(input, dialect, curr.offset)
      case EXPORT => Token.KwExport(input, dialect, curr.offset)
      case CLASS => Token.KwClass(input, dialect, curr.offset)
      case OBJECT => Token.KwObject(input, dialect, curr.offset)
      case TRAIT => Token.KwTrait(input, dialect, curr.offset)
      case EXTENDS => Token.KwExtends(input, dialect, curr.offset)
      case WITH => Token.KwWith(input, dialect, curr.offset)
      case TYPE => Token.KwType(input, dialect, curr.offset)
      case FORSOME => Token.KwForsome(input, dialect, curr.offset)
      case DEF => Token.KwDef(input, dialect, curr.offset)
      case VAL => Token.KwVal(input, dialect, curr.offset)
      case VAR => Token.KwVar(input, dialect, curr.offset)
      case ENUM => Token.KwEnum(input, dialect, curr.offset)
      case GIVEN => Token.KwGiven(input, dialect, curr.offset)

      case IF => Token.KwIf(input, dialect, curr.offset)
      case ELSE => Token.KwElse(input, dialect, curr.offset)
      case WHILE => Token.KwWhile(input, dialect, curr.offset)
      case DO => Token.KwDo(input, dialect, curr.offset)
      case FOR => Token.KwFor(input, dialect, curr.offset)
      case YIELD => Token.KwYield(input, dialect, curr.offset)
      case THEN => Token.KwThen(input, dialect, curr.offset)
      case THROW => Token.KwThrow(input, dialect, curr.offset)
      case TRY => Token.KwTry(input, dialect, curr.offset)
      case CATCH => Token.KwCatch(input, dialect, curr.offset)
      case FINALLY => Token.KwFinally(input, dialect, curr.offset)
      case CASE => Token.KwCase(input, dialect, curr.offset)
      case RETURN => Token.KwReturn(input, dialect, curr.offset)
      case MATCH => Token.KwMatch(input, dialect, curr.offset)

      case LPAREN => Token.LeftParen(input, dialect, curr.offset)
      case RPAREN => Token.RightParen(input, dialect, curr.offset)
      case LBRACKET => Token.LeftBracket(input, dialect, curr.offset)
      case RBRACKET => Token.RightBracket(input, dialect, curr.offset)
      case LBRACE => Token.LeftBrace(input, dialect, curr.offset)
      case RBRACE => Token.RightBrace(input, dialect, curr.offset)

      case COMMA => Token.Comma(input, dialect, curr.offset)
      case SEMI => Token.Semicolon(input, dialect, curr.offset)
      case DOT => Token.Dot(input, dialect, curr.offset)
      case COLON => Token.Colon(input, dialect, curr.offset)
      case EQUALS => Token.Equals(input, dialect, curr.offset)
      case AT => Token.At(input, dialect, curr.offset)
      case HASH => Token.Hash(input, dialect, curr.offset)
      case USCORE => Token.Underscore(input, dialect, curr.offset)
      case ARROW => Token.RightArrow(input, dialect, curr.offset, curr.endOffset)
      case LARROW => Token.LeftArrow(input, dialect, curr.offset, curr.endOffset)
      case SUBTYPE => Token.Subtype(input, dialect, curr.offset)
      case SUPERTYPE => Token.Supertype(input, dialect, curr.offset)
      case VIEWBOUND => Token.Viewbound(input, dialect, curr.offset)
      case TYPELAMBDAARROW => Token.TypeLambdaArrow(input, dialect, curr.offset)
      case CTXARROW => Token.ContextArrow(input, dialect, curr.offset)

      case MACROQUOTE => Token.MacroQuote(input, dialect, curr.offset)

      case WHITESPACE_SPC => Token.Space(input, dialect, curr.offset)
      case WHITESPACE_TAB => Token.Tab(input, dialect, curr.offset)
      case WHITESPACE_CR => Token.CR(input, dialect, curr.offset)
      case WHITESPACE_LF => Token.LF(input, dialect, curr.offset)
      case WHITESPACE_CRLF => Token.CRLF(input, dialect, curr.offset)
      case WHITESPACE_FF => Token.FF(input, dialect, curr.offset)

      case COMMENT =>
        val stripEnd = if (scanner.openComments == 0) 2 else 0
        val beg = curr.offset
        val end = curr.endOffset
        Token.Comment(input, dialect, beg, end, getPart(beg + 2, end - stripEnd))

      case COMMENT_START =>
        val beg = curr.offset
        val end = curr.endOffset
        Token.CommentStart(input, dialect, beg, end, getPart(beg + 2, end))

      case COMMENT_PART =>
        val beg = curr.offset
        val end = curr.endOffset
        Token.CommentPart(input, dialect, beg, end, getPart(beg, end))

      case COMMENT_END =>
        val stripEnd = if (scanner.openComments == 0) 2 else 0
        val beg = curr.offset
        val end = curr.endOffset
        Token.CommentEnd(input, dialect, beg, end, getPart(beg, end - stripEnd))

      case COMMENT_UNQUOTE => Token.CommentUnquote(input, dialect, curr.offset, curr.endOffset)

      case ELLIPSIS => Token.Ellipsis(input, dialect, curr.offset, curr.endOffset, curr.base)
      case UNQUOTE => Token.Unquote(input, dialect, curr.offset, curr.endOffset)

      case EOF => new Token.EOF(input, dialect)
      case SHEBANG => new Token.Shebang(input, dialect, curr.offset, curr.endOffset, curr.strVal)
      case INVALID => getInvalid(curr, curr.strVal)
      case _ => getInvalid(curr, s"Unexpected token id ${curr.token}, contents:\n" + curr.strVal)
    }
  }

  private def getInvalid(curr: LegacyTokenData, error: String): Token.Invalid =
    new Token.Invalid(input, dialect, curr.offset, curr.endOffset, error)

  // tokens is non-empty, contains BOF
  private def lastEmittedToken(implicit toks: ju.ArrayList[Token]): Token = toks.get(toks.size() - 1)

}

object ScalametaTokenizer {

  @EnableReflectiveInstantiation
  object AsTokenize extends Tokenize {

    def apply(input: Input, dialect: Dialect): Tokenized = {
      def tokenize = {
        implicit val options: TokenizerOptions = input.tokenizerOptions
        new ScalametaTokenizer(input.withoutTokenizerOptions, dialect).tokenize()
      }
      try Tokenized.Success(input.tokenCache.getOrElseUpdate(dialect, tokenize))
      catch {
        case details @ TokenizeException(pos, message) => Tokenized.Error(pos, message, details)
      }
    }

  }

  def register(): Unit = Tokenize.global.value = AsTokenize

}
