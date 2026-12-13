package scala.meta.internal.tokenizers

import scala.meta.Dialect
import scala.meta.tokens.Token

import scala.annotation.tailrec
import scala.collection.mutable

/**
 * Provides the dialect after each token of a token stream.
 */
private[tokenizers] final class DialectFeatureReader {

  import DialectFeatureReader.*

  private val directives = new DirectiveReader
  private var state = Preamble
  private var callerDialect: Dialect = null // the dialect before the first directive that counts
  private var braces = false
  private val names = new mutable.ArrayBuffer[String] // of the importer, but not a renamed selector
  private var refLength = 0 // the number of names before the last dot

  /** Returns the dialect of the tokens after `token`. */
  def next(token: Token, dialect: Dialect): Dialect =
    if (state == Idle) {
      if (token.isInstanceOf[Token.KwImport]) state = Name
      dialect
    } else if (state == Preamble)
      if (!directives.readPreamble(token)) {
        state = Idle
        next(token, dialect)
      } else if (token.isInstanceOf[Token.Comment]) {
        // a later `-source` replaces the version of `using scala`, so widen the caller's dialect
        if (callerDialect eq null) callerDialect = dialect
        directives.featureNames.foldLeft(callerDialect)(DialectFeatures.enable)
      } else dialect
    else token match {
      case _: Token.Comment => dialect
      case _ if state == Rename =>
        state = AfterName
        dialect
      case t: Token.Ident if state == Name =>
        names += t.value
        state = AfterName
        dialect
      case _: Token.Underscore | _: Token.KwGiven if state == Name =>
        state = AfterName
        dialect
      case _: Token.LeftBrace if state == Name =>
        braces = true
        dialect
      case _: Token.Dot if !braces =>
        refLength = names.length
        state = Name
        dialect
      case t: Token.Ident if t.value == "as" => rename(dialect)
      case _: Token.RightArrow => rename(dialect)
      case _: Token.Comma =>
        state = Name
        if (braces) dialect else widen(dialect)
      case _: Token.RightBrace if braces =>
        braces = false
        state = AfterName
        widen(dialect)
      case _ if braces => dialect
      case _ =>
        state = if (token.isInstanceOf[Token.KwImport]) Name else Idle
        widen(dialect)
    }

  private def rename(dialect: Dialect): Dialect = {
    if (names.length > refLength) names.remove(names.length - 1)
    state = Rename
    dialect
  }

  private def widen(dialect: Dialect): Dialect = {
    val last = if (refLength > 1) names(refLength - 1) else null
    val category = if (DialectFeatures.isSubCategory(last)) last else null
    val pathLength = if (category eq null) refLength else refLength - 1
    val offset = DialectFeatures.Path.length - pathLength
    val res =
      if (pathLength == 0 || offset < 0 || !isPathSuffix(0, offset)) dialect
      else enableFrom(refLength, category, dialect)
    names.clear()
    refLength = 0
    res
  }

  // whether the names from `i` on, up to the selectors, match `DialectFeatures.Path` from `offset`
  @tailrec
  private def isPathSuffix(i: Int, offset: Int): Boolean =
    offset + i == DialectFeatures.Path.length ||
      names(i) == DialectFeatures.Path(offset + i) && isPathSuffix(i + 1, offset)

  @tailrec
  private def enableFrom(i: Int, category: String, dialect: Dialect): Dialect =
    if (i == names.length) dialect
    else enableFrom(
      i + 1,
      category,
      DialectFeatures.enable(dialect, DialectFeatures.featureName(category, names(i))),
    )

}

private object DialectFeatureReader {

  final val Idle = 0
  final val Name = 1 // a name may follow
  final val AfterName = 2
  final val Rename = 3 // the next token is the new name of a selector
  final val Preamble = 4 // before the first code token

}
