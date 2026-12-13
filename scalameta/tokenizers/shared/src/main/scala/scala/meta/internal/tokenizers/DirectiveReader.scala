package scala.meta.internal.tokenizers

import scala.meta.tokens.{Token, Tokens}

import scala.annotation.tailrec

/**
 * Provides the names that the scala-cli directives in the preamble of a file turn on, as they
 * follow `language.` in an import.
 */
private[meta] final class DirectiveReader {

  import DirectiveReader.*

  private var languageNames: List[String] = Nil // of the `-language` options
  private var source: String = null // the value of the first `-source` option
  private var scala: String = null // the source version of the first `using scala` that has one

  /** Reads `token` of the preamble. Returns false if `token` ends the preamble. */
  def readPreamble(token: Token): Boolean = token match {
    case t: Token.Comment =>
      // `/*>` does not open a directive
      if (t.value.startsWith(">") && t.input.chars(t.start + 1) == '/')
        readDirective(splitValues(t.value, 1))
      true
    case _: Token.Trivia | _: Token.BOF | _: Token.Shebang => true
    case _ => false
  }

  /** Returns the names that the directives turn on, up to the last token read. */
  def featureNames: List[String] = {
    // `-source` overrides `using scala`, as in the compiler
    val version = if (source ne null) source else scala
    if (version eq null) languageNames else version :: languageNames
  }

  private def readDirective(values: List[String]): Unit = values match {
    // with several versions, scala-cli cross-builds the file; the caller's dialect selects one
    case "using" :: "scala" :: version :: Nil =>
      if (scala eq null) scala = DialectFeatures.sourceVersion(version)
    case "using" :: key :: options if isOptionsKey(key) => readOptions(options)
    case _ =>
  }

  @tailrec
  private def readOptions(options: List[String]): Unit = options match {
    case ("-language" | "--language") :: value :: rest =>
      languageNames = value.split(',').filter(_.nonEmpty).toList ::: languageNames
      readOptions(rest)
    case ("-source" | "--source") :: value :: rest =>
      // only the first `-source` counts: scala-cli drops the later ones
      if (source eq null) source = value
      readOptions(rest)
    case option :: rest =>
      // read `<option>:<value>` as `<option> <value>`
      val colon = option.indexOf(':')
      if (colon < 0) readOptions(rest)
      else readOptions(option.substring(0, colon) :: option.substring(colon + 1) :: rest)
    case _ =>
  }

}

private[meta] object DirectiveReader {

  /** Returns the names that the directives in the preamble of `tokens` turn on. */
  def read(tokens: Tokens): List[String] = {
    val reader = new DirectiveReader
    @tailrec
    def iter(i: Int): Unit = if (i < tokens.length && reader.readPreamble(tokens(i))) iter(i + 1)
    iter(0)
    reader.featureNames
  }

  private def isOptionsKey(key: String): Boolean = key.stripPrefix("test.") match {
    case "options" | "option" | "scalacOptions" | "scalacOption" | "scalac-options" |
        "scalac-option" => true
    case _ => false
  }

  // the values in `text` from `from`, without their quotes
  private def splitValues(text: String, from: Int): List[String] = {
    val res = List.newBuilder[String]
    @tailrec
    def iter(beg: Int): Unit = if (beg < text.length) {
      val ch = text.charAt(beg)
      if (isSeparator(text, beg)) iter(beg + 1)
      else if (ch == '"' || ch == '`') {
        val close = text.indexOf(ch, beg + 1)
        val end = if (close < 0) text.length else close
        res += text.substring(beg + 1, end)
        iter(end + 1)
      } else {
        val end = bareValueEnd(text, beg)
        res += text.substring(beg, end)
        iter(end)
      }
    }
    iter(from)
    res.result()
  }

  // whitespace, or a comma before whitespace; scala-cli accepts the comma with a warning
  private def isSeparator(text: String, i: Int): Boolean = {
    val ch = text.charAt(i)
    Character.isWhitespace(ch) ||
    ch == ',' && (i + 1 == text.length || Character.isWhitespace(text.charAt(i + 1)))
  }

  @tailrec
  private def bareValueEnd(text: String, i: Int): Int =
    if (i == text.length || text.charAt(i) == '"' || isSeparator(text, i)) i
    else bareValueEnd(text, i + 1)

}
