package scala.meta.internal.quasiquotes

import scala.meta.Dialect
import scala.meta.inputs.Input
import scala.meta.internal.tokenizers.ScalametaTokenizer
import scala.meta.tokenizers.*
import scala.meta.trees.Origin

/**
 * Tokenizes a term quasiquote's text as the macro's parser did, whatever `TokenizerOptions.global`
 * and `Tokenize.global` hold. The token indexes that the macro fixed refer to those tokens.
 */
object QuasiquoteTokenize extends Tokenize {

  /**
   * Returns the source of a term quasiquote's trees. The code that the macro generates calls it.
   */
  def parsedSource(text: String)(implicit dialect: Dialect): Origin.ParsedSource = Origin
    .ParsedSource(Input.String(text), this)

  def apply(input: Input, dialect: Dialect): Tokenized =
    try Tokenized.Success(new ScalametaTokenizer(input, dialect)(TokenizerOptions.default).tokenize())
    catch { case e: TokenizeException => Tokenized.Error(e.pos, e.shortMessage, e) }

}
