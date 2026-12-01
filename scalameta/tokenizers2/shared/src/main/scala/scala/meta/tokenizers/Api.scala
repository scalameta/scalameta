package scala.meta
package tokenizers

import scala.meta.common._
import scala.meta.inputs._

private[meta] trait Api {

  implicit class XtensionTokenizeInputLike[T](self: T) {

    def tokenizeWith(
        dialect: Dialect,
    )(implicit convert: Convert[T, Input], tokenizer: Tokenize): Tokenized = {
      val input = convert(self)
      input.tokenizerOptions.getTokenize.apply(input, dialect)
    }

    def tokenize(implicit
        convert: Convert[T, Input],
        tokenize: Tokenize,
        dialect: Dialect,
    ): Tokenized = tokenizeWith(dialect)

  }

  // TODO: drop the dialect tuples in a release that breaks binary compatibility
  implicit class XtensionTokenizersDialectApply(dialect: Dialect) {

    @deprecated("Use input.parseWith(dialect) or input.tokenizeWith(dialect)", ">4.17.4")
    def apply[T](inputLike: T)(implicit convert: Convert[T, Input]): (Dialect, Input) =
      (dialect, convert(inputLike))

  }

  implicit class XtensionTokenizeDialectInput(dialectInput: (Dialect, Input)) {

    @deprecated("Use input.tokenizeWith(dialect)", ">4.17.4")
    def tokenize(implicit tokenize: Tokenize): Tokenized = {
      val (dialect, input) = dialectInput
      input.tokenizerOptions.getTokenize.apply(input, dialect)
    }

  }

  implicit class XtensionTokenizeInputDialect(inputDialect: (Input, Dialect)) {

    @deprecated("Use input.tokenizeWith(dialect)", ">4.17.4")
    def tokenize(implicit tokenize: Tokenize): Tokenized = {
      val (input, dialect) = inputDialect
      (dialect, input).tokenize
    }

  }

}
