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

  implicit class XtensionTokenizersDialectApply(dialect: Dialect) {
    def apply[T](inputLike: T)(implicit convert: Convert[T, Input]): (Dialect, Input) =
      (dialect, convert(inputLike))
  }

  implicit class XtensionTokenizeDialectInput(dialectInput: (Dialect, Input)) {

    def tokenize(implicit tokenize: Tokenize): Tokenized = {
      val (dialect, input) = dialectInput
      input.tokenizerOptions.getTokenize.apply(input, dialect)
    }

  }

  implicit class XtensionTokenizeInputDialect(inputDialect: (Input, Dialect)) {

    def tokenize(implicit tokenize: Tokenize): Tokenized = {
      val (input, dialect) = inputDialect
      (dialect, input).tokenize
    }

  }

}
