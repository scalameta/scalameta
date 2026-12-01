package scala.meta

import scala.meta.common.Convert
import scala.meta.inputs.Input
import scala.meta.tokenizers.{Tokenize, Tokenized}

import scala.annotation.nowarn
import scala.language.implicitConversions

object TokenizerImplicits {

  // TODO: drop with `TokenizerImplicitsImport`
  implicit val tokenizerImplicitsImport: tokenizers.TokenizerImplicitsImport =
    tokenizers.TokenizerImplicitsImport.instance

  class XtensionTokenizeInputLike[T](private val self: T) extends AnyVal {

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

  @nowarn("cat=unused-params") // the implicit applies only to a value that converts to an input
  implicit def XtensionTokenizeInputLikeImplicit[T](self: T)(implicit
      convert: Convert[T, Input],
  ): XtensionTokenizeInputLike[T] = new XtensionTokenizeInputLike(self)

}
