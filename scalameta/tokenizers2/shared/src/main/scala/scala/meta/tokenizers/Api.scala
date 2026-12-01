package scala.meta
package tokenizers

import scala.meta.common._
import scala.meta.inputs._
import scala.meta.internal.{CompanionTokenize, NotGiven}

import scala.annotation.nowarn
import scala.language.implicitConversions

private[meta] trait Api {

  // TODO: drop with its class in a release that breaks binary compatibility
  @deprecated("import scala.meta.TokenizerImplicits._", ">4.17.4")
  def XtensionTokenizeInputLike[T](inputLike: T): XtensionTokenizeInputLike[T] =
    new XtensionTokenizeInputLike(inputLike)

  class XtensionTokenizeInputLike[T](self: T) {

    private def ops = new TokenizerImplicits.XtensionTokenizeInputLike(self)

    def tokenizeWith(
        dialect: Dialect,
    )(implicit convert: Convert[T, Input], tokenizer: Tokenize): Tokenized = ops
      .tokenizeWith(dialect)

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

// TODO: drop with the classes of its implicits in a release that breaks binary compatibility
private[meta] trait DeprecatedApi {

  @deprecated("import scala.meta.TokenizerImplicits._", ">4.17.4") @nowarn("cat=unused-params")
  implicit def XtensionTokenizeInputLikeDeprecated[T](self: T)(implicit
      convert: Convert[T, Input],
      noCompanion: NotGiven[CompanionTokenize[T]],
      notImported: NotGiven[TokenizerImplicitsImport],
  ): tokenizers.XtensionTokenizeInputLike[T] = new tokenizers.XtensionTokenizeInputLike(self)

}

// TODO: drop with the deprecated implicits
/**
 * The deprecated implicits do not apply where `scala.meta.TokenizerImplicits._` is imported.
 */
final class TokenizerImplicitsImport private ()

object TokenizerImplicitsImport {
  private[meta] val instance = new TokenizerImplicitsImport
}
