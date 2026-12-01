package scala.meta
package parsers

import scala.meta.common.*
import scala.meta.inputs.*

import scala.annotation.nowarn
import scala.language.implicitConversions

private[meta] trait Api {

  // TODO: drop with its class in a release that breaks binary compatibility
  @deprecated("import scala.meta.ParserImplicits._", ">4.17.4")
  def XtensionParseInputLike[T](inputLike: T): XtensionParseInputLike[T] =
    new XtensionParseInputLike(inputLike)

  class XtensionParseInputLike[T](self: T) {

    private def ops = new ParserImplicits.XtensionParseInputLike(self)

    def parseWith[U](
        dialect: Dialect,
    )(implicit convert: Convert[T, Input], parser: Parse[U]): Parsed[U] = ops.parseWith(dialect)

    def parse[U](implicit
        convert: Convert[T, Input],
        parse: Parse[U],
        dialect: Dialect,
    ): Parsed[U] = parseWith(dialect)

  }

  // TODO: drop the dialect tuples in a release that breaks binary compatibility
  implicit class XtensionParsersDialectInput(dialect: Dialect) {

    @deprecated("Use input.parseWith(dialect) or input.tokenizeWith(dialect)", ">4.17.4")
    def apply[T](inputLike: T)(implicit convert: Convert[T, Input]): (Dialect, Input) =
      (dialect, convert(inputLike))

  }

  implicit class XtensionParseDialectInput(dialectInput: (Dialect, Input)) {

    @deprecated("Use input.parseWith(dialect)", ">4.17.4")
    def parse[U](implicit parse: Parse[U]): Parsed[U] = {
      val (dialect, input) = dialectInput
      parse.apply(input, dialect)
    }

  }

  implicit class XtensionParseInputDialect(inputDialect: (Input, Dialect)) {

    @deprecated("Use input.parseWith(dialect)", ">4.17.4")
    def parse[U](implicit parse: Parse[U]): Parsed[U] = {
      val (input, dialect) = inputDialect
      (dialect, input).parse[U]
    }

  }

}

// TODO: drop with the classes of its implicits in a release that breaks binary compatibility
private[meta] trait DeprecatedApi {
  this: Api =>

  @deprecated("import scala.meta.ParserImplicits._", ">4.17.4") @nowarn("msg=never used|unused")
  implicit def XtensionParseInputLikeDeprecated[T](self: T)(implicit
      convert: Convert[T, Input],
      notImported: internal.NotGiven[ParserImplicitsImport],
  ): XtensionParseInputLike[T] = new XtensionParseInputLike(self)

}

// TODO: drop with the deprecated implicits
/**
 * The deprecated implicits do not apply where `scala.meta.ParserImplicits._` is imported.
 */
final class ParserImplicitsImport private ()

object ParserImplicitsImport {
  private[meta] val instance = new ParserImplicitsImport
}
