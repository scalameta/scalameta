package scala.meta
package parsers

import scala.meta.common._
import scala.meta.inputs._

private[meta] trait Api {

  implicit class XtensionParseInputLike[T](self: T) {

    def parseWith[U](
        dialect: Dialect,
    )(implicit convert: Convert[T, Input], parser: Parse[U]): Parsed[U] =
      parser(convert(self), dialect)

    def parse[U](implicit
        convert: Convert[T, Input],
        parse: Parse[U],
        dialect: Dialect,
    ): Parsed[U] = parseWith(dialect)

  }

  implicit class XtensionParsersDialectInput(dialect: Dialect) {
    def apply[T](inputLike: T)(implicit convert: Convert[T, Input]): (Dialect, Input) =
      (dialect, convert(inputLike))
  }

  implicit class XtensionParseDialectInput(dialectInput: (Dialect, Input)) {

    def parse[U](implicit parse: Parse[U]): Parsed[U] = {
      val (dialect, input) = dialectInput
      parse.apply(input, dialect)
    }

  }

  implicit class XtensionParseInputDialect(inputDialect: (Input, Dialect)) {

    def parse[U](implicit parse: Parse[U]): Parsed[U] = {
      val (input, dialect) = inputDialect
      (dialect, input).parse[U]
    }

  }

}
