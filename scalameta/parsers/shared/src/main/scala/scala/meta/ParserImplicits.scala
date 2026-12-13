package scala.meta

import scala.meta.common.Convert
import scala.meta.inputs.Input
import scala.meta.parsers.{Parse, Parsed}

import scala.annotation.nowarn
import scala.language.implicitConversions
import scala.reflect.ClassTag

object ParserImplicits {

  // TODO: drop with `ParserImplicitsImport`
  implicit val parserImplicitsImport: parsers.ParserImplicitsImport =
    parsers.ParserImplicitsImport.instance

  class XtensionParseInputLike[T](private val self: T) extends AnyVal {

    def parse[U](implicit
        convert: Convert[T, Input],
        parse: Parse[U],
        dialect: Dialect,
    ): Parsed[U] = parseWith(dialect)

    def parseWith[U](
        dialect: Dialect,
    )(implicit convert: Convert[T, Input], parser: Parse[U]): Parsed[U] =
      parser(convert(self), dialect)

  }

  @nowarn("msg=never used|unused") // the implicit applies only to a value that converts to an input
  implicit def XtensionParseInputLikeImplicit[T](self: T)(implicit
      convert: Convert[T, Input],
  ): XtensionParseInputLike[T] = new XtensionParseInputLike(self)

  class XtensionTree[A <: Tree](private val self: A) extends AnyVal {

    def maybeParseAs[B <: Tree: ClassTag](implicit dialect: Dialect, parse: Parse[B]): Parsed[B] =
      maybeParseAsWith[B](dialect)

    def maybeParseAsWith[B <: Tree: ClassTag](
        dialect: Dialect,
    )(implicit parser: Parse[B]): Parsed[B] = self match {
      case t: B => new XtensionTree[B](t).maybeParseWith(dialect)
      case _ => reparseAsWith[B](dialect)
    }

    def reparseAs[B <: Tree](implicit dialect: Dialect, parse: Parse[B]): Parsed[B] =
      reparseAsWith[B](dialect)

    def reparseAsWith[B <: Tree](dialect: Dialect)(implicit parser: Parse[B]): Parsed[B] =
      parser(self.textAsInput, dialect)

    def maybeParse(implicit dialect: Dialect, parse: Parse[A]): Parsed[A] = maybeParseWith(dialect)

    def maybeParseWith(dialect: Dialect)(implicit parser: Parse[A]): Parsed[A] = self.origin match {
      case o: trees.Origin.ParsedPartial if o.dialect.isEquivalentTo(dialect) => Parsed.Success(self)
      case _ => reparseAsWith[A](dialect)
    }

    /**
     * Returns the dialect that the parser read the tree with; for a copy of a parsed tree, the
     * dialect of the tree it copies; for any other tree, the dialect of its origin.
     */
    def finalDialectOrNull: Dialect = trees.Origin.finalDialectOrNull(self.origin)

  }

  implicit def XtensionTreeImplicit[A <: Tree](self: A): XtensionTree[A] = new XtensionTree(self)

}
