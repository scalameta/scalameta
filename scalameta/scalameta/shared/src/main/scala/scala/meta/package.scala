package scala

import scala.annotation.nowarn
import scala.language.implicitConversions
import scala.reflect.ClassTag

// TODO: drop the parent `quasiquotes.Api` on Scala 2 in a release that breaks binary compatibility
package object meta
    extends classifiers.Api
    with parsers.Api
    with prettyprinters.Api
    with tokenizers.Api
    with tokens.Api
    with trees.Api
    with transversers.Api
    with quasiquotes.Api
    with VersionSpecificApis {

  /*
   * aliases
   */

  // inputs

  type Input = inputs.Input
  val Input = inputs.Input

  type Position = inputs.Position
  val Position = inputs.Position

  // io

  type AbsolutePath = io.AbsolutePath
  val AbsolutePath = io.AbsolutePath

  type RelativePath = io.RelativePath
  val RelativePath = io.RelativePath

  type Classpath = io.Classpath
  val Classpath = io.Classpath

  // parsers

  type Parsed[+T] = parsers.Parsed[T]
  val Parsed = parsers.Parsed

  type ParseException = parsers.ParseException
  val ParseException = parsers.ParseException

  // prettyprinters

  type Structure[T] = prettyprinters.Structure[T]
  type Syntax[T] = prettyprinters.Syntax[T]

  // quasiquotes

  type Lift[O, I] = quasiquotes.Lift[O, I]
  val Lift = quasiquotes.Lift

  type Unlift[I, O] = quasiquotes.Unlift[I, O]
  val Unlift = quasiquotes.Unlift

  // tokenizers

  type Tokenized = tokenizers.Tokenized
  val Tokenized = tokenizers.Tokenized

  type TokenizeException = tokenizers.TokenizeException
  val TokenizeException = tokenizers.TokenizeException

  // tokens

  type Token = tokens.Token
  val Token = tokens.Token

  type Tokens = tokens.Tokens
  val Tokens = tokens.Tokens

  // transversers

  type Transformer = transversers.Transformer
  type Traverser = transversers.Traverser

  /*
   * extensions
   */

  // TODO: drop the dialect tuples in a release that breaks binary compatibility
  implicit class XtensionDialectApply(private val dialect: Dialect) extends AnyVal {

    @deprecated("Use input.parseWith(dialect) or input.tokenizeWith(dialect)", ">4.17.4")
    def apply[T](value: T)(implicit
        convert: common.Convert[T, inputs.Input],
    ): (Dialect, inputs.Input) = (dialect, convert(value))

    @deprecated("Use Token methods with an implicit dialect directly", ">4.17.4")
    def apply(value: tokens.Token): (Dialect, tokens.Token) = (dialect, value)
    @deprecated("Use tokens.parseWith(dialect), .tokenizeWith(dialect) or .syntax", ">4.17.4")
    def apply(value: tokens.Tokens): (Dialect, tokens.Tokens) = (dialect, value)
    @deprecated("Use Tree methods with an implicit dialect directly", ">4.17.4")
    def apply(value: Tree): (Dialect, Tree) = (dialect, value)
  }

  implicit class XtensionDialectTokenSyntax(private val dialectToken: (Dialect, tokens.Token))
      extends AnyVal {

    @deprecated("Use token.syntax with an implicit dialect", ">4.17.4")
    def syntax: String = {
      implicit val (dialect, token) = dialectToken
      token.syntax
    }

  }

  implicit class XtensionDialectTokensSyntax(private val dialectTokens: (Dialect, tokens.Tokens))
      extends AnyVal {

    @deprecated("Use tokens.syntax with an implicit dialect", ">4.17.4")
    def syntax: String = {
      implicit val (dialect, tokens) = dialectTokens
      tokens.syntax
    }

    @deprecated("Use tokens.tokenizeWith(dialect)", ">4.17.4")
    def tokenize(implicit tokenize: tokenizers.Tokenize): tokenizers.Tokenized = {
      val (dialect, tokens) = dialectTokens
      val input = Tokens.tokensToInput(tokens)
      tokenize.apply(input, dialect)
    }

    @deprecated("Use tokens.parseWith(dialect)", ">4.17.4")
    def parse[U](implicit parse: parsers.Parse[U]): parsers.Parsed[U] = {
      val (dialect, tokens) = dialectTokens
      val input = Tokens.tokensToInput(tokens)
      parse.apply(input, dialect)
    }

  }

  implicit class XtensionDialectTreeSyntax(private val dialectTree: (Dialect, Tree))
      extends AnyVal {

    @deprecated("Use tree.syntax with an implicit dialect", ">4.17.4")
    def syntax: String = {
      implicit val (dialect, tree) = dialectTree
      tree.syntax
    }

  }

  // TODO: drop with its class in a release that breaks binary compatibility
  @deprecated("import scala.meta.ParserImplicits._", ">4.17.4")
  def XtensionTree(tree: Tree): XtensionTree = new XtensionTree(tree)

  class XtensionTree(private val self: Tree) extends AnyVal {
    private def ops = new ParserImplicits.XtensionTree(self)

    def maybeParseAs[A <: Tree: ClassTag](implicit
        dialect: Dialect,
        parse: parsers.Parse[A],
    ): Parsed[A] = ops.maybeParseAs[A]

    def maybeParseAsWith[A <: Tree: ClassTag](dialect: Dialect)(implicit
        parser: parsers.Parse[A],
    ): Parsed[A] = ops.maybeParseAsWith[A](dialect)

    def reparseAs[A <: Tree](implicit dialect: Dialect, parse: parsers.Parse[A]): Parsed[A] = ops
      .reparseAs[A]

    def reparseAsWith[A <: Tree](dialect: Dialect)(implicit parser: parsers.Parse[A]): Parsed[A] =
      ops.reparseAsWith[A](dialect)
  }

  // TODO: drop with its class in a release that breaks binary compatibility
  @deprecated("import scala.meta.ParserImplicits._", ">4.17.4") @nowarn("msg=never used|unused")
  implicit def XtensionTreeDeprecated(self: Tree)(implicit
      notImported: internal.NotGiven[parsers.ParserImplicitsImport],
  ): XtensionTree = new XtensionTree(self)

  // TODO: drop with its class in a release that breaks binary compatibility
  @deprecated("import scala.meta.ParserImplicits._", ">4.17.4")
  def XtensionTreeT[A <: Tree](tree: A): XtensionTreeT[A] = new XtensionTreeT(tree)

  class XtensionTreeT[A <: Tree](private val self: A) extends AnyVal {
    private def ops = new ParserImplicits.XtensionTree(self)

    def maybeParse(implicit dialect: Dialect, parse: parsers.Parse[A]): Parsed[A] = ops.maybeParse

    def maybeParseWith(dialect: Dialect)(implicit parser: parsers.Parse[A]): Parsed[A] = ops
      .maybeParseWith(dialect)
  }

  // TODO: drop with its class in a release that breaks binary compatibility
  @deprecated("import scala.meta.ParserImplicits._", ">4.17.4") @nowarn("msg=never used|unused")
  implicit def XtensionTreeTDeprecated[A <: Tree](self: A)(implicit
      notImported: internal.NotGiven[parsers.ParserImplicitsImport],
  ): XtensionTreeT[A] = new XtensionTreeT(self)

}
