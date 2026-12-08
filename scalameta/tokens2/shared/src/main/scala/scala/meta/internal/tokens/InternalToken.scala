package scala.meta
package internal
package tokens

import scala.meta.common.Convert
import scala.meta.inputs.Input
import scala.meta.prettyprinters.{Reprint, Structure, Syntax}
import scala.meta.tokens.*

import scala.annotation.nowarn
import scala.language.implicitConversions

trait InternalToken {
  self: Token =>

  def name: String
}

object InternalToken {

  implicit def companionClassifiable[T <: Token]: CompanionClassifiable[T] = CompanionClassifiable()

  implicit def XtensionClassifiable[T <: Token](
      self: T,
  ): ClassifierImplicits.XtensionClassifiable[T] = new ClassifierImplicits.XtensionClassifiable(self)

  implicit def XtensionOptionClassifiable[T <: Token](
      self: Option[T],
  ): ClassifierImplicits.XtensionOptionClassifiable[T] =
    new ClassifierImplicits.XtensionOptionClassifiable(self)

  implicit def companionStyle[T]: CompanionStyle[T] = CompanionStyle()

  implicit def XtensionShow[T](self: T): PrettyprinterImplicits.XtensionShow[T] =
    new PrettyprinterImplicits.XtensionShow(self)

  implicit def XtensionSyntax[T](
      self: T,
  )(implicit style: Syntax[T]): PrettyprinterImplicits.XtensionSyntax[T] =
    new PrettyprinterImplicits.XtensionSyntax(style(self).toString)

  @nowarn("cat=unused-params") // the implicit applies only to a type that has a `Reprint`
  implicit def XtensionReprint[T](self: T)(implicit
      style: Reprint[T],
  ): PrettyprinterImplicits.XtensionReprint[T] = new PrettyprinterImplicits.XtensionReprint(self)

  implicit def XtensionStructure[T](
      self: T,
  )(implicit style: Structure[T]): PrettyprinterImplicits.XtensionStructure[T] =
    new PrettyprinterImplicits.XtensionStructure(style(self).toString)

  implicit class TokenExtensions(private val self: Token) extends AnyVal {
    @inline
    def isBackquoted: Boolean = new TokenImplicits.StringExtensions(self.text).isBackquoted

    @inline
    def isSymbolicInfixOperator: Boolean = self.isInstanceOf[Token.Ident] &&
      isIdentSymbolicInfixOperator

    @inline
    def isIdentSymbolicInfixOperator: Boolean =
      new TokenImplicits.StringExtensions(self.text).isIdentSymbolicInfixOperator

  }

  implicit val listTokenToInput: Convert[List[Token], Input] =
    Convert(tokens => Tokens.tokensToInput(Tokens(tokens.toArray)))

  // TODO: drop with `CompanionTokenize`
  implicit def companionTokenize[T]: CompanionTokenize[T] = CompanionTokenize()

  @nowarn("cat=unused-params") // the implicit applies only to a value that converts to an input
  implicit def XtensionTokenizeInputLike[T](
      self: T,
  )(implicit convert: Convert[T, Input]): TokenizerImplicits.XtensionTokenizeInputLike[T] =
    new TokenizerImplicits.XtensionTokenizeInputLike(self)

}
