package scala.meta

package object tokens extends tokens.Api with tokens.DeprecatedApi {

  // TODO: drop with its class in a release that breaks binary compatibility
  @deprecated("Call the extension method directly", ">4.17.4")
  def TokenExtensions(value: Token): TokenExtensions = new TokenExtensions(value)

  class TokenExtensions(private val self: Token) extends AnyVal {
    private def ops = new internal.tokens.InternalToken.TokenExtensions(self)
    @inline
    def isBackquoted: Boolean = ops.isBackquoted
    @inline
    def isSymbolicInfixOperator: Boolean = ops.isSymbolicInfixOperator
    @inline
    def isIdentSymbolicInfixOperator: Boolean = ops.isIdentSymbolicInfixOperator
  }

  // TODO: drop with its class in a release that breaks binary compatibility
  @deprecated("import scala.meta.TokenImplicits._", ">4.17.4")
  def StringExtensions(value: String): StringExtensions = new StringExtensions(value)

  class StringExtensions(private val self: String) extends AnyVal {
    private def ops = new TokenImplicits.StringExtensions(self)

    private[meta] def isBackquotedNonEmpty: Boolean = ops.isBackquotedNonEmpty

    def isBackquoted: Boolean = ops.isBackquoted

    def isPatVar: Boolean = ops.isPatVar

    private[meta] def isAlphanumIdentifierNonEmpty: Boolean = ops.isAlphanumIdentifierNonEmpty

    def isIdentSymbolicNonBackquotedInfixOperator: Boolean =
      ops.isIdentSymbolicNonBackquotedInfixOperator

    def isIdentSymbolicInfixOperator: Boolean = ops.isIdentSymbolicInfixOperator
  }

}
