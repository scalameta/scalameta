package scala.meta

import scala.meta.internal.tokens.Chars

import scala.annotation.tailrec
import scala.language.implicitConversions

/** The extensions of `String`, for the text of a token. */
object TokenImplicits {

  // TODO: drop with `TokenImplicitsImport`
  implicit val tokenImplicitsImport: tokens.TokenImplicitsImport =
    tokens.TokenImplicitsImport.instance

  class StringExtensions(private val self: String) extends AnyVal {

    private[meta] def isBackquotedNonEmpty: Boolean = self.head == '`' && self.last == '`'

    def isBackquoted: Boolean = self.nonEmpty && isBackquotedNonEmpty

    def isPatVar: Boolean = self.nonEmpty && self.head.isLower && !isBackquotedNonEmpty

    private[meta] def isAlphanumIdentifierNonEmpty: Boolean = Chars
      .isIdentifierStart(self.codePointAt(0))

    def isIdentSymbolicNonBackquotedInfixOperator: Boolean = {
      @tailrec
      def iter(idx: Int, nonEmpty: Boolean): Boolean = {
        val ch = self(idx)
        if (ch == '_') nonEmpty || idx > 0 && iter(idx - 1, false)
        else Chars.isOperatorPart(ch) && (idx == 0 || iter(idx - 1, true))
      }

      val len = self.length
      len == 0 || iter(len - 1, false)
    }

    def isIdentSymbolicInfixOperator: Boolean = isBackquoted ||
      isIdentSymbolicNonBackquotedInfixOperator
  }

  implicit def StringExtensionsImplicit(self: String): StringExtensions = new StringExtensions(self)

}
