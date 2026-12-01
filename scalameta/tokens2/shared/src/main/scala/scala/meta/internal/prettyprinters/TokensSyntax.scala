package scala.meta
package internal
package prettyprinters

import scala.meta.prettyprinters.*
import scala.meta.tokens.*

object TokensSyntax {
  def apply[T <: Tokens]: Syntax[T] = Syntax(xs => Show.repeat(xs.map(TokenSyntax.show), ""))
}
