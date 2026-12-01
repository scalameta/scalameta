package scala.meta
package tokenizers

import scala.meta.inputs.*

case class TokenizeException(pos: Position, shortMessage: String)
    extends InputException(pos, shortMessage)
