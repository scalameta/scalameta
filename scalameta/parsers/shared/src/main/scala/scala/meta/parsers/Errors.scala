package scala.meta
package parsers

import scala.meta.inputs.*

case class ParseException(pos: Position, shortMessage: String)
    extends InputException(pos, shortMessage)
