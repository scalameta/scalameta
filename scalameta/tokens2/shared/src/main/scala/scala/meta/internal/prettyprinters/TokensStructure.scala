package scala.meta
package internal
package prettyprinters

import scala.meta.prettyprinters.*
import scala.meta.tokens.*

object TokensStructure {
  import Show.{repeat as r, sequence as s}

  def apply[T <: Tokens]: Structure[T] = Structure { xs =>
    // val prefix = xs.productPrefix
    val prefix = "Tokens"
    val contents = r(xs.toList.map(_.structure), ", ")
    s(prefix, "(", contents, ")")
  }

}
