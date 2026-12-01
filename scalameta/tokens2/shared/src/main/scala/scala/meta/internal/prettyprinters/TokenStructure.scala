package scala.meta
package internal
package prettyprinters

import scala.meta.internal.tokens.Chars
import scala.meta.prettyprinters.*
import scala.meta.prettyprinters.Show.{literal as lit, sequence as s}
import scala.meta.tokens.Token
import scala.meta.tokens.Token.*

object TokenStructure {

  def apply[T <: Token]: Structure[T] = Structure[Token] { x =>
    val text = x match {
      case t: Ident => t.value
      case t: Constant.Char => Chars.escape(t.value)
      case t: Constant.String => Chars.escape(t.value)
      case t: Constant.Symbol => Chars.escape(t.value.name)
      case t: NumericConstant[?] => t.value.toString
      case t: Interpolation.Id => Chars.escape(t.value)
      case t: Interpolation.Start => t.text
      case t: Interpolation.Part => Chars.escape(t.value)
      case t: Interpolation.End => t.text
      case t: Xml.Part => Chars.escape(t.value)
      case t: CommentValue => Chars.escape(t.value)
      case t: Ellipsis => t.rank.toString
      case _: Unquote | _: CommentUnquote => x.text
      case t: MultiHS => t.len.toString
      case t: MultiNL => t.tokens.length.toString
      case t: Invalid => t.error
      case _ => null
    }
    val label = {
      val name = x.getClass.getName
      val idx = name.lastIndexOf(".Token$")
      if (idx < 0) x.name else name.substring(idx + 7).replace("$", ".")
    }
    val syntax = if (text eq null) s() else s("(", lit(text), ")")
    s(label, syntax, " [", x.start.toString, "..", x.end.toString, ")")
  }

}
