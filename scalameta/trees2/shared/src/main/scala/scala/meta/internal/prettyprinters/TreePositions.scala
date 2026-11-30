package scala.meta
package internal
package prettyprinters

import scala.meta.inputs._
import scala.meta.prettyprinters._

import scala.Console._
import scala.annotation.{implicitNotFound, nowarn}

trait PositionStyle

object PositionStyle {
  object BlackAndWhite extends PositionStyle
  object Colorful extends PositionStyle
  implicit val default: PositionStyle = BlackAndWhite
}

trait SliceStyle

object SliceStyle {
  object Hide extends SliceStyle
  object Show extends SliceStyle
  implicit val default: SliceStyle = Hide
}

@implicitNotFound(msg = "don't know how to show[Positions] for ${T}")
trait Positions[T] extends Show[T]

object Positions {
  import Show.{repeat => r, sequence => s}

  def apply[T](f: T => Show.Result): Positions[T] = new Positions[T] {
    def apply(input: T) = f(input)
  }

  @nowarn("cat=unused-params") // public signature
  implicit def positionsTree[T <: Tree: Syntax](implicit
      positionStyle: PositionStyle,
      sliceStyle: SliceStyle,
  ): Positions[T] = Positions { x =>
    def loopTree(x: Tree): Show.Result = {
      implicit class XtensionString(s: String) {
        def colored(color: String) =
          if (positionStyle == PositionStyle.Colorful) color + s + RESET else s
        def sliced(slice: => String) =
          if (sliceStyle == SliceStyle.Show) s + "<" + slice + ">" else s
      }
      def loopField(x: Any, color: String): Show.Result = x match {
        case el: String => s(DoubleQuotes(el).colored(color))
        case el: Tree => loopTree(el)
        case _: Nil.type => s("Nil".colored(color))
        case List(List()) => s("List(List())".colored(color))
        case el: ::[_] => s(
            "List(".colored(color),
            r(el.map(el => loopField(el, color)), ", ".colored(color)),
            ")".colored(color),
          )
        case _: None.type => s("None".colored(color))
        case el: Some[_] => s("Some(".colored(color), loopField(el.get, color), ")".colored(color))
        case el => Show.literal(el.toString.colored(color))
      }
      def pos(x: Tree): String =
        if (x.pos != Position.None) s"{${x.pos.start}..${x.pos.end}}".sliced(x.toString) else ""
      def color(x: Tree): String = if (x.pos != Position.None) GREEN else RED
      val prefix = (x.productPrefix + pos(x) + "(").colored(color(x))
      val fields =
        r(x.productIterator.toList.map(el => loopField(el, color(x))), ", ".colored(color(x)))
      val suffix = ")".colored(color(x))
      s(prefix, fields, suffix)
    }
    loopTree(x)
  }

}
