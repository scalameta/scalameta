package example

import scala.annotation.StaticAnnotation
import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** Keeps the annotated object and adds a method `g` at the position of its first member. */
class PositionedMember extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro PositionedMember.impl
}

object PositionedMember {

  def impl(c: blackbox.Context)(annottees: c.Tree*): c.Tree = {
    import c.universe.*
    val q"$mods object $name extends { ..$early } with ..$parents { $self => ..$stats }" =
      annottees.head
    val stats1 = stats :+ atPos(stats.head.pos)(q"def g = implicitly[Ordering[Int]]")
    q"$mods object $name extends { ..$early } with ..$parents { $self => ..$stats1 }"
  }

}
