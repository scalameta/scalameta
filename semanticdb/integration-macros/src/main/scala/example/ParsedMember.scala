package example

import scala.annotation.StaticAnnotation
import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** Keeps the annotated object and adds a method `g` parsed from a string, as `c.parse` does. */
class ParsedMember extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro ParsedMember.impl
}

object ParsedMember {

  def impl(c: blackbox.Context)(annottees: c.Tree*): c.Tree = {
    import c.universe.*
    val q"$mods object $name extends { ..$early } with ..$parents { $self => ..$stats }" =
      annottees.head
    val stats1 = stats :+ c.parse("def g = implicitly[Ordering[Int]]")
    q"$mods object $name extends { ..$early } with ..$parents { $self => ..$stats1 }"
  }

}
