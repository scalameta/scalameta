package example

import scala.annotation.StaticAnnotation
import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/**
 * Keeps the annotated object and adds `ordering`, a method whose body calls a method with an
 * implicit argument, as a codec macro does.
 */
class AddImplicit extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro AddImplicit.impl
}

object AddImplicit {

  def impl(c: blackbox.Context)(annottees: c.Tree*): c.Tree = {
    import c.universe.*
    val q"$mods object $name extends { ..$early } with ..$parents { $self => ..$stats }" =
      annottees.head
    val stats1 = stats :+
      q"def ordering = _root_.scala.Predef.implicitly[_root_.scala.Ordering[_root_.scala.Int]]"
    q"$mods object $name extends { ..$early } with ..$parents { $self => ..$stats1 }"
  }

}
