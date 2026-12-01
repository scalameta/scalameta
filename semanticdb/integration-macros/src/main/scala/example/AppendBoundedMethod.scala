package example

import scala.annotation.StaticAnnotation
import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** Keeps the annotated method and adds a method with a context bound after it. */
class AppendBoundedMethod extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro AppendBoundedMethod.impl
}

object AppendBoundedMethod {

  def impl(c: blackbox.Context)(annottees: c.Tree*): c.Tree = {
    import c.universe.*
    val Seq(d: DefDef) = annottees
    q"$d; def bounded[A: Ordering](a: A): A = a"
  }

}
