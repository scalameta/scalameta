package example

import scala.annotation.StaticAnnotation
import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** Returns the annotated class or method with new trees for its parameters. */
class RebuildParams extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro RebuildParams.impl
}

object RebuildParams {

  def impl(c: blackbox.Context)(annottees: c.Tree*): c.Tree = {
    import c.universe.*
    def rebuild(d: DefDef) = {
      val paramss = d.vparamss.map(_.map(p => q"${p.mods} val ${p.name}: ${p.tpt}"))
      treeCopy.DefDef(d, d.mods, d.name, d.tparams, paramss, d.tpt, d.rhs)
    }
    annottees.head match {
      case d: DefDef => rebuild(d)
      case t: ClassDef =>
        val body = t.impl.body.map {
          case d: DefDef if d.name == termNames.CONSTRUCTOR => rebuild(d)
          case stat => stat
        }
        val impl = treeCopy.Template(t.impl, t.impl.parents, t.impl.self, body)
        treeCopy.ClassDef(t, t.mods, t.name, t.tparams, impl)
    }
  }

}
