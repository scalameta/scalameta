package example

import scala.annotation.StaticAnnotation
import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** Adds a method `f$fwd` at the position of each method `f` of the annotated class. */
class AppendGenericForwarders extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro AppendGenericForwarders.impl
}

object AppendGenericForwarders {

  def impl(c: blackbox.Context)(annottees: c.Tree*): c.Tree = {
    import c.universe.*
    val (t: ClassDef) +: companion = annottees
    val body = t.impl.body.flatMap {
      case d: DefDef if d.name != termNames.CONSTRUCTOR =>
        val name = TermName(s"${d.name}$$fwd")
        val targs = d.tparams.map(t => tq"${t.name}")
        val args = d.vparamss.map(_.map(p => q"${p.name}"))
        val rhs = q"${d.name}[..$targs](...$args)"
        val tparams = d.tparams.map(_.duplicate)
        val params = d.vparamss.map(_.map(_.duplicate))
        List(d, treeCopy.DefDef(d, d.mods, name, tparams, params, d.tpt.duplicate, rhs))
      case stat => List(stat)
    }
    val impl = treeCopy.Template(t.impl, t.impl.parents, t.impl.self, body)
    q"..${treeCopy.ClassDef(t, t.mods, t.name, t.tparams, impl) +: companion}"
  }

}
