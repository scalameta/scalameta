package example

import scala.annotation.StaticAnnotation
import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** As `RenameGenericDefs`, but puts `f$impl` before the method `f` that calls it. */
class RenameGenericDefsCopyFirst extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro RenameGenericDefsCopyFirst.impl
}

object RenameGenericDefsCopyFirst {

  def impl(c: blackbox.Context)(annottees: c.Tree*): c.Tree = {
    import c.universe.*
    val (t: ClassDef) +: companion = annottees
    val body = t.impl.body.flatMap {
      case d: DefDef if d.name != termNames.CONSTRUCTOR =>
        val name = TermName(s"${d.name}$$impl")
        val targs = d.tparams.map(t => tq"${t.name}")
        val args = d.vparamss.map(_.map(p => q"${p.name}"))
        val params = d.vparamss.map(_.map(p => q"val ${p.name}: ${p.tpt.duplicate}"))
        val tparams = d.tparams.map(_.duplicate)
        val wrapper = q"def ${d.name}[..$tparams](...$params) = $name[..$targs](...$args)"
        val impl = treeCopy.DefDef(d, d.mods, name, d.tparams, d.vparamss, d.tpt, d.rhs)
        List(impl, wrapper)
      case stat => List(stat)
    }
    val impl = treeCopy.Template(t.impl, t.impl.parents, t.impl.self, body)
    q"..${treeCopy.ClassDef(t, t.mods, t.name, t.tparams, impl) +: companion}"
  }

}
