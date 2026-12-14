package example

import scala.language.experimental.macros
import scala.reflect.macros.whitebox

object ArgumentExpansion {
  def same(t: Any): Any = macro sameImpl

  def sameImpl(c: whitebox.Context)(t: c.Tree): c.Tree = t

  def fwd(t: Any): Any = macro fwdImpl

  def fwdImpl(c: whitebox.Context)(t: c.Tree): c.Tree = {
    import c.universe.*
    q"_root_.example.ArgumentExpansion.same($t)"
  }

}
