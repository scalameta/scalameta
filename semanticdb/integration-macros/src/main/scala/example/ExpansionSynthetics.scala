package example

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

object ExpansionSynthetics {

  def typeApply(): Any = macro typeApplyImpl
  def implicitArg(): Any = macro implicitArgImpl
  def implicitView(): Any = macro implicitViewImpl
  def untyped(): Any = macro untypedImpl
  def implicitParam(x: Int)(implicit o: Ordering[Int]): Int = macro implicitParamImpl
  def stabilized(): Any = macro stabilizedImpl

  def typeApplyImpl(c: blackbox.Context)(): c.Tree = {
    import c.universe.*
    c.typecheck(q"_root_.scala.collection.immutable.List(1).map(x => x)")
  }

  def implicitArgImpl(c: blackbox.Context)(): c.Tree = {
    import c.universe.*
    c.typecheck(q"_root_.scala.collection.immutable.List(1, 2).sorted")
  }

  def implicitViewImpl(c: blackbox.Context)(): c.Tree = {
    import c.universe.*
    c.typecheck(q""""a".reverse""")
  }

  def untypedImpl(c: blackbox.Context)(): c.Tree = {
    import c.universe.*
    q"""_root_.scala.collection.immutable.List(1, 2).sorted.map(x => x + "a")"""
  }

  def implicitParamImpl(c: blackbox.Context)(x: c.Tree)(o: c.Tree): c.Tree = x

  // a dependent method of an unstable qualifier, which scalac 2.13 stabilizes
  def stabilizedImpl(c: blackbox.Context)(): c.Tree = {
    import c.universe.*
    c.typecheck(q"_root_.example.ExpansionSynthetics.mk(1).enc(2)")
  }

  trait Codec {
    type T
    def enc(t: T): Int
  }

  def mk[A](a: A)(implicit o: Ordering[A]): Codec { type T = A } = null

}
