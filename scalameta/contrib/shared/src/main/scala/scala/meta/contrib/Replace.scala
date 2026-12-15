package scala.meta.contrib

import scala.meta.*

/**
 * The purpose of this typeclass is to replace one list of things with another of that type.
 *
 * eg. replacing the statements of a Defn.Class with a new set of statements
 *
 * @tparam A
 *   the object you are replacing the items in
 * @tparam B
 *   the type of items you are replacing
 */
trait Replace[A, B] {
  def replace(a: A, bs: List[B]): A
}

object Replace {

  def apply[A, B](f: (A, List[B]) => A): Replace[A, B] = new Replace[A, B] {
    override def replace(a: A, bs: List[B]): A = f(a, bs)
  }

  // NOTE: We presume when using replace that the
  // stat block is always generated, even if
  // supplied with an empty stat list
  // `new Foo` vs `new Foo {}` (We use the latter)
  implicit val replaceTemplateStats: Replace[Template, Stat] = Replace((a, bs) => a.copy(stats = bs))

  implicit val replaceClassStats: Replace[Defn.Class, Stat] =
    Replace((a, bs) => a.copy(templ = a.templ.copy(stats = bs)))

  implicit val replaceTraitStats: Replace[Defn.Trait, Stat] =
    Replace((a, bs) => a.copy(templ = a.templ.copy(stats = bs)))

  implicit val replaceObjectStats: Replace[Defn.Object, Stat] =
    Replace((a, bs) => a.copy(templ = a.templ.copy(stats = bs)))

  implicit val replaceDefStats: Replace[Defn.Def, Stat] =
    Replace((a, bs) => a.copy(body = statsToTerm(bs)))

  implicit val replaceValStats: Replace[Defn.Val, Stat] =
    Replace((a, bs) => a.copy(rhs = statsToTerm(bs)))

  // NOTE: We do not cover the None case for rhs,
  // we presume a block is required.
  implicit val replaceVarStats: Replace[Defn.Var, Stat] =
    Replace((a, bs) => a.copy(rhs = Some(statsToTerm(bs))))

  private def statsToTerm(bs: List[Stat]): Term = bs match {
    case (head: Term) :: Nil => head
    case _ => Term.Block(bs)
  }

  implicit val replaceClassMods: Replace[Defn.Class, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceTraitMods: Replace[Defn.Trait, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceObjectMods: Replace[Defn.Object, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceDefMods: Replace[Defn.Def, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceValMods: Replace[Defn.Val, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceVarMods: Replace[Defn.Var, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceTypeMod: Replace[Defn.Type, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceTypeParamMod: Replace[Type.Param, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceTermParamMod: Replace[Term.Param, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceDeclDefMod: Replace[Decl.Def, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceDeclVarMod: Replace[Decl.Var, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceDeclValMod: Replace[Decl.Val, Mod] = Replace((a, bs) => a.copy(mods = bs))

  implicit val replaceDeclTypeMod: Replace[Decl.Type, Mod] = Replace((a, bs) => a.copy(mods = bs))

}
