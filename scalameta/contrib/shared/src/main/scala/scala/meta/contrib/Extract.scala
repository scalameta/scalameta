package scala.meta.contrib

import scala.meta.*

/**
 * The motivation for this typeclass is to extract values out of trees that could have been fields
 * on the classes. However, these values are not included as fields on the tree nodes because of
 * various reasons.
 */
trait Extract[A, B] {
  def extract(a: A): List[B]
}

object Extract {

  def apply[A, B](f: A => List[B]): Extract[A, B] = new Extract[A, B] {
    override def extract(a: A): List[B] = f(a)
  }

  implicit def extractAnnotationsFromMods[A](implicit ev: Extract[A, Mod]): Extract[A, Mod.Annot] =
    Extract(a => ev.extract(a).collect { case m: Mod.Annot => m })

  implicit val extractClassMods: Extract[Defn.Class, Mod] = Extract(_.mods)

  implicit val extractTraitMods: Extract[Defn.Trait, Mod] = Extract(_.mods)

  implicit val extractObjectMods: Extract[Defn.Object, Mod] = Extract(_.mods)

  implicit val extractDefMods: Extract[Defn.Def, Mod] = Extract(_.mods)

  implicit val extractValMods: Extract[Defn.Val, Mod] = Extract(_.mods)

  implicit val extractVarMods: Extract[Defn.Var, Mod] = Extract(_.mods)

  implicit val extractTypeMod: Extract[Defn.Type, Mod] = Extract(_.mods)

  implicit val extractTypeParamMod: Extract[Type.Param, Mod] = Extract(_.mods)

  implicit val extractTermParamMod: Extract[Term.Param, Mod] = Extract(_.mods)

  implicit val extractDeclDefMod: Extract[Decl.Def, Mod] = Extract(_.mods)

  implicit val extractDeclVarMod: Extract[Decl.Var, Mod] = Extract(_.mods)

  implicit val extractDeclValMod: Extract[Decl.Val, Mod] = Extract(_.mods)

  implicit val extractDeclTypeMod: Extract[Decl.Type, Mod] = Extract(_.mods)

  implicit val extractTemplateStats: Extract[Template, Stat] = Extract(_.stats)

  implicit val extractClassStats: Extract[Defn.Class, Stat] = Extract(_.templ.stats)

  implicit val extractTraitStats: Extract[Defn.Trait, Stat] = Extract(_.templ.stats)

  implicit val extractObjectStats: Extract[Defn.Object, Stat] = Extract(_.templ.stats)

  implicit val extractPkgStats: Extract[Pkg, Stat] = Extract(_.stats)

  implicit val extractSourceStats: Extract[Source, Stat] = Extract(_.stats)

  implicit val extractDefStats: Extract[Defn.Def, Stat] = Extract(d => extractStatsFromTerm(d.body))

  implicit val extractValStats: Extract[Defn.Val, Stat] = Extract(v => extractStatsFromTerm(v.rhs))

  implicit val extractVarStats: Extract[Defn.Var, Stat] =
    Extract(_.rhs.map(extractStatsFromTerm).getOrElse(Nil))

  private def extractStatsFromTerm(term: Term): List[Stat] = term match {
    case Term.Block(stats) => stats
    case s => s :: Nil
  }

  implicit def extractDefsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Defn.Def] =
    Extract(a => ev.extract(a).collect { case d: Defn.Def => d })

  implicit def extractValsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Defn.Val] =
    Extract(a => ev.extract(a).collect { case v: Defn.Val => v })

  implicit def extractVarsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Defn.Var] =
    Extract(a => ev.extract(a).collect { case v: Defn.Var => v })

  implicit def extractTraitsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Defn.Trait] =
    Extract(a => ev.extract(a).collect { case t: Defn.Trait => t })

  implicit def extractObjectsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Defn.Object] =
    Extract(a => ev.extract(a).collect { case o: Defn.Object => o })

  implicit def extractClassesFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Defn.Class] =
    Extract(a => ev.extract(a).collect { case c: Defn.Class => c })

  implicit def extractTypesFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Defn.Type] =
    Extract(a => ev.extract(a).collect { case t: Defn.Type => t })

  implicit def extractTermsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Term] =
    Extract(a => ev.extract(a).collect { case t: Term => t })

  implicit def extractMembersFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Member] =
    Extract(a => ev.extract(a).collect { case d: Member => d })

  implicit def extractDefnsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Defn] =
    Extract(a => ev.extract(a).collect { case d: Defn => d })

  implicit def extractDeclsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Decl] =
    Extract(a => ev.extract(a).collect { case d: Decl => d })

  implicit def extractDeclDefsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Decl.Def] =
    Extract(a => ev.extract(a).collect { case d: Decl.Def => d })

  implicit def extractDeclVarsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Decl.Var] =
    Extract(a => ev.extract(a).collect { case v: Decl.Var => v })

  implicit def extractDeclValsFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Decl.Val] =
    Extract(a => ev.extract(a).collect { case v: Decl.Val => v })

  implicit def extractDeclTypesFromStats[A](implicit ev: Extract[A, Stat]): Extract[A, Decl.Type] =
    Extract(a => ev.extract(a).collect { case v: Decl.Type => v })

}
