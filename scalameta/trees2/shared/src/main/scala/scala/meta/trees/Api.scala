package scala.meta
package trees

import scala.language.implicitConversions

private[meta] trait ApiLowPriority {
  implicit def typeValuesToParamClause(v: List[Type.Param]): Type.ParamClause = Type.ParamClause(v)

  implicit def termValuesToParamClause(v: List[Term.Param]): Term.ParamClause = Term
    .ParamClause(v, Term.ParamClause.getMod(v))
  implicit def termListValuesToListParamClause(v: List[List[Term.Param]]): List[Term.ParamClause] =
    v.map(termValuesToParamClause)

  implicit def typeValuesToArgClause(v: List[Type]): Type.ArgClause = Type.ArgClause(v)

  implicit def typeValuesToFuncParamClause(v: List[Type]): Type.FuncParamClause = Type
    .FuncParamClause(v)

  implicit def termValuesToArgClause(v: List[Term]): Term.ArgClause = Term.ArgClause(v, None)
  implicit def termListValuesToListArgClause(v: List[List[Term]]): List[Term.ArgClause] = v
    .map(termValuesToArgClause)

  implicit def patValuesToArgClause(v: List[Pat]): Pat.ArgClause = Pat.ArgClause(v)
  implicit def patListValuesToListArgClause(v: List[List[Pat]]): List[Pat.ArgClause] = v
    .map(patValuesToArgClause)

  // XXX: do not add any additional conversions here, instead add with dialect in Api below
}

private[meta] trait Api extends ApiLowPriority {

  implicit class XtensionTreesName(name: Name) {

    /**
     * A `Name` is a definition when it is the `name` of its enclosing `Member` (a binding site,
     * e.g. the `x` in `val x = ...`), as opposed to a reference to some other definition.
     */
    def isDefinition: Boolean = name.parent match {
      case Some(parent: Member) => parent.name == name
      case _ => false
    }

    /**
     * A `Name` is a reference when it is a use of a definition (a call site, e.g. the `y` in
     * `val x = y`) rather than a binding site. Inverse of [[isDefinition]].
     */
    def isReference: Boolean = !isDefinition
  }

  implicit def typeParamClauseToValues(v: Type.ParamClause): List[Type.Param] = v.values

  implicit def typeValuesToParamClauseWithDialect(v: List[Type.Param])(implicit
      dialect: Dialect,
  ): Type.ParamClause = Type.ParamClause(v)

  implicit def termParamClauseToValues(v: Term.ParamClause): List[Term.Param] = v.values

  implicit def termValuesToParamClauseWithDialect(v: List[Term.Param])(implicit
      dialect: Dialect,
  ): Term.ParamClause = Term.ParamClause(v, Term.ParamClause.getMod(v))

  implicit def termListValuesToListParamClauseWithDialect(v: List[List[Term.Param]])(implicit
      dialect: Dialect,
  ): List[Term.ParamClause] = v.map(termValuesToParamClauseWithDialect)

  implicit def typeArgsToValues(v: Type.ArgClause): List[Type] = v.values

  implicit def typeValuesToArgClauseWithDialect(v: List[Type])(implicit
      dialect: Dialect,
  ): Type.ArgClause = Type.ArgClause(v)

  implicit def typeFuncParamsToValues(v: Type.FuncParamClause): List[Type] = v.values

  implicit def typeValuesToFuncParamClauseWithDialect(v: List[Type])(implicit
      dialect: Dialect,
  ): Type.FuncParamClause = Type.FuncParamClause(v)

  implicit def termArgsToValues(v: Term.ArgClause): List[Term] = v.values

  implicit def termValuesToArgClauseWithDialect(v: List[Term])(implicit
      dialect: Dialect,
  ): Term.ArgClause = Term.ArgClause(v, None)

  implicit def termListValuesToListArgClauseWithDialect(v: List[List[Term]])(implicit
      dialect: Dialect,
  ): List[Term.ArgClause] = v.map(termValuesToArgClauseWithDialect)

  implicit def importeesToClauseWithDialect(
      v: List[Importee],
  )(implicit dialect: Dialect): Importee.ClauseLike = v match {
    case x :: Nil => x
    case _ => Importee.Clause(v)
  }

  implicit def patArgsToValues(v: Pat.ArgClause): List[Pat] = v.values

  implicit def patValuesToArgClauseWithDialect(v: List[Pat])(implicit
      dialect: Dialect,
  ): Pat.ArgClause = Pat.ArgClause(v)

  implicit def patListValuesToListArgClauseWithDialect(v: List[List[Pat]])(implicit
      dialect: Dialect,
  ): List[Pat.ArgClause] = v.map(patValuesToArgClauseWithDialect)

  implicit def typeCasesBlockToValues(v: Type.CasesBlock): List[TypeCase] = v.cases

  implicit def typeCaseValuesToCasesBlockWithDialect(v: List[TypeCase])(implicit
      dialect: Dialect,
  ): Type.CasesBlock = Type.CasesBlock(v)

  implicit def casesBlockToValues(v: Term.CasesBlock): List[Case] = v.cases

  implicit def caseValuesToCasesBlockWithDialect(v: List[Case])(implicit
      dialect: Dialect,
  ): Term.CasesBlock = Term.CasesBlock(v)

  implicit def caseValuesToOptionCasesBlockWithDialect(v: List[Case])(implicit
      dialect: Dialect,
  ): Option[Term.CasesBlock] = if (v.isEmpty) None else Some(Term.CasesBlock(v))

  implicit def enumsBlockToValues(v: Term.EnumeratorsBlock): List[Enumerator] = v.enums

  implicit def enumValuesToEnumsBlockWithDialect(v: List[Enumerator])(implicit
      dialect: Dialect,
  ): Term.EnumeratorsBlock = Term.EnumeratorsBlock(v)

  implicit def statsBlockToValues(v: Stat.Block): List[Stat] = v.stats

  implicit def statValuesToStatBlockWithDialect(v: List[Stat])(implicit
      dialect: Dialect,
  ): Stat.Block = Stat.Block(v)

  implicit def statValuesToOptionStatBlockWithDialect(v: List[Stat])(implicit
      dialect: Dialect,
  ): Option[Stat.Block] = if (v.isEmpty) None else Some(Stat.Block(v))

  implicit def pkgBodyToValues(v: Pkg.Body): List[Stat] = v.stats
  implicit def statValuesToPkgBodyWithDialect(v: List[Stat])(implicit dialect: Dialect): Pkg.Body =
    Pkg.Body(v)

}
