package scala.meta
package trees

// TODO: drop in a release that breaks binary compatibility
private[meta] trait ApiLowPriority {
  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeValuesToParamClause(v: List[Type.Param]): Type.ParamClause = Type.ParamClause(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def termValuesToParamClause(v: List[Term.Param]): Term.ParamClause = Term
    .ParamClause(v, Term.ParamClause.getMod(v))

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def termListValuesToListParamClause(v: List[List[Term.Param]]): List[Term.ParamClause] = v
    .map(termValuesToParamClause)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeValuesToArgClause(v: List[Type]): Type.ArgClause = Type.ArgClause(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeValuesToFuncParamClause(v: List[Type]): Type.FuncParamClause = Type.FuncParamClause(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def termValuesToArgClause(v: List[Term]): Term.ArgClause = Term.ArgClause(v, None)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def termListValuesToListArgClause(v: List[List[Term]]): List[Term.ArgClause] = v
    .map(termValuesToArgClause)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def patValuesToArgClause(v: List[Pat]): Pat.ArgClause = Pat.ArgClause(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def patListValuesToListArgClause(v: List[List[Pat]]): List[Pat.ArgClause] = v
    .map(patValuesToArgClause)

  // XXX: do not add conversions here; add them with a dialect to InternalTree
}

// TODO: drop in a release that breaks binary compatibility
private[meta] trait Api extends ApiLowPriority {

  @deprecated("Call the extension method directly", ">4.17.4")
  def XtensionTreesName(name: Name): XtensionTreesName = new XtensionTreesName(name)

  class XtensionTreesName(self: Name) {
    private def ops = new internal.trees.InternalTree.XtensionTreesName(self)
    def isDefinition: Boolean = ops.isDefinition
    def isReference: Boolean = ops.isReference
  }

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeParamClauseToValues(v: Type.ParamClause): List[Type.Param] = v.values

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeValuesToParamClauseWithDialect(v: List[Type.Param])(implicit
      dialect: Dialect,
  ): Type.ParamClause = Type.ParamClause(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def termParamClauseToValues(v: Term.ParamClause): List[Term.Param] = v.values

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def termValuesToParamClauseWithDialect(v: List[Term.Param])(implicit
      dialect: Dialect,
  ): Term.ParamClause = Term.ParamClause(v, Term.ParamClause.getMod(v))

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def termListValuesToListParamClauseWithDialect(v: List[List[Term.Param]])(implicit
      dialect: Dialect,
  ): List[Term.ParamClause] = v.map(termValuesToParamClauseWithDialect)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeArgsToValues(v: Type.ArgClause): List[Type] = v.values

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeValuesToArgClauseWithDialect(v: List[Type])(implicit dialect: Dialect): Type.ArgClause =
    Type.ArgClause(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeFuncParamsToValues(v: Type.FuncParamClause): List[Type] = v.values

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeValuesToFuncParamClauseWithDialect(v: List[Type])(implicit
      dialect: Dialect,
  ): Type.FuncParamClause = Type.FuncParamClause(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def termArgsToValues(v: Term.ArgClause): List[Term] = v.values

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def termValuesToArgClauseWithDialect(v: List[Term])(implicit dialect: Dialect): Term.ArgClause =
    Term.ArgClause(v, None)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def termListValuesToListArgClauseWithDialect(v: List[List[Term]])(implicit
      dialect: Dialect,
  ): List[Term.ArgClause] = v.map(termValuesToArgClauseWithDialect)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def importeesToClauseWithDialect(
      v: List[Importee],
  )(implicit dialect: Dialect): Importee.ClauseLike = v match {
    case x :: Nil => x
    case _ => Importee.Clause(v)
  }

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def patArgsToValues(v: Pat.ArgClause): List[Pat] = v.values

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def patValuesToArgClauseWithDialect(v: List[Pat])(implicit dialect: Dialect): Pat.ArgClause = Pat
    .ArgClause(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def patListValuesToListArgClauseWithDialect(v: List[List[Pat]])(implicit
      dialect: Dialect,
  ): List[Pat.ArgClause] = v.map(patValuesToArgClauseWithDialect)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeCasesBlockToValues(v: Type.CasesBlock): List[TypeCase] = v.cases

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def typeCaseValuesToCasesBlockWithDialect(v: List[TypeCase])(implicit
      dialect: Dialect,
  ): Type.CasesBlock = Type.CasesBlock(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def casesBlockToValues(v: Term.CasesBlock): List[Case] = v.cases

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def caseValuesToCasesBlockWithDialect(v: List[Case])(implicit dialect: Dialect): Term.CasesBlock =
    Term.CasesBlock(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def caseValuesToOptionCasesBlockWithDialect(v: List[Case])(implicit
      dialect: Dialect,
  ): Option[Term.CasesBlock] = if (v.isEmpty) None else Some(Term.CasesBlock(v))

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def enumsBlockToValues(v: Term.EnumeratorsBlock): List[Enumerator] = v.enums

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def enumValuesToEnumsBlockWithDialect(v: List[Enumerator])(implicit
      dialect: Dialect,
  ): Term.EnumeratorsBlock = Term.EnumeratorsBlock(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def statsBlockToValues(v: Stat.Block): List[Stat] = v.stats

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def statValuesToStatBlockWithDialect(v: List[Stat])(implicit dialect: Dialect): Stat.Block = Stat
    .Block(v)

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def statValuesToOptionStatBlockWithDialect(v: List[Stat])(implicit
      dialect: Dialect,
  ): Option[Stat.Block] = if (v.isEmpty) None else Some(Stat.Block(v))

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def pkgBodyToValues(v: Pkg.Body): List[Stat] = v.stats

  @deprecated("Pass the value; the conversion is implicit", ">4.17.4")
  def statValuesToPkgBodyWithDialect(v: List[Stat])(implicit dialect: Dialect): Pkg.Body = Pkg
    .Body(v)

}
