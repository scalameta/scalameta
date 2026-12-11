package scala.meta.internal.semanticdb.scalac

import scala.meta as m

trait SyntheticOps {
  self: SemanticdbOps =>

  import m.internal.semanticdb as s
  import s.Implicits.*

  val toSemanticTree: g.Tree => s.Tree = {
    case gTree: g.ApplyToImplicitArgs => s.ApplyTree(
        function = toSemanticQualifierTree(gTree.fun),
        arguments = gTree.args.map(toSemanticImplicitArgTree),
      )
    case gTree: g.Apply => s.ApplyTree(
        function = toSemanticQualifierTree(gTree.fun),
        arguments = gTree.args.map(toSemanticTree),
      )
    case gTree: g.TypeApply => s.TypeApplyTree(
        function = toSemanticQualifierTree(gTree.fun),
        typeArguments = gTree.args.map(toSemanticTreeTpe),
      )
    case gTree: g.Select =>
      val qual = toSemanticCallTree(gTree.qualifier)
      val id = toSemanticId(gTree)
      if (qual.isEmpty) id else s.SelectTree(qualifier = qual, id = Some(id))
    case gTree: g.Ident => toSemanticId(gTree)
    case gTree: g.This => toSemanticId(gTree)
    case gTree: g.Literal => toTree(gTree.value)
    case AssignOrNamedArg(lhs, rhs) => s
        .AssignTree(lhs = toSemanticTree(lhs), rhs = toSemanticTree(rhs))
    case gTree: g.Typed =>
      val att = attachmentOf(gTree, MacroExpansionTag)
      if (null ne att) s.MacroExpansionTree(
        beforeExpansion =
          if (att.expandee.pos.isRange) toSemanticOriginal(att.expandee)
          else toSemanticTree(att.expandee),
        tpe = toSemanticTpe(gTree.tpt.tpe),
      )
      else s.NoTree
    case _ => s.NoTree
  }

  val toSemanticImplicitArgTree: g.Tree => s.Tree = gTree => toSemanticTree(unexpanded(gTree))

  def toSemanticQualifierTree(gTree: g.Tree): s.Tree = gTree match {
    case sel: g.Select =>
      val id = toSemanticId(sel)
      val qual = sel.qualifier
      if (qual.isInstanceOf[g.New] || sel.symbol.owner == qual.symbol) id
      else s.SelectTree(qualifier = toSemanticCallTreeOrId(qual), id = Some(id))
    case _ => toSemanticCallTreeOrId(gTree)
  }

  def toSemanticCallTreeOrId(gTree: g.Tree): s.Tree = {
    val res = toSemanticCallTree(gTree)
    if (res.isEmpty) toSemanticId(gTree) else res
  }

  private def toSemanticCallTree(gTree: g.Tree): s.Tree =
    if (gTree.isInstanceOf[g.GenericApply]) toSemanticTree(gTree) else s.NoTree

  def toSemanticId(gTree: g.Tree): s.IdTree = s.IdTree(symbol = toSemantic(gTree.symbol))

  def toMeta(gTree: g.Tree): m.Position = toMeta(gTree.pos)
  def toRange(gTree: g.Tree): s.Range = toMeta(gTree).toRange
  def toSemanticOriginal(gTree: g.Tree): s.OriginalTree = toRange(gTree).toSemanticOriginal

  def hasSyntheticSymbol(gTree: g.Tree): Boolean = gTree.symbol match {
    case s: g.Symbol => s.isSynthetic
    case _ => false
  }

}
