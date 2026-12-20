package scala.meta
package internal
package transversers

import scala.annotation.StaticAnnotation
import scala.language.experimental.macros
import scala.reflect.macros.whitebox.Context

class traverser extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro TraverserMacros.impl
}

class TraverserMacros(val c: Context) extends TransverserMacros {
  import c.universe.*

  def leafHandler(l: Leaf, treeName: TermName): Tree = {
    val relevantFields = l.sourceFields
      .filter(x => !(x.field.tpe =:= typeOf[Any]) && !PrimitiveTpe.unapply(x.field.tpe))
    val recursiveTraversals = relevantFields.map {
      case x: SourceField if x.interlaced ne null =>
        q"this.apply($InterlacedListsModule($treeName.${x.field.name}, $treeName.${x.interlaced.name}))"
      case x: SourceField => q"this.apply($treeName.${x.field.name})"
    }
    q"..$recursiveTraversals"
  }

  def leafHandlerType(): Tree = UnitClass

  def generatedMethods(): Tree =
    q"""
      def apply(treeopt: $OptionClass[$TreeClass]): $UnitClass = treeopt match {
        case $SomeModule(tree) => apply(tree)
        case $NoneModule => // do nothing
      }

      def apply(trees: $IterableClass[$TreeClass]): $UnitClass = {
        trees.foreach(apply(_))
      }
    """

}
