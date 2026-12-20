package scala.meta
package internal
package transversers

import scala.meta.internal.trees.AstNamerMacros

import scala.annotation.StaticAnnotation
import scala.language.experimental.macros
import scala.reflect.macros.whitebox.Context

class transformer extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro TransformerMacros.impl
}

class TransformerMacros(val c: Context) extends TransverserMacros {
  import c.universe.*

  override def applyModifiers: Modifiers = Modifiers(Flag.PROTECTED)

  def transformField(treeName: TermName)(sourceField: SourceField): List[Tree] = {
    def treeTransformer(f: Field)(input: Tree, tpe: Type): Tree = {
      val from = c.freshName(TermName("from"))
      val to = c.freshName(TermName("to"))
      q"""
          val $from = $input
          val $to = transformChild($from)
          $to match {
            case $to: ${hygienicRef(tpe.typeSymbol)} =>
              if ($from ne $to) same = false
              $to
            case $to =>
              this.fail(${f.owner.prefix + "." + f.name}, $from, $to)
          }
        """
    }
    def optionTransformer(input: Tree, tpe: Type, nested: (Tree, Type) => Tree): Tree = {
      val fromopt = c.freshName(TermName("fromopt"))
      val from = c.freshName(TermName("from"))
      val to = c.freshName(TermName("to"))
      q"""
          val $fromopt = $input
          $fromopt match {
            case $SomeModule($from) =>
              val $to = ${nested(q"$from", tpe)}
              if ($from eq $to) $fromopt
              else $SomeModule($to)
            case $NoneModule =>
              $NoneModule
          }
        """
    }
    def transformed(f: Field, rhs: Tree): Tree = q"val ${TermName(f.name.toString + "1")} = $rhs"
    def listTransformer(x: SourceField): List[Tree] = {
      val xs = x.field
      val ys = x.interlaced
      val lists = xs :: x.interlacedAsList
      def from(f: Field) = TermName(f.name.toString + "From")
      def same(f: Field) = TermName(f.name.toString + "Same")
      def to(f: Field) = TermName(f.name.toString + "To")
      val init = lists.flatMap { f =>
        val ListTreeTpe(tpe) = f.tpe
        q"val ${from(f)} = $treeName.${f.name}" :: q"var ${same(f)} = true" ::
          q"val ${to(f)} = $ListModule.newBuilder[$tpe]" :: Nil
      }
      def step(f: Field) = {
        val ListTreeTpe(tpe) = f.tpe
        q"""
          (src: $TreeClass) => {
            val dst = ${treeTransformer(f)(q"src", tpe)}
            if (src ne dst) ${same(f)} = false
            ${to(f)} += dst
          }
        """
      }
      val walk =
        if (ys eq null) q"${from(xs)}.foreach(${step(xs)})"
        else q"$InterlacedListsModule.foreach(${from(xs)}, ${from(ys)}, ${step(xs)}, ${step(ys)})"
      val results = lists
        .map(f => transformed(f, q"if (${same(f)}) ${from(f)} else ${to(f)}.result()"))
      init ::: walk :: results
    }
    val f = sourceField.field
    val fname = q"$treeName.${f.name}"
    f.tpe match {
      case tpe @ TreeTpe() => transformed(f, treeTransformer(f)(fname, tpe)) :: Nil
      case OptionTreeTpe(tpe) =>
        transformed(f, optionTransformer(fname, tpe, treeTransformer(f))) :: Nil
      case ListTreeTpe(_) => listTransformer(sourceField)
      case _ => transformed(f, fname) :: Nil
    }
  }

  def leafHandler(l: Leaf, treeName: TermName): Tree = {
    val constructor = hygienicRef(l.sym.companion)
    val hasOnlyPrimitiveFields = l.fields
      .forall(f => f.tpe =:= typeOf[Any] || PrimitiveTpe.unapply(f.tpe))
    if (hasOnlyPrimitiveFields) return q"$treeName"
    val transformedFields = l.sourceFields.flatMap(transformField(treeName))

    val required = AstNamerMacros.getRequiredFieldNames(c.universe)(l.sym.companion)
    def transformed(f: Field) = TermName(f.name.toString + "1")
    val requiredArgs = required.map(n => q"${TermName(n + "1")}")
    val others = l.fields.filterNot(f => required.contains(f.name.toString))
    val built = others.foldLeft(q"$constructor.newBuilder(..$requiredArgs)": Tree)((acc, f) =>
      q"$acc.${f.name}(${transformed(f)})",
    )
    q"""
      var same = true
      ..$transformedFields
      if (same) $treeName
      else $built.origin($OriginModule.PartialProxy($treeName.origin)).result()
    """
  }

  def leafHandlerType(): Tree = TreeClass

  def generatedMethods(): Tree =
    q"""
      private def fail(field: String, from: $TreeClass, to: $TreeClass): $NothingClass = {
        val errorPrefix = "Invalid transformation of " + field + ": "
        val errorHeader = errorPrefix + from.productPrefix + " -> " + to.productPrefix + ". "
        val errorDetails = "From: " + from.structure + ", to: " + to.structure
        throw new UnsupportedOperationException(errorHeader + errorDetails)
      }
    """

}
