package org.scalameta.adt

import scala.meta.internal.trees.{AstNamerMacros, Reflection as AstReflection}

import scala.language.experimental.macros
import scala.reflect.macros.blackbox.Context

object TransversersGenerate {
  def generateTransformerParts(): List[String] = macro TransversersGenerateMacros.implTransformer
  def generateTraverserParts(): List[String] = macro TransversersGenerateMacros.implTraverser
}

class TransversersGenerateMacros(val c: Context) extends GenerateHelper with AstReflection {

  import c.universe.*

  private lazy val TermAdt = mirror.staticClass("scala.meta.Term").asAdt
  private lazy val TypeAdt = mirror.staticClass("scala.meta.Type").asAdt
  private lazy val DefnAdt = mirror.staticClass("scala.meta.Defn").asAdt
  private lazy val TreeAdt = TreeSymbol.asRoot
  private lazy val QuasiAdt = QuasiSymbol.asAdt

  private val InterlacedLists = "scala.meta.internal.trees.InterlacedLists"

  private def allLeafsNonQuasi: List[Leaf] = TreeAdt.allLeafs.filter(l => !(l <:< QuasiAdt))

  private def categorize(leaves: List[Leaf]): (List[Leaf], List[Leaf], List[Leaf], List[Leaf]) = {
    val terms = List.newBuilder[Leaf]
    val types = List.newBuilder[Leaf]
    val defns = List.newBuilder[Leaf]
    val rest = List.newBuilder[Leaf]
    leaves.foreach(l =>
      if (l <:< TermAdt) terms += l
      else if (l <:< TypeAdt) types += l
      else if (l <:< DefnAdt) defns += l
      else rest += l,
    )
    (terms.result(), types.result(), defns.result(), rest.result())
  }

  private def leafTypeName(l: Leaf): String = getFullName(l.sym)

  private def getSecondaryApply(name: String, leaves: List[Leaf], returnType: String)(
      f: (Leaf, StringBuilder) => Unit,
  ): String = {
    val sb = new StringBuilder
    val header = s"  private def apply$name(tree: scala.meta.Tree): $returnType = tree match {"
    val footer = "\n  }\n"
    sb.append(header)
    leaves.foreach { l =>
      sb.append("\n    ").append("case tree: ").append(leafTypeName(l)).append(" =>")
      f(l, sb)
    }
    sb.append(footer)
    sb.result()
  }

  // ============== TRANSFORMER ==============

  private def transformerLeafHandler(l: Leaf, sb: StringBuilder): Unit = {
    val hasOnlyPrimitiveFields = l.fields
      .forall(f => f.tpe =:= typeOf[Any] || PrimitiveTpe.unapply(f.tpe))
    if (hasOnlyPrimitiveFields) {
      sb.append(" tree")
      return
    }

    sb.append(
      """|
         |        var same = true
         |""".stripMargin,
    )

    def getTpeName(tpe: Type): String = getFullName(tpe.typeSymbol)
    def param(fname: String): String = s"_$fname"
    def header(fname: String): String = s"""|        val ${param(fname)} = {
                                            |          val original = tree.$fname
                                            |""".stripMargin
    val footer = "        }\n"
    def transformLists(x: SourceField): Unit = {
      val xs = x.field
      val ys = x.interlaced
      val lists = xs :: x.interlacedAsList
      def from(f: Field) = param(s"${f.name}_from")
      def same(f: Field) = param(s"${f.name}_same")
      def to(f: Field) = param(s"${f.name}_to")
      def elemType(f: Field) = {
        val ListTreeTpe(tpe) = f.tpe
        getTpeName(tpe)
      }
      lists.foreach(f =>
        sb.append(
          s"""|        val ${from(f)} = tree.${f.name}
              |        var ${same(f)} = true
              |        val ${to(f)} = List.newBuilder[${elemType(f)}]
              |""".stripMargin,
        ),
      )
      def step(f: Field) =
        s"""|{ from =>
            |          transformChild(from) match {
            |            case to: ${elemType(f)} =>
            |              if (from ne to) ${same(f)} = false
            |              ${to(f)} += to
            |            case to =>
            |              fail("${l.prefix}.${f.name}", from, to)
            |          }
            |        }""".stripMargin
      val walk =
        if (ys eq null) s"${from(xs)}.foreach ${step(xs)}"
        else s"$InterlacedLists.foreach(${from(xs)}, ${from(ys)}, ${step(xs)}, ${step(ys)})"
      sb.append("        ").append(walk).append("\n")
      lists.foreach(f =>
        sb.append(
          s"""|        val ${param(f.name.toString)} =
              |          if (${same(f)}) ${from(f)}
              |          else { same = false; ${to(f)}.result() }
              |""".stripMargin,
        ),
      )
    }
    def transformField(f: Field): Unit = {
      val fname = f.name.toString
      val code = f.tpe match {
        case tpe @ TreeTpe() =>
          s"""|          val to = transformChild(original)
              |          to match {
              |            case to: ${getTpeName(tpe)} =>
              |              if (original ne to) same = false
              |              to
              |            case to =>
              |              fail("${l.prefix}.$fname", original, to)
              |          }
              |""".stripMargin
        case OptionTreeTpe(tpe) =>
          s"""|          original match {
              |            case Some(from) =>
              |              transformChild(from) match {
              |                case to: ${getTpeName(tpe)} =>
              |                  if (from eq to) original
              |                  else { same = false; Some(to) }
              |                case to =>
              |                  fail("${l.prefix}.$fname", from, to)
              |              }
              |            case None => None
              |          }
              |""".stripMargin
        case _ => "          original\n"
      }
      sb.append(header(fname))
      sb.append(code)
      sb.append(footer)
    }
    l.sourceFields.foreach(x =>
      x.field.tpe match {
        case ListTreeTpe(_) => transformLists(x)
        case _ => transformField(x.field)
      },
    )

    val required = AstNamerMacros.getRequiredFieldNames(c.universe)(l.sym.companion)
    val requiredArgs = required.map(param).mkString(", ")
    val setters = l.fields.map(_.name.toString).filterNot(required.contains)
      .map(n => s".$n(${param(n)})").mkString
    sb.append(
      s"""|
          |        if (same) tree
          |        else ${leafTypeName(l)}.newBuilder($requiredArgs)$setters
          |          .origin(scala.meta.trees.Origin.PartialProxy(tree.origin)).result()
          |""".stripMargin,
    )
  }

  private def secondaryApply(name: String, leaves: List[Leaf], returnType: String): String =
    getSecondaryApply(name, leaves, returnType)(transformerLeafHandler)

  def implTransformer(): c.Expr[List[String]] = {
    val (terms, types, defns, rest) = categorize(allLeafsNonQuasi)

    val header =
      s"""|package scala.meta
          |package transversers
          |
          |abstract class Transformer extends scala.meta.transversers.TransformerBase {
          |  protected def apply(tree: scala.meta.Tree): scala.meta.Tree = {
          |    tree match {
          |      case t: scala.meta.Term => applyTerm(t)
          |      case t: scala.meta.Type => applyType(t)
          |      case t: scala.meta.Defn => applyDefn(t)
          |      case t => applyRest(t)
          |    }
          |  }
          |""".stripMargin

    val termApply = secondaryApply("Term", terms, "scala.meta.Term")
    val typeApply = secondaryApply("Type", types, "scala.meta.Type")
    val defnApply = secondaryApply("Defn", defns, "scala.meta.Defn")
    val restApply = secondaryApply("Rest", rest, "scala.meta.Tree")

    val footer =
      s"""|
          |  private def fail(field: String, from: scala.meta.Tree, to: scala.meta.Tree): Nothing = {
          |    val errorPrefix = "Invalid transformation of " + field + ": "
          |    val errorHeader = errorPrefix + from.productPrefix + " -> " + to.productPrefix + ". "
          |    val errorDetails = "From: " + from.structure + ", to: " + to.structure
          |    throw new UnsupportedOperationException(errorHeader + errorDetails)
          |  }
          |}
          |""".stripMargin

    mkStringList(header, termApply, typeApply, defnApply, restApply, footer)
  }

  // ============== TRAVERSER ==============

  private def traverserSecondaryApply(name: String, leaves: List[Leaf]): String =
    getSecondaryApply(name, leaves, "Unit") { (l, sb) =>
      def append(arg: String) = sb.append("\n      this.apply(").append(arg).append(")")
      l.sourceFields.foreach {
        case x: SourceField if x.interlaced ne null =>
          append(s"$InterlacedLists(tree.${x.field.name}, tree.${x.interlaced.name})")
        case x: SourceField =>
          if (!(x.field.tpe =:= typeOf[Any]) && !PrimitiveTpe.unapply(x.field.tpe))
            append(s"tree.${x.field.name}")
      }
    }

  def implTraverser(): c.Expr[List[String]] = {
    val (terms, types, defns, rest) = categorize(allLeafsNonQuasi)

    val header =
      s"""|package scala.meta
          |package transversers
          |
          |abstract class Traverser {
          |  def apply(tree: scala.meta.Tree): Unit = {
          |    tree match {
          |      case t: scala.meta.Term => applyTerm(t)
          |      case t: scala.meta.Type => applyType(t)
          |      case t: scala.meta.Defn => applyDefn(t)
          |      case t => applyRest(t)
          |    }
          |  }
          |""".stripMargin

    val termApply = traverserSecondaryApply("Term", terms)
    val typeApply = traverserSecondaryApply("Type", types)
    val defnApply = traverserSecondaryApply("Defn", defns)
    val restApply = traverserSecondaryApply("Rest", rest)

    val footer =
      s"""|
          |  def apply(treeopt: Option[scala.meta.Tree]): Unit = treeopt.foreach(apply)
          |
          |  def apply(trees: Iterable[scala.meta.Tree]): Unit = trees.foreach(apply)
          |}
          |""".stripMargin

    mkStringList(header, termApply, typeApply, defnApply, restApply, footer)
  }

}
