package scala.meta
package internal
package trees

import org.scalameta.adt.Reflection as AdtReflection
import org.scalameta.internal.{AdtHelpers, MacroHelpers}

import scala.annotation.nowarn
import scala.language.experimental.macros
import scala.reflect.macros.blackbox.Context

// Parts of @root, @branch and @ast logic that need a typer context and can't be run in a macro annotation.
object CommonTyperMacros {

  def hierarchyCheck[T]: Unit = macro CommonTyperMacrosBundle.hierarchyCheck[T]
  def productPrefix[T]: String = macro CommonTyperMacrosBundle.productPrefix[T]
  def loadField[T](f: T, s: String): Unit = macro CommonTyperMacrosBundle.loadField
  def storeField[T](f: T, v: T, s: String): Unit = macro CommonTyperMacrosBundle.storeField
  def storeFieldIfSet[T](f: T, s: String): Unit = macro CommonTyperMacrosBundle.storeFieldIfSet
  def initField[T](f: T): T = macro CommonTyperMacrosBundle.initField
  def initParam[T](f: T): T = macro CommonTyperMacrosBundle.initField
  def childrenCount[T]: Int = macro CommonTyperMacrosBundle.childrenCount[T]
  def foreachChild[T, U](f: U => Unit): Unit = macro CommonTyperMacrosBundle.foreachChild[T]
  def findLastChild[T, U](pred: U => Boolean): U = macro CommonTyperMacrosBundle.findLastChild[T]
  def findChild[T, U](pred: U => Boolean): U = macro CommonTyperMacrosBundle.findChild[T]

}

class CommonTyperMacrosBundle(val c: Context) extends AdtReflection with MacroHelpers {

  lazy val u: c.universe.type = c.universe
  lazy val mirror: u.Mirror = c.mirror
  import c.universe.*

  def hierarchyCheck[T](implicit T: c.WeakTypeTag[T]): c.Tree = {
    // NOTE: sealedness is turned off because we can't have @ast hierarchy sealed anymore
    // hopefully, in the future we'll find a way to restore sealedness
    checkHierarchy(T.tpe, c.abort(c.enclosingPosition, _), checkSealed = false)
    q"()"
  }

  @nowarn("cat=unused-params") // the macro definition fixes the signature
  def interfaceToApi[I, A](
      interface: c.Tree,
  )(implicit I: c.WeakTypeTag[I], A: c.WeakTypeTag[A]): c.Tree = q"$interface.asInstanceOf[$A]"

  def productPrefix[T](implicit T: c.WeakTypeTag[T]): c.Tree = q"${T.tpe.typeSymbol.asLeaf.prefix}"

  @nowarn("cat=unused-params") // the macro definition fixes the signature
  def loadField(f: c.Tree, s: c.Tree): c.Tree = {
    def lazyLoad(fn: c.Tree => c.Tree) = {
      val q"$self.$finternalName" = f
      val selfTpe = self.tpe
      val ownerName = c.internal.enclosingOwner.owner.name
      val externalName = AdtHelpers.getterName(finternalName.toString)
      val assertionMessage = s"internal error when initializing $ownerName.$externalName"
      val proto = c.freshName(TermName("proto"))
      // Walk the privatePrototype chain iteratively to the nearest ancestor whose
      // field is already materialized, then reparent that value directly onto
      // `this`. Recursing through the chain instead (via each prototype's getter)
      // both overflows the stack and rebuilds progressively deeper lazy chains,
      // making a full traversal O(n^2). The chain is walked via the base-typed
      // `privatePrototype`, casting to this node's type to reach the field.
      q"""
        if ($f == null) {
          // there's not much sense in using org.scalameta.invariants.require here
          // because when the assertion trips, the tree is most likely in inconsistent state
          // which will either lead to useless printouts or maybe even worse errors
          _root_.scala.Predef.require(this.privatePrototype != null, $assertionMessage)
          var $proto: $selfTpe = this
          do $proto = $proto.privatePrototype.asInstanceOf[$selfTpe]
          while ($proto.$finternalName == null)
          $f = ${fn(q"$proto.$finternalName")}
        }
      """
    }
    def copySubtree(subtree: c.Tree, subtp: c.Type) =
      q"$subtree.loadFieldForParent(parent = this).asInstanceOf[$subtp]"
    f.tpe.finalResultType match {
      case AnyTpe() => q"()"
      case PrimitiveTpe() => q"()"
      case tpe @ TreeTpe() => lazyLoad(pf => q"${copySubtree(pf, tpe)}")
      case OptionTreeTpe(tpe) => lazyLoad(pf => q"$pf.map(el => ${copySubtree(q"el", tpe)})")
      case ListTreeTpe(tpe) => lazyLoad(pf => q"$pf.map(el => ${copySubtree(q"el", tpe)})")
      case tpe => c.abort(c.enclosingPosition, s"unsupported field type $tpe")
    }
  }

  def storeField(f: c.Tree, v: c.Tree, s: c.Tree): c.Tree = {
    def copySubtree(subtree: c.Tree, subtp: c.Type) =
      q"$subtree.storeFieldInParent(parent = node, destination = $s).asInstanceOf[$subtp]"
    f.tpe.finalResultType match {
      case AnyTpe() => q"()"
      case PrimitiveTpe() => q"()"
      case tpe @ TreeTpe() => q"$f = ${copySubtree(v, tpe)}"
      case OptionTreeTpe(tpe) => q"$f = $v.map(el => ${copySubtree(q"el", tpe)})"
      case ListTreeTpe(tpe) => q"$f = $v.map(el => ${copySubtree(q"el", tpe)})"
      case tpe => c.abort(c.enclosingPosition, s"unsupported field type $tpe")
    }
  }

  // a null field of a copy is loaded from the prototype on first use
  def storeFieldIfSet(f: c.Tree, s: c.Tree): c.Tree = f.tpe.finalResultType match {
    case AnyTpe() | PrimitiveTpe() => q"()"
    case _ => q"if ($f != null) ${storeField(f, f, s)}"
  }

  def initField(f: c.Tree): c.Tree = f.tpe.finalResultType match {
    case AnyTpe() => q"$f"
    case PrimitiveTpe() => q"$f"
    case TreeTpe() => q"null"
    case OptionTreeTpe(_) => q"null"
    case ListTreeTpe(_) => q"null"
    case tpe => c.abort(c.enclosingPosition, s"unsupported field type $tpe")
  }

  // Sum of: one per single-Tree field (folded into a constant), plus `.size`
  // for each Option[Tree] field and `.length` for each List[Tree] field. No
  // collection is materialized -- lets a caller pre-size before foreachChild.
  def childrenCount[T](implicit T: c.WeakTypeTag[T]): c.Tree = {
    var base = 0
    val terms = T.tpe.typeSymbol.asLeaf.fields.flatMap(f =>
      f.tpe match {
        case TreeTpe() =>
          base += 1
          None
        case OptionTreeTpe(_) => Some(q"this.${f.sym}.size")
        case ListTreeTpe(_) => Some(q"this.${f.sym}.length")
        case _ => None
      },
    )
    terms.foldLeft(q"$base": Tree)((acc, t) => q"$acc + $t")
  }

  // Applies `f` to each child in field order, visiting Option/List fields
  // in place -- allocation-free (no intermediate List, unlike `children`).
  def foreachChild[T](f: c.Tree)(implicit T: c.WeakTypeTag[T]): c.Tree = {
    val stmts = T.tpe.typeSymbol.asLeaf.sourceFields.flatMap {
      case x: SourceField if x.interlaced ne null =>
        Some(
          q"$InterlacedListsModule.foreach(this.${x.field.sym}, this.${x.interlaced.sym}, $f, $f)",
        )
      case x: SourceField => x.field.tpe match {
          case TreeTpe() => Some(q"$f.apply(this.${x.field.sym})")
          case OptionTreeTpe(_) => Some(q"this.${x.field.sym}.foreach($f)")
          case ListTreeTpe(_) => Some(q"this.${x.field.sym}.foreach($f)")
          case _ => None
        }
    }
    q"{ ..$stmts; () }"
  }

  def findLastChild[T](pred: c.Tree)(implicit T: c.WeakTypeTag[T]): c.Tree = T.tpe.typeSymbol.asLeaf
    .sourceFields.foldLeft(q"null": Tree) {
      case (earlier, sf: SourceField) if sf.interlaced ne null =>
        val x = c.freshName(TermName("x"))
        q"""{
          val $x = $InterlacedListsModule.findLast(this.${sf.field.sym}, this.${sf.interlaced.sym}, $pred)
          if ($x eq null) $earlier else $x
        }"""
      case (earlier, sf: SourceField) =>
        val x = c.freshName(TermName("x"))
        sf.field.tpe match {
          case TreeTpe() => q"{ val $x = this.${sf.field.sym}; if ($pred($x)) $x else $earlier }"
          case OptionTreeTpe(_) =>
            q"this.${sf.field.sym} match { case _root_.scala.Some($x) if $pred($x) => $x; case _ => $earlier }"
          case ListTreeTpe(tpe) =>
            val xs = c.freshName(TermName("xs"))
            q"""{
              var $x: $tpe = null
              var $xs = this.${sf.field.sym}
              while ($xs.nonEmpty) {
                if ($pred($xs.head)) $x = $xs.head
                $xs = $xs.tail
              }
              if ($x eq null) $earlier else $x
            }"""
          case _ => earlier
        }
    }

  // the first child in field order that `pred` accepts, or null; allocation-free
  def findChild[T](pred: c.Tree)(implicit T: c.WeakTypeTag[T]): c.Tree = T.tpe.typeSymbol.asLeaf
    .sourceFields.foldRight(q"null": Tree) {
      case (sf: SourceField, later) if sf.interlaced ne null =>
        val x = c.freshName(TermName("x"))
        q"""{
          val $x = $InterlacedListsModule.find(this.${sf.field.sym}, this.${sf.interlaced.sym}, $pred)
          if ($x eq null) $later else $x
        }"""
      case (sf: SourceField, later) => sf.field.tpe match {
          case TreeTpe() =>
            val x = c.freshName(TermName("x"))
            q"{ val $x = this.${sf.field.sym}; if ($pred($x)) $x else $later }"
          case OptionTreeTpe(_) =>
            val x = c.freshName(TermName("x"))
            q"this.${sf.field.sym} match { case _root_.scala.Some($x) if $pred($x) => $x; case _ => $later }"
          case ListTreeTpe(_) =>
            val xs = c.freshName(TermName("xs"))
            q"""{
              var $xs = this.${sf.field.sym}
              while ($xs.nonEmpty && !$pred($xs.head)) $xs = $xs.tail
              if ($xs.isEmpty) $later else $xs.head
            }"""
          case _ => later
        }
    }

}
