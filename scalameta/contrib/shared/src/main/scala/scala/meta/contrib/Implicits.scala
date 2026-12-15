package scala.meta
package contrib

import scala.meta.contrib.equality.{Equal, TreeEquality}

import scala.language.implicitConversions

/** Extensions of contrib. The instances of `Extract` and `Replace` are in their companions. */
object Implicits {

  implicit class convertName(private val n: Name) extends AnyVal {
    def asTerm: Term.Name = Term.Name(n.value)
    def asType: Type.Name = Type.Name(n.value)
    def asPat: Pat.Var = Pat.Var(n.asTerm)
  }

  /** Helper to default tree equality to use structural equality. */
  implicit def treeToContainer(tree: Tree): Structurally[Tree] = equality.Structurally
    .toStructural(tree)

  type Structurally[A <: Tree] = equality.Structurally[A]
  type Syntactically[A <: Tree] = equality.Syntactically[A]

  implicit final class XtensionTreeEquality[A <: Tree](private val a: A) extends AnyVal {

    @inline
    def isEqual[F[x <: Tree] <: TreeEquality[x]](
        b: A,
    )(implicit conv: Tree => F[Tree], eqEv: Equal[F[Tree]]): Boolean =
      (a eq b) || eqEv.isEqual(conv(a), conv(b))

  }

  implicit class ExtensionReplacers[A](private val a: A) extends AnyVal {
    def withStats(bs: List[Stat])(implicit ev: Replace[A, Stat]): A = ev.replace(a, bs)
    def withMods(bs: List[Mod])(implicit ev: Replace[A, Mod]): A = ev.replace(a, bs)
  }

  implicit class XtensionExtractors[A](private val a: A) extends AnyVal {
    def extract[B](implicit ev: Extract[A, B]): List[B] = ev.extract(a)

    def hasMod(mod: Mod)(implicit ev: Extract[A, Mod]): Boolean = ev.extract(a).exists(_.isEqual(mod))
  }

  implicit class SetEnrichments[A <: Tree](private val set: Set[A]) extends AnyVal {
    def structurally: Set[equality.Structurally[A]] = set.map(equality.Structurally(_))

    def syntactically: Set[equality.Syntactically[A]] = set.map(equality.Syntactically(_))
  }

  implicit final class XtensionTreeOps[A <: Tree](private val a: A) extends AnyVal {
    @inline
    def ancestors: List[Tree] = TreeOps.ancestors(a)

    @inline
    def descendants: List[Tree] = TreeOps.descendants(a)

    @inline
    def foreach(f: Tree => Unit): Unit = TreeOps.foreach(a)(f)

    @inline
    def collectFirst[B](pf: PartialFunction[Tree, B]): Option[B] = TreeOps.collectFirst(a)(pf)

    @inline
    def find(f: Tree => Boolean): Option[Tree] = TreeOps.find(a)(f)

    @inline
    def forall(f: Tree => Boolean): Boolean = TreeOps.forall(a)(f)

    @inline
    def exists(f: Tree => Boolean): Boolean = TreeOps.exists(a)(f)

    @inline
    def contains[F[x <: Tree] <: TreeEquality[x]](
        toFind: Tree,
    )(implicit conv: Tree => F[Tree], eqEv: Equal[F[Tree]]): Boolean = TreeOps.contains(a)(toFind)

  }

}
