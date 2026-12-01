package scala.meta
package transversers

import scala.meta.internal.trees.InternalTree

import scala.annotation.nowarn
import scala.language.implicitConversions

// TODO: drop in a release that breaks binary compatibility
private[meta] trait Api extends VersionSpecificApis {

  @deprecated("import scala.meta.TransverserImplicits._", ">4.17.4")
  def XtensionCollectionLikeUI(tree: Tree): XtensionCollectionLikeUI =
    new XtensionCollectionLikeUI(tree)

  class XtensionCollectionLikeUI(self: Tree) {
    private def ops = new TransverserImplicits.XtensionCollectionLikeUI(self)
    // legacy calls
    def transform(fn: PartialFunction[Tree, Tree]): Tree = ops.transform(fn)
    def traverse(f: PartialFunction[Tree, Unit]): Unit = ops.traverse(f)
    def collect[A](f: PartialFunction[Tree, A]): List[A] = ops.collect(f)
  }

  @deprecated("Call the extension method directly", ">4.17.4")
  def XtensionTreeLike[T <: Tree](tree: T): XtensionTreeLike[T] = new XtensionTreeLike(tree)

  class XtensionTreeLike[T <: Tree](self: T) {
    private def ops = new InternalTree.XtensionTreeLike(self)

    private[meta] def withOriginRecursive(origin: trees.Origin): T = ops.withOriginRecursive(origin)

    def withDialectIfRootAndNotSet(implicit dialect: Dialect): T = ops.withDialectIfRootAndNotSet
  }

  @deprecated("Call the extension method directly", ">4.17.4")
  def XtensionTreeTraversalOps(tree: Tree): XtensionTreeTraversalOps =
    new XtensionTreeTraversalOps(tree)

  class XtensionTreeTraversalOps(self: Tree) {

    private def ops = new InternalTree.XtensionTreeTraversalOps(self)
    def bfsIf(f: Tree => Boolean): Unit = ops.bfsIf(f)
    def bfsFind(f: Tree => Boolean): Option[Tree] = ops.bfsFind(f)
    def dfsIf(f: Tree => Boolean): Unit = ops.dfsIf(f)
    def dfsFind(f: Tree => Boolean): Option[Tree] = ops.dfsFind(f)
    def bfsIf(f: PartialFunction[Tree, Unit]): Unit = ops.bfsIf(f)
    private[meta] def bfsPartial(f: PartialFunction[Tree, Unit]): Unit = ops.bfsPartial(f)
    def dfsIf(f: PartialFunction[Tree, Unit]): Unit = ops.dfsIf(f)
    private[meta] def dfsPartial(f: PartialFunction[Tree, Unit]): Unit = ops.dfsPartial(f)
    def bfs(f: Tree => Unit): Unit = ops.bfs(f)
    def dfs(f: Tree => Unit): Unit = ops.dfs(f)
    def bfsExists(f: Tree => Boolean): Boolean = ops.bfsExists(f)
    def dfsExists(f: Tree => Boolean): Boolean = ops.dfsExists(f)
    def bfsForall(f: Tree => Boolean): Boolean = ops.bfsForall(f)
    def dfsForall(f: Tree => Boolean): Boolean = ops.dfsForall(f)
    def bfsCollectFirst[A](f: PartialFunction[Tree, A]): Option[A] = ops.bfsCollectFirst(f)
    def dfsCollectFirst[A](f: PartialFunction[Tree, A]): Option[A] = ops.dfsCollectFirst(f)
    def bfsCollect[A](f: Tree => Option[A]): List[A] = ops.bfsCollect(f)
    def dfsCollect[A](f: Tree => Option[A]): List[A] = ops.dfsCollect(f)
    def bfsCollect[A](f: PartialFunction[Tree, A]): List[A] = ops.bfsCollect(f)
    def dfsCollect[A](f: PartialFunction[Tree, A]): List[A] = ops.dfsCollect(f)
    def bfsCollectEach[A](f: Tree => Iterable[A]): List[A] = ops.bfsCollectEach(f)
    def dfsCollectEach[A](f: Tree => Iterable[A]): List[A] = ops.dfsCollectEach(f)
    def bfsCollectEach[A](f: PartialFunction[Tree, Iterable[A]]): List[A] = ops.bfsCollectEach(f)
    def dfsCollectEach[A](f: PartialFunction[Tree, Iterable[A]]): List[A] = ops.dfsCollectEach(f)

  }

}

// TODO: drop with the classes of its implicits in a release that breaks binary compatibility
private[meta] trait DeprecatedApi {
  this: Api =>

  @deprecated("import scala.meta.TransverserImplicits._", ">4.17.4") @nowarn("msg=never used|unused")
  implicit def XtensionCollectionLikeUIDeprecated(self: Tree)(implicit
      notImported: internal.NotGiven[TransverserImplicitsImport],
  ): XtensionCollectionLikeUI = new XtensionCollectionLikeUI(self)

}

// TODO: drop with the deprecated implicits
/**
 * The deprecated implicit does not apply where `scala.meta.TransverserImplicits._` is imported.
 */
final class TransverserImplicitsImport private ()

object TransverserImplicitsImport {
  private[meta] val instance = new TransverserImplicitsImport
}
