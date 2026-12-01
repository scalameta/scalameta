package scala.meta

import scala.language.implicitConversions

object TransverserImplicits {

  // TODO: drop with `TransverserImplicitsImport`
  implicit val transverserImplicitsImport: transversers.TransverserImplicitsImport =
    transversers.TransverserImplicitsImport.instance

  class XtensionCollectionLikeUI(private val self: Tree) extends AnyVal {

    def transform(fn: PartialFunction[Tree, Tree]): Tree = new transversers.Transformer {
      override protected def transformNode(tree: Tree): Tree = fn.applyOrElse(tree, identity[Tree])
    }.transform(self)

    def traverse(f: PartialFunction[Tree, Unit]): Unit = self.dfs(f.applyOrElse(_, (_: Tree) => ()))
    def collect[A](f: PartialFunction[Tree, A]): List[A] = self.dfsCollect(f)
  }

  implicit def XtensionCollectionLikeUIImplicit(self: Tree): XtensionCollectionLikeUI =
    new XtensionCollectionLikeUI(self)

}
