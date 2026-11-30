package scala.meta
package internal
package trees

import scala.meta.inputs._
import scala.meta.internal.prettyprinters.TreeSyntax
import scala.meta.tokenizers._
import scala.meta.tokens.Token._
import scala.meta.tokens._
import scala.meta.trees.{Error, Origin}

import scala.annotation.tailrec

// NOTE: Methods that start with "private" are NOT intended to be called outside scala.meta.
// Calling these methods from hosts will compile (because hosts are in meta), but is strongly discouraged.
trait InternalTree extends Product {
  self: Tree =>

  // ==============================================================
  // Pieces of internal state of scala.meta ASTs.
  // Some nodes define all of them as fields, some nodes define only a subset.
  // However, all nodes have corresponding defs to simplify uniform treatment.
  // Everyone except for scala.meta's core should be using "private"-less versions of these methods,
  // because those are only available on appropriate trees.
  // ==============================================================

  private[meta] def privatePrototype: Tree
  def prototype: Option[Tree] = Option(privatePrototype)

  @tailrec
  final def originalPrototype(): Tree = privatePrototype match {
    case null => this
    case x => x.originalPrototype()
  }

  def parent: Option[Tree]
  private[meta] def loadFieldForParent(parent: Tree): Tree
  private[meta] def storeFieldInParent(parent: Tree, destination: String): Tree

  /**
   * Applies `f` to each direct child tree, in field order. Implemented per `@ast` node
   * (allocation-free); `children`/`childrenCount` derive from it.
   */
  def foreachChild(f: Tree => Unit): Unit

  def children: List[Tree] = {
    val buf = List.newBuilder[Tree]
    foreachChild(buf += _)
    buf.result()
  }

  /** the last direct child tree, or null */
  private[meta] def lastChild: Tree

  /** the first direct child tree which matches predicate, or null */
  private[meta] def findChild(pred: Tree => Boolean): Tree
  private[meta] final def hasChild(pred: Tree => Boolean): Boolean = null ne findChild(pred)

  /**
   * Number of direct child trees; implemented per `@ast` node, without the `children` builder.
   */
  def childrenCount: Int

  // NOTE: InternalTree inherits traditional productXXX methods from Product
  // and also adds a new method called productFields.
  // def productPrefix: String
  // def productArity: Int
  // def productElement(n: Int): Any
  // def productIterator: Iterator[Any]
  def productFields: List[String]

  def origin: Origin

  def pos: Position = origin.position
  // Cheap offsets that avoid forcing (allocating) `pos`'s Position.
  def begOffset: Int = origin.begOffset
  def endOffset: Int = origin.endOffset

  private[meta] def begTokenIdx: Int = origin.begTokenIdx
  private[meta] def endTokenIdx: Int = origin.endTokenIdx

  def begComment: Option[Tree.Comments]
  def endComment: Option[Tree.Comments]
  final def hasComments: Boolean = begComment.nonEmpty || endComment.nonEmpty

  private[meta] final def begCommentOrNull: Tree.Comments = InternalTree.getOrNull(begComment)
  private[meta] final def endCommentOrNull: Tree.Comments = InternalTree.getOrNull(endComment)

  private[meta] def privateCopyOrigin(
      origin: Origin,
      begComment: Option[Tree.Comments] = this.begComment,
      endComment: Option[Tree.Comments] = this.endComment,
  ): Tree

  private[meta] def privateSetBegComment(begComment: Option[Tree.Comments]): Unit
  private[meta] def privateSetEndComment(endComment: Option[Tree.Comments]): Unit

  private[meta] final def privateSetBegComment(begComment: Tree.Comments): Unit =
    privateSetBegComment(Option(begComment))
  private[meta] final def privateSetEndComment(endComment: Tree.Comments): Unit =
    privateSetEndComment(Option(endComment))

  private[meta] def privateSetOrigin(
      origin: Origin,
      begComment: Option[Tree.Comments] = this.begComment,
      endComment: Option[Tree.Comments] = this.endComment,
  ): Unit

  private[meta] def privateSetOrigin(tree: Tree): Unit =
    privateSetOrigin(tree.origin, tree.begComment, tree.endComment)

  // ==============================================================
  // Tokens
  // ==============================================================

  @deprecated("dialect is ignored, use parameterless `tokens` method", "4.9.0")
  private[meta] final def tokens(dialect: Dialect): Tokens = tokens

  def tokens: Tokens = tokensOpt.getOrElse(
    throw new Error.MissingDialectException(
      "Tree missing a dialect; update root tree `.withDialectIfRootAndNotSet` first, or call `.tokenizeFor`.",
    ),
  )

  def tokenizeFor(dialect: Dialect): Tokens =
    if (origin.dialectOpt.contains(dialect)) tokensOpt.get else retokenizeFor(dialect)

  private def tokensOpt: Option[Tokens] = origin.tokensOpt.orElse(syntaxTokensOpt)
  private lazy val syntaxTokensOpt: Option[Tokens] = origin.dialectOpt.map(retokenizeFor)

  private[meta] def retokenize(implicit
      tokenize: Tokenize,
      dialect: Dialect,
      tokenizerOptions: TokenizerOptions,
  ): Tokens = retokenizeFor(dialect)

  private[meta] def retokenizeFor(
      dialect: Dialect,
  )(implicit tokenize: Tokenize, tokenizerOptions: TokenizerOptions): Tokens = this match {
    case Lit.String(value) =>
      val input = Input.VirtualFile("<InternalTrees.tokens>", value)
      Tokens(Array(Constant.String(input, dialect, 0, value.length, value)))
    case _ => tokenizerOptions.getTokenize
        .apply(origin.inputOpt.fold(textAsInput)(_.withTokenizerOptions), dialect).get
  }

  private[meta] def textAsInput(implicit
      dialect: Dialect,
      tokenizerOptions: TokenizerOptions,
  ): Input = Input.VirtualFile("<InternalTrees.text>", printSyntaxFor(dialect))
    .withTokenizerOptions(tokenizerOptions)

  // ==============================================================
  // Text or syntax
  // ==============================================================

  def text: String = textOpt.getOrElse(
    throw new Error.MissingDialectException(
      "Tree missing a dialect; update root tree `.withDialectIfRootAndNotSet` first, or call `.printSyntaxFor`.",
    ),
  )

  def printSyntaxFor(dialect: Dialect): String =
    if (origin.dialectOpt.contains(dialect)) textOpt.get else reprintSyntax(dialect)

  private def reprintSyntax(dialect: Dialect): String = TreeSyntax.reprint(this)(dialect).toString

  private def textOpt: Option[String] = origin.textOpt.orElse(syntaxTextOpt)
  private lazy val syntaxTextOpt: Option[String] = origin.dialectOpt.map(reprintSyntax)

}

object InternalTree {
  private[meta] def getOrNull[A >: Null](value: Option[A]): A =
    if (value.isEmpty) null else value.get
}

trait InternalTreeXtensions {

  private[meta] implicit class XtensionOriginTree[T <: Tree](tree: T) {

    def withOrigin(origin: Origin): T =
      if (tree.origin eq Origin.None) {
        tree.privateSetOrigin(origin)
        tree
      } else tree.privateCopyOrigin(origin = origin).asInstanceOf[T]

    def withDialectNonRecursiveIfNotSet(implicit dialect: Dialect): T = {
      if (tree.origin eq Origin.None) tree.privateSetOrigin(Origin.DialectOnly(dialect))
      tree
    }

  }

}
