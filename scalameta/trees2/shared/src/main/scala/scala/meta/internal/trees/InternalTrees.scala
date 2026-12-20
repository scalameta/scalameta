package scala.meta
package internal
package trees

import scala.meta.inputs.*
import scala.meta.internal.prettyprinters.TreeSyntax
import scala.meta.prettyprinters.{Reprint, Structure, Syntax}
import scala.meta.tokenizers.*
import scala.meta.tokens.*
import scala.meta.tokens.Token.*
import scala.meta.trees.{Error, Origin}

import scala.annotation.{nowarn, tailrec}
import scala.language.implicitConversions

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
  private[meta] final def lastChild: Tree = findLastChild(InternalTree.anyTree)

  /** the last direct child tree which matches predicate, or null */
  private[meta] def findLastChild(pred: Tree => Boolean): Tree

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

object InternalTree extends InternalTreeLowPriority {

  private val anyTree: Tree => Boolean = _ => true

  private[meta] def getOrNull[A >: Null](value: Option[A]): A =
    if (value.isEmpty) null else value.get

  implicit def companionClassifiable[T <: Tree]: CompanionClassifiable[T] = CompanionClassifiable()

  implicit def XtensionClassifiable[T <: Tree](
      self: T,
  ): ClassifierImplicits.XtensionClassifiable[T] = new ClassifierImplicits.XtensionClassifiable(self)

  implicit def XtensionOptionClassifiable[T <: Tree](
      self: Option[T],
  ): ClassifierImplicits.XtensionOptionClassifiable[T] =
    new ClassifierImplicits.XtensionOptionClassifiable(self)

  implicit def companionStyle[T]: CompanionStyle[T] = CompanionStyle()

  implicit def XtensionShow[T](self: T): PrettyprinterImplicits.XtensionShow[T] =
    new PrettyprinterImplicits.XtensionShow(self)

  implicit def XtensionSyntax[T](
      self: T,
  )(implicit style: Syntax[T]): PrettyprinterImplicits.XtensionSyntax[T] =
    new PrettyprinterImplicits.XtensionSyntax(style(self).toString)

  @nowarn("cat=unused-params") // the implicit applies only to a type that has a `Reprint`
  implicit def XtensionReprint[T](self: T)(implicit
      style: Reprint[T],
  ): PrettyprinterImplicits.XtensionReprint[T] = new PrettyprinterImplicits.XtensionReprint(self)

  implicit def XtensionStructure[T](
      self: T,
  )(implicit style: Structure[T]): PrettyprinterImplicits.XtensionStructure[T] =
    new PrettyprinterImplicits.XtensionStructure(style(self).toString)

  implicit class XtensionTreesName(private val self: Name) extends AnyVal {

    /**
     * A `Name` is a definition when it is the `name` of its enclosing `Member` (a binding site,
     * e.g. the `x` in `val x = ...`), as opposed to a reference to some other definition.
     */
    def isDefinition: Boolean = self.parent match {
      case Some(parent: Member) => parent.name == self
      case _ => false
    }

    /**
     * A `Name` is a reference when it is a use of a definition (a call site, e.g. the `y` in
     * `val x = y`) rather than a binding site. Inverse of [[isDefinition]].
     */
    def isReference: Boolean = !isDefinition
  }

  implicit def typeParamClauseToValues(v: Type.ParamClause): List[Type.Param] = v.values

  implicit def typeValuesToParamClauseWithDialect(v: List[Type.Param])(implicit
      dialect: Dialect,
  ): Type.ParamClause = Type.ParamClause(v)

  implicit def termParamClauseToValues(v: Term.ParamClause): List[Term.Param] = v.values

  implicit def termValuesToParamClauseWithDialect(v: List[Term.Param])(implicit
      dialect: Dialect,
  ): Term.ParamClause = Term.ParamClause(v, Term.ParamClause.getMod(v))

  implicit def termListValuesToListParamClauseWithDialect(v: List[List[Term.Param]])(implicit
      dialect: Dialect,
  ): List[Term.ParamClause] = v.map(termValuesToParamClauseWithDialect)

  implicit def typeArgsToValues(v: Type.ArgClause): List[Type] = v.values

  implicit def typeValuesToArgClauseWithDialect(v: List[Type])(implicit
      dialect: Dialect,
  ): Type.ArgClause = Type.ArgClause(v)

  implicit def typeFuncParamsToValues(v: Type.FuncParamClause): List[Type] = v.values

  implicit def typeValuesToFuncParamClauseWithDialect(v: List[Type])(implicit
      dialect: Dialect,
  ): Type.FuncParamClause = Type.FuncParamClause(v)

  implicit def termArgsToValues(v: Term.ArgClause): List[Term] = v.values

  implicit def termValuesToArgClauseWithDialect(v: List[Term])(implicit
      dialect: Dialect,
  ): Term.ArgClause = Term.ArgClause(v, None)

  implicit def termListValuesToListArgClauseWithDialect(v: List[List[Term]])(implicit
      dialect: Dialect,
  ): List[Term.ArgClause] = v.map(termValuesToArgClauseWithDialect)

  implicit def importeesToClauseWithDialect(
      v: List[Importee],
  )(implicit dialect: Dialect): Importee.ClauseLike = v match {
    case x :: Nil => x
    case _ => Importee.Clause(v)
  }

  implicit def patArgsToValues(v: Pat.ArgClause): List[Pat] = v.values

  implicit def patValuesToArgClauseWithDialect(v: List[Pat])(implicit
      dialect: Dialect,
  ): Pat.ArgClause = Pat.ArgClause(v)

  implicit def patListValuesToListArgClauseWithDialect(v: List[List[Pat]])(implicit
      dialect: Dialect,
  ): List[Pat.ArgClause] = v.map(patValuesToArgClauseWithDialect)

  implicit def typeCasesBlockToValues(v: Type.CasesBlock): List[TypeCase] = v.cases

  implicit def typeCaseValuesToCasesBlockWithDialect(v: List[TypeCase])(implicit
      dialect: Dialect,
  ): Type.CasesBlock = Type.CasesBlock(v)

  implicit def casesBlockToValues(v: Term.CasesBlock): List[Case] = v.cases

  implicit def caseValuesToCasesBlockWithDialect(v: List[Case])(implicit
      dialect: Dialect,
  ): Term.CasesBlock = Term.CasesBlock(v)

  implicit def caseValuesToOptionCasesBlockWithDialect(v: List[Case])(implicit
      dialect: Dialect,
  ): Option[Term.CasesBlock] = if (v.isEmpty) None else Some(Term.CasesBlock(v))

  implicit def enumsBlockToValues(v: Term.EnumeratorsBlock): List[Enumerator] = v.enums

  implicit def enumValuesToEnumsBlockWithDialect(v: List[Enumerator])(implicit
      dialect: Dialect,
  ): Term.EnumeratorsBlock = Term.EnumeratorsBlock(v)

  implicit def statsBlockToValues(v: Stat.Block): List[Stat] = v.stats

  implicit def statValuesToStatBlockWithDialect(v: List[Stat])(implicit
      dialect: Dialect,
  ): Stat.Block = Stat.Block(v)

  implicit def statValuesToOptionStatBlockWithDialect(v: List[Stat])(implicit
      dialect: Dialect,
  ): Option[Stat.Block] = if (v.isEmpty) None else Some(Stat.Block(v))

  implicit def pkgBodyToValues(v: Pkg.Body): List[Stat] = v.stats
  implicit def statValuesToPkgBodyWithDialect(v: List[Stat])(implicit dialect: Dialect): Pkg.Body =
    Pkg.Body(v)

  implicit class XtensionTreeLike[T <: Tree](private val self: T) extends AnyVal {

    private[meta] def withOrigin(origin: Origin): T =
      if (self.origin eq Origin.None) {
        self.privateSetOrigin(origin)
        self
      } else self.privateCopyOrigin(origin = origin).asInstanceOf[T]

    private[meta] def withDialectNonRecursiveIfNotSet(implicit dialect: Dialect): T = {
      if (self.origin eq Origin.None) self.privateSetOrigin(Origin.DialectOnly(dialect))
      self
    }

    private[meta] def withOriginRecursive(origin: Origin): T = {
      self.bfs(_.privateSetOrigin(origin))
      self
    }

    def withDialectIfRootAndNotSet(implicit dialect: Dialect): T =
      if (self.parent.nonEmpty) self // must set on root
      else if (self.origin ne Origin.None) self // only if not set
      else withOriginRecursive(Origin.DialectOnly(dialect))

  }

  implicit class XtensionTreeTraversalOps(private val self: Tree) extends AnyVal {

    /**
     * Traverse the tree applying the visitor function.
     * @param f
     *   if function returns false, skip subtree
     */
    def bfsIf(f: Tree => Boolean): Unit = {
      val buf = new collection.mutable.Queue[Tree]
      buf += self
      while (buf.nonEmpty) {
        val elem = buf.dequeue()
        if (f(elem)) elem.foreachChild(buf += _)
      }
    }

    /**
     * Traverse the tree using breadth-first-search applying the predicate function.
     * @param f
     *   if predicate returns true, stop traversing and return the triggering tree
     */
    def bfsFind(f: Tree => Boolean): Option[Tree] = {
      val buf = new collection.mutable.Queue[Tree]
      buf += self
      while (buf.nonEmpty) {
        val elem = buf.dequeue()
        if (f(elem)) return Some(elem)
        elem.foreachChild(buf += _)
      }
      None
    }

    /**
     * Traverse the tree using depth-first-search applying the visitor function.
     * @param f
     *   if function returns false, skip subtree
     */
    def dfsIf(f: Tree => Boolean): Unit = {
      val buf = new java.util.LinkedList[Tree]
      buf.add(self)
      while (!buf.isEmpty) {
        val elem = buf.removeFirst()
        if (f(elem)) elem.foreachChild(buf.listIterator().add)
      }
    }

    /**
     * Traverse the tree using depth-first-search applying the predicate function.
     * @param f
     *   if predicate returns true, stop traversing and return the triggering tree
     */
    def dfsFind(f: Tree => Boolean): Option[Tree] = {
      val buf = new java.util.LinkedList[Tree]
      buf.add(self)
      while (!buf.isEmpty) {
        val elem = buf.removeFirst()
        if (f(elem)) return Some(elem)
        elem.foreachChild(buf.listIterator().add)
      }
      None
    }

    /**
     * Traverse the tree using breadth-first-search applying the visitor function.
     * @param f
     *   if function doesn't match a tree, skip subtree
     */
    def bfsIf(f: PartialFunction[Tree, Unit]): Unit = bfsIf(f.runWith(_ => ()))
    private[meta] def bfsPartial(f: PartialFunction[Tree, Unit]): Unit = bfsIf(f)

    /**
     * Traverse the tree using depth-first-search applying the visitor function.
     * @param f
     *   if function doesn't match a tree, skip subtree
     */
    def dfsIf(f: PartialFunction[Tree, Unit]): Unit = dfsIf(f.runWith(_ => ()))
    private[meta] def dfsPartial(f: PartialFunction[Tree, Unit]): Unit = dfsIf(f)

    /**
     * Traverse the tree using breadth-first-search applying the visitor function.
     */
    def bfs(f: Tree => Unit): Unit = bfsIf { x =>
      f(x)
      true
    }

    /**
     * Traverse the tree using depth-first-search applying the visitor function.
     */
    def dfs(f: Tree => Unit): Unit = dfsIf { x =>
      f(x)
      true
    }

    def bfsExists(f: Tree => Boolean): Boolean = bfsFind(f).isDefined
    def dfsExists(f: Tree => Boolean): Boolean = dfsFind(f).isDefined

    def bfsForall(f: Tree => Boolean): Boolean = !bfsExists(!f(_))
    def dfsForall(f: Tree => Boolean): Boolean = !dfsExists(!f(_))

    def bfsCollectFirst[A](f: PartialFunction[Tree, A]): Option[A] = {
      var res = Option.empty[A]
      bfsFind(f.runWith(x => res = Some(x)))
      res
    }

    def dfsCollectFirst[A](f: PartialFunction[Tree, A]): Option[A] = {
      var res = Option.empty[A]
      dfsFind(f.runWith(x => res = Some(x)))
      res
    }

    def bfsCollect[A](f: Tree => Option[A]): List[A] = {
      val buf = List.newBuilder[A]
      bfs(f(_).foreach(buf.+=))
      buf.result()
    }

    def dfsCollect[A](f: Tree => Option[A]): List[A] = {
      val buf = List.newBuilder[A]
      dfs(f(_).foreach(buf.+=))
      buf.result()
    }

    def bfsCollect[A](f: PartialFunction[Tree, A]): List[A] = bfsCollect(f.lift)
    def dfsCollect[A](f: PartialFunction[Tree, A]): List[A] = dfsCollect(f.lift)

    def bfsCollectEach[A](f: Tree => Iterable[A]): List[A] = {
      val buf = List.newBuilder[A]
      bfs(buf ++= f(_))
      buf.result()
    }

    def dfsCollectEach[A](f: Tree => Iterable[A]): List[A] = {
      val buf = List.newBuilder[A]
      dfs(buf ++= f(_))
      buf.result()
    }

    def bfsCollectEach[A](f: PartialFunction[Tree, Iterable[A]]): List[A] =
      bfsCollectEach(f.applyOrElse(_, (_: Tree) => Nil))
    def dfsCollectEach[A](f: PartialFunction[Tree, Iterable[A]]): List[A] =
      dfsCollectEach(f.applyOrElse(_, (_: Tree) => Nil))

  }

}

private[meta] trait InternalTreeLowPriority {
  implicit def typeValuesToParamClause(v: List[Type.Param]): Type.ParamClause = Type.ParamClause(v)

  implicit def termValuesToParamClause(v: List[Term.Param]): Term.ParamClause = Term
    .ParamClause(v, Term.ParamClause.getMod(v))
  implicit def termListValuesToListParamClause(v: List[List[Term.Param]]): List[Term.ParamClause] =
    v.map(termValuesToParamClause)

  implicit def typeValuesToArgClause(v: List[Type]): Type.ArgClause = Type.ArgClause(v)

  implicit def typeValuesToFuncParamClause(v: List[Type]): Type.FuncParamClause = Type
    .FuncParamClause(v)

  implicit def termValuesToArgClause(v: List[Term]): Term.ArgClause = Term.ArgClause(v, None)
  implicit def termListValuesToListArgClause(v: List[List[Term]]): List[Term.ArgClause] = v
    .map(termValuesToArgClause)

  implicit def patValuesToArgClause(v: List[Pat]): Pat.ArgClause = Pat.ArgClause(v)
  implicit def patListValuesToListArgClause(v: List[List[Pat]]): List[Pat.ArgClause] = v
    .map(patValuesToArgClause)
}

// TODO: drop in a release that breaks binary compatibility
trait InternalTreeXtensions
