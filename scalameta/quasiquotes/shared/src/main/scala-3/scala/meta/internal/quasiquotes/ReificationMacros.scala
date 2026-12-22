package scala.meta
package internal
package quasiquotes

import org.scalameta.*
import org.scalameta.internal.ScalaCompat.EOL
import scala.meta.internal.parsers.Absolutize.*
import scala.meta.internal.parsers.Messages
import scala.meta.internal.prettyprinters.TokensToString
import scala.meta.internal.trees.*
import scala.meta.parsers.*
import scala.meta.quasiquotes.*
import scala.meta.tokenizers.*
import scala.meta.trees.Origin

import scala.annotation.tailrec
import scala.collection.mutable
import scala.language.implicitConversions
import scala.quoted.*
import scala.runtime.ScalaRunTime

object ReificationMacros {

  def statImpl(using Quotes)(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]) =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.Stat)
      .asExprOf[scala.meta.Tree]

  def termParamImpl(using Quotes)(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]) =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.TermParam)
      .asExprOf[scala.meta.Term.Param]

  def typeImpl(using Quotes)(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]) =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.Type)
      .asExprOf[scala.meta.Type]

  def typeParamImpl(using Quotes)(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]) =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.TypeParam)
      .asExprOf[scala.meta.Type.Param]

  def caseOrPatternImpl(using
      Quotes,
  )(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]): Expr[scala.meta.Tree] =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.CaseOrPattern)
      .asExprOf[scala.meta.Tree]

  def initImpl(using
      Quotes,
  )(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]): Expr[scala.meta.Init] =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.Init)
      .asExprOf[scala.meta.Init]

  def selfImpl(using
      Quotes,
  )(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]): Expr[scala.meta.Self] =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.Self)
      .asExprOf[scala.meta.Self]

  def templateImpl(using
      Quotes,
  )(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]): Expr[scala.meta.Template] =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.Template)
      .asExprOf[scala.meta.Template]

  def modImpl(using
      Quotes,
  )(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]): Expr[scala.meta.Mod] =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.Mod)
      .asExprOf[scala.meta.Mod]

  def enumeratorImpl(using
      Quotes,
  )(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]): Expr[scala.meta.Enumerator] =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.Enumerator)
      .asExprOf[scala.meta.Enumerator]

  def importerImpl(using
      Quotes,
  )(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]): Expr[scala.meta.Importer] =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.Importer)
      .asExprOf[scala.meta.Importer]

  def importeeImpl(using
      Quotes,
  )(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]): Expr[scala.meta.Importee] =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.Importee)
      .asExprOf[scala.meta.Importee]

  def sourceImpl(using
      Quotes,
  )(scExpr: Expr[StringContext], argsExpr: Expr[Seq[Any]]): Expr[scala.meta.Source] =
    new ReificationMacros().expandApply(scExpr, argsExpr, QuasiquoteType.Source)
      .asExprOf[scala.meta.Source]

  def unapplyImpl(using
      Quotes,
  )(scCallExpr: Expr[QuasiquoteUnapply], scrutineeExpr: Expr[Any]): Expr[Any] =
    import quotes.reflect.*
    // match by name: `quasiquotes.Api` and `QuasiquoteImplicits` each define these methods
    val (stringContext, quasiquoteType) = scCallExpr.asTerm.underlyingArgument match
      case Apply(fn, List(sc)) if UnapplyTypes.contains(fn.symbol.name) =>
        (sc.asExprOf[StringContext], UnapplyTypes(fn.symbol.name))
      case _ => report.errorAndAbort("Expected call to quasiquote extension method. ")
    new ReificationMacros().expandUnapply(stringContext, scrutineeExpr, quasiquoteType)

  private val UnapplyTypes = Map(
    "q" -> QuasiquoteType.Stat,
    "param" -> QuasiquoteType.TermParam,
    "t" -> QuasiquoteType.Type,
    "tparam" -> QuasiquoteType.TypeParam,
    "p" -> QuasiquoteType.CaseOrPattern,
    "init" -> QuasiquoteType.Init,
    "self" -> QuasiquoteType.Self,
    "template" -> QuasiquoteType.Template,
    "mod" -> QuasiquoteType.Mod,
    "enumerator" -> QuasiquoteType.Enumerator,
    "importer" -> QuasiquoteType.Importer,
    "importee" -> QuasiquoteType.Importee,
    "source" -> QuasiquoteType.Source,
  )

  private def throwSourceFileError() = // should never be reached
    throw new Exception("Source file contents could not be read while expanding quasiquote")

}

class ReificationMacros(using val internalQuotes: Quotes) extends HasInternalQuotes {
  rei =>

  import scala.meta.inputs.{Position as _, *}
  import scala.meta.{Dialect, Tree as MetaTree}

  import ReificationMacros.*
  import internalQuotes.reflect.*

  type MetaParser = (Input, Dialect) => MetaTree

  private sealed trait Mode {
    def isTerm: Boolean = this.isInstanceOf[Mode.Term]
    def isPattern: Boolean = this.isInstanceOf[Mode.Pattern]

    def hasHoles: Boolean = this match
      case x: Mode.Term => x.holes.nonEmpty
      case x: Mode.Pattern => x.holes.nonEmpty

    def multiline: Boolean
  }

  private object Mode {
    case class Term(multiline: Boolean, holes: List[TermHole]) extends Mode
    case class Pattern(multiline: Boolean, holes: List[PatternHole], unapplySelector: Expr[Any])
        extends Mode
  }

  private case class TermHole(name: String, arg: Term, var reifier: Option[Term])

  private case class PatternHole(
      name: String,
      posStart: Int,
      posEnd: Int,
      tpe: Option[TypeRepr],
      var symbol: Option[Symbol],
      var reifier: Option[Term],
  )

  lazy val ListClass = TypeRepr.of[scala.List]

  def expandUnapply(
      strCtx: Expr[StringContext],
      unapplySelector: Expr[Any],
      qType: QuasiquoteType,
  ): Expr[Any] = {
    given strCtxExpr: Expr[StringContext] = strCtx
    val file = sourceFile()
    val parts = stringParts()
    expand(qType, extractModePattern(file, parts, unapplySelector), metaInput(file, parts.last))
  }

  def expandApply(
      strCtx: Expr[StringContext],
      args: Expr[Seq[Any]],
      qType: QuasiquoteType,
  ): Expr[Any] = {
    given strCtxExpr: Expr[StringContext] = strCtx
    val file = sourceFile()
    expand(qType, extractModeTerm(file, args), metaInput(file, stringParts().last))
  }

  private def expand(qType: QuasiquoteType, mode: Mode, input: Input)(using
      strCtxExpr: Expr[StringContext],
  ) = {
    val (dialect, dialectExpr) = instantiateDialect(mode)
    val parser = instantiateParser(qType)
    val skeleton = parseSkeleton(parser, input, dialect)
    reifySkeleton(skeleton, mode, qType, dialectExpr, input)
  }

  private def sourceFile()(using strCtxExpr: Expr[StringContext]): Input = {
    val reflectInput = strCtxExpr.asTerm.pos.sourceFile
    val content = reflectInput.content.getOrElse(throwSourceFileError())
    Input.VirtualFile(reflectInput.path, content)
  }

  private def stringParts()(using strCtxExpr: Expr[StringContext]): Seq[Expr[String]] = {
    val '{ StringContext(${ Varargs(parts) }*) } = strCtxExpr: @unchecked
    parts
  }

  private def metaInput(file: Input, lastPart: Expr[String])(using
      strCtxExpr: Expr[StringContext],
  ): Input = Input.Slice(file, strCtxExpr.asTerm.pos.start, partEnd(file, lastPart))

  private def partEnd(file: Input, part: Expr[String]): Int = {
    val pos = part.asTerm.pos
    part.value match {
      // `pos.end` may be one character short for each escape
      case Some(x) => StringPart.end(file.text, pos.start, x.length)
      case _ => pos.end
    }
  }

  private def isMultiline(file: Input)(using strCtxExpr: Expr[StringContext]) = {
    val pos = strCtxExpr.asTerm.pos
    val content = file.text
    content(pos.start - 1) == '"' && content(pos.start - 2) == '"'
  }

  private def extractModeTerm(file: Input, argsExpr: Expr[Seq[Any]])(using
      strCtxExpr: Expr[StringContext],
  ): Mode = {
    val Varargs(args) = argsExpr: @unchecked
    val argsIter = args.iterator

    val holes = List.newBuilder[TermHole]
    @tailrec
    def iter(i: Int): Unit = if (argsIter.hasNext) {
      val arg = argsIter.next()
      val name = "quasiquote" + "$hole$" + i
      holes += TermHole(name, arg.asTerm, reifier = None)
      iter(i + 1)
    }
    iter(0)

    Mode.Term(isMultiline(file), holes.result())
  }

  private def extractModePattern(file: Input, parts: Seq[Expr[String]], selectorExpr: Expr[Any])(
      using strCtxExpr: Expr[StringContext],
  ): Mode = {
    val partIter = parts.iterator

    // EXPERIMENT: Workaround mechanism for getting type declarations from unapply pattern.
    // Only works for `val q"${: T}" = (...)`, does nothing for pattern matching cases.
    // Even then, it stops working if macro entry method is a transparent inline method
    // (which we want to have, so for now it's turned off).
    val argTypes: Option[List[TypeRepr]] = None
    // try
    //   Symbol.spliceOwner.owner.owner.owner.tree match
    //     case ValDef(_, tpe, Some(Match(_, List(CaseDef(Unapply(Select(Block(List(typeDef), _), "unapplySeq"), _, _), _, _))))) if typeDef == Symbol.spliceOwner.owner.owner.tree =>
    //       if parts.length > 2 then
    //         tpe.tpe match
    //           case AppliedType(tuple, lst) => Some(lst)
    //       else
    //         Some(List(tpe.tpe))
    //     case _ => None
    // catch
    //   case _ => None

    val holes = List.newBuilder[PatternHole]
    @tailrec
    def iter(i: Int, prevPart: Expr[String]): Unit = if (partIter.hasNext) {
      val part = partIter.next()
      val name = "quasiquote" + "$hole$" + i
      val argType = argTypes.map(_(i))
      holes += PatternHole(name, partEnd(file, prevPart), part.asTerm.pos.start, argType, None, None)
      iter(i + 1, part)
    }
    if (partIter.hasNext) iter(0, partIter.next())

    Mode.Pattern(isMultiline(file), holes.result(), selectorExpr)
  }

  private def instantiateDialect(mode: Mode): (Dialect, Expr[Dialect]) = {
    val dialectExpr = Implicits.search(TypeRepr.of[Dialect]) match
      case x: ImplicitSearchSuccess => x.tree.asExprOf[Dialect]
      case x: ImplicitSearchFailure => report
          .errorAndAbort("ambiguous implicit dialect: " + x.explanation)
    // For now only a predefined set of dialects is supported.
    // See comment in the scala 2 counterpart file.
    val underlyingDialect = {
      def instantiateStandardDialect(sym: Symbol): Option[Dialect] = {
        val dialectsSym = Symbol.classSymbol("scala.meta.dialects.package$").companionModule
        if sym.exists && dialectsSym == sym.owner.companionModule &&
          dialectsSym.declarations.contains(sym) then Dialect.standards.get(sym.name)
        else None
      }

      // allow `scala.meta.dialects.Scala211`
      val standardDialectReference = instantiateStandardDialect(dialectExpr.asTerm.tpe.termSymbol)

      // allow `scala.meta.dialects.current`
      def standardDialectSingleton = dialectExpr.asTerm.tpe match
        case tr: TermRef => // prefix=`scala.meta.Dialect` symbol=`current`
          instantiateStandardDialect(tr.qualifier.memberType(tr.termSymbol).termSymbol)
        case _ => None

      standardDialectReference.orElse(standardDialectSingleton).getOrElse {
        val suggestion =
          s"to fix this, import something from scala.meta.dialects, e.g. scala.meta.dialects.${Dialect.current}"
        val message =
          s"${dialectExpr.show} of type ${dialectExpr.asTerm.tpe.widen.show} is not supported by quasiquotes ($suggestion)"
        report.errorAndAbort(message)
      }
    }
    (
      if (mode.isTerm) underlyingDialect.unquoteTerm(mode.multiline)
      else underlyingDialect.unquotePat(mode.multiline),
      dialectExpr,
    )
  }

  private def instantiateParser(qType: QuasiquoteType): MetaParser = {
    val parserModule = Symbol.classSymbol(qType.parserClass())
    val parsersModuleClass = Class
      .forName("scala.meta.quasiquotes.package$", true, this.getClass.getClassLoader)
    val parsersModule = parsersModuleClass.getField("MODULE$").get(null)
    val parserModuleGetter = parsersModule.getClass.getDeclaredMethod(parserModule.name.toString)
    val parserModuleInstance = parserModuleGetter.invoke(parsersModule)
    val parserMethod = parserModuleInstance.getClass.getDeclaredMethods.find(_.getName == "parse")
      .head
    (input: Input, dialect: Dialect) =>
      try parserMethod.invoke(parserModuleInstance, input, dialect).asInstanceOf[MetaTree]
      catch { case ex: java.lang.reflect.InvocationTargetException => throw ex.getTargetException }
  }

  private def parseSkeleton(parser: MetaParser, input: Input, dialect: Dialect): MetaTree =
    def convertPosition(pos: scala.meta.inputs.Position): Position =
      Position(Position.ofMacroExpansion.sourceFile, pos.start, pos.end)
    try parser(input, dialect)
    catch {
      case TokenizeException(pos, message) => report.errorAndAbort(message, convertPosition(pos))
      case ParseException(pos, message) => report.errorAndAbort(message, convertPosition(pos))
    }

  private def reifySkeleton(
      meta: MetaTree,
      mode: Mode,
      qType: QuasiquoteType,
      dialectExpr: Expr[Dialect],
      input: Input,
  )(using strCtxExpr: Expr[StringContext]): Expr[Any] = {
    val pendingQuasis = mutable.Stack[Quasi]()

    def getValRef[T: Type](name: String)(obj: Expr[T]): (ValDef, Expr[T]) = {
      val tpe = TypeRepr.of[T]
      val sym = Symbol.newVal(Symbol.spliceOwner, name, tpe, Flags.EmptyFlags, Symbol.noSymbol)
      (ValDef(sym, Some(obj.asTerm.changeOwner(sym))), Ref(sym).asExprOf[T])
    }

    val (psourceVal, psourceExpr) = getValRef("psource")('{
      QuasiquoteTokenize
        .parsedSource(${ Expr(TokensToString.quasi(meta.tokens, input)) })(using $dialectExpr)
    })
    // the source of a quasiquote that lifts only its holes stays unused
    def valDefs(body: List[Tree]): List[ValDef] = {
      val reads = new TreeAccumulator[Boolean] {
        def foldTree(found: Boolean, tree: Tree)(owner: Symbol): Boolean = found ||
          tree.symbol == psourceVal.symbol || foldOverTree(found, tree)(owner)
      }
      if (reads.foldTrees(false, body)(Symbol.spliceOwner)) List(psourceVal) else Nil
    }

    object Internal extends TreeLifts(using quotes)(mode.isPattern, dialectExpr) {
      import internalQuotes.reflect.*
      def liftTree(tree: MetaTree): internalQuotes.reflect.Tree = this.liftableSubTree0(tree)
        .asInstanceOf[internalQuotes.reflect.Tree]
      def liftOptionTree[T: Type](maybeTree: Option[MetaTree]): internalQuotes.reflect.Tree =
        maybeTree match {
          case Some(tree: Quasi) => liftHole(tree, optional = true)
          case Some(otherTree) =>
            if mode.isTerm then
              Apply(
                TypeApply(Select.unique('{ scala.Some }.asTerm, "apply"), List(TypeTree.of[T])),
                List(liftTree(otherTree).asInstanceOf[Term]),
              )
            else
              TypedOrTest(
                Unapply(
                  TypeApply(Select.unique(Ref(defn.SomeModule), "unapply"), List(TypeTree.of[T])),
                  Nil,
                  List(liftTree(otherTree)),
                ),
                TypeTree.of[Some[T]],
              )
          case None => '{ scala.None }.asTerm match
              case Inlined(_, _, none) => none
        }
      def liftTrees[T: Type](trees: Seq[MetaTree]): Tree = {
        def liftListHole(quasi: Quasi) = liftHole(quasi, fieldTpe = Some(TypeRepr.of[List[T]]))
        @tailrec
        def loop(trees: Seq[MetaTree], acc: Option[Tree], prefix: List[MetaTree]): Tree =
          trees match {
            case (quasi: Quasi) +: rest if quasi.rank == 1 =>
              acc match {
                case None if prefix.isEmpty => loop(rest, Some(liftListHole(quasi)), Nil)
                case None =>
                  val acc = prefix.foldRight(Option.empty[Tree]) { (curr, acc) =>
                    // Note copied from the Scala 2 counterpart file.
                    // NOTE: We cannot do just q"${liftTree(curr)} +: ${liftQuasi(quasi)}"
                    // because that creates a synthetic temp variable that doesn't make any sense in a pattern.
                    // Neither can we do q"${liftQuasi(quasi)}.+:(${liftTree(curr)})",
                    // because that still wouldn't work in pattern mode.
                    // Finally, we can't do something like q"+:(${liftQuasi(quasi)}, (${liftTree(curr)}))",
                    // because would violate evaluation order guarantees that we must keep.
                    val currElement = liftTree(curr)
                    val alreadyLiftedList = acc.getOrElse(liftListHole(quasi))
                    Some(
                      if (mode.isTerm) Apply(
                        TypeApply(
                          Select.unique(alreadyLiftedList.asInstanceOf[Term], "+:"),
                          List(TypeTree.of[T]),
                        ),
                        List(currElement.asInstanceOf[Term]),
                      )
                      else Unapply(
                        TypeApply(
                          Select.unique('{ +: }.asTerm, "unapply"),
                          List(TypeTree.of[T], TypeTree.of[List], TypeTree.of[List[T]]),
                        ),
                        Nil,
                        List(currElement, alreadyLiftedList),
                      ),
                    )
                  }
                  loop(rest, acc, Nil)
                case Some(x: Term) if mode.isTerm =>
                  Predef.require(prefix.isEmpty && debug(trees, acc, prefix))
                  val tree = Apply(
                    TypeApply(Select.unique(x, "++"), List(TypeTree.of[T])),
                    List(liftQuasi(quasi).asInstanceOf[Term]),
                  )
                  loop(rest, Some(tree), Nil)
                case _ => report
                    .errorAndAbort(Messages.QuasiquoteAdjacentEllipsesInPattern(quasi.rank))
              }
            case other +: rest => acc match
                case None => loop(rest, acc, prefix :+ other)
                case Some(x) =>
                  Predef.require(prefix.isEmpty && debug(trees, acc, prefix))
                  val otherTree = liftTree(other)
                  val tree =
                    if mode.isTerm then
                      Apply(
                        TypeApply(Select.unique(x.asInstanceOf[Term], ":+"), List(TypeTree.of[T])),
                        List(otherTree.asInstanceOf[Term]),
                      )
                    else
                      TypedOrTest(
                        Unapply(
                          TypeApply(
                            Select.unique('{ :+ }.asTerm, "unapply"),
                            List(TypeTree.of[T], TypeTree.of[List], TypeTree.of[List[T]]),
                          ),
                          Nil,
                          List(x, otherTree),
                        ),
                        TypeTree.of[List[Any]],
                      )
                  loop(rest, Some(tree), Nil)
            case _ => acc.getOrElse {
                val args = prefix.map(liftTree(_)).toList
                if mode.isTerm then
                  Select.overloaded(
                    '{ List }.asTerm,
                    "apply",
                    List(TypeRepr.of[T]),
                    args.asInstanceOf[List[Term]],
                  )
                else
                  TypedOrTest(
                    Unapply(
                      TypeApply(Select.unique('{ List }.asTerm, "unapplySeq"), List(TypeTree.of[T])),
                      Nil,
                      args,
                    ),
                    TypeTree.of[List[T]],
                  )
              }
          }
        loop(trees, None, Nil)
      }
      def liftTreess(treess: List[List[MetaTree]]): Tree = {
        val tripleDotQuasis = treess.flatten.collect { case quasi: Quasi if quasi.rank == 2 => quasi }
        if (tripleDotQuasis.isEmpty) {
          val args = treess.map(liftTrees)
          if mode.isTerm then
            Select.overloaded(
              '{ List }.asTerm,
              "apply",
              List(TypeRepr.of[Any]),
              args.asInstanceOf[List[Term]],
            )
          else
            TypedOrTest(
              Unapply(
                TypeApply(Select.unique('{ List }.asTerm, "unapplySeq"), List(TypeTree.of[Any])),
                Nil,
                args,
              ),
              TypeTree.of[List[Any]],
            )
        } else if (tripleDotQuasis.length == 1)
          if (treess.flatten.length == 1) liftQuasi(tripleDotQuasis(0))
          else report.errorAndAbort(
            "implementation restriction: can't mix ...$ with anything else in parameter lists." +
              EOL + "See https://github.com/scalameta/scalameta/issues/406 for details.",
          )
        else report.errorAndAbort(Messages.QuasiquoteAdjacentEllipsesInPattern(2))
      }
      def liftHole(
          quasi: Quasi,
          optional: Boolean = false,
          fieldTpe: Option[TypeRepr] = None,
      ): Tree =
        try {
          pendingQuasis.push(quasi)
          if (quasi.rank == 0) {
            val inferredPt = {
              val unwrappedPt = quasi.pt.wrap(pendingQuasis.map(_.rank).sum).toTpe
              if optional then
                unwrappedPt.asType match
                  case '[t] => rei.internalQuotes.reflect.TypeRepr.of[Option[t]]
              else unwrappedPt
            }
            val lifted = mode match {
              case Mode.Term(_, _) => inferredPt.asType match
                  case '[t] => '{
                      scala.meta.internal.quasiquotes.Lift[t](${ quasi.termHole.arg.asExpr })
                    }.asTerm
              case Mode.Pattern(_, _, _) =>
                // Note copied from the Scala 2 counterpart file.
                // NOTE: Here, we would like to say q"$InternalUnlift[$inferredPt](${quasi.hole.arg})".
                // Unfortunately, the way how patterns work prevents us from having it this easy:
                // 1) unapplications can't have explicitly specified type arguments
                // 2) pattern language is very limited and can't express what we want to express in Unlift
                // Therefore, we're forced to take a two-step unquoting scheme: a) match everything in the corresponding hole,
                // b) call Unlift.unapply as a normal method in the right-hand side part of the pattern matching clause.
                val hole = quasi.patternHole
                // bind a list as the type of its field; the hole can be narrower
                val boundTpe = fieldTpe.getOrElse(inferredPt.asInstanceOf[TypeRepr])
                val symbol = Symbol
                  .newBind(Symbol.spliceOwner, hole.name, Flags.EmptyFlags, boundTpe)
                val reifier = hole.tpe match
                  case Some(tpe) => Select.overloaded(
                      '{ scala.meta.internal.quasiquotes.Unlift }.asTerm,
                      "unapply",
                      List(tpe.asInstanceOf[TypeRepr]),
                      List(Ref(symbol)),
                    )
                  case None => Select.overloaded(
                      '{ scala.meta.internal.quasiquotes.Unlift }.asTerm,
                      "unapply",
                      List(inferredPt.asInstanceOf[TypeRepr]),
                      List(Ref(symbol)),
                    )
                hole.symbol = Some(symbol).asInstanceOf[Option[rei.internalQuotes.reflect.Symbol]]
                hole.reifier = Some(reifier).asInstanceOf[Option[rei.internalQuotes.reflect.Term]]
                Bind(symbol, TypedOrTest(Wildcard(), Inferred(boundTpe)))
            }
            lifted
          } else quasi.tree match {
            case quasi: Quasi if quasi.rank == 0 => liftHole(quasi, fieldTpe = fieldTpe)
            case _ => report.errorAndAbort("complex ellipses are not supported yet")
          }
        } finally pendingQuasis.pop()

      private val liftPartialOrigin: (Int, Int) => Expr[Origin.Partial] =
        if (mode.hasHoles) // direct syntax will not make much sense, need to regenerate
          (beg, end) => '{ Origin.ParsedSpliced($psourceExpr, ${ Expr(beg) }, ${ Expr(end) }) }
        else (beg, end) => '{ Origin.Parsed($psourceExpr, ${ Expr(beg) }, ${ Expr(end) }) }

      def liftOrigin(origin: Origin): internalQuotes.reflect.Tree = origin match {
        case x: Origin.Partial => liftPartialOrigin(x.begTokenIdx, x.endTokenIdx).asTerm
        case _ => report.errorAndAbort("likely missing positions in the parser")
      }

      // Depending on pattern types, this is able to cause some custom errors to be thrown
      // We cannot obtain the types of the pattern in Scala 3 for now
      protected def unquotesName(q: scala.meta.internal.trees.Quasi): Boolean = false
    }

    implicit class XtensionRankedClazz(clazz: Class[?]) {
      def unwrap: Class[?] = if (clazz.isArray) clazz.getComponentType.unwrap else clazz
      def wrap(rank: Int): Class[?] =
        if (rank == 0) clazz else ScalaRunTime.arrayClass(clazz).wrap(rank - 1)
      def toTpe: TypeRepr =
        if (clazz.isArray) clazz.getComponentType.toTpe.asType match
          case '[t] => TypeRepr.of[List[t]]
        else {
          val name = clazz.getName.replace("$", ".")
          TypeIdent(Symbol.classSymbol(name)).tpe
        }
    }
    implicit class XtensionQuasiHole(quasi: scala.meta.internal.trees.Quasi) {
      def termHole: TermHole = {
        val pos = quasi.pos.absolutize
        (mode: @unchecked) match
          case Mode.Term(_, holes) =>
            val maybeHole = holes
              .find(h => pos.start <= h.arg.pos.start && h.arg.pos.start <= pos.end)
            maybeHole.getOrElse {
              val message = "this code path should've been unreachable"
              val relevantValues =
                s"""
                   |quasi = $quasi
                   |quasi.pos.absolutize = ${quasi.pos.absolutize}
                   |holes = $holes
                   |""".stripMargin
              throw new UnreachableError(message + relevantValues)
            }
      }
      def patternHole: PatternHole = {
        val pos = quasi.pos.absolutize
        (mode: @unchecked) match
          case Mode.Pattern(_, holes, _) =>
            val maybeHole = holes.find(h => pos.start <= h.posStart && h.posStart <= pos.end)
            maybeHole.getOrElse {
              val message = "this code path should've been unreachable"
              val relevantValues =
                s"""
                   |quasi = $quasi
                   |quasi.pos.absolutize = ${quasi.pos.absolutize}
                   |holes = $holes
                   |""".stripMargin
              throw new UnreachableError(message + relevantValues)
            }
      }
    }

    mode match {
      case Mode.Term(_, _) =>
        val internalResult = Internal.liftTree(meta).asInstanceOf[Term].asExpr
        if (sys.props("quasiquote.debug") != null) println(internalResult)
        val resType = qType match
          case QuasiquoteType.Stat => TypeRepr.of[scala.meta.Tree]
          case QuasiquoteType.TermParam => TypeRepr.of[scala.meta.Term.Param]
          case QuasiquoteType.Type => TypeRepr.of[scala.meta.Type]
          case QuasiquoteType.TypeParam => TypeRepr.of[scala.meta.Type.Param]
          case QuasiquoteType.CaseOrPattern => TypeRepr.of[scala.meta.Tree]
          case QuasiquoteType.Init => TypeRepr.of[scala.meta.Init]
          case QuasiquoteType.Self => TypeRepr.of[scala.meta.Self]
          case QuasiquoteType.Template => TypeRepr.of[scala.meta.Template]
          case QuasiquoteType.Mod => TypeRepr.of[scala.meta.Mod]
          case QuasiquoteType.Enumerator => TypeRepr.of[scala.meta.Enumerator]
          case QuasiquoteType.Importer => TypeRepr.of[scala.meta.Importer]
          case QuasiquoteType.Importee => TypeRepr.of[scala.meta.Importee]
          case QuasiquoteType.Source => TypeRepr.of[scala.meta.Source]
        resType.asType match
          case '[t] => Block(
              valDefs(List(internalResult.asTerm)),
              '{ scala.meta.internal.quasiquotes.Unlift[t]($internalResult) }.asTerm,
            ).asExprOf[t]

      case Mode.Pattern(_, holes, unapplySelector) =>
        import Internal.internalQuotes.reflect.*

        val pattern = Internal.liftTree(meta)

        val args = holes.map(hole =>
          // a pattern does not lift comments; only an unquote in one lacks a reifier
          hole.reifier.getOrElse(report.errorAndAbort(
            Messages.QuasiquoteUnquoteInPatternComment,
            Position(strCtxExpr.asTerm.pos.sourceFile, hole.posStart, hole.posEnd),
          )).asInstanceOf[Term],
        )
        val argsContents = args.flatMap(
          _.tpe match
            case AppliedType(tpe, content) if tpe =:= TypeRepr.of[Option] => content,
        )
        val lst = Select.overloaded('{ List }.asTerm, "apply", List(TypeRepr.of[Option[Any]]), args)
          .asExprOf[List[Option[Any]]]

        val n = args.length
        val (returned, isBooleanExtractor) =
          if (n == 0)
            // boolean extractor
            ('{ true }, true)
          else if (n == 1)
            // returning Tuple1 requires us to manually unapply later, so we return the raw value instead
            ('{ ${ args.head.asExprOf[Option[Any]] }.get }, false)
          else (
            Select.overloaded(
              Ref(defn.TupleClass(n).companionModule),
              "apply",
              argsContents,
              args.map(arg => '{ ${ arg.asExprOf[Option[Any]] }.get }.asTerm),
            ).asExpr,
            false,
          )
        returned.asTerm.tpe.asType match
          case '[t] =>
            def thenp(using Quotes) =
              if isBooleanExtractor then '{ true }
              else
                '{
                  val tpl = $lst
                  if tpl.toList.forall(_.asInstanceOf[Option[Any]].isDefined) then
                    Some(${ returned.asExprOf[t] })
                  else None
                }
            def elsep(using Quotes) = if (isBooleanExtractor) '{ false } else '{ scala.None }

            def matchp(input: Expr[Any])(using Quotes) = {
              val matchTerm = Match(
                input.asTerm,
                List(CaseDef(pattern, None, thenp.asTerm), CaseDef(Wildcard(), None, elsep.asTerm)),
              )
              if (isBooleanExtractor) matchTerm.asExprOf[Boolean] else matchTerm.asExprOf[Option[t]]
            }

            val valDefsAsStatements =
              valDefs((pattern :: args).asInstanceOf[List[quotes.reflect.Tree]])
                .map(_.asInstanceOf[Internal.internalQuotes.reflect.Statement])
            val internalResult =
              if (isBooleanExtractor) Block(
                valDefsAsStatements,
                '{ ${ matchp(unapplySelector) }.asInstanceOf[Boolean] }.asTerm,
              ).asExprOf[Boolean]
              else Block(
                valDefsAsStatements,
                '{ ${ matchp(unapplySelector) }.asInstanceOf[Option[t]] }.asTerm,
              ).asExprOf[Option[t]]

            if (sys.props("quasiquote.debug") != null) println(internalResult)

            internalResult

    }
  }

}
