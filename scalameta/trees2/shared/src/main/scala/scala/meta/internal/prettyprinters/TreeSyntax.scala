package scala.meta
package internal
package prettyprinters

import org.scalameta.internal.ScalaCompat.EOL
import scala.meta.TokenImplicits.*
import scala.meta.inputs.Position
import scala.meta.internal.NullableOps.*
import scala.meta.internal.tokens.Chars.*
import scala.meta.internal.trees.*
import scala.meta.prettyprinters.*
import scala.meta.tokens.*
import scala.meta.tokens.Token as T
import scala.meta.trees.Origin

import scala.annotation.tailrec
import scala.collection.mutable.ListBuffer
import scala.reflect.{ClassTag, classTag}

object TreeSyntax {

  import Show.{Meta as M, alt, blank, indent as i, keyword as kw, literal as lit, meta as m,
    newline as n, nosplit as nosp, opt as o, repeat as r, sequence as s, sequenceFiltered as sf,
    spaceOnly as spc, spacei as spi, spacen as spn, wrap as w}

  /** Collects from `iter` up to and including the first element that satisfies `isLast`. */
  private def collect[T](iter: Iterator[T], isLast: T => Boolean)(
      f: T => Show.Result,
  ): Show.Result = {
    val res = List.newBuilder[Show.Result]
    var done = false
    while (!done && iter.hasNext) {
      val elem = iter.next()
      val x = f(elem)
      if (x ne Show.None) res += x
      done = isLast(elem)
    }
    sf(res.result()*)
  }

  private def sequenceWithLast[T](xs: Seq[T])(f: (T, Boolean) => Show.Result): Show.Result = {
    val res = List.newBuilder[Show.Result]
    val iter = xs.iterator
    while (iter.hasNext) {
      val x = f(iter.next(), !iter.hasNext)
      if (x ne Show.None) res += x
    }
    s(res.result()*)
  }

  private sealed trait OperatorState

  private object OperatorState {
    case object Accepted extends OperatorState
    case object Required extends OperatorState
    case object Forbidden extends OperatorState
  }

  private final class SyntaxInstances(comments: Boolean)(implicit dialect: Dialect) {

    val keywords = tokenizers.keywords(dialect)
    import TreeSyntacticGroup.*

    private val escapableSoftKeywords: Map[String, Seq[Class[?]]] = {
      val seq = Seq.newBuilder[(String, Seq[ClassTag[?]])]

      seq += "|" -> Seq(classTag[Pat.ExtractInfix])

      if (dialect.allowExtensionMethods) seq +=
        "extension" -> Seq(classTag[Term.Apply], classTag[Term.ApplyUsing])

      if (dialect.allowInlineMods) seq +=
        "inline" -> Seq(classTag[Term.Apply], classTag[Term.ApplyUsing], classTag[Term.ApplyInfix])

      if (dialect.allowStarWildcardImport) seq += "*" -> Seq(classTag[Importee])
      if (dialect.allowGivenImports) seq += "given" -> Seq(classTag[Importee])
      if (dialect.allowStarAsTypePlaceholder) {
        seq += "*" -> Seq(classTag[Type.ArgClause])
        seq += "-*" -> Seq(classTag[Type.ArgClause])
        seq += "+*" -> Seq(classTag[Type.ArgClause])
      }
      seq += "*" -> Seq(classTag[Term.SelectPostfix])

      if (dialect.allowQuestionMarkAsTypeWildcard) seq += "?" -> Seq(classTag[Type.ArgClause])

      seq.result().groupBy(_._1).map { case (k, vs) =>
        k -> vs.flatMap(_._2).distinct.map(_.runtimeClass)
      }
    }

    def p(og: TreeSyntacticGroup, t: Tree, force: Boolean = false) = parens(og, s(t), force, t)

    private def pOpt(og: TreeSyntacticGroup, t: Option[Tree]) = t match {
      case Some(x) => p(og, x)
      case _ => Show.None
    }

    // the expression goes on after the tree, so a comment that ends its line needs the parens
    private def pContinued(og: TreeSyntacticGroup, t: Tree) = p(og, t, force = forcesParens(t))
    private def forcesParens(t: Tree) = ownEndComments(t)
      .nnHas(c => c.hasBreakAfter || c.hasBreakInside) && sameInParens(t)

    // without parens, parser might treat trailing comments as leading comments of next tree
    private def pBeforeKeyword(og: TypeGroup, t: Type) =
      p(og, t, force = hasDetachedEndComment(t) && sameInParens(t))

    private def pAfterColon(og: TreeSyntacticGroup, t: Tree, okParens: Boolean) = {
      val force = t match {
        case _ if !okParens => false
        case _: Type.ByNameType | _: Type.Repeated => false // does not take parens
        case _ =>
          val begComments = ownBegComments(t)
          (begComments ne null) &&
          (begComments.hasBreakInside ||
            // with fewer braces, a self's type on a deeper line reads back as a colon argument
            dialect.allowFewerBraces && t.parent.is[Self] && begComments.hasBreakAround)
      }
      p(og, t, force = force)
    }

    private def parens(
        og: TreeSyntacticGroup,
        res: Show.Result,
        force: Boolean = false,
        tree: Tree = null,
    ) = res match {
      case x: Show.Meta =>
        val needParens = force ||
          (x.data match {
            // if parens change the tree, the source has none; the grammar allows the tree bare
            case ig: TreeSyntacticGroup => groupNeedsParens(og, ig) &&
              ((tree eq null) || sameInParens(tree))
            case _ => false
          })
        w("(", x, ")", needParens)
      case res => res
    }

    def guessIsBackquoted(t: Name): Boolean = {
      def cantBeWrittenWithoutBackquotes(t: Name): Boolean = {
        // These rules are transcribed from
        // https://github.com/scala/scala/blob/2.13.x/spec/01-lexical-syntax.md#lexical-syntax
        def lexicalDigit(codepoint: Int): Boolean = '0' <= codepoint && codepoint <= '9'
        def lexicalAlnum(codepoint: Int): Boolean = isNameStart(codepoint) || codepoint == '$' ||
          lexicalDigit(codepoint)

        def validPlainid(string: String): Boolean = {
          import OperatorState.*
          var state: OperatorState = Accepted
          var offset = 0
          while (offset < string.length) {
            val next = string.codePointAt(offset)
            state =
              if ((state eq Forbidden) && next == '_') Accepted
              else if ((state ne Forbidden) && isOperatorPart(next)) Required
              else if ((state ne Required) && lexicalAlnum(next)) Forbidden
              else return false
            offset += Character.charCount(next)
          }

          true
        }

        @tailrec
        def withinMacroQuote(tree: Tree): Boolean = tree.parent match {
          case Some(_: Term.QuotedMacroExpr) => true
          case Some(p: Stat) => withinMacroQuote(p)
          case _ => false
        }

        val name = t.value
        name.nonEmpty &&
        (keywords.contains(name) || name.contains("//") || name.contains("/*") ||
          name.contains("*/") || !validPlainid(name) || {
            val ch = name.codePointAt(0)
            lexicalDigit(ch) ||
            ch == '$' && dialect.allowSpliceAndQuote && name.length > 1 && withinMacroQuote(t)
          })
      }
      def thisLocationAlsoAcceptsPatVars(p: Tree): Boolean = p match {
        case _: Pat.Bind | _: Pat.Alternative | _: Pat.Tuple => true
        case p: Pat.ArgClause => p.values.contains(t)
        case p: Pat.ExtractInfix => p.lhs eq t
        case p: Pat.Interpolate => p.args.contains(t)
        case p: Case => p.pat eq t
        case p: Defn.Val => p.pats.contains(t)
        case p: Defn.Var => p.pats.contains(t)
        case p: Enumerator.Assign => p.pat eq t
        case _ => false
      }
      @tailrec
      def thisLocationAlsoAcceptsTypeVars(p: Tree): Boolean = p match {
        case _: Type.Var | _: Pat.Typed => false
        case _: Pat => true
        case p @ (_: Type | _: Type.ArgClause) => p.parent match {
            case Some(pp) => thisLocationAlsoAcceptsTypeVars(pp)
            case _ => false
          }
        case _ => false
      }
      /* Soft keywords might need to be written with backquotes in some places.
       * Previously used match clause fails due to:
       * https://github.com/scala-native/scala-native/issues/2187
       * instead we went with if clause to work around the issue.
       */
      def isEscapableSoftKeyword(t: Name, parent: Tree): Boolean =
        escapableSoftKeywords.get(t.value) match {
          case Some(classes) => classes.exists(_.isInstance(parent))
          case _ => false
        }

      def isAmbiguousInParent(t: Tree)(parent: Tree): Boolean = t match {
        case t: Name =>
          def patVarIsOk = t match {
            case _: Term => thisLocationAlsoAcceptsPatVars(parent)
            case _: Type => thisLocationAlsoAcceptsTypeVars(parent)
            case _ => false
          }
          t.value.isEmpty || t.value.head.isLower && patVarIsOk || isEscapableSoftKeyword(t, parent)
        case _ => false
      }
      cantBeWrittenWithoutBackquotes(t) || knownParent(t).nnHas(isAmbiguousInParent(t))
    }

    def guessHasExpr(t: Term.Return): Boolean = t.expr match {
      case _: Lit.Unit => false
      case _ => true
    }

    def guessHasElsep(t: Term.If): Boolean = t.elsep match {
      case _: Lit.Unit => false
      case _ => true
    }

    def guessHasBraces(t: Pkg): Boolean = {
      @tailrec
      def isOnlyChildOfOnlyChild(t: Tree): Boolean = t.parent match {
        case Some(p: Pkg.Body) => p.stats.lengthCompare(1) == 0 && isOnlyChildOfOnlyChild(p)
        case Some(p: Pkg) => isOnlyChildOfOnlyChild(p)
        case Some(p: Source) => p.stats.lengthCompare(1) == 0
        case _ => true
      }
      t.body.is[Quasi] ||
      hasComments(t.body) && (t.body.stats.nonEmpty || endCommentsInside(t.body)) ||
      !isOnlyChildOfOnlyChild(t)
    }

    def guessNeedsLineSepBeforeLeftDelim(t: Tree, delim: Char): Boolean = t match {
      // a brace after a type, on the next line, refines it even in a dialect with indentation
      case _: Decl.Val | _: Decl.Var | _: Decl.Def | _: Defn.Type => true
      // a brace after `new`, on the next line, opens its template body in every dialect
      case _: Term.New => !dialect.allowSignificantIndentation || delim == '{'
      case _: Term.Ref | _: Member.Apply | _: Term.Ascribe | _: Term.Tuple | _: Term.Interpolate |
          _: Term.Xml | _: Term.Placeholder | _: Lit => !dialect.allowSignificantIndentation
      // if lambda prints in parentheses, without a blank a next `{` would read as an argument
      case _: Term.FunctionLike => !dialect.allowSignificantIndentation
      case t: Stat.WithTemplate => isQuasiOr(t.templ)(x =>
          x.stats.isEmpty && x.body.selfOpt.forall(y => !y.is[Quasi] && y.isEmpty),
        )
      case _: Term.ApplyInfix => true
      case t: Quasi => delim == '{' && t.rank == 0 && !dialect.allowSignificantIndentation
      case _ => false
    }

    /** The body that ends the tree, such as the one of `while`, `else` or `return`, or null. */
    private def lastBody(t: Tree): Tree = t match {
      case _: Term.Do => null
      case t: Tree.WithBody => t.body
      case t: Term.AnonymousFunction => t.body
      case t: Term.Return => t.expr
      case t: Term.Throw => t.expr
      case t: Term.If => if (guessHasElsep(t)) t.elsep else t.thenp
      case t: Term.TryClause => t.lastChild
      case _ => null
    }

    /** True if `cond` is true for `t`, or for any of the bodies that it ends in. */
    @tailrec
    private def existsAtEnd(t: Tree)(cond: Tree => Boolean): Boolean =
      (t ne null) && (cond(t) || existsAtEnd(lastBody(t))(cond))

    /** True if parens around the tree would make it a named tuple. */
    private def mustUseBracesNotParens(t: Tree): Boolean = dialect.allowNamedTuples &&
      t.is[Term.Assign]

    private val isIfWithoutElse: Tree => Boolean = {
      case t: Term.If => !guessHasElsep(t)
      case _ => false
    }

    private val isBareTry: Tree => Boolean = {
      case t: Term.TryClause => t.catchClause.isEmpty && t.finallyp.isEmpty
      case _ => false
    }

    private val isTryWithoutFinally: Tree => Boolean = {
      case t: Term.TryClause => t.finallyp.isEmpty
      case _ => false
    }

    // the tree that ends the statement, past the bodies and operands that end it
    @tailrec
    private def lastExpr(t: Tree): Tree = t match {
      case t: Term.ApplyUnary => lastExpr(t.arg)
      case _: Decl.Val | _: Decl.Var | _: Decl.Def | _: Defn.Type => t
      case t: Term.ApplyInfix =>
        val arg = onlyArg(t.argClause)
        if (arg eq null) t else lastExpr(arg)
      case t: Enumerator.Guard => lastExpr(t.cond)
      case t =>
        val body = lastBody(t)
        if (body eq null) t else lastExpr(body)
    }

    // the parser would read a token after the text as the operand of its postfix operator
    private def endsWithPostfix(t: Tree): Boolean = lastExpr(t) match {
      case x: Term.SelectPostfix =>
        @tailrec
        def isBare(tree: Tree): Boolean = (tree eq t) ||
          (tree.parentOrNull match {
            case _: Term.ArgClause | _: Term.ApplyUnary => false
            case p => isBare(p)
          })
        isBare(x)
      case _ => false
    }

    // Branches
    private def showTree(t: Tree): Show.Result = t match {
      // Bottom
      case t: Quasi =>
        if (null eq dialect.unquoteParentDialect)
          throw new UnsupportedOperationException(s"$dialect doesn't support unquoting")
        if (t.tree.is[Quasi]) printEllipsis(t) else printUnquote(t)

      // Name
      case _: Name.This => s("this")
      case _: Name.Anonymous => s()
      case _: Name.Placeholder => s("_")
      case _: Term.Anonymous => s("")
      case t: Name.Indeterminate => printMaybeBackquoted(t)

      // Term
      case t: Term.This => new M(Path) {
          def render = s(w(t.qual, "."), kw("this"))
        }
      case t: Term.Super => new M(Path) {
          def render = s(w(t.thisp, "."), kw("super"), w("[", t.superp, "]"))
        }
      case t: Term.Name => m(Path, printMaybeBackquoted(t))
      case t: Term.CapSetName => m(Path, s(printMaybeBackquoted(t), "^"))
      case t: Term.Select => new M(Path) {
          def render = s(printSelectLhs(t.qual), beforeKeyword(t.name, "."))
        }
      case t: Term.SelectPostfix => new M(PostfixExpr) {
          def render = {
            val (sep, backquoteExpr) = t.qual match {
              case q: Term.Name // if it looks like a leading infix, don't use space
                  if dialect.allowInfixOperatorAfterNL &&
                    q.value.isIdentSymbolicNonBackquotedInfixOperator =>
                "" -> mayBeSymbolicOp(t.name)
              case _ => " " -> false
            }
            s(printSelectLhs(t.qual, backquote = backquoteExpr), sep, t.name)
          }
        }
      case t: Term.Interpolate => new M(SimpleExpr1) {
          def render = printInterpolate(t.prefix, t.parts, t.args)(printInterpolateArg)
        }
      case t: Term.Xml => new M(SimpleExpr1) {
          def render = {
            if (!dialect.allowXmlLiterals)
              throw new UnsupportedOperationException(s"$dialect doesn't support xml literals")
            val partsIter = t.parts.iterator.map { case Lit.String(part) => part }
            val partsArgs = printPartsArgs(partsIter, t.args, "xml literal")(printBracedTerm)
            partsArgs
          }
        }

      case t: Term.ArgClause => t.parent match {
          // an infix argument drops its parentheses unless its kind or its modifier needs them
          case Some(ai: Term.ApplyInfix) if (t.values match {
                case _ if t.mod.isDefined => false
                case head :: Nil => head match {
                    case _: Lit.Unit => false
                    case _: Lit | _: Term.Ref | _: Term.Function | _: Term.Apply |
                        _: Term.Placeholder | _: Term.MatchLike | _: Term.ApplyInfix |
                        _: Term.MacroLike | _: Term.If => !hasBlankComments(head)
                    // more parentheses would bind the placeholder
                    case x: Term.Tuple => PlaceholderChecks.hasPlaceholder(x, includeArg = false)
                    case _ => false
                  }
                case _ => false
              }) => p(new InfixExpr(ai), t.values.head)
          case _ if t.isEmpty => nosp(emptyBlock(t, comments, "(", ")"))
          case _ => delimited(t, "(", t.values, ")", o(t.mod, " "), nosplit = true)(showTree)
        }
      case t: Term.Apply =>
        val cond = hasBlankInsideBegComments(t.argClause) && sameInParens(t)
        val owned = ownParens(t, t.fun, cond)
        new M(SimpleExpr1) {
          def render = {
            val res = s(pContinued(SimpleExpr1, t.fun), printApplyArgs(t.argClause, " "))
            inParens(res, cond, owned)
          }
        }
      case t: Term.ApplyUsing => new M(SimpleExpr1) {
          def render = {
            val args = s("(", kw("using"), " ", rsep(t.argClause.values), ")")
            s(pContinued(SimpleExpr1, t.fun), nosp(withComments(t.argClause)(args)))
          }
        }
      case t: Term.ApplyType => new M(SimpleExpr1) {
          def render = s(pContinued(SimpleExpr, t.fun), t.targClause)
        }
      case t: Term.ApplyInfix => printInfix(t, new InfixExpr(t), SimpleExpr1)
      case t: Term.ApplyUnary => new M(PrefixExpr) {
          def render = {
            val needSpace = !t.op.value.lastOption.forall(isOperatorPart)
            val arg = p(SimpleExpr, t.arg)
            val needParens = t.arg match {
              case _: Lit.Unit => false
              // the parser reads an operator and the literal after it as one literal
              case _: Lit => true
              // a minus joins a number, and operator characters join the operator
              case _ =>
                val elem = Show.firstSyntaxElem(arg)
                (elem ne null) && {
                  val c = elem.codePointAt(0)
                  isOperatorPart(c) || t.op.value == "-" && (c == '.' || Character.isDigit(c))
                }
            }
            s(w(t.op, " ", needSpace), w("(", arg, ")", needParens))
          }
        }
      case t: Term.Assign => new M(Expr1) {
          def render = s(p(SimpleExpr1, t.lhs), " ", kw("="), " ", p(Expr, t.rhs))
        }
      case t: Term.Return => new M(Expr1) {
          def render = s(kw("return"), if (guessHasExpr(t)) s(" ", p(Expr, t.expr)) else s())
        }
      case t: Term.Throw => new M(Expr1) {
          def render = s(kw("throw"), " ", p(Expr, t.expr))
        }
      case t: Term.Ascribe => new M(Expr1) {
          def render = s(p(PostfixExpr, t.expr), printColonType(t.tpe, AnyInfixTyp))
        }
      case t: Term.Annotate => new M(Expr1) {
          def render = s(p(PostfixExpr, t.expr), kw(":"), " ", t.annots)
        }
      case t: Term.Tuple => new M(SimpleExpr1) {
          def render = delimited(t, "(", t.args, ")")(showTree)
        }
      case t: Term.Block =>
        def block(pre: Show.Result, x: Show.Result) = s("{", w(" ", pre), x, n("}"))
        def bare(stats: List[Stat]) = printStats(stats, indent = false)
        def plain(stats: List[Stat]) = // a commented block must keep its braces for idempotency
          if (!hasComments(t) && isCaseBody(t) && !stats.onlyOrNull.is[Quasi]) bare(stats)
          else new M(SimpleExpr) {
            def render = printBlock(t, stats)
          }
        t.stats match {
          case stats @ (f: Term.Function) :: Nil => f.body match {
              // a body of one statement keeps its braces: after `x =>`, one statement is no block
              case body: Term.Block if body.stats.lengthCompare(1) != 0 =>
                new M(SimpleExpr) {
                  def render = {
                    val pre = s(f.paramClause, " =>")
                    body.stats match {
                      case Nil => block(withComments(f)(pre), s()) // else the comments are lost
                      case x => block(withComments(f)(s(pre, i(withComments(body)(bare(x))))), s())
                    }
                  }
                }
              case _ => plain(stats)
            }
          case stats => plain(stats)
        }
      case t: Term.If => new M(Expr1) {
          def render = {
            val hasElsep = guessHasElsep(t)
            val needParens = hasElsep && existsAtEnd(t.thenp)(isIfWithoutElse)
            val showThen =
              if (needParens && mustUseBracesNotParens(t.thenp)) s("{", i(t.thenp), n("}"))
              else p(Expr, t.thenp, force = needParens)
            val showElse = if (!hasElsep) s() else beforeKeyword(t.elsep, "else", p(Expr, t.elsep))
            breakBeforeKeywords(t, printMods(t), kw("if"), " (", t.cond, ") ", showThen)(showElse)
          }
        }
      case t: Term.SelectMatch if dialect.allowMatchAsOperator =>
        val mods = t.mods
        val pref = if (mods.isEmpty) Path else Expr1
        new M(pref) {
          def render = {
            val casesBlock = beforeKeyword(t.casesBlock, ".match")
            s(printMods(mods), printSelectLhs(t.expr), casesBlock)
          }
        }
      case t: Term.MatchLike => new M(Expr1) {
          def render = {
            val casesBlock = beforeKeyword(t.casesBlock, "match")
            s(printMods(t.mods), p(PostfixExpr, t.expr), casesBlock)
          }
        }
      case t: Term.TryClause => new M(Expr1) {
          def render = {
            val showExpr = p(Expr, t.expr)
            val showCatch = t.catchClause.fold(s()) { x =>
              val needParens = t.finallyp.isDefined && existsAtEnd(x)(isTryWithoutFinally)
              beforeKeyword(x, "catch", p(Expr, x, force = needParens))
            }
            val showFinally = t.finallyp.fold(s())(beforeKeyword(_, "finally"))
            val notBareTry = !showCatch.isEmpty || !showFinally.isEmpty
            def isOpenTry = if (showCatch.isEmpty) isTryWithoutFinally else isBareTry
            val needParensAroundExpr = t.expr match {
              // a body on lines of its own, then a detached comment: scala 3 would read a block
              case e // need parens for comments
                  if comments && notBareTry && e.begComment.hasBreakBeforeOrAfter &&
                    hasDetachedEndComment(e) => true
              case e => notBareTry && existsAtEnd(e)(isOpenTry)
            }
            val showTry =
              if (!needParensAroundExpr) showExpr
              else if (mustUseBracesNotParens(t.expr)) s("{", i(showExpr), n("}"))
              else s("(", i(showExpr), n(")"))
            breakBeforeKeywords(t, kw("try"), " ", showTry)(showCatch, showFinally)
          }
        }
      case t: Term.AnonymousFunction =>
        if (t.parent.is[Term.Repeated]) s(t.body) else m(Expr, s(t.body))
      case t: Term.FunctionTerm => new M(Expr) {
          def render = {
            val arrow = t match {
              case _: Term.Function => "=>"
              case _: Term.ContextFunction => "?=>"
            }
            s(t.paramClause, " ", kw(arrow), " ", p(Expr, t.body))
          }
        }
      case t: Term.PolyFunction => new M(Expr) {
          def render = s(t.tparamClause, " ", kw("=>"), " ", p(Expr, t.body))
        }
      case t: Term.QuotedMacroType => s("'[ ", p(Typ, t.tpe), spn("]"))
      case t: Term.QuotedMacroExpr => printMacroExprBody(t.body, "'")
      case t: Term.SplicedMacroExpr => printMacroExprBody(t.body, "$")
      case t: Term.SplicedMacroPat => s("${ ", t.pat, spn("}"))
      case t: Pat.Macro => new M(SimplePattern) {
          def render = s(t.body)
        }
      case t: Type.Macro => new M(SimpleTyp) {
          def render = s(t.body)
        }
      case t: Term.PartialFunction => new M(SimpleExpr) {
          def render = s("{", t.cases, n("}"))
        }
      case t: Term.While => new M(Expr1) {
          def render = s(kw("while"), " (", t.expr, ") ", p(Expr, t.body))
        }
      case t: Term.Do => new M(Expr1) {
          def render = {
            val cond = beforeKeyword(t.expr, "while", t.expr, wrapPre = "(", wrapPost = ")")
            val body = p(Expr, t.body, force = endsWithPostfix(t.body))
            breakBeforeKeywords(t, kw("do"), " ", body)(cond)
          }
        }
      case t: Term.For => new M(Expr1) {
          def render = {
            // a comment after the enumerators would end them: a commented body starts a line
            val body = if (comments && t.body.begComment.isDefined) i(t.body) else s(" ", t.body)
            s(kw("for"), " ", t.enumsBlock, body)
          }
        }
      case t: Term.ForYield => new M(Expr1) {
          def render =
            breakBeforeKeywords(t, kw("for"), " ", t.enumsBlock)(beforeKeyword(t.body, "yield"))
        }
      // enumerators with comments print one per line, in braces
      case t: Term.EnumeratorsBlock =>
        val enums = t.enums
        // a line break inside parens would end an enumerator
        val useBraces = hasComments(enums) || hasMultilineComments(enums*)
        if (useBraces) {
          // after a postfix operator, the parser reads a next line without `case` as its operand
          val lines = List.newBuilder[Show.Result]
          @tailrec
          def iter(enums: List[Enumerator]): Unit = enums match {
            case head :: rest =>
              val blankAfter = rest.nonEmpty && !rest.head.is[Enumerator.CaseGenerator] &&
                endsWithPostfix(head)
              lines += i(withComments(head, blankAfter = blankAfter)(showTree(head)))
              if (blankAfter) lines += blank()
              iter(rest)
            case _ =>
          }
          lines += "{"
          iter(enums)
          lines += n("}")
          Show.Sequence(lines.result()*)
        } else s("(", rsep(enums, ";"), ")")
      case t: Term.New => new M(SimpleExpr) {
          def render = s(kw("new"), " ", t.init)
        }
      case t: Term.EndMarker => s(kw("end"), " ", withComments(t.name)(printBareName(t.name)))
      case t: Term.NewAnonymous =>
        val blank = hasBlankInsideBegComments(t.templ.body) ||
          hasBlankInsideEndComments(t.templ.inits)
        val owned = ownParens(t, t.templ, blank)
        new M(SimpleExpr) {
          def render = {
            val res = s(kw("new"), " ", alt(t.templ, "{}"))
            inParens(res, blank, owned)
          }
        }
      case _: Term.Placeholder => m(SimpleExpr1, kw("_"))
      case t: Term.Eta => new M(PostfixExpr) {
          def render = s(pContinued(SimpleExpr1, t.expr), " ", kw("_"))
        }
      case t: Term.Repeated =>
        val varargs = if (dialect.allowPostfixStarVarargSplices) kw("*") else nosp(kw(": _*"))
        s(p(PostfixExpr, t.expr), varargs)
      case t: Term.Param =>
        // NOTE: `implicit/using` in parameters is skipped as it applies to whole list
        printParam(t)
      case t: Term.ParamClause =>
        val v = t.values
        if (v.isEmpty) emptyBlock(t, comments, "(", ")")
        else {
          val modOpt = t.mod
          val useParens = v match {
            case head :: Nil =>
              if (t.parent.is[Term]) modOpt match {
                case Some(mod) => !mod.is[Mod.Implicit]
                case _ => !head.is[Quasi] && head.decltpe.isDefined
              }
              // in parentheses, the parser would read an unquoted type as a parameter
              else if (!head.is[Quasi] && head.decltpe.is[Quasi]) head.mods.nonEmpty ||
              !head.isNameAnonymous
              else true
            case _ => true
          }
          val mod = o(modOpt, " ")
          if (useParens) delimited(t, "(", v, ")", mod)(printParam(_, mod.isEmpty))
          else s(mod, rsepWith(v)(printParam(_, mod.isEmpty)))
        }

      // Type
      case _: Type.AnonymousName => m(Path, s(""))
      case t: Type.Name => m(Path, printMaybeBackquoted(t))
      case t: Type.CapSetName => m(Path, s(printMaybeBackquoted(t), "^"))
      case t: Type.Select => new M(SimpleTyp) {
          def render = s(t.qual, kw("."), t.name)
        }
      case t: Type.Project => new M(SimpleTyp) {
          def render = s(p(SimpleTyp, t.qual), nosp(s(kw("#"), t.name)))
        }
      case t: Type.Singleton => new M(SimpleTyp) {
          def render = s(p(SimpleExpr1, t.ref), ".", kw("type"))
        }
      case t: Type.ArgClause =>
        def arg(x: Type) = parens(Typ, showTree(x))
        if (t.isEmpty) s() else delimited(t, "[", t.values, "]", nosplit = true)(arg)
      case t: Type.Apply => new M(SimpleTyp) {
          def render = s(p(SimpleTyp, t.tpe), t.argClause)
        }
      case t: Type.ApplyInfix => printInfix(t, new InfixTyp(t), SimpleTyp)
      case t: Type.FuncParamClause => t.values match {
          case arg :: Nil if ((arg match {
                case t: Type.AnonymousLambda => t.tpe
                case t => t
              }) match {
                case _: Type.Tuple | _: Type.FunctionLikeType | _: Type.FunctionParamOrArg |
                    _: Type.PolyFunction => false
                case _ => true
              }) => p(AnyInfixTyp, arg)
          case args => delimited(t, "(", args, ")")(showTree)
        }
      case t: Type.Function => printFunctionType(t, "=>")
      case t: Type.ContextFunction => printFunctionType(t, "?=>")
      case t: Type.PureFunction => printFunctionType(t, Token.pureFunctionArrow)
      case t: Type.PureContextFunction => printFunctionType(t, Token.pureContextFunctionArrow)
      case t: Type.Tuple => new M(SimpleTyp) {
          def render = delimited(t, "(", t.args, ")")(showTree)
        }
      case t: Type.With => new M(WithTyp) {
          def render = s(pBeforeKeyword(WithTyp, t.lhs), " with ", p(WithTyp, t.rhs))
        }
      case t: Type.And => s(Type.ApplyInfix(t.lhs, Type.Name("&"), t.rhs))
      case t: Type.Or => s(Type.ApplyInfix(t.lhs, Type.Name("|"), t.rhs))
      case t: Type.Refine =>
        // a blank line between the type and the body would end the refinement
        val blank = t.tpe match {
          // in delimiters, or if parens move comments, only a blank line in a comment counts
          case Some(tpe) => (hasBlankBegComments(t.body) || hasBlankNotBeforeEndComments(tpe)) &&
            (nlEndsStatIn(t) && !parensMoveComments(t) || hasBlankInsideBegComments(t.body) ||
              hasBlankInsideEndComments(tpe))
          case None => hasBlankInsideBegComments(t.body)
        }
        val owned = ownParens(t, t.tpe.getOrElse(t.body), blank)
        new M(RefineTyp) {
          def render = {
            val res = s(t.tpe.fold(s(""))(tpe => s(p(WithTyp, tpe), " ")), t.body)
            inParens(res, blank, owned)
          }
        }
      case t: Type.Existential => new M(Typ) {
          def render = s(pBeforeKeyword(AnyInfixTyp, t.tpe), " ", kw("forSome"), " ", t.body)
        }
      case t: Type.Annotate => new M(AnnotTyp) {
          def render = s(p(SimpleTyp, t.tpe), " ", t.annots)
        }
      case t: Type.Lambda => new M(Typ) {
          def render = s(t.tparamClause, " ", kw("=>>"), " ", p(Typ, t.tpe))
        }
      case t: Type.PolyFunction => new M(Typ) {
          def render = s(t.tparamClause, " ", kw("=>"), " ", p(Typ, t.tpe))
        }
      case t: Type.Match => new M(Typ) {
          def render = {
            val cases = withComments(t.casesBlock)(s("{", t.cases, n("}")))
            s(pBeforeKeyword(AnyInfixTyp, t.tpe), " ", kw("match"), " ", cases)
          }
        }
      case t: Type.AnonymousLambda =>
        if (t.tpe.is[Type.FunctionLikeType]) m(SimpleTyp, s("(", t.tpe, ")"))
        else m(AnyInfixTyp, s(t.tpe))
      case t: Type.AnonymousParam => new M(SimpleTyp) {
          def render = {
            val useStar = dialect.allowStarAsTypePlaceholder &&
              t.origin.tokensOpt.forall(!_.lastOption.is[Token.Underscore])
            val ph = if (useStar) "*" else "_"
            s(o(t.variant), ph)
          }
        }
      case t: Type.Wildcard => new M(SimpleTyp) {
          def render = {
            /* In order not to break existing tools `.syntax` should still return
             * `_` instead `?` unless specifically used.
             */
            def questionMarkNeeded = t.origin.tokensOpt
              .fold(isTypeCasePat(t))(!_.headOption.is[Token.Underscore])
            val useQM = dialect.allowQuestionMarkAsTypeWildcard &&
              (dialect.allowUnderscoreAsTypePlaceholder || questionMarkNeeded)
            s(kw(if (useQM) "?" else "_"), spn(t.bounds))
          }
        }
      case _: Type.PatWildcard => m(SimpleTyp, kw("_"))
      case t: Type.Placeholder => new M(SimpleTyp) {
          def render = {
            /* In order not to break existing tools `.syntax` should still return
             * `_` instead `?` unless specifically used.
             */
            def questionMarkUsed = t.origin.tokensOpt.exists(!_.exists(_.is[Token.Underscore]))
            val useQM = dialect.allowQuestionMarkAsTypeWildcard &&
              (dialect.allowUnderscoreAsTypePlaceholder || questionMarkUsed)
            s(kw(if (useQM) "?" else "_"), spn(t.bounds))
          }
        }
      case t: Type.Bounds =>
        val res = Seq.newBuilder[Show.Result]
        def add(str: String)(tpe: Type): Unit = res += " " += kw(str) += " " += p(Typ, tpe)
        t.lo.foreach(add(">:"))
        t.hi.foreach(add("<:"))
        t.view.foreach(add("<%"))
        t.context match {
          case cbs @ x :: xs =>
            val bounds =
              if (xs.isEmpty) s(x)
              else if (dialect.allowImprovedTypeClassesSyntax &&
                x.origin.tokensOpt.exists(_.rfindWideNotOrNull(_.is[T.Trivia], -1).is[T.LeftBrace]))
                s("{", rsep(cbs), "}")
              else r(cbs, ": ")
            res += nosp(s(kw(": "), bounds))
          case _ =>
        }
        s(res.result()*)
      case t: Type.Repeated => new M(ParamTyp) {
          def render = t.tpe match {
            case tByName: Type.ByName => s(kw("=>"), " ", p(Typ, tByName.tpe), kw("*"))
            case _ => s(p(Typ, t.tpe), kw("*"))
          }
        }
      case t: Type.ByName => printByNameType(t, "=>")
      case t: Type.PureByName => printByNameType(t, Token.pureFunctionArrow)
      case t: Type.Var => m(SimpleTyp, s(t.name.value))
      case t: Type.FunctionArg => new M(ParamTyp) {
          def render = s(w(t.mods, " "), p(Typ, t.tpe))
        }
      case t: Type.TypedParam => new M(NamedTupleTyp) {
          def render = s(w(t.mods, " "), t.name, printColonType(t.typ, Typ))
        }
      case t: Type.Assign => new M(SimpleTyp) {
          def render = s(printBareName(t.name), " ", kw("="), " ", p(Typ, t.rhs))
        }
      case t: Type.ParamClause => if (t.isEmpty) s() else delimited(t, "[", t.values, "]")(showTree)
      case t: Type.BoundsAlias => new M(SimpleTyp) {
          def render = s(pBeforeKeyword(AnyInfixTyp, t.bounds), " ", "as", " ", t.name)
        }
      case t: Type.Param =>
        def isVariant(m: Mod) = m.is[Mod.Variant]
        val mods = t.mods.filterNot(isVariant)
        val variance = o(t.mods.find(isVariant))
        s(w(mods, " "), variance, t.name, t.tparamClause, t.bounds)
      case t: Type.Block => s(w(r(t.typeDefs, "; "), "; "), t.tpe)
      case _: Type.CapturesAny => s()
      case t: Type.CapturesSet =>
        if (t.isEmpty) emptyBlock(t, comments) else s("{", rsep(t.values), "}")
      case t: Type.Capturing => t.tpe match {
          case tpe: Type.FunctionLikeType => s(tpe)
          case tpe => s(tpe, "^", t.caps)
        }

      // Pat
      case t: Pat.Var => new M(SimplePattern) {
          def render = t.name
        }
      case _: Pat.Wildcard => m(SimplePattern, kw("_"))
      case a: Pat.Assign => new M(SimplePattern) {
          def render = s(a.name, " ", kw("="), " ", a.rhs)
        }
      case _: Pat.SeqWildcard => m(SimplePattern, kw("_*"))
      case t: Pat.Repeated => new M(SimplePattern) {
          def render = s(t.name, kw("*"))
        }
      case pat: Pat.Given => new M(AnyPattern3) {
          def render = s(kw("given"), " ", p(RefineTyp, pat.tpe))
        }
      case t: Pat.Bind => new M(Pattern2) {
          def render = {
            val separator = t.rhs match {
              case Pat.SeqWildcard() =>
                if (dialect.allowAtForExtractorVarargs) s(" ", kw("@"))
                else if (dialect.allowColonForExtractorVarargs) s(kw(":"))
                else throw new UnsupportedOperationException(
                  s"$dialect doesn't support extractor varargs",
                )
              case _ => s(" ", kw("@"))
            }
            s(p(SimplePattern, t.lhs), separator, " ", p(AnyPattern3, t.rhs))
          }
        }
      case t: Pat.Alternative => new M(Pattern) {
          def render = {
            val indent = !comments || !isBarAfterDetachedBar(t)
            s(p(Pattern, t.lhs), beforeKeyword(t.rhs, "|", p(Pattern, t.rhs), indent = indent))
          }
        }
      case t: Pat.Tuple => new M(SimplePattern) {
          def render = delimited(t, "(", t.args, ")")(showTree)
        }
      case t: Pat.ArgClause => new M(SimplePattern) {
          def render = {
            val args =
              if (t.isEmpty) nosp(emptyBlock(t, comments, "(", ")"))
              else delimited(t, "(", t.values, ")")(showTree)
            args
          }
        }
      case t: Pat.Extract => new M(SimplePattern) {
          def render = s(t.fun, t.argClause)
        }
      case t: Pat.ExtractInfix => printInfix(t, new InfixPat(t), SimplePattern)
      case t: Pat.Interpolate => new M(SimplePattern) {
          def render = printInterpolate(t.prefix, t.parts, t.args)(printBracedExpr(_))
        }
      case t: Pat.Xml => new M(SimplePattern) {
          def render = {
            if (!dialect.allowXmlLiterals)
              throw new UnsupportedOperationException(s"$dialect doesn't support xml literals")
            val partsIter = t.parts.iterator.map { case Lit.String(part) => part }
            val partsArgs = printPartsArgs(partsIter, t.args, "xml literal")(printBracedExpr(_))
            partsArgs
          }
        }
      case t: Pat.Typed => new M(Pattern1) {
          def render = s(p(SimplePattern, t.lhs), printColonType(t.rhs, RefineTyp))
        }

      // Lit
      case Lit.Boolean(value) => m(Literal, s(value.toString))
      case Lit.Byte(value) => m(
          Literal,
          s(
            "ByteLiterals.",
            if (value == 0) "Zero" else if (value > 0) "Plus" + value else "Minus" + value,
          ),
        )
      case Lit.Short(value) => m(
          Literal,
          s(
            "ShortLiterals.",
            if (value == 0) "Zero" else if (value > 0) "Plus" + value else "Minus" + value,
          ),
        )
      case Lit.Int(value) => m(Literal, s(value.toString))
      case Lit.Long(value) => m(Literal, s(value.toString + "L"))
      case t: Lit.Float =>
        val format = t.format
        w(s(format), "f", Character.toLowerCase(format.last) != 'f')
      case t: Lit.Double =>
        val format = t.format
        val suffix =
          if (Character.toLowerCase(format.last) == 'd') ""
          else if (t.origin.textOpt.exists(x => Character.toLowerCase(x.last) == 'd')) "d"
          else if (format.forall(c => Character.isDigit(c) || c == '-')) ".0"
          else ""
        s(format, suffix)
      case t: Lit.IntXL => s(t.value.toString)
      case t: Lit.FloatXL => s(t.digits, w("e", s(t.exponent)))
      case t: Lit.WithUnary => s(t.op, t.arg)
      case t @ Lit.Char(value) =>
        val syntax = t.pos match {
          case Position.None => SingleQuotes(value)
          case pos => pos.text
        }
        m(Literal, s(syntax))
      case t @ Lit.String(value) =>
        val syntax = t.pos match {
          case Position.None => DoubleQuotes.orTriple(value)
          case pos => pos.text
        }
        m(Literal, s(syntax))
      case Lit.Symbol(value) => m(Literal, s("'", value.name))
      case Lit.Null() => m(Literal, s(kw("null")))
      case t: Lit.Unit => m(Literal, emptyBlock(t, comments, "(", ")"))

      // Member
      case t: Member.ParamClauseGroup => s(t.tparamClause, t.paramClauses)
      case t: Decl.Val => s(printMods(t), kw("val "), printPats(t), printColonType(t.decltpe))
      case t: Decl.Var => s(printMods(t), kw("var "), printPats(t), printColonType(t.decltpe))
      case t: Decl.Type => s(printMods(t), kw("type "), t.name, t.tparamClause, t.bounds)
      case t: Decl.Def => printDefWithType(t, printColonType(t.decltpe))
      case t: Decl.GivenLike =>
        val sig = givenSig(t.name, t.paramClauseGroups)
        s(printMods(t), sig, spn(), p(AnnotTyp, t.decltpe))
      case t: Defn.Val =>
        s(printMods(t), kw("val "), printPats(t), printColonTypeOpt(t.decltpe), " = ", t.rhs)
      case t: Defn.Var =>
        s(printMods(t), kw("var "), printPats(t), printColonTypeOpt(t.decltpe), " = ", t.body)
      case t: Defn.Type =>
        s(printMods(t), kw("type "), t.name, t.tparamClause, t.bounds, " = ", p(Typ, t.body))
      case t: Defn.Class => s(
          printMods(t),
          r(" ")(
            kw("class"),
            s(t.name, t.tparamClause, w(" ", t.ctor, t.ctor.mods.nonEmpty)),
            t.templ,
          ),
        )
      case t: Defn.Trait =>
        if (dialect.allowTraitParameters || t.ctor.mods.isEmpty) s(
          printMods(t),
          r(" ")(
            kw("trait"),
            s(t.name, t.tparamClause, w(" ", t.ctor, t.ctor.mods.nonEmpty)),
            t.templ,
          ),
        )
        else throw new UnsupportedOperationException(s"$dialect doesn't support trait parameters")

      case t: Defn.GivenAlias =>
        val sig = givenSig(t.name, t.paramClauseGroups)
        s(printMods(t), sig, spn(), p(AnnotTyp, t.decltpe), kw(" = "), t.body)
      case t: Defn.Given =>
        val sig = givenSig(t.name, t.paramClauseGroups)
        s(printMods(t), sig, spn(), t.templ)

      case t: Defn.Enum =>
        s(printMods(t), r(" ")(kw("enum"), s(t.name, t.tparamClause, t.ctor), t.templ))
      case t: Defn.RepeatedEnumCase => s(printMods(t), kw("case"), " ", rsep(t.cases))
      case t: Defn.EnumCase =>
        def init() = if (t.inits.nonEmpty) s(" extends ", rsep(t.inits)) else s("")
        s(printMods(t), kw("case"), " ", t.name, t.tparamClause, t.ctor, init())

      case t: Defn.ExtensionGroup =>
        // on the same line, the parser would not read an unquote as the body
        val needsNL = t.body.is[Quasi] && !ownBegComments(t.body).nnHas(_.hasBreakAfter)
        s(kw("extension"), " ", o(t.paramClauseGroup), if (needsNL) i(t.body) else s(" ", t.body))
      case t: Defn.Object => s(printMods(t), r(" ")(kw("object"), t.name, t.templ))
      case t: Defn.Def => printDef(t, t.body)
      case t: Defn.Macro => printDef(t, beforeKeyword(t.body, "macro"))
      case t: Pkg.Body =>
        val body = printBlock(t, t.stats)
        if (comments && t.begComment.isDefined) Show.outerNewline(body) else body
      case t: Pkg =>
        val body = if (guessHasBraces(t)) spn(t.body) else r(t.body.stats.map(n(_)))
        s(kw("package"), " ", t.ref, body)
      case t: Pkg.Object => r(" ")(kw("package"), t.mods, kw("object"), t.name, t.templ)
      case t: Ctor.Primary =>
        s(w(t.mods, " ", t.mods.nonEmpty && t.paramClauses.nonEmpty), s(t.paramClauses*))
      // a block with a comment before it keeps its braces, so the comment stays its own
      case t: Ctor.Block =>
        val isEmpty = t.stats.isEmpty && (!comments || t.begComment.isEmpty)
        if (isEmpty) s(t.init) else s("{", i(t.init), "", t.stats, n("}"))
      case t: Ctor.Secondary =>
        val name = withComments(t.name)(kw("this"))
        s(printMods(t), kw("def "), name, t.paramClauses, " = ", t.body)

      // Init
      case t: Init =>
        val tpe = t.tpe match {
          case tpe @ Type.Singleton(ref @ Term.This(_: Name.Anonymous)) =>
            withComments(tpe)(p(RefineTyp, ref))
          // without parentheses, an annotation at the end of the type would take the arguments
          case _ => printInitType(t, if (t.argClauses.isEmpty) RefineTyp else SimpleTyp)
        }
        s(tpe, t.argClauses)

      // Self
      case t: Self => w(s(t.name, printColonTypeOpt(t.decltpe, AnyInfixTyp)), " =>")

      // Template
      case t: Template =>
        def bk(kw: String, res: Show.Result = Show.None)(x: Tree) =
          beforeKeyword(x, kw, if (res.isEmpty) s(x) else res, indent = true)
        val allParents = t.earlyClause match {
          case Some(x) => x :: t.inits
          case None => t.inits
        }
        val pparents = allParents match {
          case x :: xs => s(x, r(xs.map(bk("with"))))
          case _ => s()
        }
        val derived = t.derives match {
          case xs @ x :: _ => beforeKeyword(x, "derives", rsep(xs))
          case _ => s()
        }
        val ptype = templateParentType(t)
        def isOldGiven = ptype eq Defn.Given
        def isNewGiven = ptype eq Decl.Given
        val hasBodyComments = isOldGiven && (null ne ownBegComments(t.body))
        // record the body now: it prints before `with`, which prints its comments
        if (hasBodyComments) addKeywordOwner(t.body)
        val pbody = s(t.body)
        val body =
          if (pbody.isEmpty && !hasBodyComments) t.inits match {
            case x :: Nil if isOldGiven => o("with {}", x.argClauses.isEmpty)
            case _ :: xs if xs.nonEmpty => s()
            case _ => o("{}", (ptype eq Term.NewAnonymous) && t.earlyClause.isEmpty || isNewGiven)
          }
          else if (isOldGiven) bk("with", alt(pbody, s("{}")))(t.body)
          else pbody
        val noExtends = ptype != null || allParents.isEmpty
        val rest = r(" ")(pparents, derived, body)
        if (noExtends) rest else beforeKeyword(allParents.head, "extends", rest, owner = t)
      case t: Template.Body =>
        val selfBeg = if (comments) t.selfOpt.flatMap(_.begComment) else None
        val selfEnd = if (comments) t.selfOpt.flatMap(lastEndComment) else None
        val detachBeforeSelf = selfBeg.exists(_.isDetached) || selfEnd.exists(_.hasDetached)
        def detachAfterSelf = detachBeforeSelf || selfEnd.exists(_.hasBreakAfter)
        val self = t.selfOpt.fold(s())(self => if (detachBeforeSelf) i(self) else s(self))
        // the comments before the brace end their lines, so the brace starts one of its own
        val leading = comments && t.begComment.isDefined && !hasKeywordOwner(t)
        // use a colon for a new-syntax given, it treats a detached brace as an unrelated block
        def useColonForGiven = t.parent match {
          case Some(p: Template) => leading && !t.isEmpty && (templateParentType(p) eq Decl.Given)
          case _ => false
        }
        val body = t.stats match {
          case stats if useColonForGiven => s(":", t.selfOpt.fold(s())(i(_)), stats)
          case Nil if !detachBeforeSelf =>
            if (self.isEmpty)
              o(emptyBlock(t, comments), leading || comments && t.endComment.isDefined)
            else s("{ ", self, spn("}"))
          case stat :: Nil =>
            val code = withComments(stat)(showStat(stat, isLast = true))
            def fallback = s("{ ", self, i(code), n("}"))
            if (leading || detachAfterSelf) fallback
            else {
              val statStr = code.toString
              if (statStr.contains(EOL)) fallback else s("{ ", self, " ", statStr, spn("}"))
            }
          case stats => s("{ ", self, stats, n("}"))
        }
        // a blank line before the brace would make the body a block of its own
        Show.noBlankBefore(if (leading) Show.outerNewline(body) else body)

      // Mod
      case Mod.Annot(init) =>
        s(kw("@"), withComments(init)(s(printInitType(init, SimpleTyp), init.argClauses)))
      case Mod.Private(within) => s(kw("private"), w("[", within, "]"))
      case Mod.Protected(within) => s(kw("protected"), w("[", within, "]"))
      case _: Mod.Implicit => kw("implicit")
      case _: Mod.Final => kw("final")
      case _: Mod.Sealed => kw("sealed")
      case _: Mod.Override => kw("override")
      case _: Mod.Case => kw("case")
      case _: Mod.Abstract => kw("abstract")
      case _: Mod.Covariant => kw("+")
      case _: Mod.Contravariant => kw("-")
      case _: Mod.Lazy => kw("lazy")
      case _: Mod.ValParam => kw("val")
      case _: Mod.VarParam => kw("var")
      case _: Mod.Inline if !dialect.allowInlineMods =>
        throw new UnsupportedOperationException(s"$dialect doesn't support inline modifiers")
      case _: Mod.Infix if !dialect.allowInfixMods =>
        throw new UnsupportedOperationException(s"$dialect doesn't support infix modifiers")
      case t: Mod.Soft => kw(t.kw)

      // Enumerator
      case t: Enumerator.Val => s(p(Pattern1, t.pat), " = ", p(Expr, t.rhs))
      case t: Enumerator.Generator => s(p(Pattern1, t.pat), " <- ", p(Expr, t.rhs))
      case t: Enumerator.CaseGenerator => s(" case ", p(Pattern1, t.pat), " <- ", p(Expr, t.rhs))
      case t: Enumerator.Guard => s(kw("if"), " ", p(PostfixExpr, t.cond))

      // Import
      case t: Importee.Name => s(t.name)
      case t: Importee.Given => s(kw("given"), " ", t.tpe)
      case _: Importee.GivenAll => s(kw("given"))
      case t: Importee.Rename =>
        // a line break after `as` ends the importee, but after `=>` it does not
        val asOK = dialect.allowAsForImportRename && !hasBreakBeforeOrAfterBegComments(t.rename)
        s(t.name, " ", kw(if (asOK) "as" else "=>"), spn(t.rename))
      case t: Importee.Unimport =>
        val arrow = if (dialect.allowAsForImportRename) "as" else "=>"
        s(t.name, " ", kw(arrow), " ", kw("_"))
      case _: Importee.Wildcard => if (dialect.allowStarWildcardImport) kw("*") else kw("_")
      case t: Importer =>
        val clause = t.clause match {
          case imp: Importee
              if dialect.allowAsForImportRename || !imp.isAny[Importee.Rename, Importee.Unimport] =>
            s(imp)
          case imp: Importee => printImporteeClause(imp :: Nil)
          case clause => s(clause)
        }
        if (t.ref.is[Term.Anonymous]) clause else s(t.ref, ".", clause)
      case t: Importee.Clause => printImporteeClause(t.values)
      case t: Import => s(kw("import"), " ", rsep(t.importers))
      case t: Export => s(kw("export"), " ", rsep(t.importers))

      // Case
      case t: Term.CasesBlock => s("{", t.cases, n("}"))
      case t: Case =>
        val ppat = p(Pattern, t.pat)
        val pcond = t.cond.fold(s())(x => beforeKeyword(x, "if", p(PostfixExpr, x)))
        val prest = t.body match {
          // Scala 3 sub-cases: the body is a `match` in the guard, printed as
          // `case p [if cond] if e match ...`, with no `=>`.
          case b: Term.SubMatch => s(kw("if"), " ", b)
          case b =>
            def isAttached(x: Tree) = !comments || !x.endComment.hasDetached
            def isOneLiner(body: Tree) = body match {
              case _: Lit | _: Term.Name | Term.Block(Nil) => isAttached(body)
              case _ => false
            }
            val body = caseBodyStat(b)
            def allOneLiner = t.parent match {
              case Some(p: Term.CasesBlock) => p.cases
                  .forall(x => isQuasiOr(x)(y => isOneLiner(caseBodyStat(y.body))))
              case _ => isOneLiner(body)
            }
            // a detached comment after the case would follow a body on the arrow's line
            val useSpace = (body.is[Term.Block] || isAttached(t)) && allOneLiner
            s(kw("=>"), if (useSpace) w(" ", body) else i(body))
        }
        s("case ", ppat, pcond, " ", prest)

      case t: TypeCase => s("case ", p(AnyInfixTyp, t.pat), " ", kw("=>"), " ", p(Typ, t.body))

      // Source
      case t: Source =>
        val shebang = t.origin.tokensOpt.flatMap { x =>
          val shebangOk = x.length >= 2 && x(0).is[Token.BOF] && x(1).is[Token.Shebang]
          if (shebangOk) Some(x(1).asInstanceOf[Token.Shebang].value) else None
        }
        // a trailing comment group may end in a blank line, which `n` does not double
        val stats = t.stats match {
          case head :: tail => s(head, r(tail.map(n(_))))
          case Nil => s()
        }
        s(o(shebang, EOL), stats)
      case t: MultiSource => r(t.sources, s"$EOL$EOL@$EOL$EOL")

      case t: Stat.Block => printBlock(t, t.stats)

      case t: Tree.Comment => printComment(t)
      // in reality, this shouldn't really be called directly as it might be printed incorrectly
      case t: Tree.Comments =>
        val isTrailing = t.parent.exists(_.endComment.contains(t))
        if (isTrailing) printEndComments(t) else printBegComments(t)
    }

    private def printInitType(t: Init, og: TypeGroup): Show.Result = {
      // without parentheses, the parser would read an unquoted type as the whole `Init`
      val force = t.tpe.is[Quasi] && t.argClauses.isEmpty &&
        (t.parent match {
          case Some(p: Template) => !p.parent.is[Defn.Given] || (p.inits.head ne t)
          case _ => true
        })
      p(og, t.tpe, force = force)
    }

    private def hasNoArgs(t: Init): Boolean = isQuasiOr(t)(_.argClauses.isEmpty)
    private def hasMod(t: Term.ParamClause): Boolean = !t.is[Quasi] && t.mod.isDefined

    // the parser lowers the rank by one for each list that the ellipsis replaces
    private def dots(t: Quasi, lists: Int = 0) = s("." * (t.rank + 1 + lists), t.tree)

    private def printEllipsis(t: Quasi): Show.Result = {
      val res = printInDelimiters(t) { t =>
        val beg = ownBegComments(t)
        val end = ownEndComments(t)
        if (beg ne null) addParensOwner(t)
        s(
          if (beg eq null) s() else printBegComments(beg, force = false),
          dots(t, if (t.is[Member.ParamClauseGroup]) 2 else 1),
          if (end eq null) s() else printEndComments(end),
        )
      }
      if (null ne res) res
      else t match {
        case _: Term => m(Expr, dots(t))
        case _: Pat => m(Pattern2, dots(t))
        case _ => dots(t)
      }
    }

    private def printUnquote(t: Quasi): Show.Result = {
      val res = t.tree match {
        case _: Term.Name | _: Term.This | _: Pat.Var | _: Pat.Wildcard => s("$", t.tree)
        case x: Term => s("$", printInterpolateArg(x))
        case x => s("$", printBracedExpr(x))
      }
      t match {
        case _: Case | _: Term.CasesBlock => s(kw("case "), res)
        case _: Mod.Annot => s(kw("@"), res)
        // on its own, a self type parses without the arrow
        case _: Self => if (t.parent.isEmpty) res else s(res, " =>")
        case _ => m(Path, res)
      }
    }

    private def givenCond(pcg: Member.ParamClauseGroup): Show.Result =
      r("", " => ", " =>")(pcg.tparamClause +: pcg.paramClauses: _*)

    private def givenSigUsesNewSyntax(
        pcgs: List[Member.ParamClauseGroup],
    )(ifEmpty: => Boolean): Boolean = dialect.allowImprovedTypeClassesSyntax &&
      (pcgs match {
        case Nil => ifEmpty
        case pcg :: Nil => !pcg.is[Quasi] && {
            val pcs = pcg.paramClauses
            pcs.nonEmpty && !pcs.exists(hasMod)
          }
        case _ => true
      })

    private def templateParentType(t: Template): AnyRef = t.parent match {
      case Some(p: Defn.Given) =>
        val isNew = givenSigUsesNewSyntax(p.paramClauseGroups)(
          t.inits.forall(hasNoArgs) && !t.body.origin.tokensOpt.forall(
            _.rfindWideNotOrNull(_.is[Token.Trivia], -1).is[Token.KwWith], // still old syntax
          ),
        )
        if (isNew) Decl.Given else Defn.Given
      case Some(_: Term.NewAnonymous) => Term.NewAnonymous
      case _ => null
    }

    private def givenSig(name: meta.Name, pcgs: List[Member.ParamClauseGroup]): Show.Result = {
      val useNewSyntax = givenSigUsesNewSyntax(pcgs)(ifEmpty = true)
      val kwGiven = kw("given")
      def oldSyntax = s(kwGiven, w(" ", s(name, o(pcgs.headOption)), ":"))
      def newSyntax = r(" ")(kwGiven, w(name, ":"), r(pcgs.map(givenCond)))
      s(if (useNewSyntax) newSyntax else oldSyntax)
    }

    // Multiples and optionals
    private def printApplyArgs(args: Term.ArgClause, beforeBrace: String): Show.Result =
      onlyArg(args) match {
        case b @ (_: Term.Block | _: Term.PartialFunction)
            if args.mod.isEmpty && !hasBlankComments(b) => s(beforeBrace, withComments(args)(b))
        case f: Term.Function if hasMod(f.paramClause) && args.mod.isEmpty =>
          s(beforeBrace, withComments(args)(s("{ ", f, spn("}"))))
        case _ => s(args)
      }

    private def printImporteeClause(imps: List[Importee]): Show.Result = {
      def getLine(x: Importee): Int = x.pos.startLine
      val oneline = {
        val lines = imps.iterator.map(getLine).filter(_ >= 0)
        !lines.hasNext || {
          val line = lines.next()
          lines.forall(_ == line)
        }
      }
      if (oneline) {
        def lspace: Boolean = {
          val imp = imps.head
          getLine(imp) >= 0 && {
            val tokens = imp.tokens
            val idx = tokens.rskipWideIf(_.is[Token.Trivia], -1)
            idx < -1 && tokens.getWideOrNull(idx).is[Token.LeftBrace]
          }
        }
        // the comments that the last selector prints end with a space of their own
        def rspace: Boolean = {
          val imp = imps.last
          getLine(imp) >= 0 && (null eq ownEndComments(imp)) && {
            val tokens = imp.tokens
            val idx = tokens.skipWideIf(_.is[Token.Trivia], tokens.length)
            idx > tokens.length && tokens.getWideOrNull(idx).is[Token.RightBrace]
          }
        }
        val space = o(" ", lspace || rspace)
        s("{", space, r(imps, ", "), space, "}")
      } else {
        // the comma precedes the trailing comments of the selector
        val res =
          sequenceWithLast(imps)((x, isLast) => i(reprint(x, after = if (isLast) s() else s(","))))
        s("{", res, n("}"))
      }
    }

    implicit def syntaxParamClauseGroups: Syntax[Seq[Member.ParamClauseGroup]] = Syntax(r(_))
    implicit def syntaxArgss: Syntax[Seq[Term.ArgClause]] = Syntax(r(_))
    implicit def syntaxMods: Syntax[Seq[Mod]] = Syntax(r(_, " "))
    // each modifier, then a space that a newline drops, so that what follows keeps their column
    private def printMods(mods: Seq[Mod]): Show.Result = r(mods.map(s(_, spn())))
    private def printMods(t: Stat.WithMods): Show.Result = printMods(t.mods)
    private def isUsingOrImplicit(m: Mod): Boolean = m.is[Mod.ParamsType]

    private def printDef(
        t: Member.Term & Stat.WithMods & Tree.WithParamClauseGroups & Tree.WithDeclTpeOpt,
        body: Show.Result,
    ): Show.Result = printDefWithType(t, tpe = printColonTypeOpt(t.decltpe), body = body)

    private def printDefWithType(
        t: Member.Term & Stat.WithMods & Tree.WithParamClauseGroups,
        tpe: Show.Result,
        body: Show.Result = Show.None,
    ): Show.Result = s(printMods(t), kw("def "), t.name, t.paramClauseGroups, tpe, w(" = ", body))

    private def printParam(t: Term.Param, keepImplicit: Boolean = false): Show.Result = {
      if (t.is[Quasi]) return showTree(t)
      val mods = if (keepImplicit) t.mods else t.mods.filterNot(isUsingOrImplicit)
      val nameType =
        if (t.isNameAnonymous) pOpt(ParamTyp, t.decltpe) else s(t.name, printColonTypeOpt(t.decltpe))
      s(w(mods, " "), nameType, o(kw(" = "), t.default))
    }

    // a typed pattern keeps its parens: the type after them is the declared one
    private def printPats(pats: List[Pat]): Show.Result =
      rsepWith(pats)(x => parens(Pattern2, showTree(x)))
    private def printPats(t: Tree.WithPats): Show.Result = printPats(t.pats)
    private def printBlock(t: Tree, stats: List[Stat]): Show.Result =
      if (stats.isEmpty) emptyBlock(t, comments) else s("{", stats, n("}"))
    implicit def syntaxAnnots: Syntax[Seq[Mod.Annot]] = Syntax(r(_, " "))

    // a term clause after a name does not split from it
    implicit def syntaxMemberParamss: Syntax[Seq[Member.ParamClause]] = Syntax(xs =>
      s(xs.map {
        case x: Term.ParamClause => nosp(x)
        case x => s(x)
      }*),
    )

    private def printColonType(tpe: Type, og: TypeGroup = ParamTyp): Show.Result = {
      // after an expression or a type, scala 3 needs the type on the colon's line
      val okParens = tpe.parentOrNull match {
        case _: Defn | _: Decl => false
        case tp: Term.Param => tp.parent.parent.is[Term.FunctionTerm]
        case _ => true
      }
      nosp(s(kw(": "), pAfterColon(og, tpe, okParens = okParens)))
    }

    private def printColonTypeOpt(tpe: Option[Type], og: TypeGroup = ParamTyp): Show.Result =
      tpe match {
        case Some(x) => printColonType(x, og)
        case _ => Show.None
      }

    implicit def syntaxCases: Syntax[Seq[CaseTree]] = Syntax(cases => r(cases.map(i(_))))

    @tailrec
    // the tree that the text of `t` starts with
    private def leftmost(t: Tree): Tree = (t match {
      case t: Term.SelectLike => t.qual
      case t: Term.MatchLike => t.expr
      case t: Member.Apply => t.fun
      case t: Member.Infix => t.lhs
      case t: Term.Ascribe => t.expr
      case t: Term.Assign => t.lhs
      case t: Term.Eta => t.expr
      case t: Term.Annotate => t.expr
      case _ => null
    }) match {
      case null => t
      case child => leftmost(child)
    }

    /**
     * Breaks the line before each keyword after the first part of the tree, and indents the tree.
     * An `else if` takes the indentation of its chain.
     *
     * @param next
     *   the keyword after `head` and its part, or `Show.None`
     * @param last
     *   the keyword after `next` and its part, or `Show.None`
     */
    private def breakBeforeKeywords(
        t: Tree,
        head: Show.Result*,
    )(next: Show.Result, last: Show.Result = Show.None): Show.Result =
      if (next.isEmpty && last.isEmpty) s(head*)
      else {
        val res = s((head :+ Show.outerNewline(next) :+ Show.outerNewline(last))*)
        t.parent match {
          case Some(p: Term.If) if (p.elsep eq t) && t.is[Term.If] => res
          case _ => Show.HangingIndent(res)
        }
      }

    // a case body of one term prints as the term, as its block prints without braces
    private def caseBodyStat(body: Term): Term = body match {
      case Term.Block((stat: Term) :: Nil) if (stat match {
            case f: Term.Function if f.body.isInstanceOf[Term.Block] => false // keep lambda braces
            case _ => !hasComments(body)
          }) => stat
      case _ => body
    }

    private def isCaseBody(t: Tree): Boolean = knownParent(t) match {
      case p: Case => p.body eq t
      case _ => false
    }

    /** a lambda prints bare only as a block's last statement */
    private def needsParens(stat: Stat, isLast: Boolean): Boolean = stat
      .isInstanceOf[Term.FunctionLike] && !(isLast && stat.parent.is[Term.Block])

    private def showStat(stat: Stat, isLast: Boolean): Show.Result =
      w("(", showTree(stat), ")", needsParens(stat, isLast))

    private def printStats(stats: Seq[Stat], indent: Boolean = true) = {
      val lines = List.newBuilder[Show.Result]
      def printStat(stat: Stat, code: Show.Result, blankAfter: Boolean): Unit = {
        val res = withComments(stat, blankAfter = blankAfter)(code)
        lines += (if (indent) i(res) else n(res))
        if (blankAfter) lines += blank()
      }
      def continuesPrevStat(lastPrevExpr: Tree, next: Tree, code: Show.Result): Boolean = {
        if (lastPrevExpr.is[Term.SelectPostfix]) return true
        val elem = Show.firstSyntaxElem(code)
        if (null eq elem) return false
        val firstch = elem.charAt(0)
        if (firstch == '{' || firstch == '(')
          return guessNeedsLineSepBeforeLeftDelim(lastPrevExpr, firstch)
        if (!dialect.allowInfixOperatorAfterNL) return false
        elem == "$" || // quasi
        elem.startsWith("..") || // ellipsis
        // the parser would read the name as an operator that continues the line before
        elem.isIdentSymbolicInfixOperator && {
          val n = leftmost(next)
          n.isInstanceOf[Term.Name] &&
          (n.parent match {
            case Some(p: Term.ApplyInfix) if p.lhs eq n =>
              val opn = p.op
              opn.isInstanceOf[Quasi] || {
                val op = opn.value
                op.isUnaryOp || !op.isIdentSymbolicInfixOperator
              }
            case _ => false
          })
        }
      }
      @tailrec
      def iter(stats: List[Stat], prevStat: Stat, prevCode: Show.Result): Unit = stats match {
        case stat :: rest =>
          val code = showStat(stat, isLast = rest.isEmpty)
          if (code.isEmpty && !hasComments(stat)) iter(rest, prevStat, prevCode)
          else if (null eq prevStat) iter(rest, stat, code)
          else {
            // the parser would read the statement as part of the one before it
            val needNL = !hasBlankBegComments(stat) && !hasBlankEndComments(prevStat) && {
              val lastPrevExpr = // a lambda in parentheses ends its statement's text
                if (needsParens(prevStat, isLast = false)) prevStat else lastExpr(prevStat)
              continuesPrevStat(lastPrevExpr, stat, code)
            }
            printStat(prevStat, prevCode, needNL)
            iter(rest, stat, code)
          }
        case _ => if (null ne prevStat) printStat(prevStat, prevCode, blankAfter = false)
      }
      iter(stats.toList, null, null)
      r(lines.result())
    }

    private def printInfix(
        t: Member.Infix,
        sg: TreeSyntacticGroup,
        enclosed: TreeSyntacticGroup,
    ): Show.Result = {
      val opBeg = ownBegComments(t.op)
      val opEnd = ownEndComments(t.op)
      val argBeg = ownBegComments(t.arg)
      val lhsEnd = ownEndComments(t.lhs)
      val opBlankInText = opBeg.nnHas(hasBlankInside) || opEnd.nnHas(hasBlankInside) ||
        argBeg.nnHas(hasBlankInside)
      val opBlankAfterComment = opBeg.nnHas(hasBlankAfterAny) || opEnd.nnHas(hasBlankAfterAny) ||
        argBeg.nnHas(hasBlankAfterAny)
      val lhsBlankAfterComment = lhsEnd.nnHas(hasBlankAfterAny)
      def parensNeeded(blank: Boolean) = (blank || opBeg.nnHas(_.hasBreakBeforeOrAfter)) &&
        (blank && t.parent.is[Term.AnonymousFunction] || sameInParens(t))
      // ignore a blank line after a comment if parens move comments, or no newline ends a statement
      val ignoreBlankAfterComment = (opBlankAfterComment || lhsBlankAfterComment) && {
        val needParens = parensNeeded(opBlankInText || opBlankAfterComment)
        val forceLhs = forcesParens(t.lhs)
        needParens && parensMoveComments(t) ||
        forceLhs && sharesBegCommentWithParentAndChild(t.lhs) || (needParens || forceLhs) &&
        !nlEndsStatIn(t)
      }
      val opBlank = opBlankInText || opBlankAfterComment && !ignoreBlankAfterComment
      // an operator may start a line after the lhs, so its comments need no parens
      if (dialect.allowInfixOperatorAfterNL && !opBlank && !lhsEnd.nnHas(hasBlankBeforeOrAfter) &&
        mayBeSymbolicOp(t.op) && (!lhsBlankAfterComment || ignoreBlankAfterComment) &&
        !lhsEnd.nnHas(hasBlankInside)) new M(sg) {
        def render = s(p(sg, t.lhs), infixRest(t, sg))
      }
      else {
        val needParens = parensNeeded(opBlank) || endsContextBoundAtOp(t)
        val owned = ownParens(t, t.lhs, needParens)
        new M(if (needParens) enclosed else sg) {
          def render = {
            // without leading operators, only the parens continue the infix at the operator
            val res = s(p(sg, t.lhs, force = forcesParens(t.lhs)), infixRest(t, sg))
            inParens(res, needParens, owned)
          }
        }
      }
    }

    /** whether the operator `as` of a bare `t` would end the type of a context bound */
    private def endsContextBoundAtOp(t: Member.Infix): Boolean =
      dialect.allowImprovedTypeClassesSyntax &&
        (t match {
          case Type.ApplyInfix(_, Type.Name("as"), _) => startsContextBound(t)
          case _ => false
        })

    /** whether the text of a context bound starts with `t`, outside any delimiters */
    @tailrec
    private def startsContextBound(t: Tree): Boolean = t.parentOrNull match {
      case p: Type.Bounds => p.context.contains(t)
      case _: Type.BoundsAlias => true
      case p: Type.ApplyInfix => (p.lhs eq t) && startsContextBound(p)
      case p: Type.ParamFunctionType => (p.paramClause eq t) && startsContextBound(p)
      case p: Type.FuncParamClause => p.values.lengthCompare(1) == 0 && startsContextBound(p)
      case p @ (_: Type.Match | _: Type.AnonymousLambda | _: Type.Capturing) => startsContextBound(p)
      case _ => false
    }

    /** whether `_` in place of `t` could be read as a `Type.PatWildcard` */
    private def isTypeCasePat(t: Tree): Boolean = t.parentOrNull match {
      case p: TypeCase => p.pat eq t
      case _ => false
    }

    private def infixRest(t: Member.Infix, sg: TreeSyntacticGroup): Show.Result = t match {
      case t: Term.ApplyInfix => s(" ", t.op, t.targClause, " ", printApplyArgs(t.argClause, ""))
      case t: Type.ApplyInfix => s(" ", t.op, " ", p(sg, t.rhs))
      case t: Pat.ExtractInfix =>
        val rhs = onlyArg(t.argClause) match {
          case null | _: Lit.Unit => s(t.argClause)
          case pat => withComments(t.argClause)(p(sg, pat))
        }
        s(" ", t.op, " ", rhs)
    }

    private def printFunctionLikeType(
        t: Type.FunctionLikeType,
        paramClause: Type.FuncParamClause, // null for a by-name type
        arrow: String,
    ): Show.Result = new M(Typ) {
      def render = {
        val params = if (paramClause eq null) s() else s(paramClause)
        val caps = t.parent match {
          case Some(p: Type.Capturing) if p.tpe eq t => s(p.caps)
          case _ => Show.None
        }
        s(w(params, " "), kw(arrow), caps, spn(p(Typ, t.res)))
      }
    }

    private def printFunctionType(t: Type.ParamFunctionType, arrow: String): Show.Result =
      printFunctionLikeType(t, t.paramClause, arrow)

    private def printByNameType(t: Type.ByNameType, arrow: String): Show.Result =
      printFunctionLikeType(t, null, arrow)

    private def mayBeSymbolicOp(name: Name): Boolean = name.is[Quasi] ||
      name.value.isIdentSymbolicNonBackquotedInfixOperator

    private def printBareName(name: Name): Show.Result =
      if (name.is[Quasi]) showTree(name) else name.value
    private def printMaybeBackquoted(name: Name, backquote: Boolean = false) =
      printBackquoted(name, backquote || guessIsBackquoted(name))
    private def printBackquoted(name: Name, isBackquoted: Boolean) =
      w("`", name.value, "`", isBackquoted)

    private def printSelectLhs(expr: Term, backquote: Boolean = false) = expr match {
      case t: Term.New if hasNoArgs(t.init) => w("(", t, ")")
      case t: Term.Name if backquote => withComments(t)(printBackquoted(t, isBackquoted = true))
      case t => p(SimpleExpr, t)
    }

    private def printMacroExprBody(t: Term, prefix: String) = new M(SimpleExpr) {
      def render = {
        val body = t match {
          case b @ Term.Block(stat :: Nil) => withComments(b)(s("{ ", stat, spn("}")))
          case body => p(Expr, body)
        }
        // a comment after the prefix would join it into another token
        s(prefix, body)
      }
    }

    private def printBracedExpr(t: Show.Result, useBraces: Boolean): Show.Result =
      w("{", t, "}", useBraces)
    private def printBracedExpr(t: Show.Result): Show.Result = printBracedExpr(t, useBraces = true)
    private def printBracedTerm(t: Term) = printBracedExpr(p(Expr, t), !t.is[Term.Block])

    // a block of one expression keeps its braces on one line
    private def printInterpolateArg(t: Term): Show.Result = t match {
      case b @ Term.Block((stat: Term) :: Nil) if !hasComments(b) => printBracedExpr(p(Expr, stat))
      case _ => printBracedTerm(t)
    }

    private def printInterpolate[A <: Tree](prefix: Term.Name, parts: List[Lit], args: Seq[A])(
        argPrinter: A => Show.Result,
    ): Show.Result = {

      /** @see LegacyScanner.getStringPart, when ch == '$' */
      def needBraces(id: String, nextPart: String): Boolean =
        !Character.isUnicodeIdentifierStart(id.head) ||
          nextPart.headOption.exists(Character.isUnicodeIdentifierPart)
      var needQuote = false
      val partsIter = parts.iterator.map { case Lit.String(part) =>
        needQuote ||= part.contains("\n") || part.contains("\r") || part.contains("\"")
        part.replace("$", "$$")
      }.buffered
      val partsArgs = printPartsArgs(partsIter, args, "interpolate") {
        case id: Name if !guessIsBackquoted(id) && !needBraces(id.value, partsIter.head) =>
          s("$", id.value)
        case arg => s("$", argPrinter(arg))
      }
      val quote = if (needQuote) "\"\"\"" else "\""
      s(prefix, quote, partsArgs, quote)
    }

    private def printPartsArgs[A <: Tree](partsIter: Iterator[String], args: Seq[A], what: String)(
        f: A => Show.Result,
    ): Show.Result = {
      val argsIter = args.iterator
      val res = Seq.newBuilder[Show.Result]
      while (partsIter.hasNext) {
        val part = partsIter.next()
        val notLast = partsIter.hasNext
        require(notLast == argsIter.hasNext, s"$what has more parts than args")
        res += { if (notLast) s(lit(part), f(argsIter.next())) else lit(part) }
      }
      s(res.result()*)
    }

    implicit def syntaxStats: Syntax[Seq[Stat]] = Syntax(printStats(_))

    def reprint(tree: Tree, after: Show.Result = Show.None): Show.Result =
      reprintWith(tree, after = after)(showTree)

    def reprintWith[T <: Tree](tree: T, after: Show.Result = Show.None, indents: Int = 1)(
        f: T => Show.Result,
    ): Show.Result = withComments(tree, after = after, indents = indents)(f(tree))

    private def newIdentitySet(): java.util.Set[Tree] = java.util.Collections
      .newSetFromMap(new java.util.IdentityHashMap[Tree, java.lang.Boolean])

    // the trees whose leading comments `beforeKeyword` prints around its keyword
    private var keywordOwners: java.util.Set[Tree] = _

    private def addKeywordOwner(tree: Tree): Unit = {
      if (keywordOwners eq null) keywordOwners = newIdentitySet()
      keywordOwners.add(tree)
    }

    private def hasKeywordOwner(tree: Tree): Boolean =
      (keywordOwners ne null) && keywordOwners.contains(tree)

    // the trees that print their leading comments inside the parens around their own output
    private var parensOwners: java.util.Set[Tree] = _

    private def addParensOwner(tree: Tree): Unit = {
      if (parensOwners eq null) parensOwners = newIdentitySet()
      parensOwners.add(tree)
    }

    private def hasParensOwner(tree: Tree): Boolean =
      (parensOwners ne null) && parensOwners.contains(tree)

    /**
     * Records the tree as a parens owner if `cond` and its first child holds the tree's leading
     * comments too; returns those comments then, else null. Call it outside `render`:
     * `withComments` reads the owners first.
     */
    private def ownParens(t: Tree, first: Tree, cond: Boolean): Tree.Comments =
      if (!cond) null
      else {
        val c = ownBegComments(t)
        if ((c eq null) || first.begComment.isEmpty || (ownBegComments(first) ne null)) null
        else {
          addParensOwner(t)
          c
        }
      }

    /** The parens around `res` if `cond`, with the leading comments `owned` inside them, if any. */
    private def inParens(res: Show.Result, cond: Boolean, owned: Tree.Comments): Show.Result =
      if (!cond) res
      else if (owned eq null) s("(", res, ")")
      else s("(", spi(s(printLeading(owned.values, owned.newlinesBefore), res), space = false), ")")

    private def beforeKeyword(body: Tree, keyword: String): Show.Result =
      beforeKeyword(body, keyword, reprint(body))

    // the keyword follows the detached comments of the block after it, on the next line
    private def beforeKeyword(
        body: Tree,
        keyword: String,
        bodyRes: => Show.Result,
        wrapPre: Show.Result = Show.None,
        wrapPost: Show.Result = Show.None,
        indent: Boolean = false,
        owner: Tree = null, // holds the comments, if not the body
    ): Show.Result = {
      val holder = if (owner eq null) body else owner
      val begComments = ownBegComments(holder)
      // record before the body prints, so it leaves its comments to us
      if (null ne begComments) addKeywordOwner(holder)
      // print the body now, so that the check below detects a parens owner
      val bodyOut = bodyRes
      def withKeyword(bodyPre: Show.Result) =
        s(kw(keyword), o(" ", keyword.last != '.'), s(wrapPre, bodyPre, bodyOut, wrapPost))
      // a continuation of the same clause, such as `with`, indents when it starts a line
      def afterPrev(bodyPre: Show.Result = Show.None) =
        s(if (keyword.head == '.') s() else if (indent) " " else spn(), withKeyword(bodyPre))
      if ((null eq begComments) || hasParensOwner(holder)) afterPrev()
      else {
        val (before, after) = commentsBeforeKeyword(begComments, body)
        if (before.isEmpty) afterPrev(printLeading(after, begComments.newlinesBefore))
        else {
          val newlines = after.headOrNull.nnFold(0)(countNewlinesBefore)
          val res = withKeyword(printLeading(after, newlines))
          i(s(newlinesBefore(begComments, force = true), printComments(before), res), indent)
        }
      }
    }

    def ownBegComments(tree: Tree): Tree.Comments =
      if (comments) TreeSyntax.ownBegComments(tree) else null
    def ownEndComments(tree: Tree): Tree.Comments =
      if (comments) TreeSyntax.ownEndComments(tree) else null

    def hasBreakBeforeOrAfterBegComments(tree: Tree): Boolean = ownBegComments(tree)
      .nnHas(_.hasBreakBeforeOrAfter)
    def hasDetachedEndComment(tree: Tree): Boolean = ownEndComments(tree).nnHas(_.hasDetached)

    // a line break after a `/* c */` before a keyword can be the printer's, so it does not count
    def hasBreakBeforeOrAfterEndComments(tree: Tree): Boolean = {
      val c = ownEndComments(tree)
      (null ne c) && {
        c.isDetached || c.values.last.isSingleline ||
        (tree.parentOrNull match {
          case p: Term.If => (p.thenp ne tree) || !guessHasElsep(p)
          case p: Term.Do => p.body ne tree
          case p: Term.TryClause => p.lastChild eq tree
          case p: Term.ForYield => p.enumsBlock ne tree
          case _ => true
        }) && c.hasBreakAfter
      }
    }

    def hasBlankInsideBegComments(tree: Tree): Boolean = ownBegComments(tree).nnHas(hasBlankInside)
    def hasBlankBegComments(tree: Tree): Boolean = ownBegComments(tree).nnHas(hasBlank)
    def hasBlankInsideEndComments(tree: Tree): Boolean = ownEndComments(tree).nnHas(hasBlankInside)
    def hasBlankInsideEndComments(trees: Seq[Tree]): Boolean = trees.nonEmpty &&
      hasBlankInsideEndComments(trees.last)
    def hasBlankEndComments(tree: Tree): Boolean = ownEndComments(tree).nnHas(hasBlank)
    def hasBlankNotBeforeEndComments(tree: Tree): Boolean = ownEndComments(tree)
      .nnHas(hasBlankNotBefore)
    def hasBlankComments(tree: Tree): Boolean = hasBlankBegComments(tree) ||
      hasBlankEndComments(tree)

    def hasComments(tree: Tree): Boolean = comments && tree.hasComments
    def hasComments(trees: Iterable[Tree]): Boolean = comments && trees.exists(_.hasComments)

    private val afterKW: Tree => Boolean = t => hasKeywordOwner(t) || hasParensOwner(t)

    def withComments(
        tree: Tree,
        after: Show.Result = Show.None,
        indents: Int = 1,
        blankAfter: Boolean = false,
    )(res: Show.Result): Show.Result =
      if (comments) TreeSyntax.withComments(
        tree,
        after = after,
        indents = indents,
        blankAfter = blankAfter,
        afterKeyword = afterKW,
      )(res)
      else s(res, after)

    // a comment that breaks a line inside the values puts them on lines of their own
    private def hasMultilineComments(t: Tree*): Boolean = comments && {
      val q = new ListBuffer[Tree]
      val appendChild: Tree => Unit = q += _
      def appendChildren(tree: Tree): Unit = tree.foreachChild(appendChild)
      t.foreach(appendChildren)
      while (q.nonEmpty) {
        val child = q.remove(0)
        if (hasBreakBeforeOrAfterBegComments(child) || hasBreakBeforeOrAfterEndComments(child))
          return true
        // a block lays out the lines inside its braces
        if (!child.is[Tree.Block]) appendChildren(child)
      }
      false
    }

    private def delimited[T <: Tree](
        t: Tree,
        open: String,
        xs: Seq[T],
        close: String,
        pre: Show.Result = s(),
        nosplit: Boolean = false,
    )(f: T => Show.Result): Show.Result =
      if (hasMultilineComments(t)) {
        // an attached comment stays after the opening delimiter
        val attached = if (xs.isEmpty) null else ownBegComments(xs.head).nnIf(!_.isDetached)
        if (null ne attached) addKeywordOwner(xs.head)
        // print the values now, so that the check below detects a parens owner
        val values = i(s(pre, rsepWith(xs, multiline = true)(f)))
        val afterOpen =
          if ((null eq attached) || hasParensOwner(xs.head)) s()
          else spi(printComments(attached), space = true)
        s(open, afterOpen, values, n(close))
      } else {
        val res = s(open, pre, rsepWith(xs)(f), close)
        if (nosplit) nosp(res) else res
      }

    private def rsep(xs: Seq[Tree], sep: String = ","): Show.Result = rsepWith(xs, sep)(showTree)

    // the separator follows the element, and precedes its trailing comments if they end the line
    private def rsepWith[T <: Tree](xs: Seq[T], sep: String = ",", multiline: Boolean = false)(
        f: T => Show.Result,
    ) = {
      // on lines of their own, the values keep their column after a line break
      val space = if (multiline) spn() else s(" ")
      sequenceWithLast(xs) { (x, isLast) =>
        // an attached comment stays after the separator before the value, as after the delimiter
        val attached =
          if (!multiline || (x eq xs.head)) null else ownBegComments(x).nnIf(!_.isDetached)
        if (attached ne null) addKeywordOwner(x)
        val res =
          if (isLast) reprintWith(x)(f)
          else if (comments && x.endComment.hasBreakAfter)
            s(reprintWith(x, after = s(sep), indents = if (multiline) 0 else 2)(f), space)
          else s(reprintWith(x)(f), sep, space)
        if ((attached eq null) || hasParensOwner(x)) res else s(printComments(attached), res)
      }
    }

    private val reprintSyntax: Syntax[Tree] = Syntax(reprint(_))
    implicit def syntaxTree[T <: Tree]: Syntax[T] = reprintSyntax

  }

  def syntax(x: Tree, comments: Boolean = true, useOriginal: Boolean = true)(implicit
      dialect: Dialect,
  ): Show.Result = x.origin match {
    case o: Origin.Parsed if useOriginal && o.dialect.isEquivalentTo(dialect) =>
      original(x, o, comments = comments)
    case _ => reprint(x, comments = comments)
  }

  def original(x: Tree, o: Origin.Parsed, comments: Boolean = true): Show.Result = w(
    printBegComments(x, tc => sf(n(), Show.asis(tc.text), n())),
    Show.asis(o.text),
    printEndComments(x, tc => sf(" ", Show.asis(tc.text), n())),
    comments && o.begTokenIdx > 0 && !x.is[Source],
  )

  def reprint(x: Tree, comments: Boolean = true)(implicit dialect: Dialect): Show.Result =
    new SyntaxInstances(comments = comments).reprint(x)

  /* the comments a tree prints itself: the parent prints the ones it refers to as well, and
   * its group holds the child's comments when it extends the child's group */
  private def ownComments(tree: Tree)(f: Tree => Option[Tree.Comments]): Tree.Comments =
    f(tree) match {
      case Some(tc) if (tree.parent match {
            case Some(p) => f(p) match {
                case Some(ptc) => (tc ne ptc) && !tokensOverlap(tc.origin, ptc.origin)
                case _ => true
              }
            case _ => true
          }) => tc
      case _ => null
    }

  // the bar before already indents this one if it starts its own line
  private def isBarAfterDetachedBar(t: Pat.Alternative): Boolean = t.parent match {
    case Some(x: Pat.Alternative) => (x.rhs eq t) && lastEndComment(x.lhs).hasBreakAfter
    case _ => false
  }

  @tailrec
  private def lastEndComment(tree: Tree): Option[Tree.Comments] = tree.endComment match {
    case None =>
      val child = tree.lastChild
      if (child ne null) lastEndComment(child) else None
    case x => x
  }

  private def tokensOverlap(a: Origin, b: Origin): Boolean = (a, b) match {
    case (a: Origin.Partial, b: Origin.Partial) => a.begTokenIdx < b.endTokenIdx &&
      b.begTokenIdx < a.endTokenIdx
    case _ => false
  }

  private implicit class XtensionOptionComments(private val self: Option[Tree.Comments])
      extends AnyVal {

    final def hasDetached: Boolean = self match {
      case None => false
      case Some(xs) => xs.hasDetached
    }

    final def hasBreakAfter: Boolean = self match {
      case None => false
      case Some(xs) => xs.hasBreakAfter
    }

    final def hasBreakBeforeOrAfter: Boolean = self match {
      case None => false
      case Some(xs) => xs.hasBreakBeforeOrAfter
    }

    final def hasBreakInside: Boolean = self match {
      case None => false
      case Some(xs) => xs.hasBreakInside
    }

  }

  private def hasBlankInside(c: Tree.Comment): Boolean = c.parts.exists(partText(_).hasBlankLine)
  private def hasBlankInside(c: Tree.Comments): Boolean = c.values.exists(hasBlankInside(_))
  private def hasBlankNotBefore(c: Tree.Comments): Boolean = c.values
    .exists(x => x.hasBlankAfter || hasBlankInside(x))
  private def hasBlank(c: Tree.Comments): Boolean = c.hasBlankBefore || hasBlankNotBefore(c)
  private def hasBlankAfterAny(c: Tree.Comments): Boolean = c.values.exists(_.hasBlankAfter)

  /** Blank before, or blank after with a detached comment */
  private def hasBlankBeforeOrAfter(c: Tree.Comments): Boolean = c.hasBlankBefore ||
    c.hasDetached && c.hasBlankAfter

  private val sharesBegCommentWithParent: Tree => Boolean =
    x => x.begComment.isDefined && (ownBegComments(x) eq null)
  private val sharesEndCommentWithParent: Tree => Boolean =
    x => x.endComment.isDefined && (ownEndComments(x) eq null)

  private def sharesBegCommentWithParentAndChild(t: Tree): Boolean =
    sharesBegCommentWithParent(t) && t.hasChild(sharesBegCommentWithParent)

  /** true if parens around the tree would leave its leading comment group to fewer trees */
  private def parensMoveComments(t: Tree): Boolean = sharesBegCommentWithParentAndChild(t)

  @tailrec
  private def nlEndsStatIn(t: Tree, p: Tree): Boolean = p match {
    // we may drop the parens of a lambda, and of an infix's argument
    case _: Member.Infix | _: Term.AnonymousFunction | _: Type.AnonymousLambda => p.parent match {
        case Some(pp) => nlEndsStatIn(p, pp)
        case _ => true
      }
    case _: Member.ArgClause => p.parent match {
        case Some(pp: Member.Infix) => nlEndsStatIn(p, pp)
        case _ => false
      }
    case _: Member.Tuple => false
    case x: Term.If => x.cond ne t
    case x: Term.While => x.expr ne t
    case x: Case => x.body eq t // a newline between `case` and `=>` ends no statement
    case _ => true
  }

  private def nlEndsStatIn(t: Tree): Boolean = t.parent match {
    case Some(p) => nlEndsStatIn(t, p)
    case _ => true
  }

  /** The argument of the clause if it is the only one, or null. */
  private def onlyArg(t: Member.ArgClause): Tree = if (t.is[Quasi]) null else t.values.onlyOrNull

  /** The parent if its members are readable, or null. */
  private def knownParent(t: Tree): Tree = t.parent match {
    case Some(p) if !p.isInstanceOf[Quasi] => p
    case _ => null
  }

  /** false if parens change the tree */
  private def sameInParens(tree: Tree): Boolean = tree.parent match {
    case Some(x: Term.ApplyType) if x.parent.is[Pat.Extract] => false
    case Some(_: Type.AnonymousLambda) => true
    case _ if tree.is[Type] =>
      !PlaceholderChecks.hasAnonymousParam(tree.asInstanceOf[Type], includeArg = false)
    case _ => !PlaceholderChecks.hasPlaceholder(tree, includeArg = false)
  }

  private def ownBegComments(tree: Tree): Tree.Comments = ownComments(tree)(_.begComment)

  // the tree prints a body first, whose brace a blank line before it would detach
  private def opensBody(tree: Tree): Boolean = tree match {
    case _: Template.Body | _: Pkg.Body => true
    case t: Template => t.earlyClause.isEmpty && t.inits.isEmpty && t.derives.isEmpty
    case _ => false
  }

  private def isAfterInfixLhs(tree: Tree): Boolean = tree.parent match {
    case Some(p: Member.Infix) => p.lhs ne tree
    case _ => false
  }

  /* how many comments of the group come before the keyword that introduces the tree; without an
   * origin, a detached group goes before the keyword and an attached one after it */
  private def commentsBeforeKeyword(
      c: Tree.Comments,
      tree: Tree,
  ): (List[Tree.Comment], List[Tree.Comment]) = tree.origin match {
    case o: Origin.Parsed =>
      val tokens = o.allInputTokens()
      var kwIdx = o.begTokenIdx - 1 // the `(` of a do-while follows the keyword
      while (kwIdx >= 0 && tokens(kwIdx).isAny[T.Trivia, T.LeftParen]) kwIdx -= 1
      var rest = c.values
      val before = List.newBuilder[Tree.Comment]
      while (rest match {
          case head :: tail if (head.origin match {
                case x: Origin.Parsed => (x.source eq o.source) && x.endTokenIdx <= kwIdx
                case _ => false
              }) =>
            before += head
            rest = tail
            true
          case _ => false
        }) {}
      (before.result(), rest)
    case _ => if (c.isDetached) (c.values, Nil) else (Nil, c.values)
  }

  private def countNewlinesBefore(x: Tree.Comment): Int = x.origin match {
    case o: Origin.Parsed => Tokens.countOf(o.allInputTokens().newlinesBefore(o.begTokenIdx))
    case _ => 0
  }

  private def ownEndComments(tree: Tree): Tree.Comments = ownComments(tree)(_.endComment)

  private def printBegComments(tree: Tree, out: Tree.Comments => Show.Result): Show.Result = {
    val tc = ownBegComments(tree)
    if (null eq tc) s() else out(tc)
  }

  private def printEndComments(tree: Tree, out: Tree.Comments => Show.Result): Show.Result =
    if (endCommentsInside(tree)) s()
    else {
      val tc = ownEndComments(tree)
      if (tc eq null) s() else out(tc)
    }

  /** Prints a clause or a block in its delimiters, or returns null for any other tree. */
  private def printInDelimiters(t: Quasi)(f: Quasi => Show.Result): Show.Result = t match {
    case _: Type.ParamClause | _: Type.ArgClause => s("[", f(t), "]")
    case _: Member.SyntaxValuesClause | _: Member.ParamClauseGroup => s("(", f(t), ")")
    case _: Tree.Block => s("{ ", f(t), spn("}"))
    case _ => null
  }

  private def hasEllipsisDelimiter(t: Tree): Boolean = t match {
    case t: Quasi if t.tree.is[Quasi] =>
      t match {
        case _: Member.SyntaxValuesClause | _: Member.ParamClauseGroup | _: Tree.Block => true
        case _ => false
      }
    case _ => false
  }

  // an empty enclosure in parens or braces prints its comments inside its delimiters
  private def endCommentsInside(tree: Tree): Boolean =
    (tree match {
      case _: Source | _: Quasi => false
      case t: Tree.Block => t.childrenCount == 0
      case t: Member.SyntaxValuesClause => t.isEmpty
      case _: Lit.Unit => true
      case _ => false
    }) && endCommentIfInside(tree).isDefined

  // the end comments if they lie before the tree's last token; without an origin, assume they do
  private def endCommentIfInside(tree: Tree): Option[Tree.Comments] = tree.endComment match {
    case x @ Some(c) if ((c.origin, tree.origin) match {
          case (co: Origin.Partial, to: Origin.Partial) => co.endTokenIdx < to.endTokenIdx
          case _ => true
        }) => x
    case _ => None
  }

  private def emptyBlock(
      t: Tree,
      comments: Boolean,
      open: String = "{",
      close: String = "}",
  ): Show.Result = (if (comments) endCommentIfInside(t) else None) match {
    case None => s(open, close)
    case Some(c) if c.isDetached => s(open, i(printComments(c)), n(close))
    case Some(c) => s(open, printComments(c), close)
  }

  private def partText(part: Lit.String): String = part match {
    case part: Quasi => "$" + part.tree.text
    case _ => part.value
  }

  private def printComment(
      t: Tree.Comment,
      pre: Show.Result = spn(),
      post: Show.Result = spc,
      layout: Boolean = true,
  ): Show.Result = s(pre, Show.Comment(r(t.parts.map(partText(_))), layout && fillsLine(t)), post)

  /** Whether a `//` comment fills its source line from column 0, as an IDE comments out a line. */
  private def fillsLine(t: Tree.Comment): Boolean = t.origin match {
    case o: Origin.Parsed => t.isSingleline && o.allInputTokens().getOrNull(o.begTokenIdx - 1)
        .isInstanceOf[T.AtEOLorF]
    case _ => false
  }

  private def printComments(t: Tree.Comments): Show.Result = printComments(t.values)

  private def printComments(
      xs: Iterator[Tree.Comment],
      isLast: Tree.Comment => Boolean = _ => false,
  ): Show.Result =
    collect(xs, isLast)(x => printComment(x, post = printNewlines(x.getNewlinesAfter, spn())))

  private def printComments(xs: Iterable[Tree.Comment]): Show.Result = printComments(xs.iterator)
  private def printBegComments(t: Tree.Comments, force: Boolean = true): Show.Result =
    printLeading(t.values, if (force) t.newlinesBefore.max(1) else t.newlinesBefore)
  private def printEndComments(t: Tree.Comments): Show.Result =
    s(newlinesBefore(t, force = false), printComments(t))

  /** Prints the group so that the parser attaches its comments to the same trees again. */
  private def printEndComments(
      t: Tree.Comments,
      tree: Tree,
      after: Show.Result,
      indents: Int,
      blankAfter: Boolean,
  ): Show.Result = {
    val all = tree match {
      // the parser attaches the comments of an empty body to its case
      case x: Case if (x.lastChild match {
            case b: Term.Block => b.stats.isEmpty
            case _ => false
          }) => true
      // if a comment is not indented, the parser keeps it with only an element, up to a blank line
      case _ => after.isEmpty && !tree.parent.is[Tree.Block] || !blankAfter && !t.hasBlankAfter ||
        t.hasBlankBeforeOrBetween
    }
    val last =
      if (all) t.values.last
      // not always the last child: the name of a class without a body
      else tree.findLastChild(sharesEndCommentWithParent)
        .nnMap(x => t.values.drop(x.endCommentOrNull.values.length - 1).headOrNull)
    val iter = t.values.iterator
    val indented = if (last eq null) Show.None else printComments(iter, _ eq last)
    // if not indented, the parser could attach these comments to the next tree
    val res = Show.indentOnly(indented, indents > 0 || !t.isDetached)
    s(newlinesBefore(t, force = false), Show.indentOnly(res, indents > 1), printComments(iter))
  }

  private def newlinesBefore(t: Tree.Comments, force: Boolean): Show.Result =
    printNewlines(t.newlinesBefore.max(if (force) 1 else 0), s())
  private def printNewlines(count: Int, none: Show.Result): Show.Result =
    if (count > 1) blank() else if (count > 0) n() else none
  // the structure printer keeps one comment per line
  private def printBegCommentsPlain(t: Tree.Comments): Show.Result =
    s(s(t.values.map(x => printComment(x, pre = n(), post = s(), layout = false))*), n())

  private def printEndCommentsPlain(t: Tree.Comments): Show.Result = {
    val rest = t.values.tail.map(x => printComment(x, pre = n(), post = s(), layout = false))
    s(printComment(t.values.head, layout = false), s(rest*), n())
  }

  // the leading comments `xs` of the tree that follows, with `newlines` before them
  private def printLeading(xs: List[Tree.Comment], newlines: Int): Show.Result =
    if (xs.isEmpty) s()
    else if (newlines > 0) s(printNewlines(newlines, s()), printComments(xs))
    else {
      val iter = xs.iterator
      // the attached comments stay on the line that introduces the tree
      val attached = printComments(iter, _.hasBreakAfter)
      Show.LeadingComments(attached, xs.hasBreakAfter, printComments(iter))
    }

  private[prettyprinters] def withComments(
      tree: Tree,
      layout: Boolean = true,
      after: Show.Result = Show.None,
      indents: Int = 1, // the levels that the comments under the tree indent
      blankAfter: Boolean = false, // the printer puts a blank line after the tree
      afterKeyword: Tree => Boolean = _ => false,
  )(syntax: Show.Result): Show.Result = {
    val beg = {
      val c = ownBegComments(tree)
      if (null eq c) syntax
      else if (!layout) s(printBegCommentsPlain(c), syntax)
      else if (afterKeyword(tree)) syntax
      // a body's comments go on lines of their own, at the column of its brace
      else if (opensBody(tree)) s(s(c.values.map(x => Show.outerNewline(printComment(x)))*), syntax)
      else { // a blank line inside an infix would end it
        val newlines = if (isAfterInfixLhs(tree)) c.newlinesBefore.min(1) else c.newlinesBefore
        s(printLeading(c.values, newlines), syntax)
      }
    }
    val end = {
      val c = if (endCommentsInside(tree)) null else ownEndComments(tree)
      if (null eq c) s()
      else if (!layout) printEndCommentsPlain(c)
      else if (hasEllipsisDelimiter(tree)) s() // `printEllipsis` prints them
      // what follows a modifier keeps its column, unless its tree continues after the comments
      else if (tree.is[Mod])
        i(printEndComments(c), c.newlinesBefore > 0 && !tree.parent.forall(_.is[Stat]))
      else if (tree.parent.forall {
          case _: Self => false
          case p: Pat.Alternative => (p.lhs ne tree) || isBarAfterDetachedBar(p)
          case p => p.lastChild eq tree
        }) printEndComments(c)
      else printEndComments(c, tree, after, indents, blankAfter)
    }
    val res = if ((after eq Show.None) && (end eq Show.None)) beg else Show.Sequence(beg, after, end)
    // keep the syntactic group, so that the parentheses go around the comments too
    syntax match {
      case x: Show.Meta if res ne x => m(x.data, res)
      case _ => res
    }
  }

}
