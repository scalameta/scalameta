package scala.meta.internal.semanticdb.scalac

import scala.meta.internal.NullableOps.*
import scala.meta.internal.inputs.*
import scala.meta.internal.scalacp.*
import scala.meta.internal.semanticdb as s

import scala.annotation.tailrec
import scala.collection.mutable
import scala.meta as m
import scala.reflect.ClassTag
import scala.reflect.internal.*
import scala.reflect.internal.{Flags as gf, util as gu}
import scala.tools.nsc.settings.ScalaVersion
import scala.util.control.NonFatal

import s.Implicits.*
import s.KnownSymbols as ks
import s.Scala.*

trait TextDocumentOps {
  self: SemanticdbOps =>

  import m.internal.trees.*
  import TextDocumentOps.*

  private lazy val gscalaPackageObject = g.definitions.ScalaPackageClass.packageObject

  private[meta] def initTextDocumentOps(interactiveOK: Boolean): Unit =
    if (isSupportedCompiler(interactiveOK = interactiveOK)) initTextDocumentOpsImpl()

  private[scalac] def initTextDocumentOpsImpl(): Unit = g.analyzer.addAnalyzerPlugin(TyperRecorder)

  def validateCompilerState(): Unit = {
    if (!g.settings.Yrangepos.value) sys.error("the compiler instance must have -Yrangepos enabled")
    if (g.useOffsetPositions) sys.error("the compiler instance must use range positions")
    if (!g.settings.plugin.value.exists(_.contains("semanticdb"))) sys
      .error("the compiler instance must use the semanticdb plugin")
    val analyzerClassName = g.analyzer.getClass.getName
    if (!analyzerClassName.contains("HijackAnalyzer")) sys
      .error(s"the compiler instance must use a hijacked analyzer, instead of $analyzerClassName")
    if (g.currentRun.phaseNamed("typer") != NoPhase) {
      if (g.phase.id < g.currentRun.phaseNamed("typer").id) sys
        .error("the compiler phase must be not earlier than typer")
    } else sys.error("the compiler instance does not have a typer phase")
    if (g.currentRun.phaseNamed("patmat") != NoPhase) {
      if (g.phase.id > g.currentRun.phaseNamed("patmat").id) sys
        .error("the compiler phase must be not later than patmat")
    } else {
      // do nothing
    }
  }

  import s.SymbolOccurrence.Role

  // walks each tree once, as a document does: its expandee, its original, itself, its children
  private[scalac] abstract class DocumentTraverser(source: gu.SourceFile) extends g.Traverser {

    // macro expandees can have cycles, keep tracks of visited nodes.
    protected val isVisited = mutable.Set.empty[g.Tree]

    override final def traverse(gtree: g.Tree): Unit =
      if (isVisited.add(gtree)) traverseUnvisited(gtree)

    protected def visit(gtree: g.Tree, hasOriginal: Boolean): Unit
    protected def enter(gtree: g.Tree): Unit = {}
    protected def leave(gtree: g.Tree): Unit = {}

    private def traverseUnvisited(gtree: g.Tree): Unit = {
      enter(gtree)
      val expandee = expandeeOf(gtree)
      if (null ne expandee) traverseExpandee(expandee)
      visit(gtree, traverseOriginal(gtree))
      super.traverse(gtree)
      leave(gtree)
    }

    /** traverses the macro call whose whole expansion is `gtree`, then `gtree` */
    private def traverseExpandee(gtree: g.Tree): Unit = if (isVisited.add(gtree)) {
      val att = attachmentOf(gtree, ExpansionOfTag)
      if (null ne att) traverseExpandee(att.expandee)
      traverseUnvisited(gtree)
    }

    // false if `tree` has no original
    private def traverseOriginal(gtree: g.Tree): Boolean = {
      gtree match {
        case OriginalTreeOf(original) => traverse(original)
        case CompoundTypeTreeOf(original) => traverse(original)
        case t: g.TypeTree if t.original != null =>
          traverse(t.original)
          // annotations in the original are untyped, like `@field` in `@(deprecated @field)`
          t.tpe match {
            case tpe: g.AnnotatedType => tpe.annotations.foreach { ann =>
                val gpos = ann.original.pos
                if (gpos.isRange && gpos.source == source) traverseAnnotation(ann)
              }
            case _ =>
          }
        case t: g.TypeTreeWithDeferredRefCheck => traverse(t.check())
        // traverse the typed copy of an argument of a Java annotation
        case t if t.tpe eq null =>
          val att = attachmentOf(t, TypedAnnotArgTag)
          if (null eq att) return false
          traverse(att.tree)
        // traverse the empty call of `List.apply` that scalac replaced with this `Nil`
        case t: g.Select if t.symbol eq g.definitions.NilModule =>
          val att = attachmentOf(t, EmptyListCallTag)
          if (null eq att) return false
          traverse(att.call)
        case _ => return false
      }
      true
    }

    protected def traverseAnnotations(gsym: g.Symbol): Unit =
      if (null ne gsym) gsym.annotations.foreach(traverseAnnotation)
    protected def traverseAnnotations(gtree: g.MemberDef): Unit = traverseAnnotations(gtree.symbol)

    /** traverses the original of `ann` and of each annotation nested in its arguments */
    private def traverseAnnotation(ann: g.AnnotationInfo): Unit = {
      traverse(ann.original)
      traverseNestedAnnotations(ann.assocs)
    }

    @tailrec
    private def traverseNestedAnnotations(gassocs: List[(g.Name, g.ClassfileAnnotArg)]): Unit =
      gassocs match {
        case gassoc :: rest =>
          traverseNestedAnnotation(gassoc._2)
          traverseNestedAnnotations(rest)
        case _ =>
      }

    private def traverseNestedAnnotation(garg: g.ClassfileAnnotArg): Unit = garg match {
      case t: g.NestedAnnotArg => traverseAnnotation(t.annInfo)
      case t: g.ArrayAnnotArg =>
        val gargs = t.args
        var i = 0
        while (i < gargs.length) {
          traverseNestedAnnotation(gargs(i))
          i += 1
        }
      case _ =>
    }

  }

  implicit class XtensionCompilationUnitDocument(unit: g.CompilationUnit) {

    // the tree index of the source, or an empty one if the source does not parse
    def toMtrees: TreeIndex =
      try {
        val msource = unit.toSource
        val mtrees = TreeIndex(msource)
        new MTreeIndexer(mtrees).apply(msource)
        mtrees
      } catch { case NonFatal(_) => TreeIndex.empty }

    private[meta] def toTextDocument: s.TextDocument = toTextDocument(None)

    private[meta] def toTextDocument(explicitDialect: Option[m.Dialect]): s.TextDocument = {
      startDocument(unit)
      try textDocument(explicitDialect)
      finally endDocument()
    }

    private def textDocument(explicitDialect: Option[m.Dialect]): s.TextDocument = {
      val occurrences = emptyOccurrenceMap()
      val samoccurrences = emptyOccurrenceMap()
      // SAM methods share positions with their classes.
      val sammethodoccurrences = emptyOccurrenceMap()
      val symbols = mutable.Map[String, s.SymbolInformation]()
      val synthetics = mutable.ArrayBuffer[s.Synthetic]()
      val syntheticTreeCache = new mutable.HashMap[g.Tree, s.Synthetic] // value can be null
      val msource = unit.toSource(explicitDialect)
      val mtrees = TreeIndex(msource)
      // the offset of an annotation -> its annottee if scalac expanded it, or null
      val mexpansions = mutable.LongMap.empty[m.Stat.WithMods]
      // a definition that a macro annotation built -> the written one that it stands for, or null
      val mwrittenDefs = mutable.HashMap.empty[g.Symbol, m.Tree]
      val mcolons = mutable.LongMap.empty[m.Pat] // the colon after a whole pattern -> the pattern
      val mfors = mutable.ArrayBuffer.empty[m.Term.ForClause] // outer first
      val mrenames = mutable.HashSet.empty[String] // the names that an import renames to
      var hasAnnottee = false // whether the document may hold annottee code
      // the range, tree class and symbol of each annottee synthetic already output
      val annotteeSyntheticKeys = mutable.HashSet.empty[(s.Range, Class[?], g.Symbol)]

      // Occurrences for names in val patterns, like `val (a, b) =`. Unlike the `occurrences` map, val pattern
      // occurrences uses "last occurrence wins" instead of "first occurrences wins" when disambiguating between
      // multiple symbols that resolve to the same position.
      val mpatoccurrences = emptyOccurrenceMap()

      def mstart(offset: Int): m.Tree = mtrees.mstart(offset)
      def mend(offset: Int): m.Tree = mtrees.mend(offset)
      @tailrec
      def mtreeOf[A >: Null <: AnyRef](mtree: m.Tree, offset: Int, atEnd: Boolean)(
          f: m.Tree => A,
      ): A = {
        if (null eq mtree) return null
        val res = f(mtree)
        if (null ne res) return res
        mtree.parent match {
          case Some(p) if (if (atEnd) p.pos.end else p.pos.start) == offset =>
            mtreeOf[A](p, offset, atEnd)(f)
          case _ => null
        }
      }
      @tailrec
      def mtreeOfAs[A >: Null <: AnyRef](mtree: m.Tree, offset: Int, atEnd: Boolean)(implicit
          ctag: ClassTag[A],
      ): A =
        if (null eq mtree) null
        else if (ctag.runtimeClass.isInstance(mtree)) mtree.asInstanceOf[A]
        else mtree.parent match {
          case Some(p) if (if (atEnd) p.pos.end else p.pos.start) == offset =>
            mtreeOfAs[A](p, offset, atEnd)
          case _ => null
        }
      // the first non-null value of `f` on the trees that start at `offset`, innermost first
      def mstartOf[A >: Null <: AnyRef](offset: Int)(f: m.Tree => A): A =
        mtreeOf[A](mstart(offset), offset, atEnd = false)(f)
      def mstartOfAs[A >: Null <: AnyRef: ClassTag](offset: Int): A =
        mtreeOfAs[A](mstart(offset), offset, atEnd = false)
      // the first non-null value of `f` on the trees that end at `offset`, innermost first
      def mendOf[A >: Null <: AnyRef](offset: Int)(f: m.Tree => A): A =
        mtreeOf[A](mend(offset), offset, atEnd = true)(f)
      def mendOfAs[A >: Null <: AnyRef: ClassTag](offset: Int): A =
        mtreeOfAs[A](mend(offset), offset, atEnd = true)
      // the innermost tree that contains `offset`, or null
      def mtreeAt(offset: Int): m.Tree = {
        @tailrec
        def iter(mtree: m.Tree): m.Tree =
          if ((null eq mtree) || mtree.contains(offset)) mtree else iter(mtree.parentOrNull)
        iter(mtrees.mbefore(offset))
      }
      // an anonymous name, `this` and `_` have lookups of their own
      def asName(mtree: m.Tree): m.Name = mtree match {
        case _: m.Name.Anonymous | _: m.Name.This | _: m.Name.Placeholder => null
        case t: m.Name if !t.pos.isEmpty => t
        case _ => null
      }
      // a name is a leaf, so it is the last tree that starts or ends at its offsets
      def mnameAt(offset: Int): m.Name = asName(mstart(offset))
      def mnameEndingAt(offset: Int): m.Name = asName(mend(offset))

      // the method's name in a method value, like `g` in `K.g`
      @tailrec
      def methodName(gtree: g.Tree): m.Name = gtree match {
        case t: g.Function => methodName(t.body)
        case t: g.Apply => methodName(t.fun)
        case t: g.TypeApply => methodName(t.fun)
        case t: g.RefTree if t.pos.isDefined => mnameAt(t.pos.point)
        case _ => null
      }

      /* Find the enumerator of a closure that scalac makes for a `for`. The point of the closure is
       * in its generator. Its end is in its guard or in the body of the `for`.
       */
      def forEnumerator(gpos: gu.Position): Option[m.Position] = {
        def findWithin[A >: Null <: m.Tree](iter: Iterator[A], beg: Int, end: Int): A = {
          while (iter.hasNext) {
            val res = iter.next()
            if (res.containsIncl(beg, end)) return res
          }
          null
        }

        val gpoint = gpos.point
        val gendIncl = gpos.end - 1
        val mfor = findWithin(mfors.reverseIterator, gpoint, gendIncl)
        if (null eq mfor) return None

        val menums = mfor.enums
        val menum = findWithin(menums.iterator, gendIncl, gendIncl) match {
          case t: m.Enumerator.Guard => t
          case _: m.Enumerator.Val => null // a value is not a function in the source
          case _ => findWithin(menums.iterator, gpoint, gpoint)
        }
        if (null eq menum) None else Some(menum.pos)
      }

      // scalac drops `implicit` from a partial function lambda's parameter
      def isImplicitPartialFunctionLambdaParam(gs: g.Symbol): Boolean =
        isPartialFunctionLambdaParam(gs) && {
          val t = mpartialFunctionLambdaParam(gs)
          (null ne t) && t.mods.exists(_.is[m.Mod.Implicit])
        }
      def mpartialFunctionLambdaOf(gparam: g.Symbol): m.Term = {
        /* we make the following assumptions about `gparam`:
         * - it points to a position somewhere within the lambda's parameter
         * - however, if it's a placeholder, it points to the placeholder itself */
        val point = gparam.pos.pointOrElse(-1)
        @tailrec
        def iter(mtree: m.Tree, isPlaceholder: Boolean): m.Term = mtree match {
          case null => null
          // a parameter of a `for` has no lambda in the source
          case _: m.Enumerator if !isPlaceholder => null
          case t: m.Term.AnonymousFunction if isPlaceholder => t
          case t: m.Term.Function if {
                val p = t.paramClause.values.onlyOrNull
                (null ne p) && p.contains(point)
              } => t
          case t => iter(t.parentOrNull, isPlaceholder)
        }
        val mtree = mtrees.mbefore(point)
        iter(mtree, mtree.isInstanceOf[m.Term.Placeholder])
      }
      def mpartialFunctionLambdaParam(gs: g.Symbol): m.Term.Param =
        mpartialFunctionLambdaOf(gs) match {
          case t: m.Term.Function => t.paramClause.values.head
          case _ => null
        }
      def partialFunctionLambdaPos(gcls: g.Symbol): m.Position = {
        val gparam = partialFunctionParamFromClass(gcls)
        if (!isPartialFunctionLambdaAnyParam(gparam)) null
        else mpartialFunctionLambdaOf(gparam) match {
          case null => null
          case t => t.pos
        }
      }

      /*
       * Methods to save symbols, occurrences, etc
       */

      def addOccurrenceFromSemantic(mpos: m.Position, ssym: String, role: Role): Unit =
        if (ssym != Symbols.None) occurrences(mpos) = Occurrence(ssym, role)

      def setSamOccurrence(
          gsym: g.Symbol,
          mdef: m.Position,
          map: mutable.Map[m.Position, Occurrence],
      ) = {
        val ssym = toSemantic(gsym)
        if (ssym == Symbols.None) null
        else {
          // keep the definition of each nested lambda that starts at this position
          val occ = map.getOrElse(mdef, null)
          val sdef = if (occ eq null) ssym else Symbols.Multi(occ.symbol.asMulti(ssym :: Nil))
          map(mdef) = Occurrence(sdef, Role.DEFINITION)
          saveSymbolFromSemantic(gsym, ssym)
        }
      }

      def addSamOccurrence(gt: g.Function, sam: global.SAMFunction, isFor: Boolean): Unit = {
        // the source does not have the check that scalac adds for a pattern that can fail
        if (isRefutabilityCheck(gt)) return
        val samSym = sam.synthCls
        def atPos(mpos: m.Position): Unit = {
          val entry = samSym.info.decls.elems
          if (entry eq null) return
          if (setSamOccurrence(samSym, mpos, samoccurrences) eq null) return

          val gmethod = entry.sym
          val info = setSamOccurrence(gmethod, mpos, sammethodoccurrences)
          if (info eq null) return

          // the method takes the lambda's parameters, also in its result type
          val gparams = gt.vparams.map(_.symbol)
          val gtpe = gmethod.info
          val gsig = toSemanticSig(
            g.MethodType(gparams, gtpe.resultType.substSym(gtpe.params, gparams)),
            SymlinkChildren,
          )
          // for an existential type, like `G[_]`, scalac does not find the overridden method
          val overrides =
            if (config.overrides.isOn) {
              val samOverrides = (sam.sam :: sam.sam.allOverriddenSymbols).map(toSemantic)
              (info.overriddenSymbols ++ samOverrides).distinct
            } else info.overriddenSymbols
          symbols(info.symbol) = info.copy(signature = gsig, overriddenSymbols = overrides)
        }
        val gsym = gt.symbol
        val gpos = gt.pos
        if (gpos.isDefined && (gsym ne null) && !config.symbols.isNone) {
          val gbeg = gpos.start
          val gend = gpos.end
          // the largest tree from `mtree` within the function, like `K.g` or `g[Int]`
          @tailrec
          def outermost(mtree: m.Tree): m.Tree = mtree.parent match {
            case Some(p) if p.pos.start >= gbeg && p.pos.end <= gend => outermost(p)
            case _ => mtree
          }
          if (isFor) forEnumerator(gpos).foreach(atPos)
          else mstartOf[m.Position](gbeg) {
            case t: m.Term.FunctionLike => t.pos
            case t: m.Term.AnonymousFunction => t.pos
            case t: m.Term.PartialFunction => t.pos
            case _ => null
          } match {
            // scalac sets a transparent position on a method value, even inside a placeholder
            case mpos: m.Position if !gpos.isTransparent => atPos(mpos)
            case _ => methodName(gt.body) match {
                case name: m.Name =>
                  val mpos = outermost(name).pos
                  if (mpos.start == gbeg && mpos.end == gend) atPos(mpos)
                case _ =>
              }
          }
        }
      }

      def addPatOccurrenceFromSemantic(mpos: m.Position, ssym: String): Unit =
        if (ssym != Symbols.None) mpatoccurrences(mpos) = Occurrence(ssym, Role.DEFINITION)

      def saveSymbol(gs: g.Symbol): Unit = if (isUsefulSymbolInformation(gs)) saveSymbolDo(gs)
      def saveSymbolDo(gs: g.Symbol): Unit = saveSymbolFromSemantic(gs, toSemantic(gs))
      def saveSymbolFromSemantic(gs: g.Symbol, ssym: String): s.SymbolInformation = {
        val gdecl = if (ssym.hasLocalFormat) localDeclaration(ssym, gs) else gs
        val info0 = gdecl.toSymbolInfo(SymlinkChildren, ssym)
        val info =
          if (!isImplicitPartialFunctionLambdaParam(gdecl)) info0
          else info0.withProperties(info0.properties | s.SymbolInformation.Property.IMPLICIT.value)
        symbols(ssym) = info
        info
      }
      // a synthetic can include a parameter that has no occurrence
      def shouldNotSaveSymbol(gsym: g.Symbol, isInSynthetic: Boolean = false): Boolean =
        config.symbols.isNone || gsym == null || gsym.hasPackageFlag ||
          isUselessSymbolInformation(gsym) || isTemporary(gsym) ||
          !isInSynthetic && isHiddenParameter(gsym)
      def shouldNotSaveSemanticSymbol(ssym: String): Boolean = ssym == Symbols.None ||
        config.symbols.isLocalOnly && !ssym.hasLocalFormat

      object MyTreeIndexerTraverser extends MTreeIndexer(mtrees) {
        // the start of the colon after a pattern that has a type, or -1
        private def typedColon(mpat: m.Pat): Int =
          if (!mpat.parent.is[m.Pat.Typed]) -1
          else {
            val mtoks = mpat.tokens
            val pred = (t: m.Token) => t.isAny[m.Token.Trivia, m.Token.RightParen]
            mtoks.findWideNotOrNull(pred, mtoks.length) match {
              case t: m.Token.Colon => t.start
              case _ => -1
            }
          }
        override protected def visit(mtree: m.Tree): Unit = mtree match {
          case mtree: m.Pat.Wildcard => if (isWholePat(mtree)) {
              // scalac before 2.13.17 puts the value of `val (_: Int) = 1` at the colon
              val colon = typedColon(mtree)
              if (colon >= 0) mcolons(colon) = mtree
            }
          // scalac before 2.13.17 puts the value of `val (a: Int) = 1` at the colon
          case mtree: m.Pat.Var => if (isWholePat(mtree)) {
              val colon = typedColon(mtree)
              if (colon >= 0) mcolons(colon) = mtree
            }
          case mtree: m.Term.ForClause => mfors += mtree
          case mtree: m.Importee.Rename => mrenames += mtree.rename.value
          case _ =>
        }
      }

      object MyDocumentTraverser extends DocumentTraverser(unit.source) {
        private var genclosing: List[g.Tree] = Nil // the current tree and its parents
        private val gnewNames: mutable.HashSet[g.Name] = mrenames.map(encodedTerm)
        // rename importees enclosing current tree
        private var grenames: List[Rename] = Nil
        // an importee renaming `target` to `name`, within a `gtree` block at `start`
        private case class Rename(gtree: g.Tree, name: g.Name, start: Int, target: g.Symbol)
        // for each template, the getters with a tree in its body
        private val ggetterTrees = mutable.HashMap.empty[g.Template, Set[g.Symbol]]
        private val grenameBindings = {
          val att = attachmentOf(unit.body, RenameBindingsTag)
          if (null ne att) att.byStart else NoRenames.byStart
        }

        /** a parameter of a named argument, and the rank of the application that passes it */
        private final class NamedParam(var gparam: g.Symbol = null, var rank: Int = -1) {
          def update(gparam: g.Symbol, rank: Int): Unit =
            if (rank > this.rank) {
              this.gparam = gparam
              this.rank = rank
            } else if (rank == this.rank && (this.gparam ne gparam)) this.gparam = g.NoSymbol
        }

        /** each named argument -> its parameter, or `NoSymbol` if two candidates are different */
        private val gnamedParams = mutable.LinkedHashMap.empty[m.Term.Name, NamedParam]
        private lazy val grootImports = g.analyzer.rootContext(unit).imports.map(_.tree)

        private def gettersFor(t: g.Template) = ggetterTrees.getOrElseUpdate(
          t,
          t.body.iterator.collect { case d: g.DefDef if d.symbol.isGetter => d.symbol }.toSet,
        )

        /** whether `gtree` is the read of an enclosing call to `ssetter`, as in `x.v += 1` */
        private def isReadOfSetter(gtree: g.Tree, ssetter: String): Boolean = {
          if (!gtree.isInstanceOf[g.RefTree]) return false
          val gsym = gtree.symbol
          if (!gsym.isMethod) return false
          val gpos = gtree.pos
          var gtrees = genclosing
          while (gtrees ne Nil) {
            gtrees.head match {
              case g.Apply(f: g.Select, _)
                  if gpos.samePointAs(f.pos) && f.name == gsym.setterName =>
                return toSemantic(f.symbol) == ssetter
              case _ =>
            }
            gtrees = gtrees.tail
          }
          false
        }

        /**
         * whether the name `mname` of a parameter also defines `gsym`, a parameter of a method. The
         * name does not define `gsym` if scalac added `gsym` or its method, such as a default
         * getter. scalac marks such a parameter or method as synthetic.
         */
        private def isDerivedParam(mname: m.Name, gsym: g.Symbol): Boolean =
          hasAllFlags(gsym, gf.PARAM, gf.SYNTHETIC) &&
            (mname.parent match {
              case Some(p: m.Member.Param) if p.name eq mname =>
                val gowner = gsym.owner
                gowner.isMethod && !gowner.isSynthetic
              case _ => false
            })

        /** whether a macro built the tree at `gpos` */
        private def isExpansion(gpos: g.Position): Boolean = gpos.isOffset && {
          // scalac sets the missing positions of a macro's trees to the call or annotation
          val gpoint = gpos.point
          isExpandedAnnotationAt(gpoint) || isMacroCallAt(gpoint, genclosing)
        }
        @tailrec
        private def isMacroCallAt(gpoint: Int, gtrees: List[g.Tree]): Boolean = gtrees match {
          case gtree :: rest =>
            val expandee = expandeeOf(gtree)
            (null ne expandee) && expandee.pos.pointOrElse(-1) == gpoint ||
            isMacroCallAt(gpoint, rest)
          case _ => false
        }

        /** whether the traversal has entered a stabilizer */
        private var hasStabilizer = false

        /**
         * whether the current tree is in a member of a macro annotation's expansion, or in a
         * written qualifier that scalac stabilizes
         */
        def isWrittenOffsetCode: Boolean = hasAnnottee && isAnnotteeCode ||
          hasStabilizer && isStabilizedCode(genclosing)

        @tailrec
        private def isStabilizedCode(gtrees: List[g.Tree]): Boolean = gtrees match {
          case gtree :: rest => !gtree.pos.isRange &&
            (gtree match {
              // scalac sets a written stabilizer's block to the range of the stabilized call
              case t: g.ValDef
                  if isStabilizer(t.symbol) && (rest ne Nil) && rest.head.pos.isRange => true
              // the expansion of a def macro call is not written code
              case _ => !isMacroExpansion(gtree) && isStabilizedCode(rest)
            })
          case _ => false
        }

        /** whether the current tree is in a member of a macro annotation's expansion */
        private def isAnnotteeCode: Boolean = isAnnotteeCode(genclosing)
        @tailrec
        private def isAnnotteeCode(gtrees: List[g.Tree]): Boolean = gtrees match {
          case gtree :: rest =>
            val gpos = gtree.pos
            // scalac makes every position of an expansion an offset
            !gpos.isRange &&
            (gtree match {
              case _: g.MemberDef if gpos.isDefined && isExpandedAnnotationAt(gpos.point) => true
              // the companion that a macro returns as written; scalac's own is synthetic
              case t: g.ModuleDef
                  if gpos.isDefined && ((rest eq Nil) || rest.head.pos.isRange) &&
                    !t.symbol.isSynthetic => true
              case t: g.DefDef if t.symbol.isDefaultGetter => false
              case _ =>
                val expandee = expandeeOf(gtree)
                // skip the expansion of a written def macro call
                if (null eq expandee) isAnnotteeCode(rest)
                else (expandee eq gtree) && isAnnotteeCode(rest.drop(1))
            })
          case _ => false
        }

        /**
         * Whether the current tree is in a def macro's expansion. A macro call that another call
         * expands to is in that expansion; the arguments of a written macro call are not.
         */
        def isMacroExpansionCode: Boolean = isMacroExpansionCode(genclosing)
        @tailrec
        private def isMacroExpansionCode(gtrees: List[g.Tree]): Boolean = gtrees match {
          case gtree :: rest =>
            val expandee = expandeeOf(gtree)
            if (null eq expandee) isMacroExpansionCode(rest)
            // the root of a written call's expansion encloses the call only in the traversal
            else (expandee ne gtree) || (null ne attachmentOf(gtree, ExpansionOfTag)) ||
            isMacroExpansionCode(rest.drop(1))
          case _ => false
        }

        /** whether the position is one that a macro annotation gives to code that it builds */
        private def isAnnotationBuiltPos(gpos: gu.Position): Boolean = gpos.source != unit.source ||
          isExpandedAnnotationAt(gpos.point)

        private def isExpandedAnnotationAt(point: Int): Boolean = mexpansions.getOrNull(point) ne
          null

        private def writesName(mname: m.Name, t: g.RefTree): Boolean = mname match {
          case n: m.Term.Name if isBoundTo(n, t.symbol) => true
          case _ => isWrittenName(mname, t.symbol, t.name)
        }

        /** whether the select is written, unlike one that scalac adds at its qualifier's point */
        def isWrittenSelect(t: g.Select): Boolean = {
          val gpos = t.pos
          val mname = if (gpos.source == unit.source) mnameAt(gpos.point) else null
          (null ne mname) && !mname.isDefinition && writesName(mname, t) && {
            val gqual = t.qualifier
            !gpos.samePointAs(gqual.pos) ||
            (gqual match {
              case _: g.This => true
              case q: g.RefTree => !writesName(mname, q)
              case _ => false
            })
          }
        }

        private def rangeOf(mtree: m.Tree, point: Int): gu.Position =
          rangeOf(mtree.pos.start, point, mtree.pos.end)
        private def rangeOf(start: Int, point: Int, end: Int): gu.Position = gu.Position
          .range(unit.source, start, point, end)

        /** the least and the greatest written point of a subtree */
        private object WrittenPoints extends g.Traverser {
          var min, max = -1
          def collect(gt: g.Tree): Unit = {
            min = Int.MaxValue
            max = -1
            traverse(gt)
          }
          override def traverse(gt: g.Tree): Unit = {
            val gpos = gt.pos
            if (gpos.isDefined && !isAnnotationBuiltPos(gpos)) {
              val point = gpos.point
              if (point < min) min = point
              if (point > max) max = point
            }
            gt match {
              case OriginalTreeOf(orig) => traverse(orig) // a folded constant
              case _ => super.traverse(gt)
            }
          }
        }

        /** the range of the smallest written tree that contains the written points of `gt` */
        private def envelope(gt: g.Tree, gpos: gu.Position): gu.Position = {
          WrittenPoints.collect(gt)
          val min = WrittenPoints.min
          val max = WrittenPoints.max
          if (max < 0) gpos
          else if (min == max && !gt.isInstanceOf[g.DefTree] && {
              val mname = mnameAt(min)
              (null ne mname) && mname.isDefinition
            }) gpos
          else {
            var mtree = mtreeAt(min)
            while ((null ne mtree) && !mtree.contains(max)) mtree = mtree.parentOrNull
            if (null eq mtree) gpos else rangeOf(mtree, gpos.point)
          }
        }

        @tailrec
        private def localValPos(
            gsym: g.Symbol,
            gtrees: List[g.Tree],
            gpos: gu.Position,
        ): gu.Position = gtrees match {
          case head :: rest =>
            val grhs = head match {
              case b: g.Block => localValRhs(b.stats, gsym)
              case _ => null
            }
            if (null ne grhs) writtenPos(grhs) else localValPos(gsym, rest, gpos)
          case _ => gpos
        }
        @tailrec
        private def localValRhs(gstats: List[g.Tree], gsym: g.Symbol): g.Tree = gstats match {
          case (v: g.ValDef) :: _ if v.symbol eq gsym => v.rhs
          case _ :: rest => localValRhs(rest, gsym)
          case _ => null
        }

        /**
         * whether `t` is the outermost call of a `for`, not that of a guard or a value definition
         */
        private def isOutermostFor(t: g.Apply): Boolean = funSelect(t.fun).name !=
          g.nme.withFilter &&
          (t.args match {
            case (f: g.Function) :: Nil => forClosureBody(f) match {
                case b: g.Block => !b.pos.isDefined || (null eq forValAt(b.pos.point))
                case _ => true
              }
            case _ => true
          })

        /** the value definition of a `for` whose pattern contains `point`, or null */
        private def forValAt(point: Int): m.Enumerator.Val = enumeratorOf(mtreeAt(point)) match {
          case v: m.Enumerator.Val if v.pat.contains(point) => v
          case _ => null
        }
        @tailrec
        private def enumeratorOf(mtree: m.Tree): m.Tree = mtree match {
          case null | _: m.Enumerator => mtree
          case _ => enumeratorOf(mtree.parentOrNull)
        }

        /** the last value definition of the run that starts at `mval`, or null */
        @tailrec
        private def getLastVal(
            menums: List[m.Enumerator],
            mval: m.Enumerator.Val,
            last: m.Enumerator.Val,
        ): m.Enumerator.Val = menums match {
          case e :: rest if last eq null => getLastVal(rest, mval, if (e eq mval) mval else null)
          case (e: m.Enumerator.Val) :: rest => getLastVal(rest, mval, e)
          case _ => last
        }

        /** whether `gt` is the root of a def macro's expansion */
        private def isMacroExpansion(gt: g.Tree): Boolean = {
          val expandee = expandeeOf(gt)
          (null ne expandee) && (gt ne expandee)
        }

        /**
         * the range of the parent that contains the point of `gpos`, or `gpos` if no parent
         * contains that point
         * @param gpos
         *   the position of a super constructor call
         */
        def parentPos(gpos: gu.Position): gu.Position = {
          val point = gpos.pointOrElse(-1)
          val minit = minitOf(mtreeAt(point))
          if (null eq minit) gpos else rangeOf(minit, point)
        }

        /** the position that `gt`, a tree of annottee code, has without the macro annotation */
        @tailrec
        def writtenPos(gt: g.Tree): gu.Position = {
          val gpos = gt.pos
          if (!gpos.isDefined || gpos.isRange || isAnnotationBuiltPos(gpos) || isMacroExpansion(gt))
            gpos
          else gt match {
            case t: g.Apply if g.treeInfo.isSuperConstrCall(t) => parentPos(gpos)
            case t: g.ApplyToImplicitArgs => writtenPos(t.fun)
            case t: g.ApplyImplicitView =>
              val arg = t.args.onlyOrNull
              if (null eq arg) gpos else writtenPos(arg)
            case t: g.TypeApply if hasInferredArgs(t, inAnnottee = true) => writtenPos(t.fun)
            // without a macro annotation, only the outermost call of a `for` has a range
            case t: g.Apply if isForFun(t.fun) && !isWrittenSelect(funSelect(t.fun)) =>
              mtreeAt(gpos.point) match {
                case e: m.Enumerator => e.parent match {
                    case Some(p: m.Term.EnumeratorsBlock)
                        if (p.enums.head eq e) && isOutermostFor(t) =>
                      rangeOf(p.parentOrNull, gpos.point)
                    case _ => gpos
                  }
                case _ => gpos
              }
            case t: g.Select =>
              if (isWrittenSelect(t)) mnameAt(gpos.point).parent match {
                // an operator's select spans its operand too
                case Some(p: m.Term.ApplyInfix) if p.op.pos.start == gpos.point =>
                  if (p.isLeftAssoc) rangeOf(p.pos.start, gpos.point, p.op.pos.end)
                  else rangeOf(p.op.pos.start, gpos.point, p.pos.end)
                case _ => envelope(t, gpos)
              }
              else { // a select that scalac adds at its qualifier's position
                val gname = t.name
                if ((isForName(gname) || isOtherName(gname) || gname == g.nme.CONSTRUCTOR) &&
                  gpos == t.qualifier.pos) writtenPos(t.qualifier)
                else gpos
              }
            case t: g.Ident =>
              val gsym = t.symbol
              mstart(gpos.point) match {
                case mt: m.Name if (asName(mt) ne null) && !mt.isDefinition && writesName(mt, t) =>
                  rangeOf(mt, gpos.point)
                case _ if null eq gsym => gpos
                // the parser places a placeholder's parameter at its `_`
                case mt: m.Term.Placeholder if gsym.isParameter => rangeOf(mt, gpos.point)
                // a local `val` that scalac adds holds written code, such as a lifted qualifier
                case _ =>
                  if (gsym.isSynthetic || gsym.isArtifact) localValPos(gsym, genclosing, gpos)
                  else gpos
              }
            case t: g.Block => // a run of value definitions in a `for`, from the first to the last
              val begVal = forValAt(gpos.point)
              val endVal =
                if (null eq begVal) null
                else begVal.parent match {
                  case Some(p: m.Term.EnumeratorsBlock) => getLastVal(p.enums, begVal, null)
                  case _ => null
                }
              if (null eq endVal) envelope(t, gpos)
              else rangeOf(begVal.pos.start, gpos.point, endVal.pos.end)
            case t => envelope(t, gpos)
          }
        }

        /** the written range of `gt` if it refers to a `val` that holds a moved qualifier */
        def movedQualifierPos(gt: g.Tree): gu.Position = gt match {
          case t: g.Ident if isMovedQualifier(t.symbol) => writtenPos(t)
          case _ => g.NoPosition
        }
        private def isMovedQualifier(gsym: g.Symbol): Boolean = (null ne gsym) &&
          (isStabilizer(gsym) || gsym.isArtifact && gsym.name.startsWith(g.nme.QUAL_PREFIX))

        private def trySymbolDefinition(gsym: g.Symbol): Unit = {
          if (shouldNotSaveSymbol(gsym)) return
          val symbol = toSemantic(gsym)
          if (shouldNotSaveSemanticSymbol(symbol)) return
          val symInfo = saveSymbolFromSemantic(gsym, symbol)

          if (gsym.isClass && !gsym.isTrait) {
            val gpos = gsym.pos
            if (gsym.isAnonymousClass && gpos.isDefined && !isExpansion(gpos)) {
              val mpos = partialFunctionLambdaPos(gsym)
              val mdef = if (mpos ne null) mpos else toMeta(gpos.focus)
              addOccurrenceFromSemantic(mdef, symbol, Role.DEFINITION)
            }
            val gprim = gsym.primaryConstructor
            saveSymbol(gprim)
            gprim.info.paramss.flatten.foreach(saveSymbol)
          }
          if (gsym.isGetter) {
            val gsetter = gsym.setterIn(gsym.owner)
            saveSymbol(gsetter)
            gsetter.info.paramss.flatten.foreach(saveSymbol)
          }
          if (isUsefulField(gsym) && gsym.isMutable) {
            val setterInfos = Synthetics.setterInfos(symInfo, SymlinkChildren)
            setterInfos.foreach(info => symbols(info.symbol) = info)
          }
        }
        // A `val`/`var` parameter of a primary constructor (and any plain parameter that scalac
        // turns into a field) gives rise to more than one symbol: the accessor (the getter, or the
        // underlying field) and the constructor PARAMETER symbol. References resolve to the
        // accessor (see the #1538 FIXME below), but per
        // https://github.com/scalameta/scalameta/issues/1327 the definition site covers both, so
        // we tuck the constructor parameter into a multi-symbol that `finalOccurrences` expands
        // into a second occurrence sharing the parameter's range.
        // Scalac keeps no symbol-level link from a param accessor back to the constructor
        // parameter it stems from, so pairing them by name is the available relation — the same
        // one the compiler itself uses, and the same one scalacp's SymbolInformationOps uses to
        // go in the opposite direction.
        private def withCtorParam(gsym: g.Symbol, ssym: String): String =
          if (!gsym.isParamAccessor) ssym
          else gsym.owner.primaryConstructor.info.paramss.flatten
            .find(x => symbolName(x) == symbolName(gsym))
            .fold(ssym)(gparam => Symbols.Multi(ssym, toSemantic(gparam)))
        /* if scalac builds a tree of its own at a name, such as the tuple of a `for` at a binder,
         * the tree has another name. If the language rewrites a name, such as `x = 1` into `x_=`,
         * scalac derives the new name from the written one */
        private def isWrittenName(
            mname: m.Name, // the name in the source
            gsym: g.Symbol, // the symbol that scalac pairs with `mname`
            gname: g.Name, // the name of scalac's tree, or of `gsym`
        ): Boolean = g.nme.isSetterName(gname) || {
          val name = gname.decoded
          val mvalue = mname.value
          def isConcat(outer: String, prefix: String, suffix: String): Boolean = outer.length ==
            prefix.length + suffix.length && outer.startsWith(prefix) && outer.endsWith(suffix)
          name == mvalue ||
          mvalue.length == name.length + 1 && mvalue.startsWith(name) && mvalue.isAssignmentOp ||
          isConcat(name, "unary_", mvalue) ||
          !gsym.isMethod && isConcat(name, mvalue, g.nme.LOCAL_SUFFIX_STRING) ||
          gsym.isClass && mname.isInstanceOf[m.Term.Name] && gsym.thisSym.nameString == mvalue
        }
        private def success(mtree: m.Name, gsym0: g.Symbol, gtree: g.Tree = null): Unit = {
          // We cannot be guaranteed that all symbols have a position, see
          // https://github.com/scalameta/scalameta/issues/665
          // Instead of crashing with "unsupported file", we ignore these cases.
          if ((null eq mtree) || (null eq gsym0)) return
          // scalac types a reference to `self` in `class C { self => }` as `C.this`
          if (gsym0.isClass && mtree.isInstanceOf[m.Term.Name]) {
            val gself = gsym0.thisSym
            if ((gself ne gsym0) && gself.nameString == mtree.value) return success(mtree, gself)
          }
          if (isUselessOccurrence(gsym0)) return
          // a parameter that scalac adds has the position of the one it copies
          if (mtree.isDefinition && isAddedParameter(gsym0)) return
          if (gsym0.isImplicitPrimitiveConversion(mtree)) return
          // scalac puts the constructor of `@a.B` at `a`
          if (gsym0.isConstructor && mtree.isInstanceOf[m.Term.Name]) return
          val pos = mtree.pos
          if (pos == m.Position.None) return
          val prev = occurrences.getOrElse(pos, null)
          if (prev ne null) {
            val ssym = prev.symbol
            // record the getter once: a multi-symbol already has it
            if (!ssym.isMulti && isReadOfSetter(gtree, ssym) ||
              // a written parameter also defines the parameters that a macro copies from it (#1327)
              prev.role == Role.DEFINITION && isDerivedParam(mtree, gsym0)) {
              val sother = toSemantic(gsym0)
              if (sother != Symbols.None && !ssym.containsSymbol(sother))
                occurrences(pos) = prev.copy(symbol = Symbols.Multi(ssym, sother))
            }
            return
          }

          val gsym =
            if (gsym0.isConstructor && !mtree.isAny[m.Name.Anonymous, m.Name.This]) gsym0.owner
            else if (isPartialFunctionLambdaAnyParam(gsym0)) partialFunctionParamFromAnyParam(gsym0)
            else gsym0

          val register: String => Unit =
            if (mtree.isDefinition)
              if (!isValPatName(mtree)) addOccurrenceFromSemantic(pos, _, Role.DEFINITION)
              else if (symbolName(gsym) == mtree.value) addPatOccurrenceFromSemantic(pos, _)
              else null
            else addOccurrenceFromSemantic(pos, _, Role.REFERENCE)
          if (register eq null) return
          val symbol = toSemantic(gsym)
          if (symbol == Symbols.None) return

          register(if (mtree.isDefinition) withCtorParam(gsym, symbol) else symbol)

          def tryWithin(mname: m.Name, gsym0: g.Symbol): Unit = if (null ne mname) {
            val gsym = gsym0.getterIn(gsym0.owner).orElse(gsym0)
            if (!gsym.hasAccessBoundary) return
            val within1 = gsym.privateWithin
            val within2 = within1.owner.info.member {
              val wname = within1.name
              if (wname.isTermName) wname.toTypeName else wname.toTermName
            }
            success(mname, wrapAlternatives("<within " + symbol + ">", within1, within2))
          }
          tryWithin(withinOf(mtree), gsym)
          tryWithin(
            mtree.parent match {
              case Some(p: (m.Member & m.Stat.WithCtor)) if p.name eq mtree => withinOf(p.ctor.mods)
              case _ => null
            },
            gsym.primaryConstructor,
          )
        }
        @tailrec
        private def successes(res: List[(m.Name, g.Symbol)]): Unit = res match {
          case Nil =>
          case (mtree, gsym) :: tail =>
            success(mtree, gsym)
            successes(tail)
        }
        // define the symbol that scalac created for an underscore, like in `_ + 1` or `List[_]`
        private def defineUnderscore(gtree: g.Tree): Unit =
          defineUnderscore(findUnderscore(gtree), gtree.symbol)
        private def defineUnderscore(mpos: m.Position, gsym: g.Symbol): Unit = if (mpos ne null) {
          val gdef =
            if (isPartialFunctionLambdaAnyParam(gsym)) partialFunctionParamFromAnyParam(gsym)
            else gsym
          addOccurrenceFromSemantic(mpos, saveUnderscore(gdef), Role.DEFINITION)
        }
        private val munderscore: m.Tree => m.Tree = {
          case t @ (_: m.Name.Placeholder | _: m.Term.Placeholder | _: m.Type.Wildcard) => t
          case t: m.Pat.Wildcard if isWholePat(t) => t
          case _ => null
        }
        // the underscore at a tree that has no occurrence yet, or null
        private def findUnderscore(gtree: g.Tree): m.Position = {
          val gpos = gtree.pos
          if (!gpos.isDefined) return null
          val mpos = findUnderscore(gpos.start)
          if (mpos ne null) mpos else findUnderscore(gpos.point)
        }
        private def findUnderscore(offset: Int): m.Position = {
          val mtree = mstartOf[m.Tree](offset)(munderscore) match {
            case null => mcolons.getOrNull(offset) match {
                case t: m.Pat.Wildcard => t
                case _ => null
              }
            case t => t
          }
          if (null eq mtree) null
          else {
            val mpos = mtree.pos.trunc(1)
            if (occurrences.contains(mpos)) null else mpos
          }
        }
        private def saveUnderscore(gsym: g.Symbol): String = {
          // define the getter rather than its field, and never an anonymous self
          if (isUseless(gsym) || isAnonymousSelfParameter(gsym)) return Symbols.None
          val ssym = toSemantic(gsym)
          if (!config.symbols.isNone && !shouldNotSaveSemanticSymbol(ssym))
            saveSymbolFromSemantic(gsym, ssym)
          ssym
        }
        /* the name of the constructor at `offset`. An empty primary constructor is at its template,
         * or at the end of its class if the template is empty. */
        private def mctorAt(offset: Int): m.Name = mstartOf[m.Name](offset) {
          case t: m.Ctor => t.name
          case t: m.Template => t.parent match {
              case Some(p: m.Stat.WithCtor) if p.ctor.pos.start == t.pos.start => p.ctor.name
              case _ => null
            }
          case _ => null
        } match {
          case t: m.Name => t
          case _ => mendOf[m.Name](offset) {
              case t: m.Stat.WithCtor if t.ctor.pos.start == t.pos.end => t.ctor.name
              case _ => null
            }
        }
        @tailrec
        private def initOf(mtpe: m.Type): m.Init = mtpe.parent match {
          case Some(p: m.Type.Apply) if p.tpe eq mtpe => initOf(p)
          case Some(p: m.Init) if p.tpe eq mtpe => p
          case _ => null
        }
        // scalac puts the constructor reference of `n.B(1)` at `B`
        private def initNamedBy(mtpe: m.Type): m.Init = mtpe.parent match {
          case Some(p: m.Type.Select) if p.name eq mtpe => initOf(p)
          case Some(p: m.Type.Project) if p.name eq mtpe => initOf(p)
          case _ => mtpe match {
              case _: m.Type.Select | _: m.Type.Project | _: m.Type.Apply => null
              case _ => initOf(mtpe)
            }
        }
        private val mctorRef: m.Tree => m.Name = {
          case t: m.Term.New => t.init.name
          case t: m.Init => t.name
          case t: m.Type =>
            val init = initNamedBy(t)
            if (null eq init) null else init.name
          case _ => null
        }
        // the name of the constructor that `new`, an init or its type name refers to at `offset`
        private def mctorRefAt(offset: Int): m.Name = mstartOf[m.Name](offset)(mctorRef)
        // the type of the init at `offset`
        private def mparentAt(offset: Int): m.Type = mstartOf[m.Type](offset) {
          case t: m.Type => t.parent match {
              case Some(p: m.Init) if p.tpe eq t => t
              case _ => null
            }
          case _ => null
        }
        private def mselfTypeAt(offset: Int): m.Type = mstartOf[m.Type](offset) {
          case t: m.Type => t.parent match {
              case Some(_: m.Self) => t
              case _ => null
            }
          case _ => null
        }
        // the type argument of the `classOf` at `offset`
        private def mclassOfAt(offset: Int): m.Type = mstartOf[m.Type](offset) {
          case t: m.Term.ApplyType => t.fun match {
              case fun: m.Term.Name if fun.value == Symbols.ClassOfLabel =>
                t.targClause.values.onlyOrNull
              case _ => null
            }
          case _ => null
        }
        private def msuperAt(end: Int): m.Term.Super = mendOfAs[m.Term.Super](end)
        private val mvalPatVarAtStart: m.Tree => m.Pat.Var = {
          case t: m.Pat.Extract => if (IsOldBehaviourOnPats) null else extractVar(t)
          case _: m.Pat.ExtractInfix if IsOldBehaviourOnPats => null
          case t: m.Term.Name if IsOldBehaviourOnPats =>
            t.parent match {
              case Some(p: m.Pat.ExtractInfix) if (p.op eq t) && isValPat(p) => onlyVar(p)
              case _ => null
            }
          case t: m.Pat if isValPat(t) => onlyVar(t)
          case _ => null
        }
        private val mvalPatVarAtEnd: m.Tree => m.Pat.Var = {
          case t: m.Term => t.parent match {
              case Some(p: m.Pat.Extract) if p.fun eq t => extractVar(p)
              case _ => null
            }
          case _ => null
        }
        /* scalac before 2.13.17 (#4118) puts the value of `val a :: Nil = xs` at the operator,
         * of `val Tuple2(a, _) = x` at the paren and of `val (a: Int) = 1` at the colon */
        private def mvalPatVarAt(offset: Int): m.Name = {
          val mvar = mcolons.getOrNull(offset) match {
            case t: m.Pat.Var => t
            case _ =>
              val atStart =
                mtreeOf[m.Pat.Var](mstart(offset), offset, atEnd = false)(mvalPatVarAtStart)
              if ((null ne atStart) || !IsOldBehaviourOnPats) atStart
              else mtreeOf[m.Pat.Var](mend(offset), offset, atEnd = true)(mvalPatVarAtEnd)
          }
          if (null eq mvar) null else mvar.name
        }

        private def tryFindMtree(gtree: g.Tree): Unit = {
          val gpos = gtree.pos
          if (gpos == null || !gpos.isDefined) return
          val gsym = gtree.symbol
          val gstart = gpos.start
          val gpoint = gpos.point
          val gend = gpos.end

          def isWritten(mname: m.Name, gsym: g.Symbol): Boolean = (null eq gsym) ||
            gsym == g.NoSymbol || gsym.isConstructor ||
            (mname match {
              case mname: m.Term.Name => isBoundTo(mname, gsym)
              case mname => null eq mname
            }) || {
              val gname = gtree match {
                case t: g.NameTree if t.symbol eq gsym => t.name
                case _ => gsym.name
              }
              isWrittenName(mname, gsym, gname)
            }
          def claim(mname: m.Name, gsym: g.Symbol): Unit =
            if (isWritten(mname, gsym)) success(mname, gsym, gtree)
          def tryMstart(pos: Int): Unit = claim(mnameAt(pos), gsym)
          def tryMend(pos: Int): Unit = claim(mnameEndingAt(pos), gsym)

          def singleValPat(sym: g.Symbol): Unit = {
            val mvar = mvalPatVarAt(gpoint)
            claim(if (null ne mvar) mvar else mnameAt(gpoint), sym)
          }

          gtree match {
            case _: g.TypeDef | _: g.Bind | _: g.ValOrDefDef =>
              trySymbolDefinition(gsym)
              // scalac 2.12 and 2.13.15 start a constructor at the `_` of `extends A(_ + 1)`
              if (!gsym.isConstructor) defineUnderscore(gtree)
            case _: g.DefTree => trySymbolDefinition(gsym)
            case _ =>
          }

          // in a macro expansion, bind a definition only to the written one that it stands for
          val mannottee = if (gpos.isRange) null else mexpansions.getOrNull(gpoint)
          val checkEvidence = if (null ne mannottee) isBuiltEvidence else isAddedEvidence

          def defineEvidences(mpoint: Int): Unit = gtree match {
            case _: g.ClassDef => defineEvidence(gsym.primaryConstructor, mpoint, checkEvidence)
            case _: g.DefDef if !gsym.isSynthetic && !gsym.isConstructor =>
              defineEvidence(gsym, mpoint, checkEvidence)
            case _ =>
          }

          if (null ne mannottee) {
            if (gtree.isInstanceOf[g.MemberDef]) {
              val mdef = mwrittenDefCached(gsym, mannottee, gpoint)
              if (null ne mdef) {
                val mname = mdefName(mdef)
                success(mname, gsym)
                mdef match { // 2.12 puts the primary constructor past the class
                  case t: m.Defn.Class => success(t.ctor.name, gsym.primaryConstructor)
                  case _ =>
                }
                defineEvidences(mname.pos.start)
              }
            }
            return
          }

          defineEvidences(gpoint)

          (gtree match {
            case gtree: g.Template => gtree.body.iterator.map(_.symbol)
                .find(x => x != null && x.isPrimaryConstructor)
            case _: g.DefDef if gsym.isConstructor => Some(gsym)
            case _ => None
          }).foreach(success(mctorAt(gstart), _))

          gtree match {
            case gtree: g.Select =>
              if (gtree.name == g.nme.CONSTRUCTOR) success(mctorRefAt(gpoint), gsym)
              else if (isDealiased(gtree)) {
                val mname = mnameAt(gpoint)
                if ((null ne mname) && mname.pos.end == gend) tryFindScalaQualifier(mname)
              }
            case _ =>
          }

          // Ideally, we'd like a perfect match when gtree.pos == mtree.pos.
          // Unfortunately, this is often not the case as demonstrated by a bunch of cases above and below.
          val gstartMtree = mnameAt(gstart)
          gstartMtree match {
            case mtree: m.Name if mtree.pos.end == gend =>
              claim(mtree, gsym)
              return
            case _ =>
          }

          gtree match {
            case _: g.ValDef if isSelfParameter(gsym) => tryMstart(gstart)
            case _: g.MemberDef
                if gsym.hasFlag(Flags.SYNTHETIC | Flags.ARTIFACT) &&
                  !isPartialFunctionLambdaParam(gsym) =>
              if (!isSemanticdbLocal(gsym) && !isUseless(gsym)) saveSymbolDo(gsym)
            case _: g.PackageDef => // NOTE: capture PackageDef.pid instead
            case gtree: g.ModuleDef if gtree.name == g.nme.PACKAGE =>
              // NOTE: if a package object comes first in the compilation unit
              // then its positions are completely mental, so we just hack around
              success(mnameAt(gpoint + 7), gsym)
              success(mnameAt(gpoint), gsym)
            case _: g.DefDef if gsym.isGetter => singleValPat(gsym)
            case _: g.ValDef =>
              val ggetter = getterForValDef(gsym)
              if (ggetter == g.NoSymbol) {
                // FIXME: https://github.com/scalameta/scalameta/issues/1538
                // Skip the field definition in favor of the associated getter.
                // This will make sure that val/var class parameters are consistently
                // resolved to getter symbols both as definition and references.
                tryMstart(gstart)
                singleValPat(gsym)
                if (isPartialFunctionLambdaParam(gsym)) mpartialFunctionLambdaParam(gsym) match {
                  case null =>
                  case mparam =>
                    success(mparam.name, gsym)
                    if (!IsOldBehaviourOnPartialFunctionLambdas) mparam.decltpe
                      .foreach(tryFindType(_, gsym.info))
                }
              } else if (genclosing match {
                  // skip if the template of the field contains `ggetter`
                  case _ :: (t: g.Template) :: _ => isSemanticdbLocal(t.symbol.owner) &&
                    !gettersFor(t)(ggetter)
                  case _ => false
                }) {
                // scalac did not keep the getter's tree
                trySymbolDefinition(ggetter)
                singleValPat(ggetter)
              }
            // mctorAt found it above; its point can be on a parent's name
            case _: g.DefDef if gsym.isConstructor =>
            /* skip the fresh name that scalac binds to the pattern of a for value definition.
             * Its point can be the operator of an infix pattern, such as `::`. */
            case gtree: g.Bind if gtree.pos == gtree.body.pos =>
            case _: g.DefTree => tryMstart(gpoint)
            case _: g.This => mnameAt(gpoint) match {
                case name: m.Name if gsym.nameString == name.value => success(name, gsym)
                case _ =>
              }
            case t: g.Super => msuperAt(gend) match {
                case mtree: m.Term.Super =>
                  success(mtree.thisp, gsym)
                  // now find the super parent
                  val parent = t.mix
                  val parents = gsym.asClass.info.parents.map(_.typeSymbol)
                  if (parent.nonEmpty) parents.find(_.name == parent)
                    .foreach(success(mtree.superp, _))
                case _ =>
              }
            // an unqualified super stands for the parent that has the selected member
            case g.Select(t: g.Super, _) if t.mix.isEmpty =>
              tryMstart(gpoint)
              if ((null ne gsym) && gsym.exists) msuperAt(t.pos.end) match {
                case mtree: m.Term.Super =>
                  val owner = gsym.owner
                  val parents = t.symbol.asClass.info.parents.map(_.typeSymbol)
                  if (parents.contains(owner)) success(mtree.superp, owner)
                  else parents.find(_.isSubClass(owner)).foreach(success(mtree.superp, _))
                case _ =>
              }
            case gtree: g.Select if gtree.symbol == g.definitions.NilModule =>
              // NOTE: List() gets desugared into mkAttributedRef(NilModule)
              // scalac puts that `Nil` at the call, and a written `Nil` at its name
              val mfun = mstartOf[m.Term](gstart) {
                case t: m.Term.Apply if t.pos.end == gend => t.fun
                case _ => null
              }
              (mfun match {
                case t: m.Term.ApplyType => t.fun
                case t => t
              }) match {
                case null => tryMstart(gpoint)
                case t: m.Term.Name => success(t, gsym)
                case t: m.Term.Select => success(t.name, gsym)
                case _ =>
              }
              // the type arguments of `List[T]()` remain only in the type of `Nil`
              if (gtree.tpe ne null) mfun match {
                case p: m.Term.ApplyType => tryFindTypes(p.targClause.values, gtree.tpe.typeArgs)
                case _ =>
              }
            case g.Select(q: g.Ident, _) // transformNamedApplication blockWithQualifier case
                if q.name.decoded.startsWith(g.nme.QUAL_PREFIX) => tryMend(gend)
            case _: g.RefTree =>
              if (!gsym.isDefaultGetter) tryMstart(gpoint)
              // scalac typed a written `_root_.x` as `x`, with the range of `_root_.x`
              if (gstart < gpoint && gtree.isInstanceOf[g.Ident]) tryFindRoot(gstartMtree, gend)
            case gtree: g.Import if gtree.expr != null && gtree.expr.tpe != null =>
              gtree.selectors.foreach { sel =>
                val gname = sel.name
                val mname = if (gname == g.nme.WILDCARD) null else mnameAt(sel.namePos)
                if (null ne mname) {
                  val gexpr = gtree.expr
                  val gtpe = gexpr.tpe
                  val import1 = gtpe.member(gname.toTermName)
                  val import2 = gtpe.member(gname.toTypeName)
                  val altName = "<import " + gexpr + "." + gname + ">"
                  success(mname, wrapAlternatives(altName, import1, import2))
                }
              }
            case _ =>
          }
        }

        @tailrec
        private def tryFindQualifier(mqual: m.Term.Ref, gpre: g.Type): Unit = mqual match {
          case mqual: m.Term.Select => mqual.qual match {
              case mq: m.Term.Ref => gpre match {
                  // scalac selects `p.T` through the package object: `p.package.T`
                  case gpre: g.SingleType
                      if gpre.sym.isPackageObject && !refersTo(mqual, gpre.sym) =>
                    tryFindQualifier(mqual, gpre.pre)
                  case gpre: g.SingleType if refersTo(mqual, gpre.sym) =>
                    success(mqual.name, gpre.sym)
                    // scalac 2.12 replaced the `scala` of `scala.Nil.type` with `Nil`'s package
                    val gqpre =
                      if (!isScalaAlias(gpre.sym) || refersTo(mq, gpre.pre.typeSymbol)) gpre.pre
                      else g.definitions.ScalaPackageClass.thisType
                    tryFindQualifier(mq, gqpre)
                  case gpre: g.ThisType if refersTo(mqual, gpre.sym) =>
                    success(mqual.name, gpre.sym)
                    tryFindQualifier(mq, gpre.sym.owner.thisType)
                  case _ =>
                }
              case _ =>
            }
          case mname: m.Term.Name => gpre match {
              case gpre: g.SingleType =>
                if (refersTo(mname, gpre.sym)) success(mname, gpre.sym)
                else if (gpre.sym.isPackageObject) tryFindQualifier(mname, gpre.pre)
              case gpre: g.ThisType if refersTo(mname, gpre.sym) => success(mname, gpre.sym)
              case _ =>
            }
          case mthis: m.Term.This => gpre match {
              case gpre: g.ThisType => if (isThisOf(mthis, gpre.sym)) success(mthis.qual, gpre.sym)
              case gpre: g.SingleType =>
                if (gpre.sym.isPackageObject) tryFindQualifier(mthis, gpre.pre)
              case _ =>
            }
          case _ =>
        }
        private def isThisOf(mthis: m.Term.This, gcls: g.Symbol): Boolean = mthis.qual match {
          case mqual: m.Name.Indeterminate =>
            val name = mqual.value
            val gpos = gcls.pos
            gcls.decodedName == name && gpos.isDefined && gpos.source == unit.source && {
              val mdefn = thisDefn(mthis, name)
              (null ne mdefn) && {
                val start = mdefn.mods.lastOption.fold(mdefn.pos.start)(_.pos.end)
                start <= gpos.point && gpos.point < mdefn.name.pos.end &&
                gcls.isModuleClass == mdefn.name.isInstanceOf[m.Term.Name] // only `object` has a term name
              }
            }
          case _ => false
        }
        @tailrec // innermost template defn enclosing `mtree` and named `name`
        private def thisDefn(
            mtree: m.Tree,
            name: String,
            inBody: Boolean = true, // false when `mtree` didn't come from the body
        ): m.Member & m.Stat.WithMods = mtree.parent match {
          case Some(p: (m.Member & m.Stat.WithMods & m.Stat.WithTemplate)) if (p match {
                case _: m.Pkg.Object => DisplayNames.PackageObject
                case _ => p.name.value
              }) == name => if (inBody) p else null
          case Some(p) =>
            val inParentBody = p match {
              case p: m.Template.Body => !p.selfOpt.contains(mtree)
              case p: m.Template => inBody && (p.body eq mtree)
              case _ => false
            }
            thisDefn(p, name, inParentBody)
          case None => null
        }
        // a selection has the name of its member; an import or a self alias may rename an identifier
        private def refersTo(mqual: m.Term.Ref, gsym: g.Symbol): Boolean = mqual match {
          case mqual: m.Term.Select => mqual.name.value == gsym.decodedName
          case mname: m.Term.Name =>
            val name = mname.value
            if (name == DisplayNames.RootPackage) gsym.isRoot || gsym.isRootPackage
            else name == gsym.decodedName || gsym.thisSym.decodedName == name ||
            isBoundTo(mname, gsym)
          case _ => false
        }

        /** whether an import renames to the name and the written name is bound to `gsym` */
        private def isBoundTo(mname: m.Term.Name, gsym: g.Symbol): Boolean = {
          if (!mrenames.contains(mname.value)) return false

          val start = mname.pos.start
          // the typer's symbol for the name, or null if the typer recorded none
          val gbound = grenameBindings.getOrNull(start)
          if (null ne gbound) return gbound == gsym || gbound.moduleClass == gsym

          val gname = encoded(mname)
          grenames.exists(r =>
            r.name == gname && r.start < start &&
              (r.target == gsym || r.target.moduleClass == gsym || isAliasOf(r.target, gsym)),
          )
        }
        // the term holds the object, such as `val Nil = scala.collection.immutable.Nil`
        private def isAliasOf(galias: g.Symbol, gobj: g.Symbol): Boolean = gobj.isModule &&
          !gobj.hasPackageFlag && galias.exists && !galias.isModule && !galias.isOverloaded &&
          galias.info.resultType.typeSymbol == gobj.moduleClass
        private def isScalaAlias(gobj: g.Symbol): Boolean = (null ne gobj) && gobj.isModule &&
          isAliasOf(gscalaPackageObject.info.decl(gobj.name), gobj)
        // scalac 2.12 replaced a reference to a member of the scala package object with its value
        private def isDealiased(gtree: g.Select): Boolean = {
          val gqpos = gtree.qualifier.pos
          gqpos.isTransparent && {
            val gpos = gtree.pos
            gqpos.start == gpos.start && gqpos.end == gpos.end && isScalaAlias(gtree.symbol)
          }
        }

        /** records the written `_root_` of a selection that ends at `end` */
        private def tryFindRoot(mname: m.Name, end: Int): Unit = mname match {
          case mname: m.Term.Name if mname.value == DisplayNames.RootPackage =>
            mname.parent match {
              case Some(p: m.Term.Select) if (p.qual eq mname) && p.pos.end == end =>
                success(mname, g.rootMirror.RootPackage)
              case _ =>
            }
          case _ =>
        }
        // find the written `scala` of `scala.List`: scalac 2.12 dropped it
        private def tryFindScalaQualifier(mname: m.Name): Unit = mname.parent match {
          case Some(p: m.Term.Select) if p.name eq mname =>
            val mq = p.qual match {
              case q: m.Term.Select => q.name
              case q: m.Term.Name => q
              case _ => null
            }
            if (null ne mq) {
              val gscala = g.definitions.ScalaPackage
              if (refersTo(mq, gscala)) success(mq, gscala)
            }
          case _ =>
        }
        private def enterRenames(gtree: g.Tree, gstats: List[g.Tree]): Unit = gstats.foreach {
          case t: g.Import if t.pos.isDefined =>
            val gtpe = t.expr.tpe
            if (gtpe ne null) t.selectors.foreach(sel =>
              if (gnewNames.contains(sel.rename)) grenames ::=
                Rename(gtree, sel.rename, t.pos.start, gtpe.member(sel.name)),
            )
          case _ =>
        }
        @tailrec
        private def leaveRenames(renames: List[Rename], gtree: g.Tree): List[Rename] = renames match {
          case head :: tail if head.gtree eq gtree => leaveRenames(tail, gtree)
          case _ => renames
        }

        /* scalac dealiased the parent, so its type and prefix may not be what the source names:
         * resolve the names from the scope around the class instead, and keep them if they
         * lead to the same class; the class itself binds only its type parameters there */
        private def tryFindParent(mtpe: m.Type, gtpe: g.Type): Boolean = {
          val gscope = genclosing.dropWhile(!_.isInstanceOf[g.ImplDef])
          resolveTypePath(mtpe, gscope, mtpe.pos.start, skipCurrentRun = false) match {
            case (gpre, gnames @ (_, gsym) :: _) =>
              val gcls =
                if (gsym.isClass) gsym else flatten(gpre.memberInfo(gsym)).dealias.typeSymbol
              val isParent = gcls == gtpe.typeSymbol
              if (isParent) successes(gnames)
              isParent
            case _ => false
          }
        }
        // the prefix of a type name and the symbols of the names in its path, the type first
        private def resolveTypePath(
            mtpe: m.Type,
            gscope: List[g.Tree],
            start: Int,
            skipCurrentRun: Boolean,
        ): (g.Type, List[(m.Name, g.Symbol)]) = mtpe match {
          case mname: m.Type.Name =>
            lookupMember(g.TypeName(mname.value).encode, gscope, start, skipCurrentRun) match {
              case null => null
              case (gpre, gsym) => (gpre, (mname -> gsym) :: Nil)
            }
          case mtpe: m.Type.Select => resolvePath(mtpe.qual, gscope, start, skipCurrentRun) match {
              case null => null
              case (gpre, gquals) =>
                val gsym = gpre.member(g.TypeName(mtpe.name.value).encode)
                if (gsym.exists) (gpre, (mtpe.name -> gsym) :: gquals) else null
            }
          case mtpe: m.Type.Project =>
            resolveTypePath(mtpe.qual, gscope, start, skipCurrentRun) match {
              case null => null
              case (gpreQual, gquals @ (_, gqual) :: _) =>
                val gpre = g.typeRef(gpreQual, gqual, Nil).dealias
                val gsym = gpre.member(g.TypeName(mtpe.name.value).encode)
                if (gsym.exists) (gpre, (mtpe.name -> gsym) :: gquals) else null
              case _ => null
            }
          case _ => null
        }
        // the type of a stable path and the symbols of its names, if scalac would accept it
        private def resolvePath(
            mqual: m.Term,
            gscope: List[g.Tree],
            start: Int,
            skipCurrentRun: Boolean,
        ): (g.Type, List[(m.Name, g.Symbol)]) = mqual match {
          case mqual: m.Term.Select =>
            resolvePath(mqual.qual, gscope, start, skipCurrentRun) match {
              case null => null
              case (gpre, gquals) => stablePath(gpre.member(encoded(mqual.name))) match {
                  case null => null
                  case (gtpe, gsym) => (gtpe, (mqual.name -> gsym) :: gquals)
                }
            }
          case mname: m.Term.Name if mname.value == DisplayNames.RootPackage =>
            (g.rootMirror.RootClass.tpe, (mname -> g.rootMirror.RootPackage) :: Nil)
          case mname: m.Term.Name =>
            stablePath(lookupName(encoded(mname), gscope, start, skipCurrentRun)) match {
              case null => null
              case (gtpe, gsym) => (gtpe, (mname -> gsym) :: Nil)
            }
          case mq: m.Term.This =>
            val gcls = enclosingClass(mq.qual, gscope)
            if (null eq gcls) null
            else (gcls.thisType, if (mq.qual.value.isEmpty) Nil else (mq.qual -> gcls) :: Nil)
          case mq: m.Term.Super => enclosingClass(mq.thisp, gscope) match {
              case null => null
              case gcls =>
                val gparents = gcls.info.parents
                val gquals = if (mq.thisp.value.isEmpty) Nil else (mq.thisp -> gcls) :: Nil
                val msuper = mq.superp
                if (msuper.value.isEmpty) (g.intersectionType(gparents), gquals)
                else gparents.find(_.typeSymbol.decodedName == msuper.value) match {
                  case Some(gparent) => (gparent, (msuper -> gparent.typeSymbol) :: gquals)
                  case _ => null
                }
            }
          case _ => null
        }
        // the class that `this` or `super` refers to, with an optional class name
        @tailrec
        private def enclosingClass(mname: m.Name, gscope: List[g.Tree]): g.Symbol = gscope match {
          case (t: g.Template) :: _
              if mname.value.isEmpty || t.symbol.owner.decodedName == mname.value => t.symbol.owner
          case _ :: tail => enclosingClass(mname, tail)
          case _ => null
        }
        private def stablePath(gsym: g.Symbol): (g.Type, g.Symbol) =
          if ((null eq gsym) || !gsym.exists || !gsym.isTerm || gsym.isOverloaded || !gsym.isStable)
            null
          else (gsym.info.finalResultType, gsym)
        private def lookupName(
            gname: g.Name,
            gscope: List[g.Tree],
            start: Int,
            skipCurrentRun: Boolean,
        ): g.Symbol = lookupMember(gname, gscope, start, skipCurrentRun) match {
          case null => null
          case (_, gsym) => gsym
        }
        /* the prefix and the symbol of a name in scope, innermost binding first, or null if
         * unsure; for a compiled tree, a binding never conflicts with one further out */
        private def lookupMember(
            gname: g.Name,
            gscope: List[g.Tree],
            start: Int,
            skipCurrentRun: Boolean,
        ): (g.Type, g.Symbol) = {
          val gbindings = gscope.iterator.map(scopeBinding(gname, _, start)) ++
            grootImports.iterator.map(importBinding(gname, _)) ++
            Iterator(member(g.rootMirror.RootClass.thisType, gname))
          gbindings.find(if (skipCurrentRun) isBindingOutsideRun else isBinding).orNull
        }
        private val isBinding: ((g.Type, g.Symbol)) => Boolean = x => (x eq null) || x._2.exists
        private val isBindingOutsideRun: ((g.Type, g.Symbol)) => Boolean = x =>
          (x eq null) || x._2.exists && { // binding unsure or outside current run
            val grun = g.currentRun
            !grun.compiles(x._2) && !grun.compiles(x._1.typeSymbol)
          }
        private def member(gpre: g.Type, gname: g.Name) = (gpre, gpre.member(gname))
        private val noBinding = (g.NoPrefix, g.NoSymbol)
        // the binding of a name in a scope: NoSymbol if none, null if unsure
        private def scopeBinding(gname: g.Name, gtree: g.Tree, start: Int): (g.Type, g.Symbol) = {
          def orElse(gbinding: (g.Type, g.Symbol))(other: => (g.Type, g.Symbol)) =
            if ((gbinding ne null) && gbinding._2 == g.NoSymbol) other else gbinding
          def imports(gstats: List[g.Tree]) = gstats.reverseIterator.collect {
            case t: g.Import if t.pos.isDefined && t.pos.start < start => importBinding(gname, t)
          }.find(x => (x eq null) || x._2.exists).getOrElse(noBinding)
          def defined(gtrees: List[g.Tree]) = gtrees.collectFirst {
            case t: g.DefTree if t.name == gname && t.symbol != null => (g.NoPrefix, t.symbol)
          }.getOrElse(noBinding)
          gtree match {
            case t: g.Block => orElse(imports(t.stats))(defined(t.stats))
            case t: g.Template => orElse(imports(t.body))(defined(t.self :: Nil)) match {
                case (_, g.NoSymbol) => member(t.symbol.owner.thisType, gname)
                case gbinding => gbinding
              }
            case t: g.PackageDef => orElse(imports(t.stats)) {
                val gpkg = t.pid.symbol.moduleClass
                val gbinding = member(gpkg.thisType, gname)
                if (gbinding._2.exists) gbinding else member(gpkg.packageObject.info, gname)
              }
            case t: g.ClassDef => defined(t.tparams)
            case t: g.DefDef => defined(t.tparams ++ t.vparamss.flatten)
            case t: g.Function => defined(t.vparams)
            case t: g.CaseDef => defined(t.pat.collect { case b: g.Bind => b })
            case _ => noBinding
          }
        }
        // the binding of a name by an import: NoSymbol if none, null if unsure
        private def importBinding(gname: g.Name, gimport: g.Import): (g.Type, g.Symbol) = {
          val gtpe = gimport.expr.tpe
          if (gtpe == null) return null
          // selectors have term names, for a type too
          val gterm = gname.toTermName
          gimport.selectors.find(_.rename == gterm) match {
            case Some(sel) =>
              member(gtpe, if (gname.isTypeName) sel.name.toTypeName else sel.name.toTermName)
            // a selector that renames the name hides it from the wildcard
            case _ if !gimport.selectors.exists(_.name == g.nme.WILDCARD) => noBinding
            case _ if gimport.selectors.exists(_.name == gterm) => noBinding
            case _ => member(gtpe, gname)
          }
        }

        // match the names in a type that scalac left without symbols to its type
        @tailrec
        private def tryFindType(mtpe: m.Type, gtpe: g.Type): Unit = (mtpe, gtpe) match {
          case (mtpe: m.Type.Apply, gtpe: g.TypeRef) =>
            tryFindTypes(mtpe.argClause.values, gtpe.args)
            tryFindType(mtpe.tpe, gtpe)
          case (mname: m.Type.Name, gtpe: g.TypeRef) => success(mname, gtpe.sym)
          case (mtpe: m.Type.Select, gtpe: g.TypeRef) =>
            success(mtpe.name, gtpe.sym)
            tryFindQualifier(mtpe.qual, gtpe.pre)
          case (mtpe: m.Type.Project, gtpe: g.TypeRef) =>
            success(mtpe.name, gtpe.sym)
            tryFindType(mtpe.qual, gtpe.pre)
          case (mtpe: m.Type.Tuple, gtpe: g.TypeRef) => tryFindTypes(mtpe.args, gtpe.args)
          case (mtpe: m.Type.Function, gtpe: g.TypeRef) =>
            tryFindTypes(mtpe.paramClause.values :+ mtpe.res, gtpe.args)
          case (mtpe: m.Type.ByName, gtpe: g.TypeRef) => tryFindTypes(mtpe.tpe :: Nil, gtpe.args)
          case (mtpe: m.Type.Repeated, gtpe: g.TypeRef) => tryFindTypes(mtpe.tpe :: Nil, gtpe.args)
          case (mtpe: m.Type.ApplyInfix, gtpe: g.TypeRef) =>
            tryFindTypes(mtpe.lhs :: mtpe.rhs :: Nil, gtpe.args)
            tryFindType(mtpe.op, gtpe)
          case (mtpe: m.Type.Singleton, _: g.SingleType | _: g.TypeRef) =>
            tryFindQualifier(mtpe.ref, gtpe)
          // only `C.this.type`: after a dealias, scalac may pair another singleton with `this`
          case (mtpe: m.Type.Singleton, _: g.ThisType) if mtpe.ref.isInstanceOf[m.Term.This] =>
            tryFindQualifier(mtpe.ref, gtpe)
          case (mtpe: m.Type.With, gtpe: g.RefinedType) => tryFindParents(mtpe, gtpe)
          case (mtpe: m.Type.Refine, gtpe: g.RefinedType) =>
            tryFindDecls(mtpe.stats, gtpe.decls.toList)
            mtpe.tpe.foreach(tryFindParents(_, gtpe))
          case (mtpe: m.Type.Annotate, gtpe: g.AnnotatedType) =>
            // scalac lists the last annotation first
            tryFindTypes(mtpe.annots.map(_.init.tpe), gtpe.annotations.reverse.map(_.atp))
            tryFindType(mtpe.tpe, gtpe.underlying)
          case (mtpe: m.Type.Existential, gtpe: g.ExistentialType) =>
            // scalac merges a nested `forSome` into this one and lists its quantifiers last
            val (gquantified, ginner) = gtpe.quantified.splitAt(mtpe.stats.foldLeft(0) {
              case (n, mstat: m.Decl.Val) => n + mstat.pats.length
              case (n, _: m.Decl.Type) => n + 1
              case (n, _) => n
            })
            val gsyms = gquantified.map(gq =>
              if (gq.hasFlag(gf.EXISTENTIAL) && g.nme.isSingletonName(gq.name)) gq.owner
                .newValue(g.tpnme.dropSingletonName(gq.name).toTermName, gq.pos, gf.EXISTENTIAL)
              else gq.cloneSymbol,
            )
            val gtpes = gsyms.map(x => if (x.isTerm) g.singleType(g.NoPrefix, x) else x.tpeHK)
            setWrittenInfos(mtpe.stats, gquantified, gsyms, gtpes)
            tryFindDecls(mtpe.stats, gsyms)
            val gbody = g.newExistentialType(ginner, gtpe.underlying)
            tryFindType(mtpe.tpe, substQuantifiers(gbody, gquantified, gtpes))
          case (_, gtpe: g.ExistentialType) => tryFindType(mtpe, gtpe.underlying)
          case (mtpe: m.Type.Wildcard, gtpe: g.TypeRef) if gtpe.sym.isExistentiallyBound =>
            defineUnderscore(findUnderscore(mtpe.pos.start), gtpe.sym)
            tryFindBounds(mtpe.bounds, gtpe.sym.info.bounds)
          case _ =>
        }
        private def tryFindTypes(mtpes: List[m.Type], gtpes: List[g.Type]): Unit = mtpes.zip(gtpes)
          .foreach { case (mtpe, gtpe) => tryFindType(mtpe, gtpe) }
        private def tryFindBounds(mbounds: m.Type.Bounds, gbounds: g.TypeBounds): Unit = {
          mbounds.lo.foreach(tryFindType(_, gbounds.lo))
          mbounds.hi.foreach(tryFindType(_, gbounds.hi))
        }
        // scalac keeps the bounds of a wildcard untyped in the original of its type
        private val tryFindWildcardBounds: g.MemberDef => Unit = {
          case t: g.TypeDef => t.rhs match {
              case b: g.TypeBoundsTree if !(b.lo.isEmpty && b.hi.isEmpty) && t.pos.isDefined =>
                val mtpe = mstartOfAs[m.Type.Wildcard](t.pos.start)
                if (mtpe ne null) tryFindBounds(mtpe.bounds, t.symbol.info.bounds)
              case _ =>
            }
          case _ =>
        }
        @tailrec
        private def tryFindParents(
            mtpe: m.Type,
            gparents: List[g.Type], // scalac flattens `A with B with C` into one list
        ): Unit = (mtpe, gparents) match {
          case (_, gparent :: Nil) => tryFindType(mtpe, gparent) // `(A with B)` is kept whole
          case (mtpe: m.Type.With, gparent :: gparents) =>
            tryFindType(mtpe.rhs, gparent)
            tryFindParents(mtpe.lhs, gparents)
          case _ =>
        }
        private def tryFindParents(mtpe: m.Type, gtpe: g.RefinedType): Unit =
          tryFindParents(mtpe, gtpe.parents.reverse)

        private def isNamed(n: String, isTerm: Boolean): g.Symbol => Boolean =
          x => x.isTerm == isTerm && x.decodedName == n
        // a `def` and a `val` or `var` of one name are different declarations
        private def isNamedTerm(n: String, isDef: Boolean): g.Symbol => Boolean = {
          val named = isNamed(n, isTerm = true)
          x => named(x) && isDefMethod(x) == isDef
        }
        private def findByName(xs: Seq[g.Symbol], n: m.Type.Name): Option[g.Symbol] = xs
          .find(isNamed(n.value, isTerm = false))
        private def findByName(xs: Seq[g.Symbol], n: m.Term.Name): Option[g.Symbol] = xs
          .find(isNamedTerm(n.value, isDef = false))
        // scalac keeps overloads in the order of their declarations
        private def findOverload(
            mstats: List[m.Stat],
            mdef: m.Decl.Def,
            gsyms: Seq[g.Symbol],
        ): g.Symbol = {
          val name = mdef.name.value
          val git = gsyms.iterator.filter(isNamedTerm(name, isDef = true))
          val mit = mstats.iterator
          while (mit.hasNext && git.hasNext) mit.next() match {
            case `mdef` => return git.next()
            case mstat: m.Decl.Def if mstat.name.value == name => git.next()
            case _ =>
          }
          null
        }

        private def tryFindDecls( // find symbols for untyped declarations (e.g. `forSome` or a refinement)
            mstats: List[m.Stat],
            gsyms: Seq[g.Symbol],
        ): Unit = mstats.foreach {
          case mstat: m.Decl.Type => findByName(gsyms, mstat.name)
              .foreach(tryFindTypeDecl(mstat.name, mstat.tparamClause.values, mstat.bounds, _))
          case mstat: m.Defn.Type => findByName(gsyms, mstat.name).foreach { gsym =>
              tryFindTypeDecl(mstat.name, mstat.tparamClause.values, mstat.bounds, gsym)
              tryFindType(mstat.body, gsym.info.resultType)
            }
          case mstat: m.Decl.Val => tryFindPatDecls(mstat.pats, mstat.decltpe, gsyms)
          case mstat: m.Decl.Var => tryFindPatDecls(mstat.pats, mstat.decltpe, gsyms)
          case mstat: m.Decl.Def =>
            val gsym = findOverload(mstats, mstat, gsyms)
            if (gsym ne null) {
              tryFindTermDecl(mstat.name, mstat.decltpe, gsym)
              mstat.paramClauseGroup.foreach { mgroup =>
                val mtparams = mgroup.tparamClause.values
                tryFindTypeParams(mtparams, gsym.typeParams)
                // scalac adds a synthetic parameter for each view and context bound
                val gevidence = new mutable.ListBuffer[g.Symbol]
                val gparams = gsym.paramss.iterator.flatten.filter { gp =>
                  val synthetic = gp.isSynthetic
                  if (synthetic) gevidence += gp
                  !synthetic
                }
                mgroup.paramClauses.iterator.flatMap(_.values).zip(gparams).foreach {
                  case (mp, gp) => mp.decltpe.foreach(tryFindTermDecl(mp.name, _, gp))
                }
                while (gparams.hasNext) gparams.next() // drain
                defineEvidence(mtparams, gevidence, findTypes = true)(isAddedEvidence)
              }
            }
          case _ =>
        }
        private def tryFindPatDecls(mpats: List[m.Pat], mtpe: m.Type, gsyms: Seq[g.Symbol]): Unit =
          mpats.foreach {
            case x: m.Pat.Var => findByName(gsyms, x.name).foreach(tryFindTermDecl(x.name, mtpe, _))
            case _ =>
          }
        private final val isAddedEvidence: g.Symbol => Boolean =
          x => x.isImplicit && (x.isSynthetic || x.owner.isConstructor)
        // a macro can copy the evidence as a plain parameter; only the name is left
        private final val hasEvidenceName: g.Symbol => Boolean =
          _.name.startsWith(g.nme.EVIDENCE_PARAM_PREFIX)
        private final val isBuiltEvidence: g.Symbol => Boolean =
          x => isAddedEvidence(x) || hasEvidenceName(x)
        // the evidence comes first in the last parameter list of `gmethod`, defined at `mpoint`
        private def defineEvidence(gmethod: g.Symbol, mpoint: Int, f: g.Symbol => Boolean): Unit = {
          val mtparams = mnameAt(mpoint).parentOrNull match {
            case t: m.Tree.WithParamClauseGroups => t.paramClauseGroups
                .flatMap(_.tparamClause.values)
            case t: m.Tree.WithParamClauseGroup => t.paramClauseGroup
                .fold(List.empty[m.Type.Param])(_.tparamClause.values)
            case t: m.Tree.WithTParamClause => t.tparamClause.values
            case _ => Nil
          }
          val gparams = if (mtparams.isEmpty) null else gmethod.paramss.lastOrNull
          if (null ne gparams) defineEvidence(mtparams, gparams, findTypes = false)(f)
        }
        // scalac types `A <% B` as `A => B` and `A: B` as `B[A]`, in the order of the bounds
        private def defineEvidence(
            mtparams: Iterable[m.Type.Param],
            gparams: Iterable[g.Symbol],
            findTypes: Boolean,
        )(f: g.Symbol => Boolean): Unit = {
          /* stop at a parameter that scalac did not add for a bound
           * (NB: the parameters of a constructor lose their `SYNTHETIC`) */
          val gps = gparams.iterator.takeWhile(f)
          val mtps = mtparams.iterator
          while (mtps.hasNext && gps.hasNext) {
            val mbounds = mtps.next().bounds
            mbounds.view.iterator.zip(gps).foreach { case (mtpe, gp) =>
              if (findTypes) gp.info.typeArgs.lastOption.foreach(tryFindType(mtpe, _))
              defineEvidence(mtpe, gp)
            }
            mbounds.context.iterator.zip(gps).foreach { case (mtpe, gp) =>
              if (findTypes) tryFindType(mtpe, gp.info)
              defineEvidence(mtpe, gp)
            }
          }
        }
        // the source writes no name for the evidence, so define it at the start of its bound
        private def defineEvidence(mtpe: m.Type, gparam: g.Symbol): Unit = {
          val ssym = toSemantic(gparam)
          if (ssym == Symbols.None) return
          // the field of a class parameter shares its definition, as in `withCtorParam`
          val fields = gparam.owner match {
            case gpo if gpo.isPrimaryConstructor =>
              val res = List.newBuilder[String]
              gpo.owner.info.decl(gparam.name).alternatives.foreach(x =>
                if (x.isParamAccessor && !isUselessOccurrence(x)) {
                  val field = toSemantic(x)
                  if (field != Symbols.None && field != ssym) res += field
                },
              )
              res.result()
            case _ => Nil
          }
          val mpos = mtpe.pos.trunc(0)
          // keep the evidence of another method at this bound
          val prev = occurrences.getOrElse(mpos, null)
          val others = if (prev eq null) fields else prev.symbol.asMulti(fields)
          val sdef = if (others.isEmpty) ssym else Symbols.Multi(ssym :: others)
          addOccurrenceFromSemantic(mpos, sdef, Role.DEFINITION)
        }
        private def tryFindTermDecl(mname: m.Name, mtpe: m.Type, gsym: g.Symbol): Unit = {
          success(mname, gsym)
          trySymbolDefinition(gsym)
          tryFindType(mtpe, gsym.info.finalResultType)
        }
        private def tryFindTypeDecl(
            mname: m.Name,
            mtparams: List[m.Type.Param],
            mbounds: m.Type.Bounds,
            gsym: g.Symbol,
        ): Unit = {
          mname match {
            case mname: m.Type.Name => success(mname, gsym)
            case _ =>
          }
          trySymbolDefinition(gsym)
          tryFindTypeParams(mtparams, gsym.typeParams)
          tryFindBounds(mbounds, gsym.info.resultType.bounds)
        }
        private def tryFindTypeParams(
            mtparams: List[m.Type.Param],
            gtparams: List[g.Symbol],
        ): Unit = mtparams.zip(gtparams).foreach { case (mtparam, gtparam) =>
          tryFindTypeDecl(mtparam.name, mtparam.tparamClause.values, mtparam.bounds, gtparam)
        }

        @tailrec
        private def tryFindMacroAnnotation( // scalac keeps no tree of a macro annotation: resolve its name in the scope around it
            mtpe: m.Type,
            gscope: List[g.Tree],
            start: Int,
        ): Boolean = mtpe match { // false only if scalac does not expand it
          case mtpe: m.Type.Apply => tryFindMacroAnnotation(mtpe.tpe, gscope, start)
          case _: m.Type.Name | _: m.Type.Select =>
            resolveTypePath(mtpe, gscope, start, skipCurrentRun = true) match {
              case (_, (mname, gann) :: gquals) if gann.isClass && gann.hasFlag(gf.MACRO) =>
                successes(gquals)
                success(mname, gann)
                true
              case null => !isRefused(resolveTypePath(mtpe, gscope, start, skipCurrentRun = false))
              case gres => !isRefused(gres)
            }
          case _ => true
        }

        /**
         * whether the annotation resolves to a class without `MACRO`, and the current run compiles
         * the unit. In another run, a lookup with `skipCurrentRun` finds the unit's definitions.
         * scalac's lookup of a macro annotation skipped them.
         */
        private def isRefused(gres: (g.Type, List[(m.Name, g.Symbol)])): Boolean = gres match {
          case (_, (_, gann) :: _) => gann.isClass && !gann.hasFlag(gf.MACRO) &&
            g.currentRun.compiledFiles.contains(unit.source.file.path)
          case _ => false
        }

        @tailrec
        private def mstatWithMods(tree: m.Tree): m.Stat.WithMods = tree.parentOrNull match {
          case p: m.Stat.WithMods => p
          case p @ (_: m.Member.ParamClauseGroup | _: m.Member.ParamClause | _: m.Member.Param |
              _: m.Ctor.Primary) => mstatWithMods(p)
          case _ => null
        }

        /**
         * the written definition that `gsym` stands for, if the macro of `stat` built it at
         * `gpoint`, or null
         */
        private def mwrittenDefCached(gsym: g.Symbol, stat: m.Stat.WithMods, gpoint: Int): m.Tree =
          mwrittenDefs.getOrElseUpdate(gsym, mwrittenDef(gsym, stat, gpoint))
        private def mwrittenDef(gsym: g.Symbol, stat: m.Stat.WithMods, gpoint: Int): m.Tree = {
          val gowner = {
            val gowner = gsym.owner
            if (gowner.isPrimaryConstructor) gowner.owner
            else if (gowner.isModuleClass) gowner.sourceModule
            else gowner
          }
          val gname = symbolName(gsym)
          if (!isWithin(stat, gowner)) { // the annottee or its companion
            val mname = mdefName(stat)
            if ((null eq mname) || mname.value != gname) null
            else if (matchTerm(mname, gsym)) {
              val greused = reusedParamAt(gsym, gpoint)
              val skip = !isWithin(stat, greused) || isClaimed(mname, gsym, gpoint, greused >= 0)
              if (skip) null else stat
            } else if (!gsym.isModuleOrModuleClass && !gsym.isClass) null
            else stat.parent match {
              case Some(p: m.Tree.Block) => mcompanion(p.stats)(mname, gsym, gname)
              case _ => null
            }
          } else if (gowner.pos.point != gpoint) null // the macro kept the owner
          else {
            val mowner = mwrittenDefCached(gowner, stat, gpoint)
            if (null eq mowner) null
            else {
              val greused = reusedParamAt(gsym, gpoint)
              val mdef = mwrittenMember(mowner, gsym, gname, greused)
              val skip = (null eq mdef) || isClaimed(mdefName(mdef), gsym, gpoint, greused >= 0)
              if (skip) null else mdef
            }
          }
        }

        /** whether `gsym` has its point within `mtree`. A package can have it in another file. */
        private def isWithin(mtree: m.Tree, gsym: g.Symbol): Boolean = {
          val gpos = gsym.pos
          gpos.isDefined && isWithin(mtree, gpos.point) && gpos.source == unit.source
        }

        /** a negative offset is within any tree */
        private def isWithin(mtree: m.Tree, offset: Int): Boolean = offset < 0 || {
          val mpos = mtree.pos
          mpos.start <= offset && offset < mpos.end
        }
        private def isNameOf(mname: m.Name, gsym: g.Symbol, gname: String): Boolean =
          mname.value == gname && matchTerm(mname, gsym)
        private def matchTerm(mname: m.Name, gsym: g.Symbol): Boolean = mname
          .isInstanceOf[m.Term.Name] == gsym.isTerm

        /** the name of a definition that defines one name, or null */
        private def mdefName(mdef: m.Tree): m.Name = mdef match {
          case t: m.Member => t.name
          case t: m.Tree.WithPats => t.pats match {
              case (p: m.Pat.Var) :: Nil => p.name
              case _ => null
            }
          case _ => null
        }

        /** the definition in `mstats`, other than `mname`'s, that `gsym` can stand for, or null */
        @tailrec
        private def mcompanion(
            mstats: List[m.Tree],
        )(mname: m.Name, gsym: g.Symbol, gname: String): m.Tree = mstats match {
          case (t: m.Member) :: _ if (t.name ne mname) && isNameOf(t.name, gsym, gname) => t
          case _ :: rest => mcompanion(rest)(mname, gsym, gname)
          case _ => null
        }

        /** the point of the first value parameter of `gsym` that is not at `gpoint`, or -1 */
        private def reusedParamAt(gsym: g.Symbol, gpoint: Int): Int =
          if (gsym.isMethod) reusedParamAt(gsym.paramss, gpoint) else -1
        @tailrec
        private def reusedParamAt(gparamss: List[List[g.Symbol]], gpoint: Int): Int = gparamss match {
          case gparams :: rest =>
            val res = reusedParamIn(gparams, gpoint)
            if (res >= 0) res else reusedParamAt(rest, gpoint)
          case _ => -1
        }
        @tailrec
        private def reusedParamIn(gparams: List[g.Symbol], gpoint: Int): Int = gparams match {
          case gparam :: rest =>
            val gpos = gparam.pos
            if (gpos.isDefined && gpos.point != gpoint) gpos.point else reusedParamIn(rest, gpoint)
          case _ => -1
        }

        /**
         * the written definition directly inside `mowner` that `gsym` can stand for, or null if
         * none or several qualify. If `greused` is not negative, the definition holds that offset.
         */
        private def mwrittenMember(
            mowner: m.Tree,
            gsym: g.Symbol,
            gname: String,
            greused: Int,
        ): m.Tree = {
          val severalDefs = mowner // use this to indicate that multiple definitions qualify
          @tailrec // the definition that qualifies, or null or `severalDefs`
          def in(seq: List[m.Tree], res: m.Tree): m.Tree = seq match {
            case head :: rest if res ne severalDefs =>
              val mname = mdefName(head)
              if ((null ne mname) && isNameOf(mname, gsym, gname) && isWithin(head, greused))
                if (null eq res) in(rest, head) else severalDefs
              else in(rest, res)
            case _ => res
          }
          @tailrec
          def inClauses(seq: Seq[m.Term.ParamClause], res: m.Tree): m.Tree =
            if (seq.isEmpty) res else inClauses(seq.tail, in(seq.head.values, res))
          @tailrec
          def inGroups(seq: List[m.Member.ParamClauseGroup], res: m.Tree): m.Tree = seq match {
            case head :: rest =>
              inGroups(rest, inClauses(head.paramClauses, in(head.tparamClause.values, res)))
            case _ => res
          }
          val mparams = mowner match {
            case t: m.Tree.WithParamClauseGroups => inGroups(t.paramClauseGroups, null)
            case t: m.Tree.WithTParamClause => in(t.tparamClause.values, null)
            case _ => null
          }
          val mctor = mowner match {
            case t: m.Stat.WithCtor => inClauses(t.ctor.paramClauses, mparams)
            case _ => mparams
          }
          val res = mowner match {
            case t: m.Stat.WithTemplate => in(t.templ.body.stats, mctor)
            case _ => mctor
          }
          if (res eq severalDefs) null else res
        }

        /**
         * whether another definition of the name of `gsym` stands for the written `mname`: one that
         * the macro kept at its name, or, if `gsym` reuses no parameter, one that it built too
         */
        private def isClaimed(
            mname: m.Name,
            gsym: g.Symbol,
            gpoint: Int,
            reused: Boolean,
        ): Boolean = {
          val gowner = gsym.owner
          gowner.isClass && {
            val gdecl = gowner.info.decl(gsym.name)
            gdecl.isOverloaded &&
            isClaimedBy(gdecl.alternatives, gsym, mname.pos.start, if (reused) -1 else gpoint)
          }
        }

        /** whether an alternative other than `gsym` sits at `start` or at `gpoint` */
        @tailrec
        private def isClaimedBy(
            galts: List[g.Symbol],
            gsym: g.Symbol,
            start: Int,
            gpoint: Int,
        ): Boolean = galts match {
          case galt :: rest =>
            val gpos = galt.pos
            if ((galt ne gsym) && gpos.isDefined && (gpos.point == start || gpos.point == gpoint))
              true
            else isClaimedBy(rest, gsym, start, gpoint)
          case Nil => false
        }

        private def processMemberDef(gtree: g.MemberDef) = {
          traverseAnnotations(gtree)
          tryFindMtree(gtree)
        }

        private def resolveAnnotation(gtree: g.MemberDef, gscope: List[g.Tree]): Unit = {
          // a macro annotation puts its expansion at the offset of the annotation
          val gpos = gtree.pos
          if (gpos.isDefined && !gpos.isRange) {
            val gp = gpos.point
            mtrees.mbefore(gp - 1) match { // resolve each annotation once
              case ma: m.Mod.Annot if !mexpansions.contains(gp) && ma.init.pos.start == gp =>
                val mannottee = mstatWithMods(ma)
                val keep =
                  (null ne mannottee) && tryFindMacroAnnotation(ma.init.tpe, gscope, ma.pos.start)
                mexpansions(gp) = if (keep) mannottee else null
                if (keep) hasAnnottee = true
              // a companion that a macro returns as written can come before its class
              case _ =>
                if (gtree.isInstanceOf[g.ModuleDef] && !gtree.symbol.isSynthetic) hasAnnottee = true
            }
          }
        }

        /* mark each refinement member that the subst copied with its original: the subst keeps the
         * shape of the type, so the members of both types are in the same order */
        private def substQuantifiers(
            gtpe: g.Type,
            gquantified: List[g.Symbol],
            gtpes: List[g.Type],
        ): g.Type = {
          val gres = gtpe.subst(gquantified, gtpes)
          if (gres ne gtpe) {
            val gorigs = refinementMembers(gtpe)
            val gcopies = refinementMembers(gres)
            if (gorigs.corresponds(gcopies)((x, y) => x.name == y.name && x.pos.point == y.pos.point))
              g.foreach2(gorigs, gcopies)((gorig, gcopy) => setRebuildCopyOf(gcopy, gorig))
          }
          gres
        }
        private def refinementMembers(gtpe: g.Type): List[g.Symbol] = {
          val gmembers = List.newBuilder[g.Symbol]
          gtpe.foreach {
            case gtpe: g.RefinedType => gmembers ++= gtpe.decls
            case _ =>
          }
          gmembers.result()
        }

        /* scalac replaces a quantifier at the top of another one's upper bound, or at the top of a
         * part of a `with` or a refinement there, with the first one's bound (`val v: T` as
         * `type v.type <: AnyRef with Singleton`): give each copy of a quantifier the bound
         * that the source writes */
        private def setWrittenInfos(
            mstats: List[m.Stat],
            gquantified: List[g.Symbol],
            gsyms: List[g.Symbol],
            gtpes: List[g.Type],
        ): Unit = {
          def quantifierType(name: m.Name, isTerm: Boolean): g.Type = {
            val idx = gsyms.indexWhere(isNamed(name.value, isTerm))
            if (0 > idx) null else gtpes(idx)
          }
          def written(mtpe: m.Type, gtpe: g.Type): g.Type = {
            val gquantifier = mtpe match {
              case mname: m.Type.Name => quantifierType(mname, isTerm = false)
              case mtpe: m.Type.Singleton => mtpe.ref match {
                  case mname: m.Term.Name => quantifierType(mname, isTerm = true)
                  case _ => null
                }
              case _ => null
            }
            if (gquantifier ne null) gquantifier
            else (mtpe, gtpe) match {
              case (mtpe: m.Type.With, gtpe: g.RefinedType) => writtenParents(mtpe, gtpe)
              case (mtpe: m.Type.Refine, gtpe: g.RefinedType) => mtpe.tpe
                  .fold[g.Type](gtpe)(writtenParents(_, gtpe))
              case _ => gtpe
            }
          }
          def writtenParents(mtpe: m.Type, gtpe: g.RefinedType): g.Type = {
            val gparents = gtpe.parents
            val mparts = withParts(mtpe, gparents.length, Nil)
            if (mparts.lengthCompare(gparents.length) != 0) gtpe
            // share the declarations: copyRefinedType clones them into extra locals
            else g.RefinedType(g.map2(mparts, gparents)(written), gtpe.decls, gtpe.typeSymbol)
          }
          def writtenInfo(gq: g.Symbol, gs: g.Symbol): g.Type = {
            val ginfo = substQuantifiers(gq.info, gquantified, gtpes)
            val mtpe = writtenBound(mstats, gs.decodedName, gs.isTerm)
            if (gs.isTerm) {
              val gtpe = ginfo.bounds.hi match {
                case g.RefinedType(gparent :: _, _) => gparent // without `with Singleton`
                case ghi => ghi
              }
              if (mtpe eq null) gtpe else written(mtpe, gtpe)
            } else ginfo match {
              case ginfo: g.TypeBounds if mtpe ne null =>
                g.TypeBounds(ginfo.lo, written(mtpe, ginfo.hi))
              case _ => ginfo
            }
          }
          // a bound may refer to a value declared later: set the value's info when it is first read
          g.foreach2(gquantified, gsyms)((gq, gs) =>
            if (gs.isTerm) gs.setInfo(new g.LazyType {
              override def complete(sym: g.Symbol): Unit = sym.setInfo(writtenInfo(gq, gs))
            }),
          )
          // a type with a lazy info has no type parameters: set it now
          g.foreach2(gquantified, gsyms)((gq, gs) => if (!gs.isTerm) gs.setInfo(writtenInfo(gq, gs)))
        }
        // scalac keeps `(B with C)` on the right as one parent: `A with (B with C)` has two
        @tailrec
        private def withParts(mtpe: m.Type, nparents: Int, mparts: List[m.Type]): List[m.Type] =
          mtpe match {
            case mtpe: m.Type.With if nparents > 1 =>
              withParts(mtpe.lhs, nparents - 1, mtpe.rhs :: mparts)
            case _ => mtpe :: mparts
          }
        /* the type of a value or the upper bound of a type, as a `forSome` declares it; null for a
         * type with type parameters, which may shadow another quantifier */
        @tailrec
        private def writtenBound(mstats: List[m.Stat], name: String, isTerm: Boolean): m.Type =
          mstats match {
            case (mstat: m.Decl.Val) :: _ if isTerm && mstat.pats.exists {
                  case mpat: m.Pat.Var => mpat.name.value == name
                  case _ => false
                } => mstat.decltpe
            case (mstat: m.Decl.Type) :: _ if !isTerm && mstat.name.value == name =>
              if (mstat.tparamClause.values.isEmpty) mstat.bounds.hi.orNull else null
            case _ :: mstats => writtenBound(mstats, name, isTerm)
            case Nil => null
          }

        override protected def enter(gtree: g.Tree): Unit = {
          // resolve the annotation first: a rebuilt `val`'s right side needs it
          gtree match {
            case t: g.MemberDef =>
              resolveAnnotation(t, genclosing)
              if (isStabilizer(t.symbol)) hasStabilizer = true
            case _ =>
          }
          genclosing = gtree :: genclosing
          if (gnewNames.nonEmpty) gtree match {
            case t: g.Block => enterRenames(t, t.stats)
            case t: g.Template => enterRenames(t, t.body)
            case t: g.PackageDef => enterRenames(t, t.stats)
            case _ =>
          }
        }
        override protected def leave(gtree: g.Tree): Unit = {
          gtree match {
            case t: g.Template => ggetterTrees -= t
            case t: g.ExistentialTypeTree => t.whereClauses.foreach(tryFindWildcardBounds)
            case _ =>
          }
          genclosing = genclosing.drop(1)
          grenames = leaveRenames(grenames, gtree)
        }

        // traverse the recorded right side of `gsym` if scalac dropped its definition
        private def tryRecoverValDefRhs(gsym: g.Symbol): Boolean = {
          val r = attachmentOf(gsym, ValDefRhsTag)
          val ok = (null ne r) && !isVisited(r.tree) && !isDefinedInBlock(gsym, genclosing)
          if (ok) {
            val savedEnclosing = genclosing
            val savedRenames = grenames
            try traverse(r.tree)
            catch {
              case NonFatal(_) =>
                genclosing = savedEnclosing
                grenames = savedRenames
            }
          }
          ok
        }

        @tailrec
        private def isDefinedInBlock(gsym: g.Symbol, gtrees: List[g.Tree]): Boolean = gtrees match {
          case head :: rest => head match {
              case t: g.Block if t.stats.exists {
                    case s: g.ValDef => s.symbol eq gsym
                    case _ => false
                  } => true
              case _ => isDefinedInBlock(gsym, rest)
            }
          case _ => false
        }

        override protected def visit(gtree: g.Tree, hasOriginal: Boolean): Unit =
          if (!hasOriginal) traverseNoOriginal(gtree)

        private def stripClassOf(pos: m.Position): m.Position = {
          val off = pos.start
          val labelEnd = off + Symbols.ClassOfLabel.length
          if (labelEnd > pos.end) return pos
          val chars = pos.input.chars
          if (labelEnd > chars.length) return pos
          var i = 0
          while (i < Symbols.ClassOfLabel.length) {
            if (chars(off + i) != Symbols.ClassOfLabel(i)) return pos
            i += 1
          }
          pos.trunc(i)
        }

        /** the outermost named argument >= `gstart`, it value covering `gpos` */
        private def mnamedArgAt(gpos: gu.Position, gstart: Int): m.Term.Assign = {
          val gbeg = if (gpos.isRange) gpos.start else gpos.point
          val gendIncl = if (gpos.isRange) gpos.end - 1 else gbeg
          @inline
          def isDone(mtree: m.Tree): Boolean = (null eq mtree) || mtree.pos.start < gstart
          @tailrec
          def iter(mtree: m.Tree)(res: m.Term.Assign): m.Term.Assign = {
            val parent = mtree.parentOrNull
            if (isDone(parent)) res
            else iter(parent)(mtree match {
              case t: m.Term.Assign
                  if t.lhs.isInstanceOf[m.Term.Name] && parent.isInstanceOf[m.Term.ArgClause] &&
                    t.rhs.containsIncl(gbeg, gendIncl) => t
              case _ => res
            })
          }
          val mtree = mtreeAt(gbeg)
          if (isDone(mtree)) null else iter(mtree)(null)
        }

        /** the init of the constructor call that contains `mtree` outside its arguments, or null */
        @tailrec
        private def minitOf(mtree: m.Tree): m.Init = mtree match {
          case null | _: m.Term.NewAnonymous | _: m.Term.ArgClause => null
          case t: m.Init => t
          case t: m.Term.New => t.init
          case t: m.Mod.Annot => t.init
          case t => minitOf(t.parentOrNull)
        }

        /** whether `marg` is in the last clause of the left side of `op=`, as in `a(i = 0) += 1` */
        private def isOpAssignArg(marg: m.Term.Assign): Boolean = marg.parent match {
          case Some(mclause) =>
            val mlhs = mclause.parentOrNull match {
              case t: m.Term.Apply => t
              case t: m.Term.ApplyInfix => if (t.op.value == Apply) t else null
              case t: m.Init => t.parent match {
                  case Some(p: m.Term.New) if t.argClauses.lastOrNull eq mclause => p
                  case _ => null
                }
              case _ => null
            }
            mlhs.parentOrNull match {
              case p: m.Term.ApplyInfix => (p.lhs eq mlhs) && p.isAssignment
              case p: m.Term.Select => (p.qual eq mlhs) && p.name.isAssignmentOp &&
                (p.parent match {
                  case Some(pp: m.Term.Apply) => pp.fun eq p
                  case _ => false
                })
              case _ => false
            }
          case _ => false
        }

        /** adds a candidate if `marg` is a named arg and `gparams` contains a symbol for it */
        private def tryNamedArg(marg: m.Tree, gparams: List[g.Symbol]): Unit = marg match {
          case t: m.Term.Assign => t.lhs match {
              case mname: m.Term.Name =>
                val gparam = gparams.findOrNull(_.decodedName == mname.value)
                if (null ne gparam) {
                  val rank = if (isOpAssignArg(t)) genclosing.count(_.isInstanceOf[g.Apply]) else 0
                  gnamedParams.getOrElseUpdate(mname, new NamedParam()).update(gparam, rank)
                }
              case _ =>
            }
          case _ =>
        }

        @tailrec
        private def tryNamedClause(margs: List[m.Term], gparams: List[g.Symbol]): Unit = margs match {
          case marg :: rest =>
            tryNamedArg(marg, gparams)
            tryNamedClause(rest, gparams)
          case _ =>
        }

        /** adds the candidates of `marg` from each list of `gparamss` */
        @tailrec
        private def tryNamedArgInLists(marg: m.Tree, gparamss: List[List[g.Symbol]]): Unit =
          gparamss match {
            case gparams :: rest =>
              tryNamedArg(marg, gparams)
              tryNamedArgInLists(marg, rest)
            case _ =>
          }

        /** adds the candidates of the values in `gargs` of a method application at `gstart` */
        @tailrec
        private def tryMethodArgs(gsym: g.Symbol, gstart: Int, gargs: List[g.Tree]): Unit =
          gargs match {
            case garg :: rest =>
              val gpos = garg.pos
              if ((null ne gpos) && gpos.isDefined) {
                val marg = mnamedArgAt(gpos, gstart)
                if (null ne marg) tryNamedArgInLists(marg, gsym.paramss)
              }
              tryMethodArgs(gsym, gstart, rest)
            case _ =>
          }

        /** adds the candidates of an application with a range */
        private def tryNamedArgs(gapp: g.Apply): Unit = {
          val gsym = gapp.symbol
          if (null ne gsym)
            if (gsym.isConstructor) minitOf(mtreeAt(gapp.pos.point)) match {
              case minit: m.Init =>
                val mclauses = minit.argClauses
                if (mclauses.exists(_.values.exists(_.isInstanceOf[m.Term.Assign]))) {
                  val gowner = gsym.owner
                  val ctorParamss =
                    if (!isClassfileAnnotation(gowner)) gsym.paramss
                    else gowner.info.decls.toList.filter(!_.isConstructor) :: Nil
                  g.foreach2(mclauses.toList, ctorParamss)((mclause, gparams) =>
                    tryNamedClause(mclause.values, gparams),
                  )
                }
              case _ =>
            }
            else if (gsym.isMethod) tryMethodArgs(gsym, gapp.pos.start, gapp.args)
        }

        /** records each named argument with its parameter, if the argument has one */
        def successNamedArgs(): Unit = gnamedParams.foreach { case (mname, p) =>
          if (p.gparam ne g.NoSymbol) success(mname, p.gparam)
        }

        /** records the `*Dynamic` method that scalac calls for a written name, at that name */
        private def tryDynamicName(gapp: g.Apply): Unit = gapp.args match {
          case (glit: g.Literal) :: Nil if glit.pos.isTransparent =>
            val gsel = funSelect(gapp.fun)
            if ((null ne gsel) && g.treeInfo.isApplyDynamicName(gsel.name)) {
              val mname = mnameAt(glit.pos.start)
              if ((null ne mname) && mname.value == glit.value.stringValue)
                success(mname, gsel.symbol)
            }
          case _ =>
        }

        private def traverseNoOriginal(gtree: g.Tree): Unit = gtree match {
          case t: g.DefTree => processDefTree(t)
          case t: g.Function => processFunction(t)
          case t: g.GenericApply => processGenericApply(t)
          case t: g.RefTree => processRefTree(t)
          case t: g.Block => processBlock(t)
          case t: g.Template => processTemplate(t)

          // skip an annotation that scalac added, like `@unchecked` on a desugared match
          case t: g.Annotated if !t.annot.pos.isOpaqueRange => isVisited += t.annot

          case t: g.Literal if t.tpe != null && t.tpe.typeSymbol == g.definitions.ClassClass =>
            val mpos = toMeta(t)
            val mposClassOf = stripClassOf(mpos)
            if (mpos ne mposClassOf) {
              addOccurrenceFromSemantic(mposClassOf, ks.PredefClassOf, Role.REFERENCE)
              // scalac replaces `classOf[T]` with a constant of type T
              mclassOfAt(mpos.start) match {
                case mtpe: m.Type => tryFindType(mtpe, t.value.typeValue)
                case _ =>
              }
            } else tryFindMtree(t)

          case t: g.ExistentialTypeTree =>
            if (t.pos.isDefined) {
              val mtpe = mstartOfAs[m.Type.Existential](t.pos.start)
              if (mtpe ne null) tryFindDecls(mtpe.stats, t.whereClauses.map(_.symbol))
            }
            tryFindMtree(t)

          case _ => tryFindMtree(gtree)
        }

        private def processDefTree(t: g.DefTree): Unit = t match {
          case t: g.DefDef => processDefDef(t)

          case t: g.Bind // skip what scalac added to a lambda's class
              if isDefaultCaseBinder(t.symbol) &&
                isPartialFunctionLambdaClass(t.symbol.owner.owner) =>

          case t: g.ValDef =>
            if (hasSyntheticSymbol(t)) {
              traverse(t.tpt)
              t.symbol.removeAttachment(ValDefRhsTag)
              // scalac puts a tuple of a pattern definition's variables at the pattern
              t.rhs match {
                case g.Match(_, (gcase @ g.CaseDef(_, _, body: g.Apply)) :: Nil)
                    if gcase.pos.sameRange(gcase.pat.pos) => isVisited += body.fun
                case _ =>
              }
            }
            traverse(t.rhs)
            processMemberDef(t)

          case t: g.MemberDef => processMemberDef(t)

          case t => tryFindMtree(t)
        }

        private def processDefDef(t: g.DefDef): Unit = {
          val gsym = t.symbol
          if (gsym.isSetter) {
            /* skip a setter but for its annotations: only the setter has `@(a @setter)`.
             * We find the name through the getter, which has the same position. */
            traverseAnnotations(t)
            isVisited ++= t.vparamss.flatten
            isVisited += t.rhs
          } else if (isUnwrittenCompanionMethod(gsym)) {
            /* skip the parameters of a method that scalac adds to the companion from a constructor:
             * we record the same parameters at the class */
            saveParamSymbols(t.tparams)
            t.vparamss.foreach(saveParamSymbols)
            isVisited += t.tpt
            isVisited += t.rhs
            processMemberDef(t)
          } else if (isPartialFunctionLambdaClass(gsym.owner)) {
            // skip what scalac added to a lambda's method, but keep its definition
            trySymbolDefinition(gsym)
            isVisited ++= t.tparams
            isVisited += t.tpt
            // skip the default case that scalac adds to call `default`
            t.rhs match {
              case rhs: g.Match if t.name == g.nme.applyOrElse => isVisited ++= rhs.cases.lastOption
              case _ =>
            }
          } else processMemberDef(t)
        }

        private def processFunction(t: g.Function): Unit = {
          val gfor = genclosing match {
            case _ :: (gapply: g.Apply) :: _ => forMethod(gapply.fun)
            case _ => null
          }
          val sam = attachmentOf(t, SAMFunctionTag)
          if ((null ne sam) && !isExpansion(t.pos)) addSamOccurrence(t, sam, gfor ne null)
          // the parameter of a guard repeats that of its generator, which defines the `_`
          val isGuard = (gfor ne null) && gfor.name == g.nme.withFilter
          // a for matches the parameter of its closure on the pattern
          val gpat = t.body match {
            case g.Match(_, cd :: Nil) => cd.pat
            case _ => g.EmptyTree
          }
          /* a for unpacks `y` of `y = x; _ <- ys` with a tuple pattern that has no range;
           * this parameter defines no `_`, though scalac 2.12 puts it at the one of `ys` */
          val isUnpacking = gpat.isInstanceOf[g.Apply] && !gpat.pos.isRange
          // scalac 2.13.15 may put a closure of a for at its body, but its pattern at `_`
          def findParamUnderscore(p: g.ValDef): m.Position = {
            val mpos = findUnderscore(gpat)
            if (mpos ne null) mpos else findUnderscore(p)
          }
          t.vparams.foreach(p =>
            if (!(p.symbol.isSynthetic || hasFreshName(p.symbol))) traverse(p)
            else if (isUnpacking) {}
            else if (!isGuard) defineUnderscore(findParamUnderscore(p), p.symbol)
            // mark it visited, or traversing the function would define the `_`
            else if (isVisited.add(p) && (findParamUnderscore(p) ne null)) saveUnderscore(p.symbol),
          )
          val gmatch = paramMatch(t)
          // skip the match of the parameter's pattern; its position can be the name after `yield`
          if (null ne gmatch) gmatch.cases.foreach(traverse) else traverse(t.body)
          tryFindMtree(t)
        }

        private def processGenericApply(t: g.GenericApply): Unit = t match {
          // skip the cast of a lambda's parameter that scalac adds to the methods of its class
          case t: g.TypeApply if (t.fun match {
                case g.Select(q: g.Ident, _) => isPartialFunctionLambdaAnyParam(q.symbol) &&
                  q.pos == t.pos
                case _ => false
              }) => isVisited += t.fun
          case _ =>
            tryFindSynthetic(t)
            t match {
              case t: g.Apply if t.pos.isRange =>
                tryNamedArgs(t)
                tryDynamicName(t)
              case t: g.Apply if t.pos.isDefined && isWrittenOffsetCode =>
                t.symbol match {
                  // scalac adds this call; its arguments copy those of the earlier lists
                  case s: g.MethodSymbol if s.isDefaultGetter =>
                  case _ => tryNamedArgs(t)
                }
              case _ =>
            }
            // fix #2040
            t match {
              case v: g.ApplyImplicitView => v.args.headOption.foreach(traverse)
              case _ =>
            }
        }

        private def processRefTree(t: g.RefTree): Unit = t match {
          case t: g.Ident => t.pos match {
              case p: gu.RangePosition if p.start >= p.end => // do nothing, empty identifier (such as empty package)
              case _ if hasSyntheticSymbol(t) && tryRecoverValDefRhs(t.symbol) =>
              case _ => tryFindMtree(t)
            }
          case t: g.Select =>
            if (t.symbol != null && t.symbol.isDefaultGetter) {
              // the qualifier of a default argument may have its offset at another name
              if (!t.qualifier.pos.isRange) isVisited += t.qualifier
              tryFindMtree(t)
            } else if ((isSyntheticForName(t) || isSyntheticOtherName(t)) &&
              // a bare call such as `apply(x)` in annottee code has its qualifier's offset too
              !(t.pos.isOffset && (hasAnnottee || hasStabilizer) && isWrittenSelect(t) &&
                isWrittenOffsetCode)) tryFindSynthetic(t)
            else {
              if (config.synthetics.isOn && t.pos.isOffset) tryOpAssignOperator(t)
              tryFindMtree(t)
            }
          case _ => tryFindMtree(t)
        }

        /**
         * records the synthetics of `a.op`, the select that scalac builds with focused positions
         * for `a op= b` on a setter or a local `var`, on the written `a` and `a op=`
         */
        private def tryOpAssignOperator(gsel: g.Select): Unit = mnameAt(gsel.pos.point) match {
          // skip annottee code: writtenPos already returns the ranges of its op-assign
          case mop: m.Term.Name if mop.value.isAssignmentOp && !isWrittenOffsetCode =>
            val mlhs = mop.parentOrNull match {
              case p: m.Term.ApplyInfix if p.op eq mop => p.lhs
              case p: m.Term.Select if p.name eq mop => p.qual
              case _ => null
            }
            if (null ne mlhs) {
              val name = gsel.name.decoded
              val mvalue = mop.value
              if (mvalue.length == name.length + 1 && mvalue.startsWith(name)) {
                genclosing match {
                  case _ :: (p: g.TypeApply) :: _ if p.fun eq gsel =>
                    Synth.opAssignTypeApply(p, mlhs, mop)
                  case _ =>
                }
                Synth.opAssignQualifier(namedApplyQualifier(gsel.qualifier), mlhs)
              }
            }
          case _ =>
        }

        /**
         * the view that NamesDefaults moved from an operator's qualifier into `val qual$1` of its
         * block, if `gqual` refers to that value; else `gqual`
         */
        private def namedApplyQualifier(gqual: g.Tree): g.Tree = gqual match {
          case q: g.Ident if (q.symbol ne null) && q.symbol.isArtifact =>
            @tailrec
            def loop(gtrees: List[g.Tree]): g.Tree = gtrees match {
              case (b: g.Block) :: _ => b.stats match {
                  case (v: g.ValDef) :: _
                      if (v.symbol eq q.symbol) &&
                        b.attachments.contains[g.analyzer.NamedApplyInfo] => v.rhs
                  case _ => gqual
                }
              case _ :: rest => loop(rest)
              case _ => gqual
            }
            loop(genclosing)
          case _ => gqual
        }

        private def processBlock(t: g.Block): Unit =
          /* Given the result of NamesDefaults.transformNamedApplication, such as:
           *    BLOCK: {
           *      <artifact> val qual$1: helper = test.this.qualifier
           *      <artifact> val x$1: Int = ao.this.local;
           *      <artifact> val x$2: Int = 3;
           *      <artifact> val x$3: Int = ao.this.foo$default$2;
           *      qual1$.foo(x$1, x$3, x$2)
           *    }
           *
           * Three issues:
           * 1 - In the case of an explicitly passed argument (ex: x$1 above), the generated ValDef and its RHS
           *     both have a Position identical to the original argument. We want to avoid matching the original
           *     argument with this ValDef, which has its own Symbol, and ensure we match it to the RHS.
           * 2 - In the case of a default-valued argument (ex: x$3 above), the generated ValDef, and several of
           *     its RHS sub-trees, have Positions starting and ending at the start of the method name in the
           *     original source. We want to avoid matching any of these w/ our "tryMstart" implementations.
           * 3 - In the case of a non-stable qualifier reference, a qual$ ValDef is generated. In these cases
           *     the Select(qual$1, foo) has a position which corresponds to `.foo` in the originating source
           *     (the period is captured).
           *
           * Current Solutions:
           * For case #1, explicitly traverse the ValDef RHS, to claim the proper association before general
           * recursion continues.
           * For case #2, explicitly traverse the function invocation, to claim the proper association before
           * recursion continues.
           * For case #3, we do not change traversal order, but have added an additional end-only match case
           * for Select's against a qual$ Ident. */
          if (t.attachments.contains[g.analyzer.NamedApplyInfo]) {
            t.stats.foreach {
              case t: g.ValDef =>
                val rhs = t.rhs
                if (rhs.symbol == null || !rhs.symbol.isDefaultGetter) traverse(rhs)
              case _ =>
            }
            traverse(t.expr)
          } else tryFindMtree(t)

        private def processTemplate(t: g.Template): Unit =
          if (isPartialFunctionLambdaClass(t.symbol.owner)) {
            // skip what scalac added to a lambda's class
            isVisited ++= t.parents
            isVisited += t.self
          } else {
            // context bounds could be moved into body
            t.body.foreach {
              case s: g.ValDef =>
                if (s.symbol.hasAllFlags(Flags.IMPLICIT | Flags.SYNTHETIC)) traverse(s.tpt)
              case _ =>
            }
            t.parents.foreach {
              // a parent with inferred type arguments, like `n.P(1)`, has no original tree
              case p: g.TypeTree if p.original == null && p.pos.isRange =>
                mparentAt(p.pos.start) match {
                  case mtpe: m.Type => if (!tryFindParent(mtpe, p.tpe)) mtpe match {
                      case mtpe: m.Type.Select => success(mtpe.name, p.tpe.typeSymbol)
                      case _ => tryFindType(mtpe, p.tpe)
                    }
                  case _ =>
                }
              case _ =>
            }
            t.self.tpt match {
              case tpt: g.TypeTree if tpt.original != null && tpt.original.pos.isDefined =>
                // the tree of `_` in `this: List[_] =>` defines it, not the type below
                traverse(t.self)
                // scalac types `this: T =>` in class C as `C with T`
                val gtpe = tpt.tpe match {
                  case g.RefinedType(gcls :: gtpe :: Nil, _) if gcls.typeSymbol == t.symbol.owner =>
                    gtpe
                  case gtpe => gtpe
                }
                mselfTypeAt(tpt.original.pos.start) match {
                  case mtpe: m.Type => tryFindType(mtpe, gtpe)
                  case _ =>
                }
              case _ =>
            }
            tryFindMtree(t)
          }

        /**
         * whether scalac adds the method to the companion from a class's constructor: the synthetic
         * `apply`, `unapply` or `unapplySeq` of a case class, or a default getter of a constructor
         * or of that `apply`. scalac types these methods at the companion, so a name in them can
         * bind to another symbol than the same name in the class
         */
        private def isUnwrittenCompanionMethod(gsym: g.Symbol): Boolean = gsym match {
          case gsym: g.MethodSymbol if gsym.isSynthetic =>
            // scalac sets `DEFAULTPARAM` on each default getter, and `referenced` to its method
            if (gsym.hasFlag(gf.DEFAULTPARAM)) {
              val gmethod = gsym.referenced
              gmethod.isConstructor || gmethod.isCaseApplyOrUnapply
            } else gsym.isCaseApplyOrUnapply
          case _ => false
        }

        /** saves the symbols of the parameters, but does not add an occurrence from them */
        private def saveParamSymbols(clause: List[g.MemberDef]): Unit = clause.foreach { gparam =>
          isVisited += gparam
          trySymbolDefinition(gparam.symbol)
          gparam match {
            case t: g.TypeDef => saveParamSymbols(t.tparams)
            case _ =>
          }
        }

      }

      MyTreeIndexerTraverser(msource)
      MyDocumentTraverser.traverse(unit.body)
      MyDocumentTraverser.successNamedArgs()

      object Synth extends SynthOps(inAnnottee = false)
      object AnnotteeSynth extends SynthOps(inAnnottee = true)
      class SynthOps(inAnnottee: Boolean) {
        def cached(gt: g.Tree)(res: => s.Synthetic): s.Synthetic = syntheticTreeCache
          .getOrElseUpdate(
            gt,
            // output only a synthetic with a range, but cache any, for the parents to read
            {
              val v = res
              if ((null ne v) && v.range.isDefined &&
                (!inAnnottee || addAnnotteeSynthetic(v.range.get, gt))) synthetics += v
              v
            },
          )

        def getCached(gt: g.Tree, gpos: gu.Position): s.Synthetic = cached(gt)(gt match {
          case t: g.ApplyImplicitView => synApplyImplicitView(t, srange(gpos))
          case t: g.ApplyToImplicitArgs => synApplyToImplicitArgs(t, srange(gpos))
          case t: g.TypeApply => getTypeApply(t, isWithinFor = false)
          case t: g.Apply =>
            val res = cachedIfSelect(t.fun)
            if (null eq res) forApply(t) else null
          case t: g.Select => getSelect(t)
          case _ => null
        })

        def syn(pos: Option[s.Range], st: s.Tree): s.Synthetic = s.Synthetic(pos, st)
        def syn(st: s.Tree): s.Synthetic = syn(None, st)
        def syn(pos: s.Range, st: s.Tree): s.Synthetic = syn(Some(pos), st)
        def syn(pos: s.Range, st: s.Tree, usePos: Boolean): s.Synthetic =
          if (usePos) syn(pos, st) else syn(st)

        private def synApplyImplicitView(gt: g.ApplyImplicitView, pos: s.Range): s.Synthetic =
          syn(pos, getApplyImplicitView(gt, pos))

        private def synApplyToImplicitArgs(gt: g.ApplyToImplicitArgs, pos: s.Range): s.Synthetic =
          gt.fun match {
            case f: g.ApplyImplicitView =>
              val x = cached(f)(syn(getApplyImplicitView(f, pos)))
              if (null eq x) null else syn(pos, getApplyToImplicitArgs(gt, x.tree))
            case f: g.Apply if g.treeInfo.isSuperConstrCall(f) =>
              syn(pos, getApplyToImplicitArgs(gt, pos.toSemanticOriginal))
            case _ => syn(pos, getApplyToImplicitArgs(gt))
          }

        private def getSelect(gt: g.Select, usePos: Boolean = true): s.Synthetic = {
          def res(qual: s.Tree, pos: s.Range) =
            syn(pos, s.SelectTree(qual, Some(toSemanticId(gt))), usePos)
          def resPos(pos: s.Range) = res(pos.toSemanticOriginal, pos)
          val qual = gt.qualifier
          if (isSyntheticForName(gt) && isAdded(gt)) res(cachedForOrOrig(qual), srange(qual))
          // skip the call of `default` that scalac adds to a partial function
          else if (gt.name == g.nme.apply && qual.isInstanceOf[g.Ident] &&
            isPartialFunctionDefaultParam(qual.symbol)) null
          else if (isSyntheticOtherName(gt) && isAdded(gt)) {
            val qpos = posOf(qual)
            // skip if `apply` is not in the code but generated for a literal such as `s"..."` or `'x`
            if (qpos.isRange || !isLiteralAt(qpos.pointOrElse(-1))) resPos(srange(qpos)) else null
          } else if (gt.pos.isTransparent && !qual.pos.isRange && isOpAssignCall(gt)) // a(i) += v
            resPos(srange(gt)) // `a`'s range is moved to `a.update` instead
          else if (isOtherName(gt.name) && gt.pos.isRange) {
            val wpos = MyDocumentTraverser.movedQualifierPos(qual)
            // a written name follows its qualifier; an added select ends with the qualifier
            if (wpos.isRange && wpos.end == gt.pos.end) resPos(srange(wpos)) else null
          } else null
        }

        private def isLiteralAt(offset: Int): Boolean = null ne mstartOf[m.Tree](offset) {
          case t @ (_: m.Lit | _: m.Term.Interpolate | _: m.Pat.Interpolate) => t
          case _ => null
        }

        /** whether scalac adds the call `gt`: `update`, or an unwritten `apply` */
        private def isOpAssignCall(gt: g.Select): Boolean = {
          val isUpdate = gt.name == g.nme.update
          if (!isUpdate && gt.name != g.nme.apply) return false
          // a written select, like the method value `m.update _`, has its point at its name
          if (!gt.pos.samePointAs(gt.qualifier.pos)) return false
          if (isUpdate) return true
          val end = gt.pos.end
          @tailrec
          def loop(t: m.Tree): Boolean = t.parentOrNull match {
            case p: m.Term.Select if p.qual eq t => p.name.value != Apply
            case p: m.Term.ApplyInfix if p.lhs eq t => p.op.value != Apply
            case p: m.Tree => p.pos.end != end || loop(p)
            case _ => true
          }
          val t = mend(end)
          (null eq t) || loop(t)
        }

        private def cachedIfSelect(gt: g.Tree, usePos: Boolean = true) = gt match {
          case t: g.Select => cached(t)(getSelect(t, usePos = usePos))
          case _ => null
        }

        private def getTypeApply(gt: g.TypeApply, isWithinFor: Boolean): s.Synthetic = {
          val fun = if (isWithinFor) cachedForApplyFun(gt.fun) else null
          if (null ne fun) syn(typeApplyTree(gt, fun.tree))
          else if (hasInferredArgs(gt, inAnnottee)) typeApplyAt(gt, srange(gt.fun))
          else null
        }

        private def typeApplyAt(gt: g.TypeApply, pos: s.Range): s.Synthetic = {
          val noApply = gt.fun match {
            case f: g.Apply =>
              cached(f)(null)
              f.fun
            case f => f
          }
          val x = cachedIfSelect(noApply, usePos = false)
          syn(pos, typeApplyTree(gt, if (null ne x) x.tree else pos.toSemanticOriginal))
        }

        private def typeApplyTree(gt: g.TypeApply, fun: s.Tree): s.TypeApplyTree = s
          .TypeApplyTree(fun, gt.args.map(toSemanticTreeTpe))

        def opAssignTypeApply(gt: g.TypeApply, mlhs: m.Tree, mop: m.Name): Unit =
          if (hasInferredArgs(gt, inAnnottee)) cached(gt) {
            val mpos = m.Position.Range(mop.pos.input, mlhs.pos.start, mop.pos.end)
            typeApplyAt(gt, mpos.toRange)
          }

        def opAssignQualifier(gt: g.Tree, mlhs: m.Tree): Unit = gt match {
          case t: g.ApplyImplicitView => cached(t)(synApplyImplicitView(t, mlhs.pos.toRange))
          case t: g.ApplyToImplicitArgs => cached(t)(synApplyToImplicitArgs(t, mlhs.pos.toRange))
          case _ =>
        }

        private def getApplyImplicitView(gt: g.ApplyImplicitView, range: s.Range): s.ApplyTree =
          getApplyImplicitView(gt, range.toSemanticOriginal)

        private def getApplyImplicitView(gt: g.ApplyImplicitView, arg: s.Tree): s.ApplyTree = {
          val fun = gt.fun match {
            // a method of a value, like `f.apply`, does not identify the conversion by itself
            case f: g.Select
                if f.qualifier.symbol != null && !f.qualifier.symbol.isModule &&
                  !f.qualifier.symbol.hasPackageFlag => toSemanticQualifierTree(f)
            case f => toSemanticTree(f)
          }
          s.ApplyTree(fun, List(arg))
        }

        private def getApplyToImplicitArgs(gt: g.ApplyToImplicitArgs, fun: s.Tree): s.ApplyTree = s
          .ApplyTree(fun, gt.args.map(toSemanticImplicitArgTree))

        private def getApplyToImplicitArgs(gt: g.ApplyToImplicitArgs): s.ApplyTree = {
          val fun = gt.fun match {
            case f: g.Apply => cachedForApplyOrOrig(f)
            case f => uncachedOrig(f)
          }
          getApplyToImplicitArgs(gt, fun)
        }

        /* A call that a `for` adds shows in the synthetic, with its view and implicit arguments.
         * Quote a source expression as `orig`, so its synthetics stay ranged as in written code. */
        private def cachedForOrOrig(gt: g.Tree): s.Tree = gt match {
          case t: g.ApplyToImplicitArgs => cachedForImplicitArgsOrOrig(t)
          case t: g.ApplyImplicitView => cachedForImplicitViewOrOrig(t)
          case t: g.Apply
              if isForFun(t.fun) && (!isSourceFor(posOf(t)) || isRefutabilityCheck(t)) =>
            cachedForApplyOrOrig(t)
          case _ => uncachedOrig(gt) // uncached: the traverser builds its own synthetic
        }
        private def cachedForApplyOrOrig(gt: g.Apply): s.Tree =
          cachedOrOrig(gt)(forApply(gt, usePos = false))
        // build a view of a desugared call inside, and leave any other view ranged
        private def cachedForImplicitViewOrOrig(gt: g.ApplyImplicitView): s.Tree = {
          val arg = gt.args.onlyOrNull
          if (null ne arg) {
            val res = cachedForOrOrig(arg)
            if (isForCall(arg)) cachedOrOrig(gt)(syn(getApplyImplicitView(gt, res))) else res
          } else uncachedOrig(gt) // uncached, as above
        }
        private def cachedForImplicitArgsOrOrig(gt: g.ApplyToImplicitArgs): s.Tree = gt.fun match {
          case f: g.ApplyImplicitView =>
            val res = cachedForImplicitViewOrOrig(f)
            if (isForCall(f)) cachedOrOrig(gt)(syn(getApplyToImplicitArgs(gt, res))) else res
          // hide the implicit arguments of the check too
          case f: g.Apply if isRefutabilityCheck(f) =>
            cachedOrOrig(gt)(cached(f)(forRefutabilityCheckFun(f.fun)))
          case f: g.Apply if isForFun(f.fun) && !isSourceFor(posOf(f)) =>
            cachedOrOrig(gt)(syn(getApplyToImplicitArgs(gt)))
          case _ => uncachedOrig(gt) // uncached, as above
        }

        // a call that a `for` adds, except the check and a source `for`, or a view of such a call
        @tailrec
        private def isForCall(gt: g.Tree): Boolean = gt match {
          case t: g.ApplyImplicitView =>
            val arg = t.args.onlyOrNull
            (null ne arg) && isForCall(arg)
          case t: g.ApplyToImplicitArgs => isForCall(t.fun)
          case t: g.Apply => isForFun(t.fun) && !isSourceFor(posOf(t)) && !isRefutabilityCheck(t)
          case _ => false
        }

        // the outermost call of a `for` has the range of the `for`
        private def isSourceFor(gpos: gu.Position): Boolean = gpos.isRange && {
          val mtpe = mstartOfAs[m.Term.ForClause](gpos.start)
          (null ne mtpe) && mtpe.pos.end == gpos.end
        }

        // use it when we don't want to output the original in `synthetics`
        private def uncachedOrig(gt: g.Tree): s.Tree = srange(
          if (inAnnottee) MyDocumentTraverser.writtenPos(gt) else sourcePos(gt),
        ).toSemanticOriginal
        private def cachedOrOrig(gt: g.Tree)(res: => s.Synthetic) = {
          val x = cached(gt)(res)
          if (null ne x) x.tree else uncachedOrig(gt)
        }

        private def forSingleFuncArgApply(
            gt: g.Apply,
            farg: g.Function,
            usePos: Boolean,
        ): s.Synthetic = {
          val x = cachedForApplyFun(gt.fun)
          if ((null eq x) || x.range.nonEmpty) null
          else {
            // skip the match that scalac adds for a generator's pattern: its range spans the generator
            val body = forClosureBody(farg)
            val arg = s.FunctionTree(farg.vparams.map(toParamId), cachedForOrOrig(body))
            val st = s.ApplyTree(x.tree, List(arg))
            if (usePos) syn(srange(gt), st) else syn(st)
          }
        }

        private def forRefutabilityCheckFun(gt: g.Tree): s.Synthetic = {
          // step through the type arguments that scalac infers for a generic `withFilter`
          val t = cachedFunSelect(gt)
          if (null eq t) null
          else {
            // show the generator: the source does not write the check
            cached(t)(null)
            syn(cachedForOrOrig(t.qualifier))
          }
        }

        /** `funSelect` of `gfun`, caching each type application on the way as empty */
        @tailrec
        private def cachedFunSelect(gfun: g.Tree): g.Select = gfun match {
          case t: g.Select => t
          case t: g.TypeApply =>
            cached(t)(null)
            cachedFunSelect(t.fun)
          case _ => null
        }

        private def forApply(gt: g.Apply, usePos: Boolean = true): s.Synthetic = gt.args match {
          case (f: g.Function) :: Nil if isForFun(gt.fun) =>
            if (isRefutabilityCheck(f)) forRefutabilityCheckFun(gt.fun)
            else forSingleFuncArgApply(gt, f, usePos)
          case _ => null
        }

        private def toParamId(gparam: g.ValDef): s.IdTree = {
          val gsym = gparam.symbol
          val ssym = toSemantic(gsym)
          if (!shouldNotSaveSymbol(gsym, isInSynthetic = true) && !shouldNotSaveSemanticSymbol(ssym))
            saveSymbolFromSemantic(gsym, ssym)
          s.IdTree(ssym)
        }

        private def cachedForApplyFun(gt: g.Tree): s.Synthetic = cached(gt)(gt match {
          case t: g.Select => getSelect(t, usePos = false)
          case t: g.TypeApply => getTypeApply(t, isWithinFor = true)
          case _ => null
        })

        private def srange(gpos: gu.Position): s.Range = toMeta(gpos).toRange
        private def srange(gt: g.Tree): s.Range = srange(posOf(gt))

        private def posOf(gt: g.Tree): gu.Position =
          if (inAnnottee) MyDocumentTraverser.writtenPos(gt) else gt.pos
        private def isAdded(gt: g.Select): Boolean = !inAnnottee ||
          !MyDocumentTraverser.isWrittenSelect(gt)
        private def isForFun(gt: g.Tree): Boolean = {
          val t = funSelect(gt)
          (null ne t) && isSyntheticForName(t) && isAdded(t)
        }

        // a macro or scalac can copy written code; an empty range is never written code
        private def addAnnotteeSynthetic(r: s.Range, gt: g.Tree): Boolean =
          (r.startLine != r.endLine || r.startCharacter != r.endCharacter) &&
            annotteeSyntheticKeys.add((r, gt.getClass, gt.symbol))
      }

      // scalac adds a synthetic only while it types: the expandee of a macro annotation is untyped
      def tryFindSynthetic(gtree: g.Tree): Unit = if (config.synthetics.isOn && (gtree.tpe ne null))
        gtree match {
          // scalac's range of a parent's call differs from the parent as written
          case t: g.ApplyToImplicitArgs if g.treeInfo.isSuperConstrCall(t) =>
            if (MyDocumentTraverser.isWrittenOffsetCode) tryAnnotteeSynthetic(t)
            else if (!MyDocumentTraverser.isMacroExpansionCode) {
              val gpos = MyDocumentTraverser.parentPos(t.pos)
              if (gpos.isRange) Synth.getCached(t, gpos)
            }
          case _ =>
            val gpos = gtree match {
              case _: g.ApplyImplicitView | _: g.ApplyToImplicitArgs => sourcePos(gtree)
              case _ => gtree.pos
            }
            if (gpos.isRange) Synth.getCached(gtree, gpos)
            else if (gpos.isDefined && MyDocumentTraverser.isWrittenOffsetCode)
              tryAnnotteeSynthetic(gtree)
        }

      def tryAnnotteeSynthetic(gtree: g.Tree): Unit = {
        val wpos = MyDocumentTraverser.writtenPos(gtree)
        if (wpos.isRange) AnnotteeSynth.getCached(gtree, wpos)
      }

      // even under `symbols:none`, the document has an entry for each local that it refers to
      val localEntries = IndexedSeq.newBuilder[s.SymbolInformation]
      // the information of every local that the document refers to, but an existential hardlink
      // repeat while a pass frees an existential, which the pass may have skipped already
      var free = -1
      while (free != freeExistentials.size) {
        free = freeExistentials.size
        foreachDocumentLocal((ssym, gdecl) =>
          if ((config.symbols.isNone || !symbols.contains(ssym)) && !isUseless(gdecl) &&
            !gdecl.isError && (!gdecl.hasFlag(gf.EXISTENTIAL) || freeExistentials.contains(ssym)))
            if (config.symbols.isNone) localEntries +=
              s.SymbolInformation(symbol = ssym, flags = s.LocalSymbolFlag)
            else saveSymbolFromSemantic(gdecl, ssym),
        )
      }

      val finalOccurrences = {
        val buf = IndexedSeq.newBuilder[s.SymbolOccurrence]
        for {
          map <- Iterator(occurrences, mpatoccurrences, samoccurrences, sammethodoccurrences)
          (pos, occ) <- map
          flatSym <- occ.symbol.asMulti
        } buf += s.SymbolOccurrence(Some(pos.toRange), flatSym, occ.role)
        buf.result()
      }

      s.TextDocument(
        schema = s.Schema.SEMANTICDB4,
        uri = toUri(unit.source),
        text = toText(unit.source),
        md5 = toMD5(unit.source),
        language = s.Language.SCALA,
        buildTarget = config.buildTarget,
        symbols = config.symbols match {
          case SymbolMode.None => localEntries.result().sorted
          case SymbolMode.All => symbols.values.toIndexedSeq.sorted
          case _ => symbols.valuesIterator.filter(_.symbol.hasLocalFormat).toIndexedSeq.sorted
        },
        occurrences = finalOccurrences.sorted,
        diagnostics =
          if (config.diagnostics.isOff) Nil
          else unit.hijackedDiagnostics(skip = 0).toDiagnostics(mstart).toIndexedSeq.sorted,
        synthetics = synthetics.toIndexedSeq.sorted,
      )
    }

  }

  private def isForName(gt: g.Name): Boolean = gt match {
    case g.nme.foreach | g.nme.withFilter | g.nme.flatMap | g.nme.map => true
    case _ => false
  }

  private def isOtherName(gt: g.Name): Boolean = gt match {
    case g.nme.apply | g.nme.update | g.nme.unapplySeq | g.nme.unapply => true
    case _ => false
  }

  /**
   * whether the type arguments are inferred; in annottee code, only written ones have an original
   */
  private def hasInferredArgs(gt: g.TypeApply, inAnnottee: Boolean): Boolean = gt.args match {
    case (arg: g.TypeTree) :: _ if null eq arg.original => !arg.pos.isRange
    case arg :: _ => !inAnnottee && !arg.pos.isRange
    case _ => false
  }

  private def isSyntheticForName(gt: g.Select): Boolean = isForName(gt.name) &&
    // the points of equal ranges may differ, as on a `Dynamic`; `==` also accepts offsets
    (gt.pos.sameRange(gt.qualifier.pos) || gt.pos == gt.qualifier.pos)

  private def isSyntheticOtherName(gt: g.Select): Boolean = isOtherName(gt.name) &&
    gt.pos == gt.qualifier.pos

  /** the source range of `gt` with the lifted operand that it refers to, or `NoPosition` */
  @tailrec
  private def liftedPos(gt: g.Tree, toUnion: gu.Position): gu.Position = gt match {
    case t: g.ApplyToImplicitArgs => liftedPos(t.fun, toUnion)
    case t: g.ApplyImplicitView =>
      val arg = t.args.onlyOrNull
      if (null ne arg) liftedPos(arg, toUnion) else gu.NoPosition
    case t: g.Apply if t.pos.isRange =>
      val arg = t.args.onlyOrNull
      if ((null ne arg) && !arg.pos.isRange) liftedPos(arg, toUnion.union(t.pos)) else gu.NoPosition
    case t: g.Literal if !t.pos.isRange =>
      t match {
        case OriginalTreeOf(original) => liftedPos(original, toUnion)
        case _ => gu.NoPosition
      }
    // take the val's range: only the compiler puts a reference inside the range of its own val
    case t: g.Ident if !t.pos.isRange && hasSyntheticSymbol(t) =>
      val pos = t.symbol.pos
      if (pos.includes(t.pos) && pos.source == t.pos.source) toUnion.union(pos) else gu.NoPosition
    case _ => gu.NoPosition
  }

  private def sourcePos(gt: g.Tree): gu.Position = {
    val pos = liftedPos(gt, gu.NoPosition)
    if (pos.isRange) pos else gt.pos
  }

  private def isForFun(gt: g.Tree): Boolean = {
    val t = funSelect(gt)
    (null ne t) && isSyntheticForName(t)
  }

  // the check that scalac adds for a generator whose pattern can fail
  private def isRefutabilityCheck(gt: g.Function): Boolean = gt.vparams
    .exists(_.name.startsWith(g.nme.CHECK_IF_REFUTABLE_STRING))

  private def isRefutabilityCheck(gt: g.Apply): Boolean = gt.args match {
    case (f: g.Function) :: Nil => isRefutabilityCheck(f)
    case _ => false
  }

  /** the body of `f` if it is a match on `f`'s parameter, else null */
  private def paramMatch(f: g.Function): g.Match = f.body match {
    case b: g.Match => b.selector match {
        case sel: g.Typed if isParam(sel.expr.symbol, f.vparams) => b
        case _ => null
      }
    case _ => null
  }

  @tailrec
  private def isParam(gsym: g.Symbol, gparams: List[g.ValDef]): Boolean = gparams match {
    case p :: rest => p.symbol == gsym || isParam(gsym, rest)
    case _ => false
  }

  /** the body of a `for`'s closure, without the match of its pattern */
  private def forClosureBody(f: g.Function): g.Tree = {
    val b = paramMatch(f)
    val c = if (null eq b) null else b.cases.onlyOrNull
    if (null ne c) c.body else f.body
  }

  private def wrapAlternatives(name: String, alts: g.Symbol*): g.Symbol = {
    val normalizedAlts = {
      val alts1 = alts.toList.filter(_.exists)
      val alts2 = alts1.map(alt => if (alt.isModuleClass) alt.asClass.module else alt)
      alts2.distinct
    }
    normalizedAlts match {
      case List(sym) => sym
      case normalizedAlts =>
        val wrapper = g.NoSymbol.newTermSymbol(g.TermName(name))
        wrapper.setFlag(gf.OVERLOADED)
        wrapper.setInfo(g.OverloadedType(g.NoType, normalizedAlts))
    }
  }

  private def encodedTerm(name: String): g.Name = g.TermName(name).encode
  private def encoded(name: m.Term.Name): g.Name = encodedTerm(name.value)

}

object TextDocumentOps {

  import s.SymbolOccurrence.Role
  case class Occurrence(symbol: String, role: Role)
  def emptyOccurrenceMap() = mutable.Map.empty[m.Position, Occurrence]

  private final val Apply = "apply"

  val IsOldBehaviourOnPats = ScalaVersion(BuildInfo.scalaVersion) < ScalaVersion("2.13.17")
  // scalac before 2.13.17 types a partial function lambda's parameter with the expected type
  val IsOldBehaviourOnPartialFunctionLambdas = ScalaVersion(BuildInfo.scalaVersion) <
    ScalaVersion("2.13.17")

  // index the trees of a source in `mtrees`
  private[scalac] class MTreeIndexer(mtrees: TreeIndex) extends m.Traverser {

    // an empty tree may not nest with the trees at its offsets
    private def index(mtree: m.Tree): Unit = {
      val mpos = mtree.pos
      if (!mpos.isEmpty) {
        mtrees(mpos.start) = mtree
        mtrees(mpos.end - 1) = mtree
      }
    }

    protected def visit(mtree: m.Tree): Unit = {}

    override def apply(mtree: m.Tree): Unit = {
      index(mtree)
      mtree match {
        // NOTE: ignore mrename for now, we may decide to make it a binder
        case mtree: m.Importee.Rename =>
          visit(mtree)
          index(mtree.name)
        case _ =>
          visit(mtree)
          super.apply(mtree)
      }
    }

  }

  object TreeIndex {
    val empty = new TreeIndex(Array.empty[m.Tree])
    def apply(msource: m.Source): TreeIndex =
      new TreeIndex(new Array[m.Tree](msource.pos.input.chars.length))
  }

  /* offset -> the last non-empty tree that starts there or ends right past it. The others that
   * start or end there are its ancestors. */
  class TreeIndex(private val self: Array[m.Tree]) extends AnyVal {
    private def contains(offset: Int): Boolean = offset >= 0 && offset < self.length

    private[scalac] def update(offset: Int, value: m.Tree): Unit =
      if (contains(offset)) self(offset) = value

    def apply(offset: Int): m.Tree = if (contains(offset)) self(offset) else null

    private[scalac] def mstart(offset: Int): m.Tree = apply(offset) match {
      case t: m.Tree if t.pos.start == offset => t
      case _ => null
    }

    private[scalac] def mend(offset: Int): m.Tree = apply(offset - 1) match {
      case t: m.Tree if t.pos.end == offset => t
      case _ => null
    }

    // the last tree at `offset` or before it
    private[scalac] def mbefore(offset: Int): m.Tree = {
      var i = math.min(offset, self.length - 1)
      while (i >= 0 && (null eq self(i))) i -= 1
      if (i < 0) null else self(i)
    }

  }

  /* the outermost `Tree.WithPats` that contains `mtree` with only patterns between them, or
   * `owner` if there is none */
  @tailrec
  private[meta] def patOwner(mtree: m.Tree, owner: m.Tree.WithPats = null): m.Tree.WithPats =
    mtree.parent match {
      case Some(p: m.Tree.WithPats) => p match {
          case _: m.Pat | _: m.Pat.ArgClause => patOwner(p, p)
          case p: m.Tree.WithBody if p.body eq mtree => owner
          case _ => p
        }
      case Some(p: m.Pat) => patOwner(p, owner)
      case _ => owner
    }

  @tailrec // only a whole pattern, like `_` in `val _ =` or `_: Int <- xs`, has a symbol
  private def isWholePat(mpat: m.Pat): Boolean = mpat.parent match {
    case Some(p: m.Pat.Typed) => isWholePat(p)
    case Some(_: m.Pat | _: m.Pat.ArgClause | _: m.Case) => false
    case _ => true
  }

  // a pattern of a val or a var, like `a :: Nil` in `val a :: Nil = xs`
  private def isValPat(mpat: m.Pat): Boolean = mpat.parent match {
    case Some(p: (m.Stat.WithMods & m.Tree.WithPats)) => p.pats.contains(mpat)
    case _ => false
  }

  // the only variable of a pattern, or null
  private def onlyVar(mpat: m.Pat): m.Pat.Var = {
    var mvar: m.Pat.Var = null
    var count = 0
    def visit(mtree: m.Tree): Unit = if (count < 2) mtree match {
      case t: m.Pat.Var =>
        mvar = t
        count += 1
      case _: m.Pat | _: m.Pat.ArgClause => mtree.foreachChild(visit)
      case _ =>
    }
    visit(mpat)
    if (count == 1) mvar else null
  }

  /* the only variable of `Foo(a)` if scalac puts its getter at `Foo`. scalac does that for a
   * pattern in a val or in the arguments of another pattern. */
  private def extractVar(mpat: m.Pat.Extract): m.Pat.Var =
    if (isValPat(mpat) || mpat.argClause.values.lengthCompare(1) == 0 && (null ne patOwner(mpat)))
      onlyVar(mpat)
    else null

  // a variable in a pattern that is more than a lone variable
  private def isValPatName(mname: m.Name): Boolean = mname.parent match {
    case Some(p: m.Pat.Var) => patOwner(p) match {
        case null => false
        case t => t.pats match {
            case (_: m.Pat.Var) :: Nil => false
            case _ => true
          }
      }
    case _ => false
  }

  @tailrec // the qualifier of the first `private[q]` or `protected[q]`, or null
  private def withinOf(mods: List[m.Mod]): m.Name = mods match {
    case (t: m.Mod.WithWithin) :: rest => t.within match {
        case mname: m.Name.Indeterminate => mname
        case _ => withinOf(rest)
      }
    case _ :: rest => withinOf(rest)
    case _ => null
  }

  // the qualifier of the access of the definition `mname`, or null
  private def withinOf(mname: m.Name): m.Name = mname.parent match {
    case Some(p: m.Pat.Var) => patOwner(p) match {
        case t: m.Stat.WithMods => withinOf(t.mods)
        case _ => null
      }
    case Some(p: m.Member) if p.name eq mname =>
      p match {
        case t: m.Stat.WithMods => withinOf(t.mods)
        case t: m.Member.Param => withinOf(t.mods)
        case t: m.Type.FunctionParamOrArg => withinOf(t.mods)
        case _ => null
      }
    case _ => null
  }

  private implicit class ImplicitMetaTreeOps(val self: m.Tree) extends AnyVal {

    def contains(offset: Int): Boolean = containsIncl(offset, offset)

    def containsIncl(beg: Int, endIncl: Int): Boolean = {
      val mpos = self.pos
      mpos.start <= beg && endIncl < mpos.end
    }

  }

}
