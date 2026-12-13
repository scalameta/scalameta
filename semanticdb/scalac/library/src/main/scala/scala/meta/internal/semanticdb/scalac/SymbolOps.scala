package scala.meta.internal.semanticdb.scalac

import scala.meta.internal.NullableOps.*
import scala.meta.internal.scalacp.*
import scala.meta.internal.semanticdb.Scala.*
import scala.meta.internal.semanticdb.Scala.{Descriptor as d, Names as n}
import scala.meta.internal.semanticdb as s

import java.nio.CharBuffer

import scala.annotation.tailrec
import scala.collection.mutable
import scala.meta as m
import scala.reflect.internal.util.{NoSourceFile as GNoSourceFile, SourceFile as GSourceFile}
import scala.reflect.internal.{Chars, Flags as gf}
import scala.reflect.io.AbstractFile
import scala.reflect.{NameTransformer, classTag}
import scala.tools.nsc.backend.jvm.GenBCode
import scala.tools.nsc.interactive.Global as InteractiveGlobal
import scala.util.control.NonFatal

trait SymbolOps {
  self: SemanticdbOps =>

  import SymbolOps.*

  def clearSymbolCaches(): Unit = {
    clearRunCaches()
    sourceEntries.clear()
    cachesRunId = 0
    clearDocumentCaches()
  }

  private[meta] def clearDocumentCaches(): Unit = {
    localCache.clear()
    freeExistentials.clear()
    documentAnnotations = null
  }

  private def clearRunCaches(): Unit = {
    symbolCache.clear()
    declarationCache.clear()
    localCache.clear()
    runSources.clear()
    runSourcesSize = -1
  }

  /** clears the caches of an earlier run, and the entries of the dropped sources */
  private def checkRun(): Unit = {
    val runId = g.currentRunId
    if (runId != cachesRunId) {
      // first, because `unitOf` calls `runSource`, which calls this method
      cachesRunId = runId
      clearRunCaches()
      sourceEntries.values.removeIf(entry => g.NoCompilationUnit eq unitOf(entry.source))
    }
  }

  private lazy val symbolCache = new mutable.HashMap[g.Symbol, String]
  // the locals that we looked up since a document started or ended: either changes a namespace
  private lazy val localCache = new mutable.HashMap[g.Symbol, String]

  /** the entry of each file, for the source of the file that we met last */
  private lazy val sourceEntries = new java.util.HashMap[AbstractFile, SourceEntry]

  // the units of the current run by source, when it had `runSourcesSize` units
  private lazy val runSources = new java.util.IdentityHashMap[GSourceFile, g.CompilationUnit]
  private var runSourcesSize = 0

  /** the id of the run that filled the caches that `clearRunCaches` clears */
  private var cachesRunId = 0

  private var documentUnit: g.CompilationUnit = _
  private var documentNamespace: Namespace = _
  private var documentAnnotations: mutable.HashMap[g.Position, g.Tree] = _

  // the declaration of each local symbol that we looked up in this run
  private lazy val declarationCache = new mutable.HashMap[g.Symbol, g.Symbol]

  private[semanticdb] def toSemanticUncached(sym: g.Symbol): String = {
    if (sym == null || sym == g.NoSymbol) return Symbols.None
    if (sym.isOverloaded) return Symbols.Multi(sym.alternatives.map(toSemantic))
    if (sym.isModuleClass) return toSemantic(sym.asClass.module)
    if (sym.isTypeSkolem) return toSemantic(sym.deSkolemize)
    if (isSemanticdbLocal(sym)) return freshSymbol(sym)

    val owner = toSemantic(sym.owner)
    val desc =
      if (isValMethod(sym)) d.Term(symbolName(sym))
      else if (sym.isMethod || isUsefulField(sym)) d.Method(symbolName(sym), disambiguator(sym))
      else if (sym.isTypeParameter && sym.name == g.tpnme.WILDCARD) {
        // 2.12 names each anonymous type param `_`: number them within the owner
        val anonymous = sym.owner.typeParams.filter(_.name == g.tpnme.WILDCARD)
        val index = anonymous.indexOf(sym)
        d.TypeParameter(if (index < 0) symbolName(sym) else "_$$" + (index + 1))
      } else if (sym.isTypeParameter) d.TypeParameter(symbolName(sym))
      else if (sym.isValueParameter) d.Parameter(symbolName(sym))
      else if (sym.isType || isJavaClass(sym)) d.Type(symbolName(sym))
      else if (sym.hasPackageFlag) d.Package(symbolName(sym))
      else d.Term(symbolName(sym))
    Symbols.Global(owner, desc)
  }

  val toSemantic: g.Symbol => String = sym => {
    def defaultValue = {
      checkRun()
      val ssym = // see https://github.com/scalameta/scalameta/issues/1194
        try toSemanticUncached(sym)
        catch { case e if isInteractiveCompiler && NonFatal(e) => Symbols.None }
      if (ssym.hasLocalFormat) localCache(sym) = ssym else symbolCache(sym) = ssym
      ssym
    }
    symbolCache.getOrElse(sym, localCache.getOrElse(sym, defaultValue))
  }

  def isSemanticdbGlobal(sym: g.Symbol): Boolean = !isSemanticdbLocal(sym)

  def isSemanticdbLocal(sym: g.Symbol): Boolean = {
    def definitelyGlobal = sym.hasPackageFlag
    def definitelyLocal = sym == g.NoSymbol || sym.owner.isTerm && !sym.isParameter ||
      (sym.owner.isAliasType || sym.owner.isAbstractType) && !sym.isParameter ||
      isSelfParameter(sym) || sym.isLocalDummy || sym.isRefinementClass || sym.isAnonymousClass ||
      sym.isAnonymousFunction || sym.hasFlag(gf.EXISTENTIAL)
    def ownerLocal = isSemanticdbLocal(sym.owner)
    !definitelyGlobal && (definitelyLocal || ownerLocal)
  }

  def isSemanticdbMulti(sym: g.Symbol): Boolean = sym.isOverloaded

  def symbolName(sym: g.Symbol): String =
    if (sym.name == g.nme.ROOTPKG) n.RootPackage.value
    else if (sym.name == g.nme.EMPTY_PACKAGE_NAME) n.EmptyPackage.value
    else if (sym.isConstructor) n.Constructor.value
    else NameTransformer.decode(sym.name.toString.stripSuffix(g.nme.LOCAL_SUFFIX_STRING))

  def disambiguator(sym: g.Symbol): String = {
    val peers = semanticdbDecls(sym.owner).gsyms
    val overloads = peers
      .filter(peer => peer.isMethod && symbolName(peer) == symbolName(sym) && !isValMethod(peer))
    val suffix =
      if (overloads.lengthCompare(1) == 0) ""
      else {
        val index = overloads.indexOf(sym)
        if (index <= 0) "" else "+" + index
      }
    "(" + suffix + ")"
  }

  def semanticdbDecls(sym: g.Symbol): SemanticdbDecls =
    if (sym.hasPackageFlag) SemanticdbDecls(Nil)
    else if (sym.isModule)
      if (sym.isJavaDefined) semanticdbDecls(sym.companionClass)
      else semanticdbDecls(sym.moduleClass)
    else if (sym.isModuleClass && sym.isJavaDefined) semanticdbDecls(sym.companionClass)
    else flatten(sym.info) match {
      case info: g.ClassInfoType =>
        /* Reorder companion objects to their source position (#1544): the namer enters an
         * eagerly-created companion right after its class, so an explicit `object` declared
         * later keeps that early slot. Only these modules move; other members keep scalac's
         * scope order.
         */
        def isReorderable(gsym: g.Symbol): Boolean = gsym.isModule && !gsym.isSynthetic &&
          !gsym.isJavaDefined && gsym.pos.isDefined
        val gbuf = List.newBuilder[g.Symbol]
        val gmod = List.newBuilder[g.Symbol]
        info.decls.sorted.foreach(x =>
          if (isUsefulSymbolInformation(x)) if (isReorderable(x)) gmod += x else gbuf += x,
        )
        if (sym.isJavaDefined) sym.companionModule.info.decls.filter(isUseful).foreach(gbuf.+=)
        val others = gbuf.result()
        val modules = gmod.result()
        if (modules.isEmpty) SemanticdbDecls(others)
        else {
          // merge the modules into the other members by source offset
          val rest = others.iterator.buffered
          val result = List.newBuilder[g.Symbol]
          modules.sortBy(_.pos.start).foreach { module =>
            def precedes(other: g.Symbol) = !other.pos.isDefined ||
              other.pos.start <= module.pos.start
            while (rest.hasNext && precedes(rest.head)) result += rest.next()
            result += module
          }
          result ++= rest
          SemanticdbDecls(result.result())
        }
      case _ => SemanticdbDecls(Nil)
    }

  def semanticdbDecls(scope: g.Scope): SemanticdbDecls =
    SemanticdbDecls(scope.sorted.filter(isUseful))

  def sscope(syms: List[g.Symbol], linkMode: LinkMode): s.Scope = linkMode match {
    case SymlinkChildren => s.Scope(symlinks = syms.map(ssym))
    case HardlinkChildren => s.Scope(hardlinks = syms.map(_.toSymbolInformation(HardlinkChildren)))
  }

  case class SemanticdbDecls(gsyms: List[g.Symbol]) {

    def sscope(linkMode: LinkMode): s.Scope = linkMode match {
      case SymlinkChildren =>
        val sbuf = List.newBuilder[String]
        gsyms.foreach { gsym =>
          val ssym = self.ssym(gsym)
          sbuf += ssym
          if (isUsefulField(gsym) && gsym.isMutable)
            if (ssym.hasGlobalFormat) {
              val setterSymbolName = s"${ssym.desc.name}_="
              val setterSym = Symbols.Global(ssym.owner, d.Method(setterSymbolName, "()"))
              sbuf += setterSym
            } else {
              val setterSym = ssym + "+1"
              sbuf += setterSym
            }
        }
        s.Scope(symlinks = sbuf.result())
      case HardlinkChildren =>
        val sbuf = List.newBuilder[s.SymbolInformation]
        gsyms.foreach { gsym =>
          val sinfo = gsym.toSymbolInformation(HardlinkChildren)
          sbuf += sinfo
          if (isUsefulField(gsym) && gsym.isMutable) Synthetics.setterInfos(sinfo, HardlinkChildren)
            .foreach(sbuf.+=)
        }
        s.Scope(hardlinks = sbuf.result())
    }

  }

  /** whether `sym` is the class of a Java annotation */
  def isClassfileAnnotation(sym: g.Symbol): Boolean = sym.isClass && sym.hasFlag(gf.JAVA_ANNOTATION)

  def hasAllFlags(sym: g.Symbol, flagsInclude: Long, flagsExclude: Long): Boolean = sym
    .getFlag(flagsInclude | flagsExclude) == flagsInclude

  val ssym: g.Symbol => String = toSemantic

  def selfType(sym: g.Symbol): g.Type = sym.thisSym.info match {
    case g.RefinedType(List(_, self), _) if sym.thisSym != sym => self
    case _ => g.NoType
  }

  def isSelfParameter(sym: g.Symbol): Boolean = sym != g.NoSymbol && sym.owner.thisSym == sym
  private def isJavaNonPackage(sym: g.Symbol): Boolean = hasAllFlags(sym, gf.JAVA, gf.PACKAGE)
  def isJavaClass(sym: g.Symbol): Boolean = isJavaNonPackage(sym) && (sym.isClass || sym.isModule)

  def isSyntheticConstructor(sym: g.Symbol): Boolean = {
    val owner = sym.owner
    sym.isConstructor &&
    (owner.isModuleClass || owner.hasAllFlags(gf.JAVA | gf.INTERFACE) || owner.hasJavaEnumFlag ||
      isClassfileAnnotation(owner)) || sym.name == g.TermName(GenBCode.CLASS_CONSTRUCTOR_NAME)
  }

  def isLocalChild(sym: g.Symbol): Boolean = sym.name == g.tpnme.LOCAL_CHILD

  def isSyntheticValueClassCompanion(sym: g.Symbol): Boolean =
    if (sym.isModule) isSyntheticValueClassCompanion(sym.moduleClass)
    else sym.isModuleClass && sym.isSynthetic && semanticdbDecls(sym).gsyms.isEmpty

  def isDefMethod(sym: g.Symbol): Boolean = sym.isMethod && !sym.isAccessor

  def isValMethod(sym: g.Symbol): Boolean = sym.kind.isMethod && {
    sym.isAccessor && sym.isStable || isUsefulField(sym) && !sym.isMutable
  }

  def isScalacField(sym: g.Symbol): Boolean = {
    val isFieldForPrivateThis = sym.isPrivateThis && sym.isTerm && !sym.isMethod && !sym.isModule
    val isFieldForOther = sym.name.endsWith(g.nme.LOCAL_SUFFIX_STRING)
    val isJavaDefined = sym.isJavaDefined || sym.hasJavaEnumFlag
    (isFieldForPrivateThis || isFieldForOther) && !isJavaDefined
  }

  def isUselessField(sym: g.Symbol): Boolean = isScalacField(sym) &&
    sym.getterIn(sym.owner) != g.NoSymbol
  def isUsefulField(sym: g.Symbol): Boolean = isScalacField(sym) && !isUselessField(sym)
  def isSyntheticCaseAccessor(sym: g.Symbol): Boolean = sym.isCaseAccessor &&
    sym.decodedName.contains("$")
  def isSyntheticJavaModule(sym: g.Symbol): Boolean = isJavaNonPackage(sym) && sym.isModule
  def isAnonymousClassConstructor(sym: g.Symbol): Boolean = sym.isConstructor &&
    sym.owner.isAnonymousClass
  def isSamClass(sym: g.Symbol): Boolean = sym.hasAllFlags(gf.SYNTHETIC | gf.ARTIFACT) &&
    sym.isAnonymousClass
  def isSyntheticAbstractType(sym: g.Symbol): Boolean = sym.isSynthetic && sym.isAbstractType // these are hardlinked to TypeOps

  /**
   * Whether `sym` is the getter or the setter of a pair of methods that a refinement declares; a
   * variable declaration is equivalent to such a pair.
   */
  def isRefinementVar(sym: g.Symbol): Boolean = sym.isMethod && sym.isDeferred &&
    sym.owner.isRefinementClass && {
      val name = sym.name.toTermName
      val isSetter = g.nme.isSetterName(name)
      val other = sym.owner.info.decls
        .lookup(if (isSetter) g.nme.setterToGetter(name) else g.nme.getterToSetter(name))
      other.isDeferred && (if (isSetter) isVarPair(other, sym) else isVarPair(sym, other))
    }

  // `def x: T` and `def x_=(x: T): Unit`
  private def isVarPair(getter: g.Symbol, setter: g.Symbol): Boolean = getter.info match {
    case getterInfo: g.NullaryMethodType => setter.info match {
        case setterInfo: g.MethodType => setterInfo.params match {
            case param :: Nil => param.tpe =:= getterInfo.resultType &&
              setterInfo.resultType.typeSymbol == g.definitions.UnitClass
            case _ => false
          }
        case _ => false
      }
    case _ => false
  }

  // scalac names a parameter `_` like `x$1`, and a user can write such a name too
  def hasFreshName(sym: g.Symbol): Boolean = {
    val name = sym.decodedName
    if (!name.startsWith(g.nme.FRESH_TERM_NAME_PREFIX)) return false
    val pos = sym.pos
    if (!pos.isDefined) return true

    !isWrittenAt(pos, name)
  }

  def isEtaExpandedParameter(sym: g.Symbol): Boolean =
    // the parameter of `m _` or of `_ + 1`; we save the latter's information with its occurrence
    sym.isParameter && hasFreshName(sym) && sym.owner.isAnonymousFunction

  def isAnonymousSelfParameter(sym: g.Symbol): Boolean = isSelfParameter(sym) && {
    sym.name == g.nme.this_ || // hardlinked in ClassSignature.self
    hasFreshName(sym) // wildcards can't be referenced: class A { _: B => }
  }

  def isUseless(sym: g.Symbol): Boolean = sym == g.NoSymbol || isSyntheticConstructor(sym) ||
    sym.isStaticConstructor || isLocalChild(sym) || isSyntheticValueClassCompanion(sym) ||
    isUselessField(sym) || isSyntheticCaseAccessor(sym) || sym.isRefinementClass ||
    isSyntheticJavaModule(sym)

  val isUseful: g.Symbol => Boolean = sym => !isUseless(sym)
  def isUselessOccurrence(sym: g.Symbol): Boolean = sym.isAnonymousClass ||
    isUseless(sym) && !isSyntheticJavaModule(sym) // references to static Java inner classes should have occurrences
  def isSyntheticLocalParam(sym: g.Symbol): Boolean = sym.hasAllFlags(gf.SYNTHETIC | gf.PARAM) &&
    isSemanticdbLocal(sym)
  // a parameter that scalac made up, or that the user wrote as `_`, has no occurrence
  def isHiddenParameter(sym: g.Symbol): Boolean = isEtaExpandedParameter(sym) ||
    isSyntheticLocalParam(sym)

  /* a parameter that scalac adds, such as `evidence$1` or a parameter of `copy`. A default
   * getter's parameter is a copy of its method's, not an added one */
  def isAddedParameter(sym: g.Symbol): Boolean = sym.isValueParameter && {
    val owner = sym.owner
    (sym.isSynthetic || owner.isSynthetic) && !owner.isAnonymousFunction &&
    !owner.isDefaultGetter && !isPartialFunctionLambdaParam(sym)
  }

  /* Partial functions.
   * - A simple lambda can be used instead of the `case ...` partial and requires special handling
   * - A partial function uses the declared type for `isDefinedAt`, and a generic in `applyOrElse`
   */
  def isPartialFunctionLambdaAnyParam(sym: g.Symbol): Boolean = sym.isSynthetic &&
    sym.isValueParameter && {
      val method = sym.owner
      val cls = method.owner
      cls.isAnonymousClass && (method.firstParam eq sym) && {
        // param of a `{ case ... }` usually sits at the method, whereas lambda does not
        val gpos = sym.pos
        val mpos = method.pos
        gpos.isDefined && mpos.isDefined && gpos.point != mpos.point
      } && cls.isSubClass(g.definitions.AbstractPartialFunctionClass)
    }

  def partialFunctionParamFromClass(sym: g.Symbol): g.Symbol = sym.info.decl(g.nme.isDefinedAt)
    .firstParam
  def isIsDefinedAt(sym: g.Symbol): Boolean = sym.name == g.nme.isDefinedAt
  def partialFunctionParamFromAnyMethod(sym: g.Symbol): g.Symbol =
    partialFunctionParamFromClass(sym.owner)
  def partialFunctionParamFromAnyParam(sym: g.Symbol): g.Symbol =
    partialFunctionParamFromAnyMethod(sym.owner)
  def isPartialFunctionLambdaParam(sym: g.Symbol): Boolean = isIsDefinedAt(sym.owner) &&
    isPartialFunctionLambdaAnyParam(sym)
  def isPartialFunctionLambdaClass(sym: g.Symbol): Boolean = sym.isSynthetic &&
    sym.isAnonymousClass && isPartialFunctionLambdaAnyParam(partialFunctionParamFromClass(sym))

  /** whether it is a `PartialFunction` class that scalac generates */
  def isSyntheticPartialFunctionClass(sym: g.Symbol): Boolean = sym.isSynthetic &&
    sym.isAnonymousClass && sym.isSubClass(g.definitions.AbstractPartialFunctionClass)

  // `A1` of `applyOrElse[A1 <: T, B1]` in a `PartialFunction` class that scalac generates
  def isPartialFunctionArgType(sym: g.Symbol): Boolean = sym.isTypeParameter && {
    val method = sym.owner
    method.name == g.nme.applyOrElse && method.typeParams.headOption.contains(sym) &&
    isSyntheticPartialFunctionClass(method.owner)
  }

  /** whether it is the `default` parameter that scalac adds to a partial function */
  def isPartialFunctionDefaultParam(sym: g.Symbol): Boolean = sym.isSynthetic &&
    sym.isValueParameter && {
      val method = sym.owner
      method.name == g.nme.applyOrElse && (method.firstParam ne sym) &&
      isSyntheticPartialFunctionClass(method.owner)
    }

  def isPartialFunctionLambdaParamPlaceholder(sym: g.Symbol): Boolean = { // is it `_` in `_ + 1`?
    val gpos = sym.pos
    gpos.isDefined && {
      // `sym` is a param, under its method and the lambda's class
      val lambdaPos = sym.owner.owner.pos
      // placeholder is usually at or after its class's start, while parameter is before
      lambdaPos.isDefined && gpos.point >= lambdaPos.start
    }
  }

  // scalac binds the pattern of a for value definition to a value like `x$1`
  def isFreshValue(sym: g.Symbol): Boolean = !sym.isParameter && !sym.isSynthetic &&
    !sym.isArtifact && hasFreshName(sym)

  // a definition that scalac adds to a block
  def isLocalTemporary(sym: g.Symbol): Boolean = sym.owner.isTerm &&
    (sym.isArtifact || sym.isDefaultGetter ||
      sym.isSynthetic &&
      sym.isTerm && !sym.isParameter && !sym.isAnonymousFunction && (!sym.isMethod || sym.isImplicit))

  // a member of a companion that scalac adds to a block, or a parameter of one
  def isInLocalCompanion(sym: g.Symbol): Boolean = {
    val owner = if (sym.isParameter) sym.owner.owner else sym.owner
    owner.isModuleClass && isLocalTemporary(owner.sourceModule)
  }

  // the binder of the default case that scalac adds to the methods of a partial function
  def isDefaultCaseBinder(sym: g.Symbol): Boolean = sym.name == g.nme.DEFAULT_CASE &&
    !sym.pos.isOpaqueRange && sym.owner.owner.isSynthetic
  // a temporary has information only if the document refers to it
  def isTemporary(sym: g.Symbol): Boolean = isLocalTemporary(sym) || isDefaultCaseBinder(sym) ||
    isInLocalCompanion(sym) || sym.isParameter && isLocalTemporary(sym.owner)

  def isUselessSymbolInformation(sym: g.Symbol): Boolean = isUseless(sym) ||
    isAnonymousClassConstructor(sym) || isSyntheticAbstractType(sym) ||
    isAnonymousSelfParameter(sym) || isFreshValue(sym) || standsForValue(sym)

  def standsForValue(sym: g.Symbol): Boolean = standsForValue(sym, sourceIndex(sym))
  def standsForValue(sym: g.Symbol, idx: => SourceIndex): Boolean = standsFor(sym, idx) ne
    g.NoSymbol
  def standsFor(sym: g.Symbol, idx: => SourceIndex): g.Symbol = patternValue(sym, idx)
    .orElse(earlyMember(sym))

  /* scalac copies an early definition, like `val a` of `extends { val a = 1 } with T`, into
   * the constructor: the member of such a copy */
  def earlyMember(sym: g.Symbol): g.Symbol =
    if (!sym.hasFlag(gf.PRESUPER | gf.LAZY) || !sym.owner.isConstructor) g.NoSymbol
    else sym.owner.owner.info.decl(sym.name).filter(_.pos.samePointAs(sym.pos))

  /* scalac desugars `val p = e` into a match of `e` against `p`, and puts the binders of
   * that match at transparent positions: the value that such a binder defines */
  def patternValue(sym: g.Symbol, sourceIndex: => SourceIndex): g.Symbol = {
    import g.*
    if (sym.pos.isTransparent) {
      val owner = earlyMember(sym.owner).orElse(sym.owner)
      if (owner.isTerm) {
        val parent = owner.owner
        if (owner.name.dropLocal == sym.name && {
            val index = sourceIndex
            (index ne null) && index.soleVariables.contains(sym)
          }) return if (parent.isClass) owner.getterIn(parent).orElse(owner) else owner
        if (owner.isArtifact && parent.isClass)
          return parent.info.decl(sym.name).filter(_.pos.samePointAs(sym.pos))
      }
    }
    NoSymbol
  }

  def getterForValDef(sym: g.Symbol): g.Symbol =
    if (sym.owner.isClass && !sym.isMethod) sym.getterIn(sym.owner) else g.NoSymbol

  def isUsefulSymbolInformation(sym: g.Symbol): Boolean = !isUselessSymbolInformation(sym)
  def isDefaultParameter(sym: g.Symbol): Boolean = sym.hasFlag(gf.DEFAULTPARAM) &&
    sym.hasFlag(gf.PARAM)
  def isDefaultMethod(sym: g.Symbol): Boolean = sym.isJavaDefined && sym.owner.isInterface &&
    !sym.isDeferred && !sym.isStatic

  // `qual.map(f)` of a `for` has `ForAttachment` on `qual.map`; scalac 2.13 marks tuples too
  private[scalac] def hasFor(tree: g.Tree): Boolean = tree.hasAttachment[g.ForAttachment.type]

  /** the select of `gfun`, through its type arguments, or null */
  @tailrec
  private[scalac] final def funSelect(gfun: g.Tree): g.Select = gfun match {
    case t: g.Select => t
    case t: g.TypeApply => funSelect(t.fun)
    case _ => null
  }

  /** the `map`, `flatMap`, `foreach` or `withFilter` that scalac calls for a `for`, or null */
  private[scalac] def forMethod(gfun: g.Tree): g.Select = {
    val t = funSelect(gfun)
    if ((null ne t) && hasFor(t)) t else null
  }

  /** Whether `sym` is the parameter for the variable that is the pattern of a `for` generator. */
  def isForVariable(sym: g.Symbol): Boolean = sym.isValueParameter &&
    sym.owner.isAnonymousFunction && {
      val index = sourceIndex(sym)
      (index ne null) && index.forVariables.contains(sym)
    }

  // the source has `name` written at the start or at the point of `pos`
  private def isWrittenAt(pos: g.Position, name: String): Boolean = {
    val text = pos.source.content
    // a parameter starts at its name, and a 2.12 value has its name at its point
    !notWrittenAt(text, pos.start, name) || !notWrittenAt(text, pos.point, name)
  }

  private def freshSymbol(sym: g.Symbol): String = {
    val gval = standsFor(sym, sourceIndex(sym))
    if (gval.exists) return toSemantic(gval)
    localSymbol(sym)
  }

  /* A local stands for a declaration. A document numbers the locals that it meets in a namespace
   * of its own. Outside a document, a local takes its number in the namespace of its source. */
  private final class Namespace {
    private val locals = new mutable.HashMap[g.Symbol, Int]
    // the declaration of each local, by its number
    private val declarations = new mutable.ArrayBuffer[g.Symbol]

    def foreach(f: (String, g.Symbol) => Unit): Unit = {
      var i = 0
      while (i < declarations.length) {
        val decl = declarations(i)
        f(Symbols.Local(i), decl)
        i += 1
      }
    }

    def addDeclaration(decl: g.Symbol, sym: g.Symbol): String = {
      val number = declarations.length
      val stored = locals.getOrElseUpdate(decl, number)
      val declToStore = if (hasRebuildCopyOf(sym)) sym else decl
      if (stored == number) declarations += declToStore
      else if (declToStore ne decl) declarations(stored) = declToStore
      Symbols.Local(stored)
    }

    def getDeclaration(local: String): g.Symbol = getDeclaration(localNumber(local))
    def getDeclaration(idx: Int): g.Symbol =
      if (idx < 0 || idx >= declarations.length) null else declarations(idx)
  }

  private[meta] def startDocument(unit: g.CompilationUnit): Unit = {
    checkRun()
    clearDocumentCaches()
    documentUnit = unit
    documentNamespace = new Namespace
    sourceEntry(unit.source).namespace = documentNamespace
  }

  private[meta] def endDocument(): Unit = {
    documentUnit = null
    documentNamespace = null
    clearDocumentCaches()
  }

  private[scalac] def documentAnnotationOriginal(pos: g.Position): g.Tree = {
    if (null eq documentUnit) return g.EmptyTree
    if (documentAnnotations eq null) {
      val annotations = new mutable.HashMap[g.Position, g.Tree]
      documentUnit.body.foreach {
        case t: g.TypeTree if t.tpe ne null =>
          t.tpe.foreach {
            case at: g.AnnotatedType => at.annotations.foreach { a =>
                val original = a.original
                if (original.nonEmpty) annotations.getOrElseUpdate(a.pos, original)
              }
            case _ =>
          }
        case _ =>
      }
      documentAnnotations = annotations
    }
    documentAnnotations.getOrElse(pos, g.EmptyTree)
  }

  private def localSymbol(sym: g.Symbol): String = {
    val decl = declarationOf(sym)
    val namespace =
      if (null ne documentNamespace) documentNamespace
      else {
        val source = enclosingSource(decl)
        if (!hasInput(source)) return Symbols.None
        val entry = sourceEntry(source)
        if (null eq entry.namespace) entry.namespace = new Namespace
        entry.namespace
      }
    namespace.addDeclaration(decl, sym)
  }

  // the declaration of a local of the document, or `sym`
  private[scalac] def localDeclaration(local: String, sym: g.Symbol): g.Symbol = {
    if (null ne documentNamespace) {
      val decl = documentNamespace.getDeclaration(local)
      if (decl ne null) return decl
    }
    sym
  }

  // calls `f` with each local of the document and its declaration, also with the locals `f` adds
  private[scalac] def foreachDocumentLocal(f: (String, g.Symbol) => Unit): Unit =
    if (null ne documentNamespace) documentNamespace.foreach(f)

  @tailrec
  private[semanticdb] final def enclosingSource(sym: g.Symbol): GSourceFile =
    if (sym == g.NoSymbol) GNoSourceFile
    else sym.pos.source match {
      case GNoSourceFile => enclosingSource(sym.owner)
      case src => src
    }

  private def declarationOf(sym: g.Symbol): g.Symbol = declarationCache.getOrElse(
    sym, {
      // a symbol whose declaration depends on itself is its own declaration
      declarationCache(sym) = sym
      val decl =
        try findDeclaration(sym)
        catch { case NonFatal(_) => sym }
      declarationCache(sym) = decl
      decl
    },
  )

  private def ownerDeclaration(sym: g.Symbol): g.Symbol = {
    val owner = sym.owner
    if (isSemanticdbLocal(owner)) declarationOf(owner) else owner
  }

  private def findDeclaration(sym: g.Symbol): g.Symbol = {
    val rebuildOrig = getRebuildCopyOf(sym)
    if (g.NoSymbol ne rebuildOrig) return declarationOf(rebuildOrig)

    // a parameter of a copy
    if (sym.isParameter) {
      val owner = sym.owner
      if (isSemanticdbLocal(owner)) {
        val odecl = declarationOf(owner)
        if (odecl ne owner) {
          val params = if (sym.isType) odecl.typeParams.iterator else odecl.paramss.iterator.flatten
          params.find(_.name == sym.name) match {
            case Some(param) => return declarationOf(param)
            case _ =>
          }
        }
      }
    }
    // an accessor of a constructor parameter, also of one whose name the source does not write
    if (sym.isParamAccessor) {
      val name = g.TermName(sym.name.toString.stripSuffix(g.nme.LOCAL_SUFFIX_STRING))
      sym.owner.primaryConstructor.paramss.iterator.flatten.find(_.name == name) match {
        case Some(param) => return declarationOf(param)
        case _ =>
      }
    }
    val pos = sym.pos
    val index = if (pos.isDefined) sourceIndex(pos.source) else null
    if (index ne null) {
      val key = DeclarationKey(sym)
      val decls = index.declarations.getOrElse(key, null)
      if (decls eq null) {
        // an existential that no tree declares, such as `?0`
        if (sym.hasFlag(gf.EXISTENTIAL)) return index.existentials.getOrElseUpdate(key, sym)
      } else {
        val decl = declarationAt(sym, decls)
        if (decl ne g.NoSymbol) return decl
      }
    }
    sym
  }

  // the declaration of `sym` at its key, or NoSymbol
  private def declarationAt(sym: g.Symbol, decls: Declarations): g.Symbol = {
    val owner = sym.owner
    // an added parameter is its own declaration, even if its method's info has a copy of it
    if (isAddedParameter(sym))
      return decls.addedParameterSymbols.find(_.owner eq owner).getOrElse(g.NoSymbol)

    val symbols = decls.symbols
    val rep = decls.representative
    if (symbols.contains(sym)) return if (rep ne null) rep else sym

    // a copy has the position and the name of its original
    lazy val ownerDecl = ownerDeclaration(sym)
    def isOriginal(decl: g.Symbol) = (decl.owner eq owner) || (ownerDeclaration(decl) eq ownerDecl)
    // a type operation copies a member of a refinement, or an existential, to another owner
    def isTypeCopy = owner.isRefinementClass || sym.hasFlag(gf.EXISTENTIAL)

    if (rep ne null) return if (symbols.exists(isOriginal) || isTypeCopy) rep else g.NoSymbol

    val originals = symbols.iterator.filter(isOriginal)
    if (originals.hasNext) {
      val original = originals.next()
      return if (originals.hasNext) g.NoSymbol else original
    }

    symbols match {
      case head :: Nil if isTypeCopy => head
      case _ => g.NoSymbol
    }
  }

  // a symbol that differs from `original` only in what the subst of a `forSome` rebuild replaced
  private final class RebuildCopyOf(val original: g.Symbol)
  private final val RebuildCopyOfTag = classTag[RebuildCopyOf]

  private[scalac] def getRebuildCopyOf(sym: g.Symbol): g.Symbol = {
    val att = attachmentOf(sym, RebuildCopyOfTag)
    if (null ne att) att.original else g.NoSymbol
  }

  private[scalac] def hasRebuildCopyOf(sym: g.Symbol): Boolean = sym.hasAttachment(RebuildCopyOfTag)
  private[scalac] def setRebuildCopyOf(sym: g.Symbol, orig: g.Symbol): Unit =
    if (sym ne orig) sym.updateAttachment(new RebuildCopyOf(orig))

  private case class DeclarationKey(point: Int, name: g.Name)

  private object DeclarationKey {
    def apply(sym: g.Symbol): DeclarationKey = DeclarationKey(sym.pos.point, sym.name)
  }

  /* The declarations at one position and name in a unit. scalac copies some definitions with
   * their position and name. If the source writes the name there, we map each copy to the
   * representative. */
  private final class Declarations {
    var addedParameterSymbols: List[g.Symbol] = Nil // contains only added parameters
    var symbols: List[g.Symbol] = Nil // contains all other symbols
    var representative: g.Symbol = _ // contains a representative among `symbols`
    private var representativeRank = Int.MaxValue // the rank of `representative`, lower is better

    /* The representative is the eligible symbol of the lowest rank, then of the lowest id, so the
     * order of the offers does not change it. `syntheticDepth` counts the generated code around
     * `sym`. */
    def add(sym: g.Symbol, syntheticDepth: Int, isPatternValue: Boolean): Unit = {
      if (isAddedParameter(sym)) {
        if (!addedParameterSymbols.contains(sym))
          addedParameterSymbols = sym :: addedParameterSymbols
        return
      }
      if (!symbols.contains(sym)) symbols = sym :: symbols
      // rank a constructor parameter above its accessor, and an original above its focused copies
      val symRank = syntheticDepth << 2 | (if (sym.isParamAccessor) 2 else 0) |
        (if (isPatternValue || sym.pos.isOpaqueRange) 0 else 1)
      if (symRank > representativeRank) return
      val rep = representative
      if ((rep ne null) && symRank == representativeRank && sym.id >= rep.id) return
      if (!isPatternValue && !isNameWritten(sym) && !isTypedPatternValue(sym)) return
      representative = sym
      representativeRank = symRank
    }

  }

  // the local declarations in the trees of a unit that a document visits
  private final class SourceIndex(source: GSourceFile, val body: g.Tree) {
    val declarations = new mutable.HashMap[DeclarationKey, Declarations]
    val existentials = new mutable.HashMap[DeclarationKey, g.Symbol]
    // the binder of each val pattern with one variable, like `a` of `val Some(a) = x`
    val soleVariables = new mutable.HashSet[g.Symbol]
    val forVariables = new mutable.HashSet[g.Symbol]

    // the declarations at the key of `sym`, or null if `sym` is not a declaration of the index
    private def declarationsOf(sym: g.Symbol): Declarations = {
      val pos = sym.pos
      val isDeclaration = pos.isDefined && (pos.source eq source) && isSemanticdbLocal(sym) &&
        !standsForValue(sym, this)
      if (isDeclaration) declarationsOfImpl(sym) else null
    }

    private def declarationsOfImpl(sym: g.Symbol): Declarations = declarations
      .getOrElseUpdate(DeclarationKey(sym), new Declarations)

    new DocumentTraverser(source) {
      /* the synthetic definitions and the `for` combinations around the tree: scalac puts each copy
       * in more of them than its original */
      private var syntheticDepth = 0
      // a binder that stands for a value, or an early definition's copy, is not a declaration
      private def add(sym: g.Symbol): Unit = add(declarationsOf(sym), sym, isPatternValue = false)
      private def add(decls: Declarations, sym: g.Symbol, isPatternValue: Boolean): Unit =
        if (decls ne null) decls.add(sym, syntheticDepth, isPatternValue)
      override protected def enter(tree: g.Tree): Unit = tree match {
        case t: g.Select if hasFor(t) => syntheticDepth += 1
        case _ =>
      }
      override protected def leave(tree: g.Tree): Unit = tree match {
        // scalac may not keep the trees of a field's accessors, as in `a(e) += 1`
        case t: g.Template if isSemanticdbLocal(t.symbol.owner) =>
          t.body.foreach {
            case v: g.ValDef =>
              val sym = v.symbol
              val getter = if (sym.exists) getterForValDef(sym) else g.NoSymbol
              if (getter.exists) {
                add(getter)
                if (sym.isMutable) add(getter.setterIn(sym.owner))
              }
            case _ =>
          }
        case t: g.MemberDef if t.symbol.isSynthetic => syntheticDepth -= 1
        case t: g.Select if hasFor(t) => syntheticDepth -= 1
        case _ =>
      }
      private val addForVariables: g.Tree => Unit = {
        case f: g.Function => f.vparams.foreach(addForVariable)
        case _ =>
      }
      // scalac generates a parameter if the generator pattern is `_` or not a name
      private val addForVariable: g.ValDef => Unit = { vparam =>
        val sym = vparam.symbol
        val pos = sym.pos
        if (sym.name != g.nme.WILDCARD && pos.isDefined && isWrittenAt(pos, sym.decodedName))
          forVariables += sym
      }
      override protected def visit(tree: g.Tree, hasOriginal: Boolean): Unit = tree match {
        case t: g.Apply if forMethod(t.fun) ne null => t.args.foreach(addForVariables)
        case t: g.DefTree if t.symbol.exists =>
          val sym = t.symbol
          // the tree of a method has the skolems of the type parameters of its signature
          add(sym.deSkolemize)
          if (t.isInstanceOf[g.MemberDef]) {
            traverseAnnotations(sym)
            if (sym.isSynthetic) syntheticDepth += 1
          }
        // scalac desugars `val Some(a) = x` into `x match { case Some(a) => a }`, the pattern first
        case t: g.Match =>
          val c = t.cases.onlyOrNull
          if (null ne c) c.body match {
            case body: g.Ident =>
              val bsym = body.symbol
              val bpos = bsym.pos
              val spos = t.selector.pos
              if (c.pat.pos.includes(bpos) && spos.isDefined && bpos.start < spos.start) {
                soleVariables += bsym
                /* the value that a sole variable stands for counts as written at the variable, where scalac
                 * puts the copies of its binder. We offer the value to both keys. */
                val value = patternValue(bsym, SourceIndex.this)
                val decls = declarationsOf(value)
                if (decls ne null) {
                  add(decls, value, isPatternValue = true)
                  add(declarationsOfImpl(bsym), value, isPatternValue = true)
                }
              }
            case _ =>
          }
        case _ =>
      }
    }.traverse(body)

  }

  private final val `Placeholder_` = 1 << 0
  private final val `Placeholder?` = 1 << 1

  private def isNameWritten(sym: g.Symbol): Boolean = {
    val pos = sym.pos
    val text = pos.source.content
    // an existential value `v` has the name `v.type`, and the setter of a `var v` the name `v_=`
    val decoded = sym.decodedName.stripSuffix(g.nme.LOCAL_SUFFIX_STRING).stripSuffix(".type")
    val name = if (sym.isSetter) decoded.stripSuffix("_=") else decoded
    def getPlaceholderMask(at: Int): Int =
      if (at < text.length) text(at) match {
        case '_' => `Placeholder_`
        case '?' => `Placeholder?`
        case _ => 0
      }
      else 0
    isWrittenAt(pos, name) || {
      val mask = getPlaceholderMask(pos.start) | getPlaceholderMask(pos.point)
      // scalac gives a placeholder `_` a fresh name
      (mask & `Placeholder_`) != 0 &&
      (name.startsWith("_$") || name.startsWith(g.nme.FRESH_TERM_NAME_PREFIX)) ||
      // an unbounded `?` in a pattern has the name `_`, not a fresh one
      (mask & `Placeholder?`) != 0 &&
      (sym.isType && (sym.name == g.tpnme.WILDCARD || name.startsWith("?$")))

    }
  }

  // scalac before 2.13.17 puts the value of `val (a: Int) = 1` at the colon
  // scalac 2.12 also puts the evidence of a context bound there, both the parameter and the field
  private def isTypedPatternValue(sym: g.Symbol): Boolean = {
    val pos = sym.pos
    val text = pos.source.content
    pos.point < text.length && text(pos.point) == ':' && !sym.isParameter && !sym.isParamAccessor
  }

  // the index of a kept unit, or null; Metals can type a unit again into a new body
  private def sourceIndex(source: GSourceFile): SourceIndex = {
    val body = unitOf(source).body
    if (g.EmptyTree eq body) return null
    val entry = sourceEntry(source)
    val index = entry.index
    if ((null ne index) && (index.body eq body)) return index
    val newIndex = new SourceIndex(source, body)
    entry.index = newIndex
    newIndex
  }

  private def sourceIndex(sym: g.Symbol): SourceIndex = sourceIndex(sym.pos.source)

  /** the unit that the compiler keeps for `source`, or `NoCompilationUnit` */
  private def unitOf(source: GSourceFile): g.CompilationUnit =
    if ((null ne documentUnit) && (source eq documentUnit.source)) documentUnit
    else {
      val unit = runSource(source)
      if (null ne unit) unit
      else g match {
        case ig: InteractiveGlobal =>
          val file = source.file
          val kept = if (null eq file) null else ig.unitOfFile.getOrElse(file, null)
          if ((null ne kept) && (kept.source eq source)) kept.asInstanceOf[g.CompilationUnit]
          else g.NoCompilationUnit
        case _ => g.NoCompilationUnit
      }
    }

  /** the parts that we built from `source`, each null until a lookup builds it */
  private[scalac] final class SourceEntry(val source: GSourceFile) {
    private[SymbolOps] var index: SourceIndex = _
    private[SymbolOps] var namespace: Namespace = _
    var input: m.Input = _
  }

  /** the entry of `source`, which replaces the entry of another source of its file */
  private[scalac] def sourceEntry(source: GSourceFile): SourceEntry = {
    val file = source.file
    val entry = sourceEntries.get(file)
    if (null ne entry) {
      if (entry.source eq source) return entry
      // remove the old key too: with the new key, a lookup matches by reference, not by path
      sourceEntries.remove(file)
    }
    val newEntry = new SourceEntry(source)
    sourceEntries.put(file, newEntry)
    newEntry
  }

  // the unit of the run, or null; `compileLate` can add units to the run
  private def runSource(source: GSourceFile): g.CompilationUnit = {
    checkRun()
    val unit = runSources.get(source)
    if (null ne unit) return unit
    val run = g.currentRun
    if (run.size == runSourcesSize) return null
    runSources.clear()
    run.units.foreach(unit => runSources.put(unit.source, unit))
    runSourcesSize = run.size
    runSources.get(source)
  }

}

object SymbolOps {

  // the number of a local such as `local12`, or -1
  private def localNumber(local: String): Int = {
    val start = Symbols.LocalPrefix.length
    // a namespace has fewer than 10^9 locals
    if (local.length <= start || local.length > start + 9) return -1
    var number = 0
    var i = start
    while (i < local.length) {
      val digit = local.charAt(i) - '0'
      if (digit < 0 || digit > 9) return -1
      number = number * 10 + digit
      i += 1
    }
    number
  }

  // the source does not have the whole name written at `at`, maybe in backquotes
  private def notWrittenAt(text: Array[Char], at: Int, name: String): Boolean = {
    val quoted = at < text.length && text(at) == '`'
    val start = if (quoted) at + 1 else at
    val end = start + name.length
    val notEndsThere =
      if (end == text.length) quoted
      else end > text.length || (if (quoted) text(end) != '`' else Chars.isIdentifierPart(text(end)))
    notEndsThere || !name.contentEquals(CharBuffer.wrap(text, start, name.length))
  }

}
