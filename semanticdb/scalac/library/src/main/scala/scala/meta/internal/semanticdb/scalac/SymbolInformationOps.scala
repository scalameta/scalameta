package scala.meta.internal.semanticdb.scalac

import scala.meta.internal.scalacp.*
import scala.meta.internal.semanticdb.Scala.{DisplayNames as dn, *}
import scala.meta.internal.semanticdb.SymbolInformation.{Kind as k, Property as p}
import scala.meta.internal.semanticdb.{KnownSymbols as ks, Language as l}
import scala.meta.internal.semanticdb as s

import scala.collection.mutable
import scala.reflect.internal.Flags as gf

trait SymbolInformationOps {
  self: SemanticdbOps =>
  import g.*

  implicit class XtensionGSymbolMSymbolInformation(gsym0: g.Symbol) {

    private val gsym: g.Symbol =
      if (isJavaClass(gsym0)) gsym0.companionClass
      else if (gsym0.isModuleClass) gsym0.asClass.module
      else if (gsym0.isTypeSkolem) gsym0.deSkolemize
      else gsym0

    // scalac copies the method of a Java SAM into a SAM class, with its JAVA flag
    private val isJava = gsym.hasFlag(gf.JAVA) && !isSamClass(gsym.owner)

    private lazy val isForVariable = self.isForVariable(gsym)

    private def language: s.Language =
      if (gsym.hasPackageFlag) l.SCALA
      else if (isJava) l.JAVA
      else if (gsym.isParameter && gsym.owner.hasFlag(gf.JAVA)) l.JAVA
      else l.SCALA

    private[meta] def kind: s.SymbolInformation.Kind = gsym match {
      // term symbols
      case _ if isSelfParameter(gsym) => k.SELF_PARAMETER
      // MIXEDIN shares the bit of EXISTENTIAL, but mixin runs after the phases we read
      case _ if gsym.isTerm && gsym.hasFlag(gf.EXISTENTIAL) => k.LOCAL
      case gsym: MethodSymbol =>
        if (gsym.isConstructor) k.CONSTRUCTOR
        else if (gsym.isMacro) k.MACRO
        else if (gsym.isGetter && gsym.isLazy && gsym.isLocalToBlock) k.LOCAL
        else k.METHOD
      case gsym: ModuleSymbol =>
        if (gsym.hasPackageFlag) k.PACKAGE
        else if (gsym.isPackageObject) k.PACKAGE_OBJECT
        else k.OBJECT
      case gsym: TermSymbol =>
        if (gsym.isParameter && !isForVariable) k.PARAMETER
        else if (gsym.isLocalToBlock) k.LOCAL
        else if (gsym.hasFlag(gf.JAVA | gf.JAVA_ENUM)) k.FIELD
        else k.METHOD

      // type symbols
      case gsym: ClassSymbol =>
        if (gsym.isTrait) if (gsym.isJavaDefined) k.INTERFACE else k.TRAIT
        else if (isClassfileAnnotation(gsym)) k.INTERFACE
        else k.CLASS
      case gsym: TypeSymbol => if (gsym.isParameter) k.TYPE_PARAMETER else k.TYPE

      case _ => k.UNKNOWN_KIND
    }

    private[meta] def properties: Int = {
      if (gsym.hasFlag(gf.PACKAGE)) return 0
      val kind = this.kind
      var flags = 0
      def flip(prop: s.SymbolInformation.Property): Unit = flags |= prop.value
      def isAbstractClass = gsym.isClass && gsym.isAbstract && !gsym.isTrait &&
        !gsym.hasFlag(gf.JAVA_ENUM)
      def isAbstractMethod = gsym.isMethod && gsym.isDeferred && !kind.isLocal
      def isAbstractType = gsym.isType && !gsym.isParameter && gsym.isDeferred
      /* scalac drops `SYNTHETIC` from a class's evidence that it copies into the primary
       * constructor, `copy`, `apply` or a factory, but the class's accessor keeps it */
      def isClassEvidence = gsym.isParameter && gsym.isImplicit && {
        val gmethod = gsym.owner
        (gmethod.isSynthetic || gmethod.isPrimaryConstructor) && {
          val gaccessor = gmethod.info.finalResultType.typeSymbol.info.decl(gsym.name)
          gaccessor.isParamAccessor && gaccessor.isSynthetic
        }
      }
      if (isJava) {
        if (gsym.hasFlag(gf.ABSOVERRIDE)) {
          flip(p.ABSTRACT)
          flip(p.OVERRIDE)
        } else {
          if (isAbstractClass || kind.isInterface || isAbstractMethod) flip(p.ABSTRACT)
          if (gsym.hasFlag(gf.OVERRIDE)) flip(p.OVERRIDE)
        }
        if (gsym.hasFlag(gf.FINAL) || gsym.hasFlag(gf.JAVA_ENUM)) flip(p.FINAL)
        if (gsym.hasFlag(gf.JAVA_ENUM)) flip(p.ENUM)
        if (gsym.hasFlag(gf.STATIC) && !gsym.hasFlag(gf.INTERFACE)) flip(p.STATIC)
        if (isDefaultMethod(gsym)) flip(p.DEFAULT)
      } else {
        // SYNTHETIC is emitted for Scala symbols only here; Java enum values/valueOf are
        // marked in javacp (metac emits no SymbolInformation for them). Self parameters
        // carry the synthetic flag even when written in source (`self =>`), but the spec
        // grants them no properties, so exclude them.
        if (!isSelfParameter(gsym) && gsym.isSynthetic &&
          (!isPartialFunctionLambdaParam(gsym) || isPartialFunctionLambdaParamPlaceholder(gsym)) ||
          isClassEvidence) flip(p.SYNTHETIC)
        if (gsym.hasFlag(gf.ABSOVERRIDE)) {
          flip(p.ABSTRACT)
          flip(p.OVERRIDE)
        } else {
          if (isAbstractClass || isAbstractMethod || isAbstractType) flip(p.ABSTRACT)
          if (gsym.hasFlag(gf.OVERRIDE)) flip(p.OVERRIDE)
        }
        if (gsym.hasFlag(gf.FINAL) || gsym.isModule) flip(p.FINAL)
        if (gsym.hasFlag(gf.SEALED)) flip(p.SEALED)
        if (gsym.hasFlag(gf.IMPLICIT)) flip(p.IMPLICIT)
        if (gsym.hasFlag(gf.LAZY)) flip(p.LAZY)
        if (gsym.hasFlag(gf.CASE) && (gsym.isClass || gsym.isModule)) flip(p.CASE)
        if (gsym.isType && gsym.hasFlag(gf.CONTRAVARIANT)) flip(p.CONTRAVARIANT)
        if (gsym.isType && gsym.hasFlag(gf.COVARIANT)) flip(p.COVARIANT)
        if (kind.isLocal || isUsefulField(gsym)) if (gsym.isMutable) flip(p.VAR) else flip(p.VAL)
        if (gsym.isGetter || gsym.isSetter) if (gsym.isStable) flip(p.VAL) else flip(p.VAR)
        if (isRefinementVar(gsym)) flip(p.VAR)
        // the member of a by-name parameter is not stable, but the parameter is not a `var`
        if (gsym.isParameter && gsym.owner.isPrimaryConstructor && !gsym.isByNameParam) {
          val gaccessor = gsym.owner.owner.info.decl(gsym.name)
          if (gaccessor != g.NoSymbol && !gaccessor.isStable) flip(p.VAR)
          else if (gaccessor != g.NoSymbol && gaccessor.isMethod) flip(p.VAL)
          else ()
        }
        if (gsym.isPrimaryConstructor) flip(p.PRIMARY)
        if (isDefaultParameter(gsym)) flip(p.DEFAULT)
      }
      flags
    }

    private def displayName: String =
      if (gsym.isRootPackage) dn.RootPackage
      else if (gsym.isEmptyPackage) dn.EmptyPackage
      else if (gsym.isConstructor) dn.Constructor
      else {
        val name = gsym.decodedName
        if (name.startsWith("_$")) dn.Anonymous
        else if (gsym.isType && name.startsWith("?$")) dn.QuestionMark
        else if (gsym.isPackageObject || gsym.isPackageObjectClass) symbolName(gsym.owner)
        else symbolName(gsym)
      }

    private def sig(linkMode: LinkMode): s.Signature =
      if (gsym.hasPackageFlag) s.NoSignature
      else {
        val gsig =
          if (gsym.hasFlag(gf.JAVA_ENUM) && gsym.isStatic) gsym.info.widen
          else if (gsym.isAliasType) {
            def preprocess(tpe: g.Type): g.Type = tpe match {
              case tpe: g.PolyType => g.PolyType(tpe.typeParams, preprocess(tpe.resultType))
              case tpe => g.TypeBounds(tpe, tpe)
            }
            preprocess(gsym.info)
          } else if (gsym.isModule) gsym.moduleClass.info
          else gsym.info
        val ssig = toSemanticSig(gsig, linkMode, gsym)
        ssig match {
          case ssig: s.MethodSignature =>
            if (gsym.isConstructor) ssig.copy(returnType = s.NoType)
            // A local is a value, even a lazy getter or a private[this] pattern temporary
            else if (kind.isLocal) {
              val ok = ssig.parameterLists.isEmpty && ssig.typeParameters.forall(_.symlinks.isEmpty)
              if (ok) s.ValueSignature(ssig.returnType) else ssig
            } else ssig
          case ssig: s.ExtendedMethodSignature =>
            if (gsym.isConstructor) ssig.copy(returnType = s.NoType)
            else if (kind.isLocal) {
              val ok = ssig.paramClauseGroups
                .forall(x => x.paramClauses.isEmpty && x.typeParamClause.forall(_.symlinks.isEmpty))
              if (ok) s.ValueSignature(ssig.returnType) else ssig
            } else ssig
          case ssig: s.ValueSignature =>
            if (kind.isLocal) ssig
            else if (isScalacField(gsym)) {
              val stparams = Some(s.Scope())
              val sparamss = Nil
              val sret = ssig.tpe
              s.MethodSignature(stparams, sparamss, sret)
            } else if (isSelfParameter(gsym)) toSemanticTpe(selfType(gsym.owner)) match {
              case s.NoType => s.NoSignature
              case stpe => s.ValueSignature(stpe)
            }
            else ssig
          case ssig: s.ClassSignature =>
            if (isClassfileAnnotation(gsym)) {
              val parents1 = ssig.parents.flatMap {
                case s.TypeRef(s.NoType, ks.Annotation, Nil) =>
                  Some(s.TypeRef(s.NoType, ks.Object, Nil))
                case s.TypeRef(s.NoType, ks.ClassfileAnnotation, Nil) => None
                case sother => Some(sother)
              }
              ssig.copy(parents = parents1)
            } else ssig
          case ssig: s.TypeSignature =>
            if (gsym.hasFlag(gf.JAVA) && kind == k.TYPE_PARAMETER) {
              val upperBound1 = ssig.upperBound match {
                case s.StructuralType(t: s.WithType, _) => s.IntersectionType(t.types)
                case s.TypeRef(s.NoType, ks.Any, Nil) => s.TypeRef(s.NoType, ks.Object, Nil)
                case sother => sother
              }
              ssig.copy(lowerBound = s.NoType, upperBound = upperBound1)
            } else ssig
          case _ => ssig
        }
      }

    private def annotations: List[s.AnnotationTree] = {
      val buf = new mutable.ListBuffer[s.AnnotationTree]
      annotations(buf += _)(gsym)
      if (gsym.isGetter) {
        val len = buf.length
        annotations(x => if (!buf.iterator.take(len).contains(x)) buf += x)(
          gsym.owner.info.decl(gsym.localName).filter(!_.isMethod),
        )
      }
      buf.toList
    }

    private def annotations(f: s.AnnotationTree => Unit)(sym: g.Symbol): Unit = sym.annotations
      .foreach(x => if (x.symbol != definitions.MacroImplAnnotation) f(x.toSemantic))

    private def isLocalDefinition: Boolean = gsym.owner.isTerm && !gsym.isParameter &&
      !gsym.hasFlag(gf.SYNTHETIC | gf.ARTIFACT | gf.EXISTENTIAL) && gsym.name != g.nme.WILDCARD &&
      gsym.name != g.tpnme.WILDCARD && !isDefaultCaseBinder(gsym) && !isFreshValue(gsym)

    private def access: s.Access =
      if (isLocalDefinition || isForVariable) s.LocalAccess()
      else kind match {
        case k.LOCAL | k.PARAMETER | k.SELF_PARAMETER | k.TYPE_PARAMETER | k.PACKAGE | k
              .PACKAGE_OBJECT => s.NoAccess
        case _ =>
          if (gsym.privateWithin == NoSymbol)
            if (gsym.isPrivateThis) s.PrivateThisAccess()
            else if (gsym.isPrivate) s.PrivateAccess()
            else if (gsym.isProtectedThis) s.ProtectedThisAccess()
            else if (gsym.isProtected) s.ProtectedAccess()
            else s.PublicAccess()
          else {
            val ssym = self.ssym(gsym.privateWithin)
            if (gsym.isProtected) s.ProtectedWithinAccess(ssym) else s.PrivateWithinAccess(ssym)
          }
      }

    def overriddenSymbols: List[String] =
      if (self.config.overrides.isOn) gsym.allOverriddenSymbols.map(toSemantic) else Nil

    def toSymbolInfo(linkMode: LinkMode, ssym: String): s.SymbolInformation = s.SymbolInformation(
      symbol = ssym,
      language = language,
      kind = kind,
      properties = properties,
      displayName = displayName,
      overriddenSymbols = overriddenSymbols,
      signature = sig(linkMode),
      annotations = annotations,
      access = access,
      flags = if (ssym.hasLocalFormat) s.LocalSymbolFlag else 0L,
    )

    def toSymbolInformation(linkMode: LinkMode): s.SymbolInformation =
      toSymbolInfo(linkMode, ssym(gsym))

  }

}
