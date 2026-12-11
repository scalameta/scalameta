package scala.meta.internal.semanticdb.scalac

import scala.meta.internal.scalacp.*
import scala.meta.internal.semanticdb as s

import scala.annotation.tailrec
import scala.collection.mutable
import scala.reflect.internal.Flags as gf

trait TypeOps {
  self: SemanticdbOps =>

  import s.Implicits.*
  import s.KnownSymbols as ks

  // the existentials of the `ExistentialType`s that a conversion is inside
  private lazy val boundExistentials = new mutable.HashSet[g.Symbol]
  // the existentials of the document that a converted type refers to outside their own type
  private[scalac] lazy val freeExistentials = new mutable.HashSet[String]

  val toSemanticTreeTpe: g.Tree => s.Type = gtree => toSemanticTpe(gtree.tpe)

  def toSemanticTpe(gtpe: g.Type): s.Type = toSemanticTpe(gtpe, null)

  // `signatureOf` is the symbol whose signature this type is in, or null
  def toSemanticTpe(gtpe: g.Type, signatureOf: g.Symbol): s.Type = {
    // A repeated type (`T*`) is only valid in parameter position; scalac widens a Scala repeated
    // to `scala.Seq[T]` everywhere else (e.g. the synthetic `unapplySeq` return), but leaves it
    // un-widened in some pickled positions such as a case class's synthetic
    // `AbstractFunction1[T*, C]` parent. Widen any nested Scala repeated so we never emit a
    // RepeatedType as a type argument. Scoped to `RepeatedParamClass`: a Java repeated
    // (`JavaRepeatedParamClass`, which would widen to `Array[T]`, not `Seq[T]`) only ever occurs
    // in parameter position, so it never reaches here. See scalameta/scalameta#1497.
    def widenRepeated(gtpe: g.Type): s.Type = gtpe match {
      case gtpe: g.TypeRef
          if gtpe.sym == g.definitions.RepeatedParamClass && gtpe.args.lengthCompare(1) == 0 =>
        s.TypeRef(s.NoType, ks.Seq, loop(gtpe.args.head) :: Nil)
      case _ => loop(gtpe)
    }
    def referenced(gsym: g.Symbol): String = {
      val ssym = self.ssym(gsym)
      if (gsym.hasFlag(gf.EXISTENTIAL) && !boundExistentials.contains(gsym.deSkolemize))
        freeExistentials += ssym
      ssym
    }
    // `A1` stays in the signature of its `applyOrElse`
    def keepsLambdaArgType(gtparam: g.Symbol): Boolean = (signatureOf ne null) && {
      val gmethod = gtparam.owner
      (signatureOf eq gmethod) || (signatureOf.owner eq gmethod) &&
      (signatureOf.isParameter || signatureOf.isTypeParameter)
    }
    def loop(gtpe: g.Type): s.Type = gtpe match {
      // the source means the type of the lambda's parameter
      case gtpe: g.TypeRef if isPartialFunctionArgType(gtpe.sym) && !keepsLambdaArgType(gtpe.sym) =>
        loop(gtpe.sym.info.bounds.hi)
      case gtpe: g.TypeRef =>
        val gsym = gtpe.sym
        gtpe.args match {
          case garg :: Nil if gsym == g.definitions.ByNameParamClass => s.ByNameType(loop(garg))
          case garg :: Nil
              if gsym == g.definitions.RepeatedParamClass ||
                gsym == g.definitions.JavaRepeatedParamClass => s.RepeatedType(loop(garg))
          case gargs =>
            val spre = if (hasTrivialPrefix(gtpe)) s.NoType else loop(gtpe.pre)
            s.TypeRef(spre, referenced(gsym), gargs.map(widenRepeated))
        }
      case gtpe: g.SingleType =>
        val gsym = gtpe.sym
        val isPFLP = isPartialFunctionLambdaAnyParam(gsym)
        s.SingleType(
          if (hasTrivialPrefix(gtpe)) s.NoType else loop(gtpe.pre),
          referenced(if (isPFLP) partialFunctionParamFromAnyParam(gsym) else gsym),
        )
      case gtpe: g.ThisType => s.ThisType(ssym(gtpe.sym))
      case gtpe: g.SuperType =>
        val spre = loop(gtpe.thistpe.typeSymbol.tpe)
        s.SuperType(spre, ssym(gtpe.supertpe.typeSymbol))
      case gtpe: g.ConstantType => gtpe.value.value match {
          case sym: g.TermSymbol if sym.hasFlag(gf.JAVA_ENUM) =>
            loop(g.SingleType(sym.owner.thisPrefix, sym))
          case _: g.Type => loop(gtpe.widen)
          case value => s.ConstantType(s.Constant(value))
        }
      case gtpe: g.RefinedType =>
        val stpe = s.WithType(gtpe.parents.map(loop))
        val sdecls = Some(semanticdbDecls(gtpe.decls).sscope(HardlinkChildren))
        s.StructuralType(stpe, sdecls)
      case gtpe: g.AnnotatedType =>
        val sanns = gtpe.annotations.reverse.map(_.toSemantic)
        s.AnnotatedType(sanns, loop(gtpe.underlying))
      case gtpe: g.ExistentialType =>
        val bound = gtpe.quantified.filter(boundExistentials.add)
        try {
          val stpe = loop(gtpe.underlying)
          s.ExistentialType(stpe, Some(sscope(gtpe.quantified, HardlinkChildren)))
        } finally boundExistentials --= bound
      case gtpe: g.PolyType => loop(gtpe.resultType) match {
          case s.NoType => s.NoType
          case stpe =>
            val stparams = sscope(gtpe.typeParams, HardlinkChildren)
            s.UniversalType(Some(stparams), stpe)
        }
      // the bound of an existential `val` in a self type keeps the type of its getter
      case gtpe: g.NullaryMethodType => loop(gtpe.resultType)
      case g.NoType => s.NoType
      case g.NoPrefix => s.NoType
      case g.ErrorType => s.NoType

      /**
       * From the Scala compiler:
       * ```
       * An object representing an unknown type, used during type inference. If you see
       * WildcardType outside of inference it is almost certainly a bug.
       * ```
       * This is essentially the same as ErrorType here.
       */
      case g.WildcardType => s.NoType
      case _: g.BoundedWildcardType => s.NoType
      case _: g.ClassInfoType => s.NoType
      case _ => s.NoType
    }
    loop(gtpe)
  }

  def toSemanticSig(gtpe: g.Type, linkMode: LinkMode, signatureOf: g.Symbol = null): s.Signature = {
    def loop(gtpe: g.Type): s.Signature = gtpe match {
      case gtpe: g.ClassInfoType =>
        val stparams = Some(s.Scope())
        val sparents = gtpe.parents.map(toSemanticTpe(_, signatureOf))
        val gclass = gtpe.typeSymbol
        val sself = toSemanticTpe(selfType(gclass), signatureOf)
        val sdecls = Some(semanticdbDecls(gclass).sscope(linkMode))
        s.ClassSignature(stparams, sparents, sself, sdecls)
      case gtpe: g.NullaryMethodType =>
        val stparams = Some(s.Scope())
        val stpe = toSemanticTpe(gtpe.resultType, signatureOf)
        s.MethodSignature(stparams, Nil, stpe)
      case gtpe: g.MethodType =>
        val sparamss = List.newBuilder[s.Scope]
        @tailrec
        def flattenParams(gtpe: g.Type): g.Type = gtpe match {
          case gtpe: g.MethodType =>
            sparamss += sscope(gtpe.params, linkMode)
            flattenParams(gtpe.resultType)
          case gret => gret
        }
        val sret = toSemanticTpe(flattenParams(gtpe), signatureOf)
        s.MethodSignature(Some(s.Scope()), sparamss.result(), sret)
      case gtpe: g.TypeBounds =>
        val stparams = Some(s.Scope())
        val slo = toSemanticTpe(gtpe.lo, signatureOf)
        val shi = toSemanticTpe(gtpe.hi, signatureOf)
        s.TypeSignature(stparams, slo, shi)
      case gtpe: g.PolyType =>
        val gtparams = gtpe.typeParams
        loop(gtpe.resultType) match { // match only what loop returns
          case t: s.ClassSignature =>
            val stparams = sscope(gtparams, linkMode)
            t.copy(typeParameters = Some(stparams))
          case t: s.MethodSignature =>
            val stparams = sscope(gtparams, linkMode)
            t.copy(typeParameters = Some(stparams))
          case t: s.TypeSignature =>
            val stparams = sscope(gtparams, linkMode)
            t.copy(typeParameters = Some(stparams))
          case t: s.ValueSignature =>
            val stparams = sscope(gtparams, HardlinkChildren)
            val stpe = t.tpe
            s.ValueSignature(s.UniversalType(Some(stparams), stpe))
          case t => t
        }
      case g.NoType => s.NoSignature
      case g.ErrorType => s.NoSignature
      case gother => s.ValueSignature(toSemanticTpe(gother, signatureOf))
    }
    loop(gtpe)
  }

  def hasTrivialPrefix(gtpe: g.Type): Boolean = gtpe match {
    case gtpe: g.TypeRef => checkTrivialPrefix(gtpe.pre, gtpe.sym)
    case gtpe: g.SingleType => checkTrivialPrefix(gtpe.pre, gtpe.sym)
    case _ => false
  }

  private def checkTrivialPrefix(gpre: g.Type, gsym: g.Symbol): Boolean = gpre =:=
    gsym.owner.thisType

  @tailrec
  final def flatten(gtpe: g.Type): g.Type = gtpe match {
    case gtpe: g.PolyType => flatten(gtpe.resultType)
    case _ => gtpe
  }

}
