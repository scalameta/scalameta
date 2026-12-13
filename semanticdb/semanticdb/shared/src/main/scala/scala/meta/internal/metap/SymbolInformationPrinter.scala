package scala.meta.internal.metap

import scala.meta.internal.semanticdb as s

import scala.collection.mutable

import s.*
import s.Implicits.*
import s.Scala.*
import s.SymbolInformation.*
import s.SymbolInformation.Kind.*

object SymbolInformationPrinter {

  /** A modifier of a definition. `modifiers` lists them in the order that metap prints them. */
  private sealed trait Modifier {

    def kw: String

    /** if non-null, overrides `kw` in `Definition` style; "" omits it */
    def defnKW: String

    /** whether the modifier appears in `Definition` style for a symbol */
    def defnOK: SymbolInformation => Boolean

    def isSet(info: SymbolInformation): Boolean

  }

  private final case class PropertyModifier(
      prop: Property,
      kw: String,
      defnKW: String = null,
      defnOK: SymbolInformation => Boolean = _ => true,
  ) extends Modifier {
    def isSet(info: SymbolInformation): Boolean = info.hasProperty(prop)
  }

  private final case class FlagModifier(
      flag: Flag,
      kw: String,
      defnKW: String = null,
      defnOK: SymbolInformation => Boolean = _ => true,
  ) extends Modifier {
    def isSet(info: SymbolInformation): Boolean = info.hasFlag(flag)
  }

  private val modifiers: List[Modifier] = List(
    PropertyModifier(Property.SYNTHETIC, "synthetic ", ""),
    PropertyModifier(Property.ABSTRACT, "abstract ", defnOK = _.isClass),
    PropertyModifier(Property.FINAL, "final ", defnOK = !_.isObject),
    PropertyModifier(Property.OVERRIDE, "override "),
    PropertyModifier(Property.SEALED, "sealed "),
    PropertyModifier(Property.IMPLICIT, "implicit ", defnOK = !_.isParameter),
    PropertyModifier(Property.LAZY, "lazy "),
    PropertyModifier(Property.CASE, "case "),
    PropertyModifier(Property.COVARIANT, "covariant ", "+"),
    PropertyModifier(Property.CONTRAVARIANT, "contravariant ", "-"),
    PropertyModifier(Property.VAL, "val ", defnOK = !_.isMethod),
    PropertyModifier(Property.VAR, "var ", defnOK = !_.isMethod),
    PropertyModifier(Property.STATIC, "static "),
    PropertyModifier(Property.PRIMARY, "primary ", ""),
    PropertyModifier(Property.ENUM, "enum "),
    PropertyModifier(Property.DEFAULT, "default ", ""),
    PropertyModifier(Property.GIVEN, "given ", ""),
    PropertyModifier(Property.INLINE, "inline "),
    PropertyModifier(Property.OPEN, "open ", ""),
    PropertyModifier(Property.TRANSPARENT, "transparent "),
    PropertyModifier(Property.INFIX, "infix "),
    PropertyModifier(Property.OPAQUE, "opaque ", defnOK = _.isType),
    FlagModifier(Flag.EXTENSION, "extension ", ""),
    FlagModifier(Flag.NATIVE, "native "),
    FlagModifier(Flag.SYNCHRONIZED, "synchronized "),
    FlagModifier(Flag.TRANSIENT, "transient "),
    FlagModifier(Flag.VOLATILE, "volatile "),
  )

}

trait SymbolInformationPrinter extends BasePrinter {

  def pprint(info: SymbolInformation): Unit = {
    str(info.symbol)
    str(" => ")

    val infoNotes = new InfoNotes
    val infoPrinter = new InfoPrinter(infoNotes)
    infoPrinter.pprint(info)
    out.println()

    if (settings.format.isDetailed) {
      val printed = mutable.Set[String]()
      infoNotes.visited.tail.foreach(info =>
        if (!printed.contains(info.symbol)) {
          printed += info.symbol
          str("  ")
          str(info.displayName)
          str(" => ")
          out.println(info.symbol)
        },
      )
    }
  }

  class InfoPrinter(notes: InfoNotes) {

    def pprint(info: SymbolInformation): Unit = {
      notes.visit(info)
      printInfo(info, Declaration)
      info.overriddenSymbols match {
        case Nil =>
        case all => str(all.mkString(" <: ", ", ", ""))
      }
    }

    private def pprint(ann: AnnotationTree): Unit = {
      str("@")
      pprint(ann.tpe)
    }

    private def pprint(acc: Access): Unit = acc match {
      case _: PrivateAccess => str("private ")
      case _: PrivateThisAccess => str("private[this] ")
      case acc: PrivateWithinAccess =>
        str("private[")
        pprint(acc.symbol, Reference)
        str("] ")
      case _: ProtectedAccess => str("protected ")
      case _: ProtectedThisAccess => str("protected[this] ")
      case acc: ProtectedWithinAccess =>
        str("protected[")
        pprint(acc.symbol, Reference)
        str("] ")
      case NoAccess | _: PublicAccess | _: LocalAccess => str("")
    }

    def pprint(sig: Signature): Unit = sig match {
      case sig: ClassSignature =>
        rep("[", sig.typeParameters.infosOrStubs, ", ", "]")(pprintDefn)
        rep(" extends ", sig.parents, " with ")(pprint)
        val inBraces = sig.self.nonEmpty || sig.declarations.infosOrStubs.nonEmpty
        if (inBraces) str(" { ")
        if (sig.self.nonEmpty) {
          str("self: ")
          pprint(sig.self)
          str(" => ")
        }
        if (sig.declarations.infosOrStubs.nonEmpty)
          str(s"+${sig.declarations.infosOrStubs.length} decls")
        if (inBraces) str(" }")
      case sig: MethodSignature =>
        pprintClauses(sig.typeParameters, sig.parameterLists)
        rep(" throws ", sig.throws, ", ", "")(pprint)
        opt(": ", sig.returnType)(pprint)
      case sig: ExtendedMethodSignature =>
        sig.paramClauseGroups.foreach(x => pprintClauses(x.typeParamClause, x.paramClauses))
        rep(" throws ", sig.throws, ", ", "")(pprint)
        opt(": ", sig.returnType)(pprint)
      case sig: TypeSignature =>
        rep("[", sig.typeParameters.infosOrStubs, ", ", "]")(pprintDefn)
        if (sig.lowerBound == sig.upperBound) opt(" = ", sig.lowerBound)(pprint)
        else {
          sig.lowerBound match {
            case TypeRef(NoType, "scala/Nothing#", Nil) => ()
            case lo => opt(" >: ", lo)(pprint)
          }
          sig.upperBound match {
            case TypeRef(NoType, "scala/Any#", Nil) => ()
            case TypeRef(NoType, "java/lang/Object#", Nil) => ()
            case hi => opt(" <: ", hi)(pprint)
          }
        }
      case sig: ValueSignature => pprint(sig.tpe)
      case _ => str("<?>")
    }

    def pprint(tpe: Type): Unit = pprintTpe(tpe, outer = true)

    private def pprintInnerTpe(tpe: Type): Unit = pprintTpe(tpe, outer = false)

    private def pprintTpe(tpe: Type, outer: Boolean): Unit = tpe match {
      case tpe: TypeRef =>
        tpe.prefix match {
          case pre @ (_: SingleType | _: ThisType | _: SuperType) =>
            pprintInnerTpe(pre)
            str(".")
          case NoType => ()
          case pre =>
            pprintInnerTpe(pre)
            str("#")
        }
        pprintRef(tpe.symbol)
        rep("[", tpe.typeArguments, ", ", "]")(pprint)
      case tpe: SingleType =>
        opt(tpe.prefix, ".")(pprintInnerTpe)
        pprintRef(tpe.symbol)
        if (outer) str(".type")
      case tpe: ThisType =>
        opt(tpe.symbol, ".")(pprintRef)
        str("this")
        if (outer) str(".type")
      case tpe: SuperType =>
        opt(tpe.prefix, ".")(pprintInnerTpe)
        str("super")
        opt("[", tpe.symbol, "]")(pprintRef)
        if (outer) str(".type")
      case tpe: ConstantType => pprint(tpe.constant)
      case tpe: IntersectionType => rep(tpe.types, " & ")(pprint)
      case tpe: UnionType => rep(tpe.types, " | ")(pprint)
      case tpe: WithType => rep(tpe.types, " with ")(pprint)
      case tpe: StructuralType =>
        notes.discover(tpe.declarations.infosOrStubs)
        opt(tpe.tpe)(pprint)
        if (tpe.declarations.infosOrStubs.isEmpty) str(" {}")
        else rep(" { ", tpe.declarations.infosOrStubs, "; ", " }")(pprintDefn)
      case tpe: AnnotatedType =>
        opt(tpe.tpe)(pprint)
        str(" ")
        rep(tpe.annotations, " ")(pprint)
      case tpe: ExistentialType =>
        notes.discover(tpe.declarations.infosOrStubs)
        opt(tpe.tpe)(pprint)
        rep(" forSome { ", tpe.declarations.infosOrStubs, "; ", " }")(pprintDefn)
      case tpe: UniversalType =>
        notes.discover(tpe.typeParameters.infosOrStubs)
        rep("[", tpe.typeParameters.infosOrStubs, ", ", "] => ")(pprintDefn)
        opt(tpe.tpe)(pprint)
      case tpe: ByNameType =>
        str("=> ")
        opt(tpe.tpe)(pprint)
      case tpe: RepeatedType =>
        opt(tpe.tpe)(pprint)
        str("*")
      case tpe: MatchType =>
        opt(tpe.scrutinee)(pprint)
        rep(" match { ", tpe.cases, ", ", " }") { kase =>
          opt(kase.key)(pprint)
          str(" => ")
          opt(kase.body)(pprint)
        }
      case tpe: LambdaType =>
        notes.discover(tpe.parameters.infosOrStubs)
        rep("[", tpe.parameters.infosOrStubs, ", ", "] =>> ")(pprintDefn)
        opt(tpe.returnType)(pprint)
      case tpe: AppliedType =>
        // keep the parentheses unless arguments after the constructor can only apply to all of it
        val inParens = tpe.tpe match {
          case _: TypeRef | _: AppliedType | _: SingleType | _: ThisType | _: SuperType |
              _: ConstantType => false
          case _ => true
        }
        if (inParens) str("(")
        pprint(tpe.tpe)
        if (inParens) str(")")
        rep("[", tpe.typeArguments, ", ", "]")(pprint)
      case NoType => str("<?>")
    }

    private def pprintRef(sym: String): Unit = pprint(sym, Reference)

    private def pprintDefn(info: SymbolInformation): Unit = {
      notes.discover(info)
      pprint(info.symbol, Definition)
    }

    private def pprintClauses(typeParameters: Option[Scope], parameterLists: Seq[Scope]): Unit = {
      rep("[", typeParameters.infosOrStubs, ", ", "]")(pprintDefn)
      rep("(", parameterLists, ")(", ")")(params =>
        params.infosOrStubs match {
          case first +: rest =>
            notes.discover(first)
            val info = notes.visit(first.symbol)
            // print the keyword of the clause once, before its first parameter
            if (info.isGiven) str("using ") else if (info.isImplicit) str("implicit ")
            printInfo(info, Definition)
            rep(", ", rest, ", ")(pprintDefn)
          case _ =>
        },
      )
    }

    protected sealed trait SymbolStyle
    protected sealed trait InfoStyle extends SymbolStyle // prints the whole information, not just name
    protected case object Declaration extends InfoStyle
    protected case object Reference extends SymbolStyle
    protected case object Definition extends InfoStyle

    protected def pprint(sym: String, style: SymbolStyle): Unit = {
      val info = notes.visit(sym)
      style match {
        case Reference => pprintName(info.displayName)
        case style: InfoStyle => printInfo(info, style)
      }
    }

    private def printInfo(info: SymbolInformation, style: InfoStyle): Unit = {
      rep(info.annotations, " ", " ")(pprint)
      pprint(info.access)
      printModifiers(info, style)
      printKind(info, style)
      pprintName(info.displayName)
      printSig(info, style)
    }

    /** Prints the words that `modifiers` lists for `info`. */
    private def printModifiers(info: SymbolInformation, style: InfoStyle): Unit =
      SymbolInformationPrinter.modifiers.foreach(m =>
        if (m.isSet(info)) str(style match {
          case Declaration => m.kw
          case Definition if m.defnOK(info) => if (m.defnKW ne null) m.defnKW else m.kw
          case _ => ""
        }),
      )

    /** Prints the SemanticDB name of the kind, or in `Definition` style its Scala keyword. */
    private def printKind(info: SymbolInformation, style: InfoStyle): Unit = str {
      info.kind match {
        case METHOD if style == Definition =>
          def emptyClause(clause: Scope) = clause.symlinks.isEmpty && clause.hardlinks.isEmpty
          def hasNoClause = info.signature match {
            case sig: MethodSignature => sig.typeParameters.forall(emptyClause) &&
              sig.parameterLists.forall(emptyClause)
            case sig: ExtendedMethodSignature => sig.paramClauseGroups.forall(x =>
                x.typeParamClause.forall(emptyClause) && x.paramClauses.forall(emptyClause),
              )
            case _ => true
          }
          info.getProperties(Property.VAL.value | Property.VAR.value) match {
            case Property.VAL.value if hasNoClause => "val "
            case Property.VAR.value if hasNoClause => "var "
            case _ => "def "
          }
        case MACRO | CONSTRUCTOR if style == Definition => "def "
        case FIELD if style == Definition =>
          info.signature match {
            case sig: ValueSignature => if (sig.tpe.isInstanceOf[ByNameType]) "def " else "val "
            case _ => ""
          }
        case LOCAL | PARAMETER | SELF_PARAMETER | TYPE_PARAMETER if style == Definition => ""
        case CONSTRUCTOR => "ctor "
        case PARAMETER => "param "
        case SELF_PARAMETER => "selfparam "
        case TYPE_PARAMETER => "typeparam "
        case PACKAGE_OBJECT => "package object "
        case UNKNOWN_KIND | _: Kind.Unrecognized => "unknown "
        case _ => s"${info.kind.name.toLowerCase} "
      }
    }

    private def printSig(info: SymbolInformation, style: InfoStyle): Unit = info.signature match {
      case NoSignature if info.isSelfParameter =>
      case sig: ValueSignature
          if info.isMethod || info.isMacro || info.isLocal || info.isField && style == Definition =>
        str(": ")
        pprint(sig.tpe match {
          case tpe: ByNameType => tpe.tpe
          case tpe => tpe
        })
      case _ => opt(info.prefixBeforeTpe, info.signature)(pprint)
    }

    private def pprintName(name: String): Unit = str(if (name.nonEmpty) name else "<?>")

    def pprint(const: Constant): Unit = const match {
      case NoConstant => str("<?>")
      case _: UnitConstant => str("()")
      case x: BooleanConstant => out.print(x.value)
      case x: ByteConstant => out.print(x.value.toByte)
      case x: ShortConstant => out.print(x.value.toShort)
      case x: CharConstant => str("'" + x.value.toChar + "'")
      case x: IntConstant => out.print(x.value)
      case x: LongConstant => str(s"${x.value}L")
      case x: FloatConstant => str(s"${x.value}f")
      case x: DoubleConstant => out.print(x.value)
      case x: StringConstant => str("\"" + x.value + "\"")
      case _: NullConstant => str("null")
    }

    private implicit class InfoOps(info: SymbolInformation) {

      def prefixBeforeTpe: String = info.kind match {
        case FIELD | PARAMETER | SELF_PARAMETER | UNKNOWN_KIND | _: Kind.Unrecognized => ": "
        case LOCAL | METHOD | CONSTRUCTOR | MACRO | TYPE | TYPE_PARAMETER | OBJECT | PACKAGE |
            PACKAGE_OBJECT | CLASS | TRAIT | INTERFACE => ""
        case _ => ""
      }

    }

  }

  class InfoNotes {
    private val buf = mutable.ListBuffer[SymbolInformation]()
    private val noteSymtab = mutable.Map[String, SymbolInformation]()

    // an entry of `UNKNOWN_KIND` only means that its symbol is local
    def discover(info: SymbolInformation): Unit =
      if (info.kind != UNKNOWN_KIND && symtab.info(info.symbol).forall(_.kind == UNKNOWN_KIND))
        noteSymtab(info.symbol) = info

    def discover(infos: Iterable[SymbolInformation]): Unit = infos.foreach(discover)

    def visit(sym: String): SymbolInformation = {
      val symtabInfo = noteSymtab.get(sym).orElse(symtab.info(sym).filter(_.kind != UNKNOWN_KIND))
      visit(symtabInfo.getOrElse(SymbolInformation(
        symbol = sym,
        displayName = if (sym.hasGlobalFormat) sym.desc.value else sym,
        annotations = Nil,
        overriddenSymbols = Nil,
      )))
    }

    def visit(info: SymbolInformation): SymbolInformation = {
      buf.append(info)
      info
    }

    def visited: List[SymbolInformation] = buf.toList
  }

}
