package scala.meta.internal.semanticdb

import scala.meta.inputs.{Input, Position}
import scala.meta.internal.io.{InputStreamIO, OutputStreamIO}
import scala.meta.internal.metap.IdentifierOrdering
import scala.meta.internal.semanticdb.Language as l
import scala.meta.internal.semanticdb.Scala.*

import java.io.{InputStream, OutputStream}

object Implicits {

  import SymbolInformation.{Flag as f, Kind as k, Property as p}

  implicit class XtensionPositionToRange(private val pos: Position) extends AnyVal {

    def toRange: Range = Range(
      startLine = pos.startLine,
      startCharacter = pos.startColumn,
      endLine = pos.endLine,
      endCharacter = pos.endColumn,
    )

  }

  implicit class XtensionRangeToPosition(private val range: Range) extends AnyVal {

    def toPosition(input: Input): Position = Position.Range(
      input = input,
      startLine = range.startLine,
      startColumn = range.startCharacter,
      endLine = range.endLine,
      endColumn = range.endCharacter,
    )

    def toSemanticOriginal: OriginalTree = OriginalTree(range = Some(range))
  }

  implicit val rangeOrdering: Ordering[Range] = new Ordering[Range] {
    override def compare(a: Range, b: Range): Int = {
      var cmp = Integer.compare(a.startLine, b.startLine)
      if (cmp != 0) return cmp

      cmp = Integer.compare(a.startCharacter, b.startCharacter)
      if (cmp != 0) return cmp

      cmp = Integer.compare(a.endLine, b.endLine)
      if (cmp != 0) return cmp

      Integer.compare(a.endCharacter, b.endCharacter)
    }
  }

  implicit val rangeOptionOrdering: Ordering[Option[Range]] = Ordering.Option[Range]

  private val identifierOrdering = new IdentifierOrdering[String]

  implicit val symbolOccurrenceOrdering: Ordering[SymbolOccurrence] =
    (a: SymbolOccurrence, b: SymbolOccurrence) => {
      val cmp = rangeOptionOrdering.compare(a.range, b.range)
      if (cmp != 0) cmp
      else {
        val bySymbol = identifierOrdering.compare(a.symbol, b.symbol)
        if (bySymbol != 0) bySymbol else Integer.compare(a.role.value, b.role.value)
      }
    }

  implicit val symbolInformationOrdering: Ordering[SymbolInformation] =
    (a: SymbolInformation, b: SymbolInformation) => identifierOrdering.compare(a.symbol, b.symbol)

  implicit val diagnosticOrdering: Ordering[Diagnostic] = (a: Diagnostic, b: Diagnostic) => {
    val cmp = rangeOptionOrdering.compare(a.range, b.range)
    if (cmp != 0) cmp
    else {
      val bySeverity = Integer.compare(a.severity.value, b.severity.value)
      if (bySeverity != 0) bySeverity else a.message.compareTo(b.message)
    }
  }

  implicit val syntheticOrdering: Ordering[Synthetic] =
    (a: Synthetic, b: Synthetic) => rangeOptionOrdering.compare(a.range, b.range)

  implicit class XtensionSemanticdbSymbolInformation(private val info: SymbolInformation)
      extends AnyVal {

    def isScala: Boolean = isLang(l.SCALA)
    def isJava: Boolean = isLang(l.JAVA)

    def isLocal: Boolean = isKind(k.LOCAL)
    def isField: Boolean = isKind(k.FIELD)
    def isMethod: Boolean = isKind(k.METHOD)
    def isConstructor: Boolean = isKind(k.CONSTRUCTOR)
    def isMacro: Boolean = isKind(k.MACRO)
    def isType: Boolean = isKind(k.TYPE)
    def isParameter: Boolean = isKind(k.PARAMETER)
    def isSelfParameter: Boolean = isKind(k.SELF_PARAMETER)
    def isTypeParameter: Boolean = isKind(k.TYPE_PARAMETER)
    def isObject: Boolean = isKind(k.OBJECT)
    def isPackage: Boolean = isKind(k.PACKAGE)
    def isPackageObject: Boolean = isKind(k.PACKAGE_OBJECT)
    def isClass: Boolean = isKind(k.CLASS)
    def isInterface: Boolean = isKind(k.INTERFACE)

    def isAnnotationInterface: Boolean = info.signature match {
      case sig: ClassSignature if isInterface =>
        sig.parents.exists {
          case tpe: TypeRef => tpe.symbol == "java/lang/annotation/Annotation#"
          case _ => false
        }
      case _ => false
    }

    def isTrait: Boolean = isKind(k.TRAIT)

    def isAbstract: Boolean = hasProperty(p.ABSTRACT)
    def isOverride: Boolean = hasProperty(p.OVERRIDE)
    def isAbstractOverride: Boolean = hasProperties(in = p.ABSTRACT.value | p.OVERRIDE.value)
    def isAbstractNoOverride: Boolean = hasProperties(in = p.ABSTRACT.value, out = p.OVERRIDE.value)
    def isFinal: Boolean = hasProperty(p.FINAL)
    def isSealed: Boolean = hasProperty(p.SEALED)
    def isImplicit: Boolean = hasProperty(p.IMPLICIT)
    def isLazy: Boolean = hasProperty(p.LAZY)
    def isCase: Boolean = hasProperty(p.CASE)
    def isCovariant: Boolean = hasProperty(p.COVARIANT)
    def isContravariant: Boolean = hasProperty(p.CONTRAVARIANT)
    def isVal: Boolean = hasProperty(p.VAL)
    def isVar: Boolean = hasProperty(p.VAR)
    def isStatic: Boolean = hasProperty(p.STATIC)
    def isPrimary: Boolean = hasProperty(p.PRIMARY)
    def isEnum: Boolean = hasProperty(p.ENUM)
    def isDefault: Boolean = hasProperty(p.DEFAULT)
    def isGiven: Boolean = hasProperty(p.GIVEN)
    def isInline: Boolean = hasProperty(p.INLINE)
    def isOpen: Boolean = hasProperty(p.OPEN)
    def isTransparent: Boolean = hasProperty(p.TRANSPARENT)
    def isInfix: Boolean = hasProperty(p.INFIX)
    def isOpaque: Boolean = hasProperty(p.OPAQUE)
    def isSynthetic: Boolean = hasProperty(p.SYNTHETIC)
    def isExtension: Boolean = hasFlag(f.EXTENSION)
    def isNative: Boolean = hasFlag(f.NATIVE)
    def isSynchronized: Boolean = hasFlag(f.SYNCHRONIZED)
    def isTransient: Boolean = hasFlag(f.TRANSIENT)
    def isVolatile: Boolean = hasFlag(f.VOLATILE)

    /** Whether the symbol is local, by the rule of `LocalSymbols`. */
    def isLocalSymbol: Boolean = hasFlag(f.LOCAL_SYMBOL) || info.symbol.hasLocalFormat

    def isPrivate: Boolean = info.access.isInstanceOf[PrivateAccess]
    def isPrivateThis: Boolean = info.access.isInstanceOf[PrivateThisAccess]
    def isPrivateWithin: Boolean = info.access.isInstanceOf[PrivateWithinAccess]
    def isProtected: Boolean = info.access.isInstanceOf[ProtectedAccess]
    def isProtectedThis: Boolean = info.access.isInstanceOf[ProtectedThisAccess]
    def isProtectedWithin: Boolean = info.access.isInstanceOf[ProtectedWithinAccess]
    def isPublic: Boolean = info.access.isInstanceOf[PublicAccess]

    def within: Option[String] = info.access match {
      case PrivateWithinAccess(symbol) => Some(symbol)
      case ProtectedWithinAccess(symbol) => Some(symbol)
      case _ => None
    }

    @inline
    def isKind(kind: k): Boolean = info.kind eq kind
    @inline
    def isLang(lang: l): Boolean = info.language eq lang
    @inline
    def hasProperties(in: Int, out: Int = 0): Boolean = getProperties(in | out) == in
    @inline
    def hasAnyProperties(bitmask: Int): Boolean = getProperties(bitmask) != 0
    @inline
    def hasProperty(prop: p): Boolean = hasAnyProperties(prop.value)
    @inline
    def getProperties(bitmask: Int): Int = info.properties & bitmask
    @inline
    def hasFlag(flag: f): Boolean = (info.flags & 1L << flag.value) != 0

  }

  implicit class XtensionSemanticdbTextDocument(private val doc: TextDocument) extends AnyVal {

    /** The local symbols of the document; a caller keeps the result for the document. */
    def buildLocalSymbols: LocalSymbols = LocalSymbols(doc)

  }

  implicit class XtensionSemanticdbScope(private val scope: Scope) extends AnyVal {
    def symbols: List[String] =
      if (scope.symlinks.nonEmpty) scope.symlinks.toList else scope.hardlinks.map(_.symbol).toList

    def infosOrStubs: List[SymbolInformation] =
      if (scope.symlinks.nonEmpty) scope.symlinks
        .map(symbol => SymbolInformation(symbol = symbol, annotations = Nil, overriddenSymbols = Nil))
        .toList
      else scope.hardlinks.toList

  }

  implicit class XtensionSemanticdbScopeOpt(private val scopeOpt: Option[Scope]) extends AnyVal {
    def symbols: List[String] = scopeOpt.map(_.symbols).getOrElse(Nil)
    def infosOrStubs: List[SymbolInformation] = scopeOpt.map(_.infosOrStubs).getOrElse(Nil)
  }

  implicit class XtensionSemanticdbScopes(private val scopes: Seq[Scope]) extends AnyVal {
    def symbols: List[List[String]] = scopes.map(_.symbols).toList
    def infosOrStubs: List[List[SymbolInformation]] = scopes.map(_.infosOrStubs).toList
  }

  implicit class XtensionSemanticdbType(private val tpe: Type) extends AnyVal {
    def nonEmpty: Boolean = tpe.isDefined
  }

  implicit class XtensionSemanticdbSignature(private val sig: Signature) extends AnyVal {
    def nonEmpty: Boolean = sig.isDefined
  }

  implicit class XtensionSemanticdbConstant(private val const: Constant) extends AnyVal {
    def nonEmpty: Boolean = const.isDefined

    def value: Option[Any] = const match {
      case NoConstant => None
      case UnitConstant() => Some(())
      case BooleanConstant(value) => Some(value)
      case ByteConstant(value) => Some(value.toByte)
      case ShortConstant(value) => Some(value.toShort)
      case CharConstant(value) => Some(value.toChar)
      case IntConstant(value) => Some(value)
      case LongConstant(value) => Some(value)
      case FloatConstant(value) => Some(value)
      case DoubleConstant(value) => Some(value)
      case StringConstant(value) => Some(value)
      case NullConstant() => Some(null)
    }

  }

  implicit class XtensionSemanticdbConstantCompanion(private val const: Constant.type)
      extends AnyVal {

    def opt(value: Any): Option[Constant] = value match {
      case () => Some(UnitConstant())
      case value: Boolean => Some(BooleanConstant(value))
      case value: Byte => Some(ByteConstant(value.toInt))
      case value: Short => Some(ShortConstant(value.toInt))
      case value: Char => Some(CharConstant(value.toInt))
      case value: Int => Some(IntConstant(value))
      case value: Long => Some(LongConstant(value))
      case value: Float => Some(FloatConstant(value))
      case value: Double => Some(DoubleConstant(value))
      case value: String => Some(StringConstant(value))
      case null => Some(NullConstant())
      case _ => None
    }

    def apply(value: Any): Constant = opt(value)
      .getOrElse(sys.error(s"unsupported value ${value.getClass} $value"))
  }

  implicit class XtensionSemanticdbTree(private val tree: Tree) extends AnyVal {
    def nonEmpty: Boolean = tree.isDefined
  }

  implicit class XtensionSemanticdbAccess(private val access: Access) extends AnyVal {
    def nonEmpty: Boolean = access.isDefined
  }

  implicit object ImplicitTextDocumentsInputStreamIO extends InputStreamIO[TextDocuments] {
    def read(is: Array[Byte]): TextDocuments = TextDocuments.parseFrom(is)
    def read(is: InputStream): TextDocuments = TextDocuments.parseFrom(is)
  }

  implicit object ImplicitTextDocumentsOutputStreamIO extends OutputStreamIO[TextDocuments] {
    def write(obj: TextDocuments, os: OutputStream): Unit = obj.writeTo(os)
  }

}
