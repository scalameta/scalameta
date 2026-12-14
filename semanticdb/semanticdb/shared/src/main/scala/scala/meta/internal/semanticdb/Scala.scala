package scala.meta.internal.semanticdb

import org.scalameta.internal.ScalaCompat.EOL
import scala.meta.internal.semanticdb.Scala.{Descriptor as d, Names as n}

import scala.annotation.tailrec

object Scala {

  object Symbols {

    val None: String = ""
    val RootPackage: String = "_root_/"
    val EmptyPackage: String = "_empty_/"
    val LocalPrefix = "local"
    val ClassOfLabel = "classOf"

    def Global(owner: String, desc: Descriptor): String =
      if (owner != RootPackage) owner + desc.toString else desc.toString
    def Local(id: Int): String = LocalPrefix + id.toString

    private def multi(symbols: Seq[String]): String = {
      val unique = symbols.distinct
      if (unique.lengthCompare(1) == 0) unique.head
      else {
        val sb = new StringBuilder
        unique.foreach { symbol =>
          if (!symbol.isMulti) sb.append(';')
          sb.append(symbol)
        }
        sb.toString()
      }
    }

    def Multi(symbols: List[String]): String = multi(symbols)
    def Multi(symbols: String*): String = multi(symbols)

  }

  implicit class ScalaSymbolOps(private val symbol: String) extends AnyVal {

    def global(desc: Descriptor): String = Symbols.Global(symbol, desc)

    def isNone: Boolean = symbol == Symbols.None
    def isRootPackage: Boolean = symbol == Symbols.RootPackage
    def isEmptyPackage: Boolean = symbol == Symbols.EmptyPackage

    // producers test the format; a tool calls `TextDocument.buildLocalSymbols` instead
    private[meta] def hasGlobalFormat: Boolean = !isNone && !isMulti &&
      (symbol.last match {
        case '.' | '#' | '/' | ')' | ']' => true
        case _ => false
      })

    // a package such as `locals/` starts with `local` too
    private[meta] def hasLocalFormat: Boolean = symbol.length > Symbols.LocalPrefix.length && {
      val c = symbol.charAt(Symbols.LocalPrefix.length)
      c >= '0' && c <= '9' && symbol.startsWith(Symbols.LocalPrefix)
    }

    def isMulti: Boolean = symbol.startsWith(";")

    def containsSymbol(other: String): Boolean =
      if (isMulti) {
        val len = symbol.length
        @tailrec
        def iter(idx: Int): Boolean = idx < len && {
          symbol.charAt(idx) match {
            case ';' =>
              val nidx = idx + 1
              if (symbol.startsWith(other, nidx)) {
                val end = nidx + other.length
                end == len || symbol.charAt(end) == ';' || iter(end)
              } else iter(nidx)
            case '`' =>
              val end = symbol.indexOf('`', idx + 1) + 1
              end > 0 && iter(end)
            case _ => iter(idx + 1)
          }
        }
        iter(0)
      } else symbol == other

    def asMulti: List[String] = asMulti(Nil)

    def asMulti(suffix: List[String]): List[String] =
      if (!isMulti) symbol :: suffix
      else {
        var res = suffix
        var end = symbol.length
        var idx = end - 1
        while (idx >= 0) {
          symbol.charAt(idx) match {
            case ';' =>
              res = symbol.substring(idx + 1, end) :: res
              end = idx
            case '`' =>
              idx -= 1
              while (symbol.charAt(idx) != '`') idx -= 1
            case _ =>
          }
          idx -= 1
        }
        res
      }

    def isTerm: Boolean = !isNone && !isMulti && symbol.last == '.'
    def isType: Boolean = !isNone && !isMulti && symbol.last == '#'
    def isPackage: Boolean = !isNone && !isMulti && symbol.last == '/'
    def isParameter: Boolean = !isNone && !isMulti && symbol.last == ')'
    def isTypeParameter: Boolean = !isNone && !isMulti && symbol.last == ']'

    def ownerChain: List[String] = {
      @tailrec
      def loop(symbol: String, res: List[String]): List[String] =
        if (symbol.isNone) res else loop(symbol.owner, symbol :: res)
      loop(symbol, Nil)
    }

    def owner: String =
      if (!hasGlobalFormat || isRootPackage) Symbols.None
      else {
        val rest = DescriptorParser(symbol)._2
        if (rest.nonEmpty) rest else Symbols.RootPackage
      }

    def desc: Descriptor = if (hasGlobalFormat) DescriptorParser.desc(symbol) else d.None

  }

  sealed trait Descriptor {

    def isNone: Boolean = this == d.None
    def isTerm: Boolean = this.isInstanceOf[d.Term]
    def isMethod: Boolean = this.isInstanceOf[d.Method]
    def isType: Boolean = this.isInstanceOf[d.Type]
    def isPackage: Boolean = this.isInstanceOf[d.Package]
    def isParameter: Boolean = this.isInstanceOf[d.Parameter]
    def isTypeParameter: Boolean = this.isInstanceOf[d.TypeParameter]
    def value: String

    def name: n.Name = this match {
      case d.None => n.TermName(value)
      case d.Term(value) => n.TermName(value)
      case d.Method(value, disambiguator) => n.TermName(value)
      case d.Type(value) => n.TypeName(value)
      case d.Package(value) => n.TermName(value)
      case d.Parameter(value) => n.TermName(value)
      case d.TypeParameter(value) => n.TypeName(value)
    }

    override def toString: String = this match {
      case d.None => sys.error("unsupported descriptor")
      case d.Term(value) => s"${n.encode(value)}."
      case d.Method(value, disambiguator) => s"${n.encode(value)}$disambiguator."
      case d.Type(value) => s"${n.encode(value)}#"
      case d.Package(value) => s"${n.encode(value)}/"
      case d.Parameter(value) => s"(${n.encode(value)})"
      case d.TypeParameter(value) => s"[${n.encode(value)}]"
    }

  }

  object Descriptor {

    case object None extends Descriptor {
      def value: String = ""
    }

    final case class Term(value: String) extends Descriptor
    final case class Method(value: String, disambiguator: String) extends Descriptor
    final case class Type(value: String) extends Descriptor
    final case class Package(value: String) extends Descriptor
    final case class Parameter(value: String) extends Descriptor
    final case class TypeParameter(value: String) extends Descriptor
  }

  object Names {

    // NOTE: This trait is defined inside Names to support the idiom of importing
    // scala.meta.internal.semanticdb.Scala._ and not being afraid of name conflicts.
    sealed trait Name {
      def value: String
      override def toString: String = value
    }

    final case class TermName(value: String) extends Name
    final case class TypeName(value: String) extends Name

    val RootPackage: TermName = TermName(DisplayNames.RootPackage)
    val EmptyPackage: TermName = TermName(DisplayNames.EmptyPackage)
    val PackageObject: TermName = TermName(DisplayNames.PackageObject)
    val Constructor: TermName = TermName(DisplayNames.Constructor)

    private[meta] def encode(value: String): String =
      if (value == "") "``"
      else {
        val (start, parts) = (value.head, value.tail)
        val isStartOk = Character.isJavaIdentifierStart(start)
        val isPartsOk = parts.forall(Character.isJavaIdentifierPart)
        if (isStartOk && isPartsOk) value else "`" + value + "`"
      }

  }

  object DisplayNames {
    val RootPackage: String = "_root_"
    val EmptyPackage: String = "_empty_"
    val PackageObject: String = "package"
    val Constructor: String = "<init>"
    val Anonymous: String = "_"
    private[meta] val QuestionMark: String = "?"
  }

  private class DescriptorParser(s: String) {

    var i = s.length

    def fail() = {
      val message = "invalid symbol format"
      val caret = " " * i + "^"
      sys.error(s"$message$EOL$s$EOL$caret")
    }

    val BOF = '\u0000'
    val EOF = '\u001A'
    var currChar = EOF

    def readChar(): Char =
      if (i <= 0)
        if (i == 0) {
          i -= 1
          currChar = BOF
          currChar
        } else fail()
      else {
        i -= 1
        currChar = s(i)
        currChar
      }

    def parseValue(): String =
      if (currChar == '`') {
        val end = i
        while (readChar() != '`') {}
        readChar()
        s.substring(i + 2, end)
      } else {
        val end = i + 1
        if (!Character.isJavaIdentifierPart(currChar)) fail()
        while (Character.isJavaIdentifierPart(readChar()) && currChar != BOF) {}
        s.substring(i + 1, end)
      }

    def parseDisambiguator(): String = {
      val end = i + 1
      if (currChar != ')') fail()
      while (readChar() != '(') {}
      readChar()
      s.substring(i + 1, end)
    }

    def parseDescriptor(): Descriptor =
      if (currChar == '.') {
        readChar()
        if (currChar == ')') {
          val disambiguator = parseDisambiguator()
          val value = parseValue()
          d.Method(value, disambiguator)
        } else d.Term(parseValue())
      } else if (currChar == '#') {
        readChar()
        d.Type(parseValue())
      } else if (currChar == '/') {
        readChar()
        d.Package(parseValue())
      } else if (currChar == ')') {
        readChar()
        val value = parseValue()
        if (currChar != '(') fail() else readChar()
        d.Parameter(value)
      } else if (currChar == ']') {
        readChar()
        val value = parseValue()
        if (currChar != '[') fail() else readChar()
        d.TypeParameter(value)
      } else fail()

    def entryPoint(): (Descriptor, String) = {
      readChar()
      val desc = parseDescriptor()
      (desc, s.substring(0, i + 1))
    }

    private def descriptorOnly(): Descriptor = {
      readChar()
      parseDescriptor()
    }

  }

  private[meta] object DescriptorParser {
    def apply(symbol: String): (Descriptor, String) = new DescriptorParser(symbol).entryPoint()

    def desc(symbol: String): Descriptor = new DescriptorParser(symbol).descriptorOnly()
  }

}
