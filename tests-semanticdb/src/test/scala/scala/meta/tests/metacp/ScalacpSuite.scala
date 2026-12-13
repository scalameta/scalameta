package scala.meta.tests.metacp

import scala.meta.internal.metacp.*
import scala.meta.internal.metap.PrinterSymtab
import scala.meta.internal.scalacp.SymbolOps.*
import scala.meta.internal.scalacp.TypeOps.*
import scala.meta.internal.scalacp.{SymlinkChildren, Synthetics}
import scala.meta.internal.semanticdb.Print
import scala.meta.internal.semanticdb as s
import scala.meta.metap.Format
import scala.meta.tests.semanticdb.MetacpSnippets

import scala.tools.scalap.scalax.rules.scalasig.*

import munit.FunSuite

class ScalacpSuite extends FunSuite with MetacpSnippets {

  private lazy val classes = compile {
    """|package a
       |class C(val v: Int, var w: Int, x: Int) {
       |  def this(y: Int) = this(y, y, y)
       |  def f[T](t: T): List[T] = Nil
       |  def g: Int = 1
       |  def h(i: Int)(j: Int): String = ""
       |  val o: Option[Int] = None
       |  def s: o.type = o
       |}
       |""".stripMargin
  }

  // the methods of `a.C`, in the order of its ScalaSig
  private def methods(show: SymbolInfoSymbol => String): String = classes.resolve("a/C.class")
    .toClassNode.scalaSig.get.scalaSig.symbols.collect {
      case m: MethodSymbol if m.isMethod && m.parent.exists(_.path == "a.C") =>
        s"${m.name}: ${show(m)}"
    }.mkString("\n")

  test("ret") {
    val obtained = methods(_.infoType.ret match {
      case t: TypeRefType => t.symbol.path
      case t => t.getClass.getSimpleName
    })
    assertNoDiff(
      obtained,
      """|v: scala.Int
         |w: scala.Int
         |w_$eq: scala.Unit
         |<init>: a.C
         |<init>: a.C
         |f: scala.package.List
         |g: scala.Int
         |h: scala.Predef.String
         |o: scala.Option
         |s: SingleType
         |""".stripMargin,
    )
  }

  test("resultClass") {
    assertNoDiff(
      methods(_.resultClass.path),
      """|v: scala.Int
         |w: scala.Int
         |w_$eq: scala.Unit
         |<init>: a.C
         |<init>: a.C
         |f: scala.package.List
         |g: scala.Int
         |h: scala.Predef.String
         |o: scala.Option
         |s: <no symbol>
         |""".stripMargin,
    )
  }

  test("primary constructor") {
    val infos = symtab(convert(classes))
    val printerSymtab: PrinterSymtab = infos.get(_)
    val obtained = infos.values.filter(_.symbol.startsWith("a/C#`<init>`"))
      .map(Print.info(Format.Compact, _, printerSymtab)).toSeq.sorted.mkString("\n")
    assertNoDiff(
      obtained,
      """|a/C#`<init>`(). => primary ctor <init>(val v: Int, var w: Int, x: Int)
         |a/C#`<init>`().(v) => val param v: Int
         |a/C#`<init>`().(w) => var param w: Int
         |a/C#`<init>`().(x) => param x: Int
         |a/C#`<init>`(+1). => ctor <init>(y: Int)
         |a/C#`<init>`(+1).(y) => param y: Int
         |""".stripMargin,
    )
  }

  private val ScalaInt = s.TypeRef(s.NoType, "scala/Int#", Nil)

  private def setterParamSig(sig: s.Signature): s.Signature = Synthetics
    .setterInfos(s.SymbolInformation("a/C#w().", signature = sig), SymlinkChildren).head.signature

  test("#2450: setter of a getter with a method signature") {
    val sig = s.MethodSignature(Some(s.Scope()), Nil, ScalaInt)
    assertEquals(setterParamSig(sig), s.ValueSignature(ScalaInt))
  }

  test("#2450: setter of a getter with an extended method signature") {
    val sig = s.ExtendedMethodSignature(List(s.ParamClauseGroup(Some(s.Scope()))), ScalaInt)
    assertEquals(setterParamSig(sig), s.ValueSignature(ScalaInt))
  }

  private lazy val refinements = compile(
    """|package a
       |import scala.language.reflectiveCalls
       |object O {
       |  def r: { def a: Int; def a_=(x: Int): Unit; val b: Int } = ???
       |  val v = new { def c: Int = 0; def c_=(x: Int): Unit = () }
       |}
       |""".stripMargin,
  )

  test("the declarations of refinements") {
    import s.Implicits.*
    val infos = symtab(convert(refinements))
    val printerSymtab: PrinterSymtab = infos.get(_)
    val obtained = for {
      sym <- List("a/O.r().", "a/O.v.")
      decl <- infos(sym).signature match {
        case sig: s.MethodSignature => sig.returnType match {
            case t: s.StructuralType => t.declarations.toList.flatMap(_.hardlinks)
            case _ => Nil
          }
        case _ => Nil
      }
    } yield Print.info(Format.Compact, decl, printerSymtab) +
      s.SymbolInformation.Flag.values.filter(decl.hasFlag).map(" " + _).mkString
    assertNoDiff(
      obtained.mkString("\n"),
      """|local0 => abstract var method a: Int LOCAL_SYMBOL
         |local1 => abstract var method a_=(x: Int): Unit LOCAL_SYMBOL
         |local3 => abstract val method b: Int LOCAL_SYMBOL
         |local4 => method c: Int LOCAL_SYMBOL
         |local5 => method c_=(x: Int): Unit LOCAL_SYMBOL
         |""".stripMargin,
    )
  }

}
