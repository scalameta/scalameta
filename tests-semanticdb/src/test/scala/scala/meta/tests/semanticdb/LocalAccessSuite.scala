package scala.meta.tests.semanticdb

import scala.meta.internal.semanticdb as s

import munit.TestOptions

class LocalAccessSuite extends SemanticdbSuite {

  import s.Implicits.*

  private def show(info: s.SymbolInformation): String = {
    val access = info.access match {
      case s.NoAccess => "NoAccess"
      case access => access.getClass.getSimpleName
    }
    val flags = s.SymbolInformation.Flag.values.filter(info.hasFlag).map(" " + _).mkString
    s"${info.symbol} ${info.displayName} ${info.kind} $access$flags"
  }

  private def hardlinks(sig: s.Signature): Seq[s.SymbolInformation] = {
    def ofType(tpe: s.Type): Seq[s.SymbolInformation] = tpe match {
      case t: s.StructuralType => t.declarations.toList.flatMap(_.hardlinks)
      case t: s.ExistentialType => t.declarations.toList.flatMap(_.hardlinks)
      case t: s.TypeRef => t.typeArguments.flatMap(ofType)
      case _ => Nil
    }
    sig match {
      case sig: s.MethodSignature => ofType(sig.returnType)
      case sig: s.ValueSignature => ofType(sig.tpe)
      case _ => Nil
    }
  }

  private def check(
      name: TestOptions,
      code: String,
      expected: String,
      compat: (ScalaVersion.Version, String)*,
  )(implicit loc: munit.Location): Unit = test(name) {
    val doc = computeDatabaseFromSnippet(code)
    val obtained = doc.symbols.sorted
      .flatMap(info => show(info) +: hardlinks(info.signature).map("  " + show(_)))
    assertNoDiff(obtained.mkString("\n"), ScalaVersion.getExpected(compat, expected))
  }

  check(
    "definitions in a block",
    """|object A {
       |  def m = {
       |    val v = 1
       |    var w = 2
       |    lazy val l = 3
       |    def f(p: Int): Int = p
       |    class C(val c: Int) { self => def g = 1 }
       |    object O
       |    trait T
       |    type U = Int
       |    new T { def h = 2 }
       |    v + w + l + f(1)
       |  }
       |}
       |""".stripMargin,
    """|_empty_/A. A OBJECT PublicAccess
       |_empty_/A.m(). m METHOD PublicAccess
       |local0 v LOCAL LocalAccess LOCAL_SYMBOL
       |local1 w LOCAL LocalAccess LOCAL_SYMBOL
       |local2 l LOCAL LocalAccess LOCAL_SYMBOL
       |local3 f METHOD LocalAccess LOCAL_SYMBOL
       |local4 p PARAMETER NoAccess LOCAL_SYMBOL
       |local5 C CLASS LocalAccess LOCAL_SYMBOL
       |local6 c PARAMETER NoAccess LOCAL_SYMBOL
       |local7 <init> CONSTRUCTOR PublicAccess LOCAL_SYMBOL
       |local8 g METHOD PublicAccess LOCAL_SYMBOL
       |local9 self SELF_PARAMETER NoAccess LOCAL_SYMBOL
       |local10 O OBJECT LocalAccess LOCAL_SYMBOL
       |local11 T TRAIT LocalAccess LOCAL_SYMBOL
       |local12 U TYPE LocalAccess LOCAL_SYMBOL
       |local13 $anon CLASS LocalAccess LOCAL_SYMBOL
       |local14 h METHOD PublicAccess LOCAL_SYMBOL
       |""".stripMargin,
  )

  check(
    "definitions in a block of a class body and of a value",
    """|class A {
       |  val a = { val x = 1; x }
       |  println({ def y = 2; y })
       |}
       |""".stripMargin,
    """|_empty_/A# A CLASS PublicAccess
       |_empty_/A#`<init>`(). <init> CONSTRUCTOR PublicAccess
       |_empty_/A#a. a METHOD PublicAccess
       |local0 x LOCAL LocalAccess LOCAL_SYMBOL
       |local1 y METHOD LocalAccess LOCAL_SYMBOL
       |""".stripMargin,
  )

  check(
    "patterns in a block",
    """|object A {
       |  def m(xs: Any) = {
       |    val List(a, b) = List(1, 2)
       |    var Some(c) = Some(3)
       |    val _ = 4
       |    val pf: PartialFunction[Int, Int] = { case z => z }
       |    val d = try 1 catch { case e: Exception => 2 }
       |    xs match {
       |      case List(x) => x
       |      case _: List[t] => 5
       |      case y: Int => y + a + b + c + d
       |    }
       |  }
       |}
       |""".stripMargin,
    """|_empty_/A. A OBJECT PublicAccess
       |_empty_/A.m(). m METHOD PublicAccess
       |_empty_/A.m().(xs) xs PARAMETER NoAccess
       |local0 a LOCAL LocalAccess LOCAL_SYMBOL
       |local1 b LOCAL LocalAccess LOCAL_SYMBOL
       |local2 c LOCAL LocalAccess LOCAL_SYMBOL
       |local3 x$2 LOCAL NoAccess LOCAL_SYMBOL
       |local4 $anonfun CLASS PublicAccess LOCAL_SYMBOL
       |local5 applyOrElse METHOD PublicAccess LOCAL_SYMBOL
       |local6 isDefinedAt METHOD PublicAccess LOCAL_SYMBOL
       |local7 x1 PARAMETER NoAccess LOCAL_SYMBOL
       |local8 default PARAMETER NoAccess LOCAL_SYMBOL
       |local9 B1 TYPE_PARAMETER NoAccess LOCAL_SYMBOL
       |local10 A1 TYPE_PARAMETER NoAccess LOCAL_SYMBOL
       |local11 z LOCAL LocalAccess LOCAL_SYMBOL
       |local12 x1 PARAMETER NoAccess LOCAL_SYMBOL
       |local13 pf LOCAL LocalAccess LOCAL_SYMBOL
       |local14 e LOCAL LocalAccess LOCAL_SYMBOL
       |local15 d LOCAL LocalAccess LOCAL_SYMBOL
       |local16 A TYPE PublicAccess LOCAL_SYMBOL
       |local17 x LOCAL LocalAccess LOCAL_SYMBOL
       |local18 t TYPE LocalAccess LOCAL_SYMBOL
       |local19 y LOCAL LocalAccess LOCAL_SYMBOL
       |""".stripMargin,
    ScalaVersion.Scala212 ->
      """|_empty_/A. A OBJECT PublicAccess
         |_empty_/A.m(). m METHOD PublicAccess
         |_empty_/A.m().(xs) xs PARAMETER NoAccess
         |local0 a LOCAL LocalAccess LOCAL_SYMBOL
         |local1 b LOCAL LocalAccess LOCAL_SYMBOL
         |local2 c LOCAL LocalAccess LOCAL_SYMBOL
         |local3 _ LOCAL NoAccess LOCAL_SYMBOL
         |local4 $anonfun CLASS PublicAccess LOCAL_SYMBOL
         |local5 applyOrElse METHOD PublicAccess LOCAL_SYMBOL
         |local6 isDefinedAt METHOD PublicAccess LOCAL_SYMBOL
         |local7 x1 PARAMETER NoAccess LOCAL_SYMBOL
         |local8 default PARAMETER NoAccess LOCAL_SYMBOL
         |local9 B1 TYPE_PARAMETER NoAccess LOCAL_SYMBOL
         |local10 A1 TYPE_PARAMETER NoAccess LOCAL_SYMBOL
         |local11 z LOCAL LocalAccess LOCAL_SYMBOL
         |local12 x1 PARAMETER NoAccess LOCAL_SYMBOL
         |local13 pf LOCAL LocalAccess LOCAL_SYMBOL
         |local14 e LOCAL LocalAccess LOCAL_SYMBOL
         |local15 d LOCAL LocalAccess LOCAL_SYMBOL
         |local16 A TYPE PublicAccess LOCAL_SYMBOL
         |local17 x LOCAL LocalAccess LOCAL_SYMBOL
         |local18 t TYPE LocalAccess LOCAL_SYMBOL
         |local19 y LOCAL LocalAccess LOCAL_SYMBOL
         |""".stripMargin,
  )

  check(
    "a lazy pattern definition in a block",
    """|object A {
       |  def m(t: (Int, Int)) = {
       |    lazy val (p, q) = t
       |    p + q
       |  }
       |}
       |""".stripMargin,
    """|_empty_/A. A OBJECT PublicAccess
       |_empty_/A.m(). m METHOD PublicAccess
       |_empty_/A.m().(t) t PARAMETER NoAccess
       |local0 p LOCAL LocalAccess LOCAL_SYMBOL
       |local1 q LOCAL LocalAccess LOCAL_SYMBOL
       |""".stripMargin,
  )

  check(
    "a pattern variable that the source names like scalac's default case",
    """|object A {
       |  val pf: PartialFunction[Int, Int] = { case defaultCase$ => defaultCase$ }
       |}
       |""".stripMargin,
    """|_empty_/A. A OBJECT PublicAccess
       |_empty_/A.pf. pf METHOD PublicAccess
       |local0 $anonfun CLASS PublicAccess LOCAL_SYMBOL
       |local1 applyOrElse METHOD PublicAccess LOCAL_SYMBOL
       |local2 isDefinedAt METHOD PublicAccess LOCAL_SYMBOL
       |local3 x1 PARAMETER NoAccess LOCAL_SYMBOL
       |local4 default PARAMETER NoAccess LOCAL_SYMBOL
       |local5 B1 TYPE_PARAMETER NoAccess LOCAL_SYMBOL
       |local6 A1 TYPE_PARAMETER NoAccess LOCAL_SYMBOL
       |local7 defaultCase$ LOCAL LocalAccess LOCAL_SYMBOL
       |local8 x1 PARAMETER NoAccess LOCAL_SYMBOL
       |""".stripMargin,
  )

  check(
    "generators and value definitions of a for",
    """|object A {
       |  for {
       |    a <- List(1)
       |    b <- List(a)
       |    if b > 1
       |    c = a + b
       |    (d, e) <- List((c, 2))
       |    _ <- List(3)
       |  } yield d + e
       |}
       |""".stripMargin,
    """|_empty_/A. A OBJECT PublicAccess
       |local0 a PARAMETER LocalAccess LOCAL_SYMBOL
       |local1 b LOCAL LocalAccess LOCAL_SYMBOL
       |local2 x$3 PARAMETER NoAccess LOCAL_SYMBOL
       |local3 x$2 PARAMETER NoAccess LOCAL_SYMBOL
       |local4 x$1 PARAMETER NoAccess LOCAL_SYMBOL
       |local5 c LOCAL LocalAccess LOCAL_SYMBOL
       |local6 d LOCAL LocalAccess LOCAL_SYMBOL
       |local7 e LOCAL LocalAccess LOCAL_SYMBOL
       |""".stripMargin,
    ScalaVersion.Scala212 ->
      """|_empty_/A. A OBJECT PublicAccess
         |local0 a PARAMETER LocalAccess LOCAL_SYMBOL
         |local1 b LOCAL LocalAccess LOCAL_SYMBOL
         |local2 x$2 PARAMETER NoAccess LOCAL_SYMBOL
         |local3 x$1 PARAMETER NoAccess LOCAL_SYMBOL
         |local4 _ PARAMETER NoAccess LOCAL_SYMBOL
         |local5 c LOCAL LocalAccess LOCAL_SYMBOL
         |local6 d LOCAL LocalAccess LOCAL_SYMBOL
         |local7 e LOCAL LocalAccess LOCAL_SYMBOL
         |""".stripMargin,
  )

  check(
    "definitions that scalac makes in a block",
    """|object A {
       |  def m = {
       |    def f(a: Int, b: Int = 1) = a + b
       |    case class K(k: Int)
       |    implicit class R(x: Int) { def r = x }
       |    val run: Runnable = () => ()
       |    f(b = 2, a = 3) + f(4) + K(5).copy().k + 6.r
       |  }
       |}
       |""".stripMargin,
    """|_empty_/A. A OBJECT PublicAccess
       |_empty_/A.m(). m METHOD PublicAccess
       |local0 f METHOD LocalAccess LOCAL_SYMBOL
       |local1 a PARAMETER NoAccess LOCAL_SYMBOL
       |local2 b PARAMETER NoAccess LOCAL_SYMBOL
       |local3 K CLASS LocalAccess LOCAL_SYMBOL
       |local4 k PARAMETER NoAccess LOCAL_SYMBOL
       |local5 <init> CONSTRUCTOR PublicAccess LOCAL_SYMBOL
       |local6 copy METHOD PublicAccess LOCAL_SYMBOL
       |local7 copy$default$1 METHOD PublicAccess LOCAL_SYMBOL
       |local8 productPrefix METHOD PublicAccess LOCAL_SYMBOL
       |local9 productArity METHOD PublicAccess LOCAL_SYMBOL
       |local10 productElement METHOD PublicAccess LOCAL_SYMBOL
       |local11 productIterator METHOD PublicAccess LOCAL_SYMBOL
       |local12 canEqual METHOD PublicAccess LOCAL_SYMBOL
       |local13 productElementName METHOD PublicAccess LOCAL_SYMBOL
       |local14 hashCode METHOD PublicAccess LOCAL_SYMBOL
       |local15 toString METHOD PublicAccess LOCAL_SYMBOL
       |local16 equals METHOD PublicAccess LOCAL_SYMBOL
       |local17 k PARAMETER NoAccess LOCAL_SYMBOL
       |local18 x$1 PARAMETER NoAccess LOCAL_SYMBOL
       |local19 x$1 PARAMETER NoAccess LOCAL_SYMBOL
       |local20 x$1 PARAMETER NoAccess LOCAL_SYMBOL
       |local21 x$1 PARAMETER NoAccess LOCAL_SYMBOL
       |local22 R CLASS LocalAccess LOCAL_SYMBOL
       |local23 x PARAMETER NoAccess LOCAL_SYMBOL
       |local24 <init> CONSTRUCTOR PublicAccess LOCAL_SYMBOL
       |local25 r METHOD PublicAccess LOCAL_SYMBOL
       |local26 $anon CLASS PublicAccess LOCAL_SYMBOL
       |local27 run METHOD PublicAccess LOCAL_SYMBOL
       |local28 run LOCAL LocalAccess LOCAL_SYMBOL
       |local29 apply METHOD PublicAccess LOCAL_SYMBOL
       |local30 K OBJECT PublicAccess LOCAL_SYMBOL
       |local31 R METHOD PublicAccess LOCAL_SYMBOL
       |local32 k PARAMETER NoAccess LOCAL_SYMBOL
       |local33 toString METHOD PublicAccess LOCAL_SYMBOL
       |local34 unapply METHOD PublicAccess LOCAL_SYMBOL
       |local35 x PARAMETER NoAccess LOCAL_SYMBOL
       |local36 x$0 PARAMETER NoAccess LOCAL_SYMBOL
       |""".stripMargin,
    ScalaVersion.Scala212 ->
      """|_empty_/A. A OBJECT PublicAccess
         |_empty_/A.m(). m METHOD PublicAccess
         |local0 f METHOD LocalAccess LOCAL_SYMBOL
         |local1 a PARAMETER NoAccess LOCAL_SYMBOL
         |local2 b PARAMETER NoAccess LOCAL_SYMBOL
         |local3 K CLASS LocalAccess LOCAL_SYMBOL
         |local4 k PARAMETER NoAccess LOCAL_SYMBOL
         |local5 <init> CONSTRUCTOR PublicAccess LOCAL_SYMBOL
         |local6 copy METHOD PublicAccess LOCAL_SYMBOL
         |local7 copy$default$1 METHOD PublicAccess LOCAL_SYMBOL
         |local8 productPrefix METHOD PublicAccess LOCAL_SYMBOL
         |local9 productArity METHOD PublicAccess LOCAL_SYMBOL
         |local10 productElement METHOD PublicAccess LOCAL_SYMBOL
         |local11 productIterator METHOD PublicAccess LOCAL_SYMBOL
         |local12 canEqual METHOD PublicAccess LOCAL_SYMBOL
         |local13 hashCode METHOD PublicAccess LOCAL_SYMBOL
         |local14 toString METHOD PublicAccess LOCAL_SYMBOL
         |local15 equals METHOD PublicAccess LOCAL_SYMBOL
         |local16 k PARAMETER NoAccess LOCAL_SYMBOL
         |local17 x$1 PARAMETER NoAccess LOCAL_SYMBOL
         |local18 x$1 PARAMETER NoAccess LOCAL_SYMBOL
         |local19 x$1 PARAMETER NoAccess LOCAL_SYMBOL
         |local20 R CLASS LocalAccess LOCAL_SYMBOL
         |local21 x PARAMETER NoAccess LOCAL_SYMBOL
         |local22 <init> CONSTRUCTOR PublicAccess LOCAL_SYMBOL
         |local23 r METHOD PublicAccess LOCAL_SYMBOL
         |local24 $anon CLASS PublicAccess LOCAL_SYMBOL
         |local25 run METHOD PublicAccess LOCAL_SYMBOL
         |local26 run LOCAL LocalAccess LOCAL_SYMBOL
         |local27 apply METHOD PublicAccess LOCAL_SYMBOL
         |local28 K OBJECT PublicAccess LOCAL_SYMBOL
         |local29 R METHOD PublicAccess LOCAL_SYMBOL
         |local30 k PARAMETER NoAccess LOCAL_SYMBOL
         |local31 toString METHOD PublicAccess LOCAL_SYMBOL
         |local32 unapply METHOD PublicAccess LOCAL_SYMBOL
         |local33 x PARAMETER NoAccess LOCAL_SYMBOL
         |local34 x$0 PARAMETER NoAccess LOCAL_SYMBOL
         |""".stripMargin,
  )

  check(
    "existential types and refinements",
    """|object A {
       |  val r: { def k: Int } = null
       |  def m = {
       |    val e: List[_] = Nil
       |    val s: { def j: Int } = null
       |    s.j + e.length + r.k
       |  }
       |}
       |""".stripMargin,
    """|_empty_/A. A OBJECT PublicAccess
       |_empty_/A.m(). m METHOD PublicAccess
       |_empty_/A.r. r METHOD PublicAccess
       |  local0 k METHOD PublicAccess LOCAL_SYMBOL
       |local0 k METHOD PublicAccess LOCAL_SYMBOL
       |local1 e LOCAL LocalAccess LOCAL_SYMBOL
       |  local2 _ TYPE PublicAccess LOCAL_SYMBOL
       |local2 _ TYPE PublicAccess LOCAL_SYMBOL
       |local3 s LOCAL LocalAccess LOCAL_SYMBOL
       |  local4 j METHOD PublicAccess LOCAL_SYMBOL
       |local4 j METHOD PublicAccess LOCAL_SYMBOL
       |""".stripMargin,
  )

}
