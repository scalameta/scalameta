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
       |local0 v LOCAL NoAccess
       |local1 w LOCAL NoAccess
       |local2 l LOCAL NoAccess
       |local3 f METHOD PublicAccess
       |local4 p PARAMETER NoAccess
       |local5 C CLASS PublicAccess
       |local6 c PARAMETER NoAccess
       |local7 <init> CONSTRUCTOR PublicAccess
       |local8 g METHOD PublicAccess
       |local9 self SELF_PARAMETER NoAccess
       |local10 O OBJECT PublicAccess
       |local11 T TRAIT PublicAccess
       |local12 U TYPE PublicAccess
       |local13 $anon CLASS PublicAccess
       |local14 h METHOD PublicAccess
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
       |local0 x LOCAL NoAccess
       |local1 y METHOD PublicAccess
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
       |local0 a LOCAL NoAccess
       |local1 b LOCAL NoAccess
       |local2 c LOCAL NoAccess
       |local3 x$2 LOCAL NoAccess
       |local4 $anonfun CLASS PublicAccess
       |local5 applyOrElse METHOD PublicAccess
       |local6 isDefinedAt METHOD PublicAccess
       |local7 x1 PARAMETER NoAccess
       |local8 default PARAMETER NoAccess
       |local9 B1 TYPE_PARAMETER NoAccess
       |local10 A1 TYPE_PARAMETER NoAccess
       |local11 z LOCAL NoAccess
       |local12 x1 PARAMETER NoAccess
       |local13 pf LOCAL NoAccess
       |local14 e LOCAL NoAccess
       |local15 d LOCAL NoAccess
       |local16 A TYPE PublicAccess
       |local17 x LOCAL NoAccess
       |local18 t TYPE PublicAccess
       |local19 y LOCAL NoAccess
       |""".stripMargin,
    ScalaVersion.Scala212 ->
      """|_empty_/A. A OBJECT PublicAccess
         |_empty_/A.m(). m METHOD PublicAccess
         |_empty_/A.m().(xs) xs PARAMETER NoAccess
         |local0 a LOCAL NoAccess
         |local1 b LOCAL NoAccess
         |local2 c LOCAL NoAccess
         |local3 _ LOCAL NoAccess
         |local4 $anonfun CLASS PublicAccess
         |local5 applyOrElse METHOD PublicAccess
         |local6 isDefinedAt METHOD PublicAccess
         |local7 x1 PARAMETER NoAccess
         |local8 default PARAMETER NoAccess
         |local9 B1 TYPE_PARAMETER NoAccess
         |local10 A1 TYPE_PARAMETER NoAccess
         |local11 z LOCAL NoAccess
         |local12 x1 PARAMETER NoAccess
         |local13 pf LOCAL NoAccess
         |local14 e LOCAL NoAccess
         |local15 d LOCAL NoAccess
         |local16 A TYPE PublicAccess
         |local17 x LOCAL NoAccess
         |local18 t TYPE PublicAccess
         |local19 y LOCAL NoAccess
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
       |local0 p LOCAL NoAccess
       |local1 q LOCAL NoAccess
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
       |local0 $anonfun CLASS PublicAccess
       |local1 applyOrElse METHOD PublicAccess
       |local2 isDefinedAt METHOD PublicAccess
       |local3 x1 PARAMETER NoAccess
       |local4 default PARAMETER NoAccess
       |local5 B1 TYPE_PARAMETER NoAccess
       |local6 A1 TYPE_PARAMETER NoAccess
       |local7 defaultCase$ LOCAL NoAccess
       |local8 x1 PARAMETER NoAccess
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
       |local0 a PARAMETER NoAccess
       |local1 b LOCAL NoAccess
       |local2 x$3 PARAMETER NoAccess
       |local3 x$2 PARAMETER NoAccess
       |local4 x$1 PARAMETER NoAccess
       |local5 c LOCAL NoAccess
       |local6 d LOCAL NoAccess
       |local7 e LOCAL NoAccess
       |""".stripMargin,
    ScalaVersion.Scala212 ->
      """|_empty_/A. A OBJECT PublicAccess
         |local0 a PARAMETER NoAccess
         |local1 b LOCAL NoAccess
         |local2 x$2 PARAMETER NoAccess
         |local3 x$1 PARAMETER NoAccess
         |local4 _ PARAMETER NoAccess
         |local5 c LOCAL NoAccess
         |local6 d LOCAL NoAccess
         |local7 e LOCAL NoAccess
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
       |local0 f METHOD PublicAccess
       |local1 a PARAMETER NoAccess
       |local2 b PARAMETER NoAccess
       |local3 K CLASS PublicAccess
       |local4 k PARAMETER NoAccess
       |local5 <init> CONSTRUCTOR PublicAccess
       |local6 copy METHOD PublicAccess
       |local7 copy$default$1 METHOD PublicAccess
       |local8 productPrefix METHOD PublicAccess
       |local9 productArity METHOD PublicAccess
       |local10 productElement METHOD PublicAccess
       |local11 productIterator METHOD PublicAccess
       |local12 canEqual METHOD PublicAccess
       |local13 productElementName METHOD PublicAccess
       |local14 hashCode METHOD PublicAccess
       |local15 toString METHOD PublicAccess
       |local16 equals METHOD PublicAccess
       |local17 k PARAMETER NoAccess
       |local18 x$1 PARAMETER NoAccess
       |local19 x$1 PARAMETER NoAccess
       |local20 x$1 PARAMETER NoAccess
       |local21 x$1 PARAMETER NoAccess
       |local22 R CLASS PublicAccess
       |local23 x PARAMETER NoAccess
       |local24 <init> CONSTRUCTOR PublicAccess
       |local25 r METHOD PublicAccess
       |local26 $anon CLASS PublicAccess
       |local27 run METHOD PublicAccess
       |local28 run LOCAL NoAccess
       |local29 apply METHOD PublicAccess
       |local30 K OBJECT PublicAccess
       |local31 R METHOD PublicAccess
       |local32 k PARAMETER NoAccess
       |local33 toString METHOD PublicAccess
       |local34 unapply METHOD PublicAccess
       |local35 x PARAMETER NoAccess
       |local36 x$0 PARAMETER NoAccess
       |""".stripMargin,
    ScalaVersion.Scala212 ->
      """|_empty_/A. A OBJECT PublicAccess
         |_empty_/A.m(). m METHOD PublicAccess
         |local0 f METHOD PublicAccess
         |local1 a PARAMETER NoAccess
         |local2 b PARAMETER NoAccess
         |local3 K CLASS PublicAccess
         |local4 k PARAMETER NoAccess
         |local5 <init> CONSTRUCTOR PublicAccess
         |local6 copy METHOD PublicAccess
         |local7 copy$default$1 METHOD PublicAccess
         |local8 productPrefix METHOD PublicAccess
         |local9 productArity METHOD PublicAccess
         |local10 productElement METHOD PublicAccess
         |local11 productIterator METHOD PublicAccess
         |local12 canEqual METHOD PublicAccess
         |local13 hashCode METHOD PublicAccess
         |local14 toString METHOD PublicAccess
         |local15 equals METHOD PublicAccess
         |local16 k PARAMETER NoAccess
         |local17 x$1 PARAMETER NoAccess
         |local18 x$1 PARAMETER NoAccess
         |local19 x$1 PARAMETER NoAccess
         |local20 R CLASS PublicAccess
         |local21 x PARAMETER NoAccess
         |local22 <init> CONSTRUCTOR PublicAccess
         |local23 r METHOD PublicAccess
         |local24 $anon CLASS PublicAccess
         |local25 run METHOD PublicAccess
         |local26 run LOCAL NoAccess
         |local27 apply METHOD PublicAccess
         |local28 K OBJECT PublicAccess
         |local29 R METHOD PublicAccess
         |local30 k PARAMETER NoAccess
         |local31 toString METHOD PublicAccess
         |local32 unapply METHOD PublicAccess
         |local33 x PARAMETER NoAccess
         |local34 x$0 PARAMETER NoAccess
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
       |  local0 k METHOD PublicAccess
       |local0 k METHOD PublicAccess
       |local1 e LOCAL NoAccess
       |  local2 _ TYPE PublicAccess
       |local2 _ TYPE PublicAccess
       |local3 s LOCAL NoAccess
       |  local4 j METHOD PublicAccess
       |local4 j METHOD PublicAccess
       |""".stripMargin,
  )

}
