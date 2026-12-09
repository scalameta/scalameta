package scala.meta.tests.parsers.dotty

import scala.meta.*
import scala.meta.internal.parsers.SoftKeywords

class SoftModifierSuite extends BaseDottySuite {

  private val defF = Defn.Def(Nil, tname("f"), Nil, Nil, None, int(1))

  test("unknown name before def") {
    val code = "x def f = 1"
    runTestAssert[Stat](code)(Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)))
  }

  test("two unknown names before def") {
    val code = "x y def f = 1"
    runTestAssert[Stat](code)(
      Defn.Def(List(Mod.SoftUnknown("x"), Mod.SoftUnknown("y")), tname("f"), Nil, Nil, None, int(1)),
    )
  }

  test("private, then an unknown name, before def") {
    val code = "private x def f = 1"
    runTestAssert[Stat](code)(
      Defn.Def(List(Mod.Private(anon), Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)),
    )
  }

  test("unknown name, then inline, before def") {
    val code = "x inline def f = 1"
    runTestAssert[Stat](code)(
      Defn.Def(List(Mod.SoftUnknown("x"), Mod.Inline()), tname("f"), Nil, Nil, None, int(1)),
    )
  }

  test("unknown name before val") {
    val code = "x val a = 1"
    runTestAssert[Stat](code)(Defn.Val(List(Mod.SoftUnknown("x")), List(patvar("a")), None, int(1)))
  }

  test("unknown name before var") {
    val code = "x var a = 1"
    runTestAssert[Stat](code)(
      Defn.Var(List(Mod.SoftUnknown("x")), List(patvar("a")), None, Some(int(1))),
    )
  }

  test("unknown name before type") {
    val code = "x type T = Int"
    runTestAssert[Stat](code)(Defn.Type(List(Mod.SoftUnknown("x")), pname("T"), Nil, pname("Int")))
  }

  test("unknown name before class") {
    val code = "x class A"
    runTestAssert[Stat](code)(
      Defn.Class(List(Mod.SoftUnknown("x")), pname("A"), Nil, EmptyCtor(), tplNoBody()),
    )
  }

  test("unknown name before trait") {
    val code = "x trait A"
    runTestAssert[Stat](code)(
      Defn.Trait(List(Mod.SoftUnknown("x")), pname("A"), Nil, EmptyCtor(), tplNoBody()),
    )
  }

  test("unknown name before object") {
    val code = "x object A"
    runTestAssert[Stat](code)(Defn.Object(List(Mod.SoftUnknown("x")), tname("A"), tplNoBody()))
  }

  test("unknown name before case class") {
    val code = "x case class A()"
    runTestAssert[Stat](code)(
      Defn.Class(List(Mod.SoftUnknown("x"), Mod.Case()), pname("A"), Nil, ctorp(), tplNoBody()),
    )
  }

  test("unknown name before enum") {
    val code = "x enum E { case A }"
    runTestAssert[Stat](code)(Defn.Enum(
      List(Mod.SoftUnknown("x")),
      pname("E"),
      Nil,
      EmptyCtor(),
      tpl(Defn.EnumCase(Nil, tname("A"), Nil, EmptyCtor(), Nil)),
    ))
  }

  test("unknown name before given") {
    val code = "x given A = a"
    runTestAssert[Stat](code)(
      Defn.GivenAlias(List(Mod.SoftUnknown("x")), anon, Nil, Nil, pname("A"), tname("a")),
    )
  }

  test("unknown name, then opaque, before type") {
    val code = "x opaque type T = Int"
    runTestAssert[Stat](code)(
      Defn.Type(List(Mod.SoftUnknown("x"), Mod.Opaque()), pname("T"), Nil, pname("Int")),
    )
  }

  test("unknown name before a local def") {
    val code = "{ x def f = 1; f }"
    val layout =
      """|{
         |  x def f = 1
         |  f
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(
      blk(Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)), tname("f")),
    )
  }

  test("unknown name before def in an object") {
    val code = "object O { x def f = 1 }"
    runTestAssert[Stat](code)(Defn.Object(
      Nil,
      tname("O"),
      tpl(Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1))),
    ))
  }

  test("unknown name before def in an enum body") {
    val code = "enum E { case A; x def f = 1 }"
    val layout =
      """|enum E {
         |  case A
         |  x def f = 1
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(Defn.Enum(
      Nil,
      pname("E"),
      Nil,
      EmptyCtor(),
      tpl(
        Defn.EnumCase(Nil, tname("A"), Nil, EmptyCtor(), Nil),
        Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)),
      ),
    ))
  }

  test("unknown name before def in a package body") {
    val code = "package p { x def f = 1 }"
    val layout =
      """|package p
         |x def f = 1""".stripMargin
    runTestAssert[Source](code, layout)(Source(List(
      Pkg(tname("p"), List(Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)))),
    )))
  }

  test("unknown name on its own line before def in a block") {
    val code =
      """|{
         |  x
         |  def f = 1
         |}""".stripMargin
    runTestAssert[Stat](code)(blk(tname("x"), defF))
  }

  test("unknown name before a local def, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "{ x def f = 1; f }"
    val layout =
      """|{
         |  x def f = 1
         |  f
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(
      blk(Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)), tname("f")),
    )
  }

  test("unknown name before def in an object, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object O { x def f = 1 }"
    runTestAssert[Stat](code)(Defn.Object(
      Nil,
      tname("O"),
      tpl(Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1))),
    ))
  }

  test("name, given, name, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "foo given x"
    runTestAssert[Stat](code)(tinfix(tname("foo"), tname("given"), tname("x")))
  }

  test("unknown name before def in an object, scala212") {
    implicit val dialect: Dialect = dialects.Scala212
    val code = "object O { x def f = 1 }"
    runTestAssert[Stat](code)(Defn.Object(
      Nil,
      tname("O"),
      tpl(Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1))),
    ))
  }

  test("one-line match with literal patterns") {
    val code = "x match { case 1 => foo case 2 => bar }"
    val layout =
      """|x match {
         |  case 1 => foo
         |  case 2 => bar
         |}""".stripMargin
    val tree = tmatch(tname("x"), Case(int(1), None, tname("foo")), Case(int(2), None, tname("bar")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("three names") {
    val code = "a b c"
    runTestAssert[Stat](code)(tinfix(tname("a"), tname("b"), tname("c")))
  }

  test("two names") {
    val code = "a b"
    runTestAssert[Stat](code)(tpostfix(tname("a"), "b"))
  }

  test("backquoted name before def") {
    val code = "`x` def f = 1"
    runTestError[Stat](code, "`;` expected but `def` found")
  }

  test("inline, then an unknown name, before def") {
    val code = "inline x def f = 1"
    runTestAssert[Stat](code)(
      Defn.Def(List(Mod.Inline(), Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)),
    )
  }

  test("open, then an unknown name, before class") {
    val code = "open x class A"
    runTestAssert[Stat](code)(
      Defn.Class(List(Mod.Open(), Mod.SoftUnknown("x")), pname("A"), Nil, EmptyCtor(), tplNoBody()),
    )
  }

  test("transparent inline, then an unknown name, before def") {
    val code = "transparent inline x def f = 1"
    runTestAssert[Stat](code)(Defn.Def(
      List(Mod.Transparent(), Mod.Inline(), Mod.SoftUnknown("x")),
      tname("f"),
      Nil,
      Nil,
      None,
      int(1),
    ))
  }

  test("inline, a name, then match") {
    val code = "inline x match { case _ => 1 }"
    val layout =
      """|inline x match {
         |  case _ => 1
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(
      tmatch(Mod.Inline())(tname("x"), Case(Pat.Wildcard(), None, int(1))),
    )
  }

  test("implicit, then an unknown name, before a local def") {
    val code = "{ implicit x def f = 1; f }"
    val layout =
      """|{
         |  implicit x def f = 1
         |  f
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(blk(
      Defn.Def(List(Mod.Implicit(), Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)),
      tname("f"),
    ))
  }

  test("implicit, a name and an arrow in a block") {
    val code = "{ implicit x => x }"
    val layout =
      """|{
         |  implicit x => x
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(blk(tfunc(tparam(List(Mod.Implicit()), "x"))(tname("x"))))
  }

  test("unknown names before a local class and a local type") {
    val code = "{ x class A; x type T = Int }"
    val layout =
      """|{
         |  x class A
         |  x type T = Int
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(blk(
      Defn.Class(List(Mod.SoftUnknown("x")), pname("A"), Nil, EmptyCtor(), tplNoBody()),
      Defn.Type(List(Mod.SoftUnknown("x")), pname("T"), Nil, pname("Int")),
    ))
  }

  test("end val and end given at the end of their lines") {
    val code =
      """|object O {
         |  val a =
         |    1
         |  end val
         |  given A =
         |    a
         |  end given
         |  def f = 1
         |}""".stripMargin
    val layout =
      """|object O {
         |  val a = 1
         |  end val
         |  given A = a
         |  end given
         |  def f = 1
         |}""".stripMargin
    val tree = Defn.Object(
      Nil,
      tname("O"),
      tpl(
        Defn.Val(Nil, List(patvar("a")), None, int(1)),
        Term.EndMarker(tname("val")),
        Defn.GivenAlias(Nil, anon, Nil, Nil, pname("A"), tname("a")),
        Term.EndMarker(tname("given")),
        defF,
      ),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("unknown name before def in an extension body") {
    val code = "extension (a: A) x def f = 1"
    runTestAssert[Stat](code)(Defn.ExtensionGroup(
      Nil,
      List(List(tparam("a", "A"))),
      Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)),
    ))
  }

  test("unknown name before defs in an indented extension body") {
    val code =
      """|extension (a: A)
         |  x def f = 1
         |  def g = 2
         |""".stripMargin
    val layout =
      """|extension (a: A) {
         |  x def f = 1
         |  def g = 2
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(Defn.ExtensionGroup(
      Nil,
      List(List(tparam("a", "A"))),
      blk(
        Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)),
        Defn.Def(Nil, tname("g"), Nil, Nil, None, int(2)),
      ),
    ))
  }

  test("annotation, then an unknown name, before def") {
    val code = "@ann x def f = 1"
    runTestAssert[Stat](code)(Defn.Def(
      List(Mod.Annot(init(pname("ann"))), Mod.SoftUnknown("x")),
      tname("f"),
      Nil,
      Nil,
      None,
      int(1),
    ))
  }

  test("annotation before def") {
    val code = "@deprecated def f = 1"
    runTestAssert[Stat](code)(
      Defn.Def(List(Mod.Annot(init(pname("deprecated")))), tname("f"), Nil, Nil, None, int(1)),
    )
  }

  test("annotation, then private, before def") {
    val code = "@ann private def f = 1"
    val mods = List(Mod.Annot(init(pname("ann"))), Mod.Private(anon))
    runTestAssert[Stat](code)(Defn.Def(mods, tname("f"), Nil, Nil, None, int(1)))
  }

  test("class name, private, then a parameter clause") {
    val code = "class A private (x: Int)"
    val ctor = Ctor
      .Primary(List(Mod.Private(anon)), anon, List(Term.ParamClause(List(tparam("x", pname("Int"))))))
    runTestAssert[Stat](code)(Defn.Class(Nil, pname("A"), Nil, ctor, tplNoBody()))
  }

  test("unknown name, then private, before def") {
    val code = "x private def f = 1"
    runTestAssert[Stat](code)(
      Defn.Def(List(Mod.SoftUnknown("x"), Mod.Private(anon)), tname("f"), Nil, Nil, None, int(1)),
    )
  }

  test("unknown name, then final, before class") {
    val code = "x final class A"
    runTestAssert[Stat](code)(
      Defn.Class(List(Mod.SoftUnknown("x"), Mod.Final()), pname("A"), Nil, EmptyCtor(), tplNoBody()),
    )
  }

  test("unknown name, then lazy, before a local val") {
    val code = "{ x lazy val a = 1; a }"
    val layout =
      """|{
         |  x lazy val a = 1
         |  a
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(blk(
      Defn.Val(List(Mod.SoftUnknown("x"), Mod.Lazy()), List(patvar("a")), None, int(1)),
      tname("a"),
    ))
  }

  test("unknown name before def in a given body after with") {
    val code =
      """|given Foo with
         |  x def f = 1
         |""".stripMargin
    runTestAssert[Stat](code, "given Foo with { x def f = 1 }")(Defn.Given(
      Nil,
      anon,
      None,
      tpl(
        List(init(pname("Foo"))),
        List(Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1))),
      ),
    ))
  }

  test("unknown name before def in a class body after with") {
    val code =
      """|class C extends A with
         |  x def f = 1
         |""".stripMargin
    runTestError[Stat](code, "`identifier` expected but `indent` found")
  }

  test("def in a class body after with") {
    val code =
      """|class C extends A with
         |  def f = 1
         |""".stripMargin
    runTestError[Stat](code, "`identifier` expected but `indent` found")
  }

  test("unknown name, then lazy, before a local val, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "{ x lazy val a = 1; a }"
    val layout =
      """|{
         |  x lazy val a = 1
         |  a
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(blk(
      Defn.Val(List(Mod.SoftUnknown("x"), Mod.Lazy()), List(patvar("a")), None, int(1)),
      tname("a"),
    ))
  }

  test("unknown name before class at the top level, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "x class A"
    runTestAssert[Source](code)(Source(
      List(Defn.Class(List(Mod.SoftUnknown("x")), pname("A"), Nil, EmptyCtor(), tplNoBody())),
    ))
  }

  test("unknown name before class after a class, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code =
      """|class B
         |x class A
         |""".stripMargin
    runTestAssert[Source](code)(Source(List(
      Defn.Class(Nil, pname("B"), Nil, EmptyCtor(), tplNoBody()),
      Defn.Class(List(Mod.SoftUnknown("x")), pname("A"), Nil, EmptyCtor(), tplNoBody()),
    )))
  }

  test("private and an unknown name, then def on the next line") {
    val code =
      """|object O {
         |  private x
         |  def f = 1
         |}""".stripMargin
    runTestAssert[Stat](code, "object O { private x def f = 1 }")(Defn.Object(
      Nil,
      tname("O"),
      tpl(Defn.Def(List(Mod.Private(anon), Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1))),
    ))
  }

  test("annotation and an unknown name, then def on the next line") {
    val code =
      """|object O {
         |  @ann x
         |  def f = 1
         |}""".stripMargin
    runTestAssert[Stat](code, "object O { @ann x def f = 1 }")(Defn.Object(
      Nil,
      tname("O"),
      tpl(Defn.Def(
        List(Mod.Annot(init(pname("ann"))), Mod.SoftUnknown("x")),
        tname("f"),
        Nil,
        Nil,
        None,
        int(1),
      )),
    ))
  }

  test("number and a name at a line end, then an unknown name before def") {
    val code =
      """|{
         |  val d = 5 seconds
         |  x def f = 1
         |}""".stripMargin
    val layout =
      """|{
         |  val d = 5 seconds
         |
         |  x def f = 1
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(blk(
      Defn.Val(Nil, List(patvar("d")), None, tpostfix(int(5), "seconds")),
      Defn.Def(List(Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1)),
    ))
  }

  test("unknown name before an enum case") {
    val code = "enum E { case A; x case B }"
    val layout =
      """|enum E {
         |  case A
         |  x case B
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(Defn.Enum(
      Nil,
      pname("E"),
      Nil,
      EmptyCtor(),
      tpl(
        Defn.EnumCase(Nil, tname("A"), Nil, EmptyCtor(), Nil),
        Defn.EnumCase(List(Mod.SoftUnknown("x")), tname("B"), Nil, EmptyCtor(), Nil),
      ),
    ))
  }

  test("one-line match with name patterns") {
    val code = "x match { case a => foo case b => bar }"
    val layout =
      """|x match {
         |  case a => foo
         |  case b => bar
         |}""".stripMargin
    val tree =
      tmatch(tname("x"), Case(patvar("a"), None, tname("foo")), Case(patvar("b"), None, tname("bar")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("one-line match with erased at the end of a case body") {
    val code = "x match { case 1 => erased case y => y }"
    val layout =
      """|x match {
         |  case 1 => erased
         |  case y => y
         |}""".stripMargin
    val tree =
      tmatch(tname("x"), Case(int(1), None, tname("erased")), Case(patvar("y"), None, tname("y")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("one-line match with open at the end of a case body") {
    val code = "x match { case 1 => open case y => y }"
    val layout =
      """|x match {
         |  case 1 => open
         |  case y => y
         |}""".stripMargin
    val tree =
      tmatch(tname("x"), Case(int(1), None, tname("open")), Case(patvar("y"), None, tname("y")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("one-line match with infix at the end of a case body") {
    val code = "x match { case 1 => infix case y => y }"
    val layout =
      """|x match {
         |  case 1 => infix
         |  case y => y
         |}""".stripMargin
    val tree =
      tmatch(tname("x"), Case(int(1), None, tname("infix")), Case(patvar("y"), None, tname("y")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("one-line match with inline at the end of a case body") {
    val code = "x match { case 1 => inline case y => y }"
    val layout =
      """|x match {
         |  case 1 => inline
         |  case y => y
         |}""".stripMargin
    val tree =
      tmatch(tname("x"), Case(int(1), None, tname("inline")), Case(patvar("y"), None, tname("y")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("one-line match with tracked at the end of a case body, scala3future") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "x match { case 1 => tracked case y => y }"
    val layout =
      """|x match {
         |  case 1 => tracked
         |  case y => y
         |}""".stripMargin
    val tree =
      tmatch(tname("x"), Case(int(1), None, tname("tracked")), Case(patvar("y"), None, tname("y")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("braceless match with open at the end of a case line") {
    val code =
      """|x match
         |  case 1 => open
         |  case Some(y) => y
         |""".stripMargin
    val layout =
      """|x match {
         |  case 1 => open
         |  case Some(y) => y
         |}""".stripMargin
    val tree = tmatch(
      tname("x"),
      Case(int(1), None, tname("open")),
      Case(Pat.Extract(tname("Some"), List(patvar("y"))), None, tname("y")),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("braceless match with erased at the end of a case line") {
    val code =
      """|x match
         |  case 1 => erased
         |  case Some(y) => y
         |""".stripMargin
    val layout =
      """|x match {
         |  case 1 => erased
         |  case Some(y) => y
         |}""".stripMargin
    val tree = tmatch(
      tname("x"),
      Case(int(1), None, tname("erased")),
      Case(Pat.Extract(tname("Some"), List(patvar("y"))), None, tname("y")),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("one-line match with erased at the end of a case body, then a wildcard") {
    val code = "x match { case 1 => erased case _ => 0 }"
    val layout =
      """|x match {
         |  case 1 => erased
         |  case _ => 0
         |}""".stripMargin
    val tree =
      tmatch(tname("x"), Case(int(1), None, tname("erased")), Case(Pat.Wildcard(), None, int(0)))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("match with erased as a case body on its own line") {
    val code =
      """|x match {
         |  case 1 =>
         |    erased
         |  case y => y
         |}""".stripMargin
    val layout =
      """|x match {
         |  case 1 => erased
         |  case y => y
         |}""".stripMargin
    val tree =
      tmatch(tname("x"), Case(int(1), None, tname("erased")), Case(patvar("y"), None, tname("y")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("one-line match with return open at the end of a case body, then a wildcard") {
    val code = "x match { case 1 => return open case _ => 0 }"
    val layout =
      """|x match {
         |  case 1 =>
         |    return open
         |  case _ =>
         |    0
         |}""".stripMargin
    val tree = tmatch(
      tname("x"),
      Case(int(1), None, Term.Return(tname("open"))),
      Case(Pat.Wildcard(), None, int(0)),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("one-line match with return open at the end of a case body") {
    val code = "x match { case 1 => return open case y => y }"
    val layout =
      """|x match {
         |  case 1 =>
         |    return open
         |  case y =>
         |    y
         |}""".stripMargin
    val tree = tmatch(
      tname("x"),
      Case(int(1), None, Term.Return(tname("open"))),
      Case(patvar("y"), None, tname("y")),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("one-line match with into at the end of a case body") {
    val code = "x match { case 1 => into case y => y }"
    val layout =
      """|x match {
         |  case 1 => into
         |  case y => y
         |}""".stripMargin
    val tree =
      tmatch(tname("x"), Case(int(1), None, tname("into")), Case(patvar("y"), None, tname("y")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("one-line partial function with erased at the end of a case body") {
    val code = "f { case 1 => erased case y => y }"
    val layout =
      """|f {
         |  case 1 => erased
         |  case y => y
         |}""".stripMargin
    val cases = List(Case(int(1), None, tname("erased")), Case(patvar("y"), None, tname("y")))
    runTestAssert[Stat](code, layout)(tapply(tname("f"), Term.PartialFunction(cases)))
  }

  test("braceless match with a leading infix operator before erased at the end of a case body") {
    val code =
      """|x match
         |  case 1 =>
         |    a
         |    + erased
         |  case y => y
         |""".stripMargin
    val layout =
      """|x match {
         |  case 1 =>
         |    a + erased
         |  case y =>
         |    y
         |}""".stripMargin
    val body = tinfix(tname("a"), tname("+"), tname("erased"))
    val tree = tmatch(tname("x"), Case(int(1), None, body), Case(patvar("y"), None, tname("y")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("braceless enum with erased as a method body on its own line") {
    val code =
      """|enum E:
         |  case A
         |  def f =
         |    erased
         |  case B
         |""".stripMargin
    val layout =
      """|enum E {
         |  case A
         |  def f = erased
         |  case B
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(Defn.Enum(
      Nil,
      pname("E"),
      Nil,
      EmptyCtor(),
      tpl(
        Defn.EnumCase(Nil, tname("A"), Nil, EmptyCtor(), Nil),
        Defn.Def(Nil, tname("f"), Nil, Nil, None, tname("erased")),
        Defn.EnumCase(Nil, tname("B"), Nil, EmptyCtor(), Nil),
      ),
    ))
  }

  test("name, extension, parenthesized name") {
    val code = "foo extension (bar)"
    runTestAssert[Stat](code, "foo extension bar")(
      tinfix(tname("foo"), tname("extension"), tname("bar")),
    )
  }

  test("unknown name, then inline, then def on the next line") {
    val code =
      """|{
         |  x inline
         |  def f = 1
         |}""".stripMargin
    val layout =
      """|{
         |  x inline
         |
         |  def f = 1
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(blk(tpostfix(tname("x"), "inline"), defF))
  }

  test("open and an unknown name, then class on the next line") {
    val code =
      """|object O {
         |  open x
         |  class A
         |}""".stripMargin
    val layout =
      """|object O {
         |  open x
         |
         |  class A
         |}""".stripMargin
    val tree = Defn.Object(
      Nil,
      tname("O"),
      tpl(tpostfix(tname("open"), "x"), Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tplNoBody())),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("inline and an unknown name, then def on the next line") {
    val code =
      """|object O {
         |  inline x
         |  def f = 1
         |}""".stripMargin
    runTestAssert[Stat](code, "object O { inline x def f = 1 }")(Defn.Object(
      Nil,
      tname("O"),
      tpl(Defn.Def(List(Mod.Inline(), Mod.SoftUnknown("x")), tname("f"), Nil, Nil, None, int(1))),
    ))
  }

  test("inline before def, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object O { inline def f = 1 }"
    runTestAssert[Stat](code)(Defn.Object(
      Nil,
      tname("O"),
      tpl(Defn.Def(List(Mod.SoftUnknown("inline")), tname("f"), Nil, Nil, None, int(1))),
    ))
  }

  test("open before class, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object O { open class A }"
    runTestAssert[Stat](code)(Defn.Object(
      Nil,
      tname("O"),
      tpl(Defn.Class(List(Mod.SoftUnknown("open")), pname("A"), Nil, EmptyCtor(), tplNoBody())),
    ))
  }

  test("number and a name at a line end, then an unknown name, then def on the next line") {
    val code =
      """|{
         |  val d = 5 seconds
         |  x
         |  def f = 1
         |}""".stripMargin
    val layout =
      """|{
         |  val d = 5 seconds x
         |  def f = 1
         |}""".stripMargin
    val tree =
      blk(Defn.Val(Nil, List(patvar("d")), None, tinfix(int(5), tname("seconds"), tname("x"))), defF)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("inline on its own line before def") {
    val code =
      """|{
         |  inline
         |  def f = 1
         |}""".stripMargin
    val layout =
      """|{
         |  inline def f = 1
         |}""".stripMargin
    runTestAssert[Stat](code, layout)(blk(
      Defn.Def(List(Mod.Inline()), tname("f"), Nil, Nil, None, int(1)),
    ))
  }

  test("trailing operator, then an operand line, then def") {
    val code =
      """|{
         |  val t = a +
         |    b
         |  def f = 1
         |}""".stripMargin
    val layout =
      """|{
         |  val t = a + b
         |  def f = 1
         |}""".stripMargin
    val tree =
      blk(Defn.Val(Nil, List(patvar("t")), None, tinfix(tname("a"), tname("+"), tname("b"))), defF)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("leading operator line, then def") {
    val code =
      """|{
         |  val t = a
         |    + b
         |  def f = 1
         |}""".stripMargin
    val layout =
      """|{
         |  val t = a + b
         |  def f = 1
         |}""".stripMargin
    val tree =
      blk(Defn.Val(Nil, List(patvar("t")), None, tinfix(tname("a"), tname("+"), tname("b"))), defF)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("return with a name, then def") {
    val code =
      """|{
         |  if (done) return result
         |  def g = 1
         |}""".stripMargin
    val tree = blk(
      tif(tname("done"), Term.Return(tname("result"))),
      Defn.Def(Nil, tname("g"), Nil, Nil, None, int(1)),
    )
    runTestAssert[Stat](code)(tree)
  }

  test("with at a line end, then a parent line, then def") {
    val code =
      """|object O {
         |  class C extends A with
         |    B
         |  def f = 1
         |}""".stripMargin
    val layout =
      """|object O {
         |  class C extends A with B
         |  def f = 1
         |}""".stripMargin
    val cls = Defn
      .Class(Nil, pname("C"), Nil, EmptyCtor(), tplNoBody(init(pname("A")), init(pname("B"))))
    runTestAssert[Stat](code, layout)(Defn.Object(Nil, tname("O"), tpl(cls, defF)))
  }

  test("unknown name before a def parameter") {
    val code = "def f(x a: A) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("f"),
      Nil,
      List(List(tparam(List(Mod.SoftUnknown("x")), "a", "A"))),
      None,
      int(1),
    ))
  }

  test("unknown name before a later def parameter") {
    val code = "def f(a: A, x b: B) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("f"),
      Nil,
      List(List(tparam("a", "A"), tparam(List(Mod.SoftUnknown("x")), "b", "B"))),
      None,
      int(1),
    ))
  }

  test("unknown name before a using parameter") {
    val code = "def f(using x a: A) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("f"),
      Nil,
      List(List(tparam(List(Mod.Using(), Mod.SoftUnknown("x")), "a", "A"))),
      None,
      int(1),
    ))
  }

  test("unknown name before a val class parameter") {
    val code = "class C(x val a: A)"
    runTestAssert[Stat](code)(Defn.Class(
      Nil,
      pname("C"),
      Nil,
      ctorp(tparam(List(Mod.SoftUnknown("x"), Mod.ValParam()), "a", "A")),
      tplNoBody(),
    ))
  }

  test("unknown name before a class parameter") {
    val code = "class C(x a: A)"
    runTestAssert[Stat](code)(
      Defn
        .Class(Nil, pname("C"), Nil, ctorp(tparam(List(Mod.SoftUnknown("x")), "a", "A")), tplNoBody()),
    )
  }

  test("annotation, then an unknown name, before a def parameter") {
    val code = "def f(@ann x a: A) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("f"),
      Nil,
      List(List(tparam(List(Mod.Annot(init(pname("ann"))), Mod.SoftUnknown("x")), "a", "A"))),
      None,
      int(1),
    ))
  }

  test("implicit, then an unknown name, before a def parameter") {
    val code = "def f(implicit x a: A) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("f"),
      Nil,
      List(List(tparam(List(Mod.Implicit(), Mod.SoftUnknown("x")), "a", "A"))),
      None,
      int(1),
    ))
  }

  test("using, then three names in a parameter clause") {
    val code = "def f(using A Or B) = 1"
    val param = Term.Param(List(Mod.Using()), anon, Some(pinfix(pname("A"), "Or", pname("B"))), None)
    runTestAssert[Stat](code)(Defn.Def(Nil, tname("f"), Nil, List(List(param)), None, int(1)))
  }

  test("unknown name before a using parameter of a given") {
    val code = "given foo(using x a: A): B = b"
    runTestAssert[Stat](code)(Defn.GivenAlias(
      Nil,
      tname("foo"),
      Nil,
      List(List(tparam(List(Mod.Using(), Mod.SoftUnknown("x")), "a", "A"))),
      pname("B"),
      tname("b"),
    ))
  }

  test("unknown name before an extension parameter") {
    val code = "extension (x a: A) def g = 1"
    runTestAssert[Stat](code)(Defn.ExtensionGroup(
      Nil,
      List(List(tparam(List(Mod.SoftUnknown("x")), "a", "A"))),
      Defn.Def(Nil, tname("g"), Nil, Nil, None, int(1)),
    ))
  }

  test("two def parameters") {
    val code = "def f(x: A, y: B) = 1"
    val params = List(tparam("x", pname("A")), tparam("y", pname("B")))
    runTestAssert[Stat](code)(Defn.Def(Nil, tname("f"), Nil, List(params), None, int(1)))
  }

  test("unknown name before a parameter of a given with an arrow") {
    val code = "given (x a: A) => B = b"
    runTestAssert[Stat](code)(Defn.GivenAlias(
      Nil,
      anon,
      Nil,
      List(List(tparam(List(Mod.SoftUnknown("x")), "a", "A"))),
      pname("B"),
      tname("b"),
    ))
  }

  test("private, then an unknown name, before a val class parameter") {
    val code = "class C(private x val a: A)"
    runTestAssert[Stat](code)(Defn.Class(
      Nil,
      pname("C"),
      Nil,
      ctorp(tparam(List(Mod.Private(anon), Mod.SoftUnknown("x"), Mod.ValParam()), "a", "A")),
      tplNoBody(),
    ))
  }

  test("unknown name before a def parameter, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "def f(x a: A) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("f"),
      Nil,
      List(List(tparam(List(Mod.SoftUnknown("x")), "a", "A"))),
      None,
      int(1),
    ))
  }

  test("using before a def parameter, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "def f(using a: A) = 1"
    val param = tparam(List(Mod.SoftUnknown("using")), "a", "A")
    runTestAssert[Stat](code)(Defn.Def(Nil, tname("f"), Nil, List(List(param)), None, int(1)))
  }

  test("annotated def parameter") {
    val code = "def f(@deprecated x: Int) = 1"
    val param = tparam(List(Mod.Annot(init(pname("deprecated")))), "x", pname("Int"))
    runTestAssert[Stat](code)(Defn.Def(Nil, tname("f"), Nil, List(List(param)), None, int(1)))
  }

  test("unknown name, then private, before a val class parameter") {
    val code = "class C(x private val a: A)"
    runTestAssert[Stat](code)(Defn.Class(
      Nil,
      pname("C"),
      Nil,
      ctorp(tparam(List(Mod.SoftUnknown("x"), Mod.Private(anon), Mod.ValParam()), "a", "A")),
      tplNoBody(),
    ))
  }

  test("inline, then an unknown name, before a def parameter") {
    val code = "def f(inline x a: A) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("f"),
      Nil,
      List(List(tparam(List(Mod.Inline(), Mod.SoftUnknown("x")), "a", "A"))),
      None,
      int(1),
    ))
  }

  test("unknown name, then erased, before a def parameter") {
    val code = "def f(x erased a: A) = 1"
    runTestAssert[Stat](code)(Defn.Def(
      Nil,
      tname("f"),
      Nil,
      List(List(tparam(List(Mod.SoftUnknown("x"), Mod.Erased()), "a", "A"))),
      None,
      int(1),
    ))
  }

  test("constructor annotation, then an unknown name before a val parameter") {
    val code = "class C @ann (x val a: A)"
    runTestAssert[Stat](code)(Defn.Class(
      Nil,
      pname("C"),
      Nil,
      ctorp(
        Mod.Annot(init(pname("ann"))),
      )(tparam(List(Mod.SoftUnknown("x"), Mod.ValParam()), "a", "A")),
      tplNoBody(),
    ))
  }

  test("constructor annotation, then parens holding two names and a type") {
    val code = "class C @ann (x a: A)"
    val arg = Term.Ascribe(tpostfix(tname("x"), "a"), pname("A"))
    val annot = Mod.Annot(Init(pname("ann"), anon, List(Term.ArgClause(List(arg)))))
    val tree = Defn.Class(Nil, pname("C"), Nil, EmptyCtor(List(annot)), tplNoBody())
    runTestAssert[Stat](code, "class C @ann(x a: A)")(tree)
  }

  test("constructor annotation, then tracked before a val parameter, scala3future") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "class C @ann (tracked val a: A)"
    runTestAssert[Stat](code)(Defn.Class(
      Nil,
      pname("C"),
      Nil,
      ctorp(Mod.Annot(init(pname("ann"))))(tparam(List(Mod.Tracked(), Mod.ValParam()), "a", "A")),
      tplNoBody(),
    ))
  }

  test("unknown name before a backquoted def parameter") {
    val code = "def f(x `a`: A) = 1"
    runTestAssert[Stat](code, "def f(x a: A) = 1")(Defn.Def(
      Nil,
      tname("f"),
      Nil,
      List(List(tparam(List(Mod.SoftUnknown("x")), "a", "A"))),
      None,
      int(1),
    ))
  }

  test("tracked before a val class parameter") {
    val code = "class C(tracked val a: A)"
    runTestAssert[Stat](code)(Defn.Class(
      Nil,
      pname("C"),
      Nil,
      ctorp(tparam(List(Mod.SoftUnknown("tracked"), Mod.ValParam()), "a", "A")),
      tplNoBody(),
    ))
  }

  test("unknown name in the modifier entry point") {
    val code = "x"
    runTestAssert[Mod](code)(Mod.SoftUnknown("x"))
  }

  test("opaque in the modifier entry point, scala3future") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "opaque"
    runTestAssert[Mod](code)(Mod.Opaque())
  }

  test("backquoted name in the modifier entry point") {
    val code = "`x`"
    runTestError[Mod](code, "modifier expected but identifier found")
  }

  test("valparam in the modifier entry point") {
    val code = "valparam"
    runTestAssert[Mod](code)(Mod.SoftUnknown("valparam"))
  }

  test("into in the modifier entry point, scala3future") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "into"
    runTestAssert[Mod](code)(Mod.Into())
  }

  test("tracked in the modifier entry point, scala3future") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "tracked"
    runTestAssert[Mod](code)(Mod.Tracked())
  }

  test("using in the modifier entry point") {
    val code = "using"
    runTestAssert[Mod](code)(Mod.Using())
  }

  private val soft = new SoftKeywords(dialects.Scala3Future)

  private val softMods = List[Mod.Soft](
    Mod.Open(),
    Mod.Infix(),
    Mod.Inline(),
    Mod.Opaque(),
    Mod.Transparent(),
    Mod.Erased(),
    Mod.Tracked(),
    Mod.Into(),
    Mod.Using(),
  )

  softMods.foreach(softMod =>
    test(s"Mod.Soft.kw: `${softMod.kw}`") {
      val expectedkw = softMod.productPrefix.stripPrefix("Mod.").toLowerCase
      assertEquals(softMod.kw, expectedkw)
      val parsedMod = soft.asKwMod(expectedkw)
      assertNotEquals(parsedMod, null)
      assertEquals(parsedMod.name, expectedkw)
      assertEquals(parsedMod.mod().productPrefix, softMod.productPrefix)
    },
  )

  test("tracked modifier for val param of class") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = """|class Vec(tracked val size: Int)""".stripMargin
    val tree = Defn.Class(
      Nil,
      Type.Name("Vec"),
      Nil,
      ctorp(Term.Param(
        List(Mod.Tracked(), Mod.ValParam()),
        Term.Name("size"),
        Some(Type.Name("Int")),
        None,
      )),
      tplNoBody(),
    )
    runTestAssert[Stat](code)(tree)
  }

  test("tracked modifier for non-val param of class") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = """|class Vec(tracked size: Int)""".stripMargin
    runTestError[Stat](code, "tracked")
  }

  test("tracked modifier for a def parameter") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = """|def foo(tracked x: Int) = x""".stripMargin
    runTestError[Stat](code, "tracked")
  }

  test("tracked modifier for a def") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = """|tracked def foo(x: Int) = x""".stripMargin
    val tree = Defn
      .Def(List(Mod.Tracked()), tname("foo"), Nil, List(List(tparam("x", "Int"))), None, tname("x"))
    runTestAssert[Stat](code)(tree)
  }

}
