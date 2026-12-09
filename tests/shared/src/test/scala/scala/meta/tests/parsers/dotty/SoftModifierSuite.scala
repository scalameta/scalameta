package scala.meta.tests.parsers.dotty

import scala.meta.*
import scala.meta.internal.parsers.SoftKeywords

class SoftModifierSuite extends BaseDottySuite {

  private val defF = Defn.Def(Nil, tname("f"), Nil, Nil, None, int(1))

  test("unknown name before def") {
    val code = "x def f = 1"
    runTestError[Stat](code, "`;` expected but `def` found")
  }

  test("two unknown names before def") {
    val code = "x y def f = 1"
    runTestError[Stat](code, "`;` expected but `def` found")
  }

  test("private, then an unknown name, before def") {
    val code = "private x def f = 1"
    runTestError[Stat](code, "expected start of definition")
  }

  test("unknown name, then inline, before def") {
    val code = "x inline def f = 1"
    runTestError[Stat](code, "`;` expected but `def` found")
  }

  test("unknown name before val") {
    val code = "x val a = 1"
    runTestError[Stat](code, "`;` expected but `val` found")
  }

  test("unknown name before var") {
    val code = "x var a = 1"
    runTestError[Stat](code, "`;` expected but `var` found")
  }

  test("unknown name before type") {
    val code = "x type T = Int"
    runTestError[Stat](code, "`;` expected but `type` found")
  }

  test("unknown name before class") {
    val code = "x class A"
    runTestError[Stat](code, "`;` expected but `class` found")
  }

  test("unknown name before trait") {
    val code = "x trait A"
    runTestError[Stat](code, "`;` expected but `trait` found")
  }

  test("unknown name before object") {
    val code = "x object A"
    runTestError[Stat](code, "`;` expected but `object` found")
  }

  test("unknown name before case class") {
    val code = "x case class A()"
    runTestError[Stat](code, "`;` expected but `case` found")
  }

  test("unknown name before enum") {
    val code = "x enum E { case A }"
    runTestError[Stat](code, "`;` expected but `enum` found")
  }

  test("unknown name before given") {
    val code = "x given A = a"
    runTestError[Stat](code, "`;` expected but `given` found")
  }

  test("unknown name, then opaque, before type") {
    val code = "x opaque type T = Int"
    runTestError[Stat](code, "`;` expected but `type` found")
  }

  test("unknown name before a local def") {
    val code = "{ x def f = 1; f }"
    runTestError[Stat](code, "`}` expected but `def` found")
  }

  test("unknown name before def in an object") {
    val code = "object O { x def f = 1 }"
    runTestError[Stat](code, "`;` expected but `def` found")
  }

  test("unknown name before def in an enum body") {
    val code = "enum E { case A; x def f = 1 }"
    runTestError[Stat](code, "`;` expected but `def` found")
  }

  test("unknown name before def in a package body") {
    val code = "package p { x def f = 1 }"
    runTestError[Source](code, "illegal start of definition `identifier`")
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
    runTestError[Stat](code, "`}` expected but `def` found")
  }

  test("unknown name before def in an object, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object O { x def f = 1 }"
    runTestError[Stat](code, "`;` expected but `def` found")
  }

  test("name, given, name, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "foo given x"
    runTestAssert[Stat](code)(tinfix(tname("foo"), tname("given"), tname("x")))
  }

  test("unknown name before def in an object, scala212") {
    implicit val dialect: Dialect = dialects.Scala212
    val code = "object O { x def f = 1 }"
    runTestError[Stat](code, "`;` expected but `def` found")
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
    runTestError[Stat](code, "`inline` must be followed by an `if` or a `match`")
  }

  test("open, then an unknown name, before class") {
    val code = "open x class A"
    runTestError[Stat](code, "`;` expected but `class` found")
  }

  test("transparent inline, then an unknown name, before def") {
    val code = "transparent inline x def f = 1"
    runTestError[Stat](code, "expected start of definition")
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
    runTestError[Stat](code, "`=>` expected but `def` found")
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
    runTestError[Stat](code, "`}` expected but `class` found")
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
    runTestError[Stat](code, "Extension without extension method")
  }

  test("unknown name before defs in an indented extension body") {
    val code =
      """|extension (a: A)
         |  x def f = 1
         |  def g = 2
         |""".stripMargin
    runTestError[Stat](code, "`;` expected but `def` found")
  }

  test("annotation, then an unknown name, before def") {
    val code = "@ann x def f = 1"
    runTestError[Stat](code, "expected start of definition")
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
    runTestError[Stat](code, "`;` expected but `private` found")
  }

  test("unknown name, then final, before class") {
    val code = "x final class A"
    runTestError[Stat](code, "`;` expected but `final` found")
  }

  test("unknown name, then lazy, before a local val") {
    val code = "{ x lazy val a = 1; a }"
    runTestError[Stat](code, "`}` expected but `lazy` found")
  }

  test("unknown name before def in a given body after with") {
    val code =
      """|given Foo with
         |  x def f = 1
         |""".stripMargin
    runTestError[Stat](code, "`;` expected but `def` found")
  }

  test("unknown name before def in a class body after with") {
    val code =
      """|class C extends A with
         |  x def f = 1
         |""".stripMargin
    runTestError[Stat](code, "`;` expected but `def` found")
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
    runTestError[Stat](code, "`}` expected but `lazy` found")
  }

  test("unknown name before class at the top level, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "x class A"
    runTestError[Source](code, "illegal start of definition `identifier`")
  }

  test("unknown name before class after a class, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code =
      """|class B
         |x class A
         |""".stripMargin
    runTestError[Source](code, "illegal start of definition `identifier`")
  }

  test("private and an unknown name, then def on the next line") {
    val code =
      """|object O {
         |  private x
         |  def f = 1
         |}""".stripMargin
    runTestError[Stat](code, "expected start of definition")
  }

  test("annotation and an unknown name, then def on the next line") {
    val code =
      """|object O {
         |  @ann x
         |  def f = 1
         |}""".stripMargin
    runTestError[Stat](code, "expected start of definition")
  }

  test("number and a name at a line end, then an unknown name before def") {
    val code =
      """|{
         |  val d = 5 seconds
         |  x def f = 1
         |}""".stripMargin
    runTestError[Stat](code, "`}` expected but `def` found")
  }

  test("unknown name before an enum case") {
    val code = "enum E { case A; x case B }"
    runTestError[Stat](code, "`;` expected but `case` found")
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
    runTestError[Stat](code, "`inline` must be followed by an `if` or a `match`")
  }

  test("inline before def, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object O { inline def f = 1 }"
    runTestError[Stat](code, "`;` expected but `def` found")
  }

  test("open before class, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "object O { open class A }"
    runTestError[Stat](code, "`;` expected but `class` found")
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
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("unknown name before a later def parameter") {
    val code = "def f(a: A, x b: B) = 1"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("unknown name before a using parameter") {
    val code = "def f(using x a: A) = 1"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("unknown name before a val class parameter") {
    val code = "class C(x val a: A)"
    runTestError[Stat](code, "`)` expected but `val` found")
  }

  test("unknown name before a class parameter") {
    val code = "class C(x a: A)"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("annotation, then an unknown name, before a def parameter") {
    val code = "def f(@ann x a: A) = 1"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("implicit, then an unknown name, before a def parameter") {
    val code = "def f(implicit x a: A) = 1"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("using, then three names in a parameter clause") {
    val code = "def f(using A Or B) = 1"
    val param = Term.Param(List(Mod.Using()), anon, Some(pinfix(pname("A"), "Or", pname("B"))), None)
    runTestAssert[Stat](code)(Defn.Def(Nil, tname("f"), Nil, List(List(param)), None, int(1)))
  }

  test("unknown name before a using parameter of a given") {
    val code = "given foo(using x a: A): B = b"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("unknown name before an extension parameter") {
    val code = "extension (x a: A) def g = 1"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("two def parameters") {
    val code = "def f(x: A, y: B) = 1"
    val params = List(tparam("x", pname("A")), tparam("y", pname("B")))
    runTestAssert[Stat](code)(Defn.Def(Nil, tname("f"), Nil, List(params), None, int(1)))
  }

  test("unknown name before a parameter of a given with an arrow") {
    val code = "given (x a: A) => B = b"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("private, then an unknown name, before a val class parameter") {
    val code = "class C(private x val a: A)"
    runTestError[Stat](code, "`val` expected but `identifier` found")
  }

  test("unknown name before a def parameter, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "def f(x a: A) = 1"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("using before a def parameter, scala213") {
    implicit val dialect: Dialect = dialects.Scala213
    val code = "def f(using a: A) = 1"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("annotated def parameter") {
    val code = "def f(@deprecated x: Int) = 1"
    val param = tparam(List(Mod.Annot(init(pname("deprecated")))), "x", pname("Int"))
    runTestAssert[Stat](code)(Defn.Def(Nil, tname("f"), Nil, List(List(param)), None, int(1)))
  }

  test("unknown name, then private, before a val class parameter") {
    val code = "class C(x private val a: A)"
    runTestError[Stat](code, "`)` expected but `private` found")
  }

  test("inline, then an unknown name, before a def parameter") {
    val code = "def f(inline x a: A) = 1"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("unknown name, then erased, before a def parameter") {
    val code = "def f(x erased a: A) = 1"
    runTestError[Stat](code, "`)` expected but `:` found")
  }

  test("constructor annotation, then an unknown name before a val parameter") {
    val code = "class C @ann (x val a: A)"
    runTestError[Stat](code, "`)` expected but `val` found")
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
    runTestError[Stat](code, "`)` expected but `val` found")
  }

  test("unknown name before a backquoted def parameter") {
    val code = "def f(x `a`: A) = 1"
    runTestError[Stat](code, "`identifier` expected but `:` found")
  }

  test("tracked before a val class parameter") {
    val code = "class C(tracked val a: A)"
    runTestError[Stat](code, "`)` expected but `val` found")
  }

  test("unknown name in the modifier entry point") {
    val code = "x"
    runTestError[Mod](code, "modifier expected but identifier found")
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
    runTestError[Mod](code, "modifier expected but identifier found")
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
