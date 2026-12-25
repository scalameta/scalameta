package scala.meta.tests
package parsers

import scala.meta.*

class TemplateSuite extends ParseSuite {

  import Defn.{Class, Object, Trait}

  implicit val dialect: Dialect = dialects.Scala211

  test("trait T") {
    val tree = templStat("trait T")
    assertTree(tree)(Trait(Nil, pname("T"), Nil, ctor, tplNoBody()))
    def testTokens(t: Tree): Unit = {
      interceptMessage[NoSuchElementException]("token 0 out of 0")(t.tokens.head)
      interceptMessage[NoSuchElementException]("token -1 out of 0")(t.tokens.last)
    }
    val traitTree = tree.asInstanceOf[Trait]
    testTokens(traitTree.tparamClause)
    testTokens(traitTree.ctor)
    testTokens(traitTree.templ)
  }

  test("trait T {}")(
    assertTree(templStat("trait T {}"))(Trait(Nil, pname("T"), Nil, EmptyCtor(), EmptyTemplate())),
  )

  test("trait F[T]")(
    assertTree(templStat("trait F[T]"))(Trait(Nil, pname("F"), pparam("T") :: Nil, ctor, tplNoBody())),
  )

  test("trait A extends B")(assertTree(templStat("trait A extends B"))(
    Trait(Nil, pname("A"), Nil, EmptyCtor(), tplNoBody(init("B"))),
  ))

  test("trait Inner <: { val x : Int = 3 }")(
    assertTree(templStat("trait Inner <: { val x : Int = 3 }"))(Trait(
      Nil,
      pname("Inner"),
      Nil,
      EmptyCtor(),
      tpl(Defn.Val(Nil, List(patvar("x")), Some(pname("Int")), int(3))),
    )),
  )

  test("trait A extends { val x: Int } with B")(
    assertTree(templStat("trait A extends { val x: Int = 2 } with B"))(Trait(
      Nil,
      pname("A"),
      Nil,
      EmptyCtor(),
      Template(
        Defn.Val(Nil, List(patvar("x")), Some(pname("Int")), int(2)) :: Nil,
        init("B") :: Nil,
        EmptySelf(),
        Nil,
      ),
    )),
  )

  test("trait A extends { self: B => }")(assertTree(templStat("trait A { self: B => }"))(
    Trait(Nil, pname("A"), Nil, EmptyCtor(), tpl(self("self", "B"))),
  ))

  test("trait T { def x: Int }")(assertTree(templStat("trait T { def x: Int }"))(
    Trait(Nil, pname("T"), Nil, EmptyCtor(), tpl(Decl.Def(Nil, tname("x"), Nil, Nil, pname("Int")))),
  ))

  test("class C")(assertTree(templStat("class C"))(Class(Nil, pname("C"), Nil, ctor, tplNoBody())))

  test("class C[T]")(
    assertTree(templStat("class C[T]"))(Class(Nil, pname("C"), pparam("T") :: Nil, ctor, tplNoBody())),
  )

  test("class A extends B")(assertTree(templStat("class A extends B"))(
    Class(Nil, pname("A"), Nil, EmptyCtor(), tplNoBody(init("B"))),
  ))

  test("class A extends B @foo(a)()")(
    runTestAssert[Stat]("class A extends B @foo(a)()", "class A extends (B @foo(a))()")(Class(
      Nil,
      pname("A"),
      Nil,
      EmptyCtor(),
      tplNoBody(init(Type.Annotate(pname("B"), List(Mod.Annot(init("foo", List(tname("a")))))), Nil)),
    )),
  )

  test("class A @foo(a)()")(runTestAssert[Stat]("class A @foo(a)()", "class A @foo(a) ()")(
    Class(Nil, pname("A"), Nil, ctorp(Mod.Annot(init("foo", List(tname("a")))))(), tplNoBody()),
  ))

  test("class A extends { val x: Int } with B")(
    assertTree(templStat("class A extends { val x: Int = 2 } with B"))(Class(
      Nil,
      pname("A"),
      Nil,
      EmptyCtor(),
      Template(
        Defn.Val(Nil, List(patvar("x")), Some(pname("Int")), int(2)) :: Nil,
        init("B") :: Nil,
        EmptySelf(),
        Nil,
      ),
    )),
  )

  test("class A extends { self: B => }")(assertTree(templStat("class A { self: B => }"))(
    Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(self("self", "B"))),
  ))

  test("class A { this => }")(assertTree(templStat("class A { this => }"))(
    Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(self(Name.This()))),
  ))

  test("class A { _ => }")(assertTree(templStat("class A { this => }"))(
    Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(self(Name.This()))),
  ))

  test("class C { def x: Int }")(assertTree(templStat("class C { def x: Int }"))(
    Class(Nil, pname("C"), Nil, EmptyCtor(), tpl(Decl.Def(Nil, tname("x"), Nil, Nil, pname("Int")))),
  ))

  test("class C(x: Int)")(assertTree(templStat("class C(x: Int)"))(
    Class(Nil, pname("C"), Nil, ctorp(tparam("x", "Int")), tplNoBody()),
  ))

  test("class C private(x: Int)")(assertTree(templStat("class C private(x: Int)"))(
    Class(Nil, pname("C"), Nil, ctorp(Mod.Private(anon))(tparam("x", "Int")), tplNoBody()),
  ))

  test("class C(val x: Int)")(assertTree(templStat("class C(val x: Int)"))(
    Class(Nil, pname("C"), Nil, ctorp(tparam(Mod.ValParam() :: Nil, "x", "Int")), tplNoBody()),
  ))

  test("class C(var x: Int)")(assertTree(templStat("class C(var x: Int)"))(
    Class(Nil, pname("C"), Nil, ctorp(tparam(Mod.VarParam() :: Nil, "x", "Int")), tplNoBody()),
  ))

  test("class C(implicit x: Int)")(assertTree(templStat("class C(implicit x: Int)"))(
    Class(Nil, pname("C"), Nil, ctorp(tparam(Mod.Implicit() :: Nil, "x", "Int")), tplNoBody()),
  ))

  test("class C(override val x: Int)")(assertTree(templStat("class C(override val x: Int)"))(Class(
    Nil,
    pname("C"),
    Nil,
    ctorp(tparam(List(Mod.Override(), Mod.ValParam()), "x", "Int")),
    tplNoBody(),
  )))

  test("case class C(x: Int)(y: => Int)")(
    assertTree(templStat("case class C(x: Int)(y: => Int)"))(Class(
      Mod.Case() :: Nil,
      pname("C"),
      Nil,
      ctorp(tparam("x", "Int") :: Nil, tparam("y", Type.ByName(pname("Int"))) :: Nil),
      tplNoBody(),
    )),
  )

  test("object O")(assertTree(templStat("object O"))(Object(Nil, tname("O"), tplNoBody())))

  test("case object O")(
    assertTree(templStat("case object O"))(Object(Mod.Case() :: Nil, tname("O"), tplNoBody())),
  )

  test("object A extends B")(
    assertTree(templStat("object A extends B"))(Object(Nil, tname("A"), tplNoBody(init("B")))),
  )

  test("object A extends { val x: Int } with B")(
    assertTree(templStat("object A extends { val x: Int = 2 } with B"))(Object(
      Nil,
      tname("A"),
      Template(
        Defn.Val(Nil, List(patvar("x")), Some(pname("Int")), int(2)) :: Nil,
        init("B") :: Nil,
        EmptySelf(),
        Nil,
      ),
    )),
  )

  test("object A extends { self: B => }")(
    assertTree(templStat("object A { self: B => }"))(Object(Nil, tname("A"), tpl(self("self", "B")))),
  )

  test("trait B extends A.type")(runTestAssert[Stat]("trait B extends A.type")(
    Defn.Trait(Nil, pname("B"), Nil, EmptyCtor(), tplNoBody(init(Type.Singleton("A")))),
  ))

  test("#3142: template with anonymous self type") {
    val code = "class foo { _: Int => }"
    val tree = Defn.Class(Nil, pname("foo"), Nil, EmptyCtor(), tpl(self("_", pname("Int"))))
    checkStat(code, code)(tree)
  }

  test("blank-after-template") {
    val code =
      """|
         |trait B extends F
         |  [Int]
         |""".stripMargin
    val code2 =
      """|
         |trait B extends F
         |  [
         |    Int]
         |""".stripMargin
    val code3 =
      """|
         |trait B extends F
         |[Int]
         |""".stripMargin

    val tree = Defn.Trait(
      Nil,
      pname("B"),
      Type.ParamClause(Nil),
      EmptyCtor(),
      Template(
        None,
        List(Init(
          Type.Apply(Type.Name("F"), Type.ArgClause(List(Type.Name("Int")))),
          Name.Anonymous(),
          Seq.empty[Term.ArgClause],
        )),
        Template.Body(None, Nil),
        Nil,
      ),
    )
    checkStat(code, "trait B extends F[Int]")(tree)
    checkStat(code2, "trait B extends F[Int]")(tree)
    checkStat(code3, "trait B extends F[Int]")(tree)
  }

  test("blank after template 1") {
    val code =
      """|class DerivationSpec {
         |  case class Foo()
         |
         |  {
         |    deriveEncoder[Foo]
         |  }
         |
         |  {
         |    deriveEncoder[Foo]
         |  }
         |}
         |""".stripMargin
    val layout =
      """|class DerivationSpec {
         |  case class Foo()
         |
         |  {
         |    deriveEncoder[Foo]
         |  }
         |  {
         |    deriveEncoder[Foo]
         |  }
         |}
         |""".stripMargin
    val tree = Defn.Class(
      Nil,
      pname("DerivationSpec"),
      Nil,
      ctor,
      tpl(
        Defn.Class(List(Mod.Case()), pname("Foo"), Nil, ctorp(), tplNoBody()),
        blk(tapplytype(tname("deriveEncoder"), pname("Foo"))),
        blk(tapplytype(tname("deriveEncoder"), pname("Foo"))),
      ),
    )
    runTestAssert[Stat](code, Some(layout))(tree)
  }

  test("blank after template 2") {
    val code =
      """|class DerivationSpec {
         |  case class Foo() extends Bar
         |
         |  {
         |    deriveEncoder[Foo]
         |  }
         |
         |  {
         |    deriveEncoder[Foo]
         |  }
         |}
         |""".stripMargin
    val layout =
      """|class DerivationSpec {
         |  case class Foo() extends Bar
         |
         |  {
         |    deriveEncoder[Foo]
         |  }
         |  {
         |    deriveEncoder[Foo]
         |  }
         |}
         |""".stripMargin
    val tree = Defn.Class(
      Nil,
      pname("DerivationSpec"),
      Nil,
      ctor,
      tpl(
        Defn.Class(List(Mod.Case()), pname("Foo"), Nil, ctorp(), tplNoBody(init("Bar"))),
        blk(tapplytype(tname("deriveEncoder"), pname("Foo"))),
        blk(tapplytype(tname("deriveEncoder"), pname("Foo"))),
      ),
    )
    runTestAssert[Stat](code, Some(layout))(tree)
  }

}
