package scala.meta.tests.parsers.dotty

import scala.meta.*
import scala.meta.parsers.ParseException

class TypeSuite extends BaseDottySuite {

  import Name.Anonymous
  import Term.{Name as TermName, Super}
  import Type.{Name as TypeName, *}

  private def assertTpe(expr: String)(tree: Tree)(implicit dialect: Dialect): Unit =
    assertTree(tpe(expr))(tree)

  test("with-type")(
    runTestAssert[Stat](
      """|type A = AnyRef with
         |  type T>: Null
         |""".stripMargin,
      assertLayout =
        """|type A = AnyRef {
           |  type T >: Null
           |}
           |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("A"),
      Nil,
      Type.Refine(Some(pname("AnyRef")), List(Decl.Type(Nil, pname("T"), Nil, loBound("Null")))),
      noBounds,
    )),
  )

  test("with-type2") {
    runTestAssert[Stat](
      """|type A = AnyRef with Product with
         |  type T>: Null
         |""".stripMargin,
      assertLayout =
        """|type A = AnyRef with Product {
           |  type T >: Null
           |}
           |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("A"),
      Nil,
      Type.Refine(
        Some(Type.With(pname("AnyRef"), pname("Product"))),
        List(Decl.Type(Nil, pname("T"), Nil, loBound("Null"))),
      ),
      noBounds,
    ))
  }

  test("with-type3") {
    runTestAssert[Stat](
      """|type A = Product with
         |  type T>: Null
         |  with
         |    type D <: Product
         |""".stripMargin,
      assertLayout =
        """|type A = Product {
           |  type T >: Null {
           |    type D <: Product
           |  }
           |}
           |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("A"),
      Nil,
      Type.Refine(
        Some(pname("Product")),
        List(Decl.Type(
          Nil,
          pname("T"),
          Nil,
          bounds(lo =
            Type.Refine(Some(pname("Null")), List(Decl.Type(Nil, pname("D"), Nil, hiBound("Product")))),
          ),
        )),
      ),
      noBounds,
    ))
  }

  test("coloneol-type3") {
    runTestAssert[Stat](
      """|type A = Product:
         |  type T>: Null:
         |    type D <: Product
         |""".stripMargin,
      assertLayout =
        """|type A = Product {
           |  type T >: Null {
           |    type D <: Product
           |  }
           |}
           |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("A"),
      Nil,
      Type.Refine(
        Some(pname("Product")),
        List(Decl.Type(
          Nil,
          pname("T"),
          Nil,
          bounds(lo =
            Type.Refine(Some(pname("Null")), List(Decl.Type(Nil, pname("D"), Nil, hiBound("Product")))),
          ),
        )),
      ),
      noBounds,
    ))
  }

  test("with-type-error")(runTestError[Stat](
    """|type A = Product with
       |  type T>: Null
       | with
       |    type D <: Product
       |""".stripMargin,
    """|<input>:3: error: illegal start of definition `with`
       | with
       | ^""".stripMargin,
  ))

  test("with-indent-error")(
    // latter type should be ignored despite indentation
    runTestAssert[Stat](
      """|type A = Product
         |  type T>: Null
         |""".stripMargin,
      assertLayout = Some("type A = Product"),
    )(Defn.Type(Nil, pname("A"), Nil, pname("Product"), noBounds)),
  )

  test("with-followed-by-brace-indent") {
    runTestAssert[Stat](
      """|type AA = String with Int with
         |    type T>: Null
         |      {
         |        type T>: Int
         |      }
         |""".stripMargin,
      assertLayout =
        """|type AA = String with Int {
           |  type T >: Null {
           |    type T >: Int
           |  }
           |}
           |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("AA"),
      Nil,
      Type.Refine(
        Some(Type.With(pname("String"), pname("Int"))),
        Decl.Type(
          Nil,
          pname("T"),
          Nil,
          loBound(Type.Refine(
            Some(pname("Null")),
            Decl.Type(Nil, pname("T"), Nil, loBound(pname("Int"))) :: Nil,
          )),
        ) :: Nil,
      ),
      noBounds,
    ))
  }

  test("coloneol-followed-by-brace-indent") {
    runTestAssert[Stat](
      """|type AA = String with Int:
         |    type T>: Null:
         |        type T>: Int
         |""".stripMargin,
      assertLayout =
        """|type AA = String with Int {
           |  type T >: Null {
           |    type T >: Int
           |  }
           |}
           |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("AA"),
      Nil,
      Type.Refine(
        Some(Type.With(pname("String"), pname("Int"))),
        List(Decl.Type(
          Nil,
          pname("T"),
          Nil,
          bounds(lo =
            Type.Refine(Some(pname("Null")), List(Decl.Type(Nil, pname("T"), Nil, loBound("Int")))),
          ),
        )),
      ),
      noBounds,
    ))
  }

  test("with-followed-by-brace") {
    runTestAssert[Stat](
      """|{
         |  type AA = String with Int with
         |    type T>: Null
         |  {
         |    type T>: Int
         |  }
         |}
         |""".stripMargin,
      Some(
        """|{
           |  type AA = String with Int {
           |    type T >: Null
           |  }
           |
           |  {
           |    type T >: Int
           |  }
           |}
           |""".stripMargin,
      ),
    )(blk(
      Defn.Type(
        Nil,
        pname("AA"),
        Nil,
        Type.Refine(
          Some(Type.With(pname("String"), pname("Int"))),
          Decl.Type(Nil, pname("T"), Nil, loBound("Null")) :: Nil,
        ),
        noBounds,
      ),
      blk(Decl.Type(Nil, pname("T"), Nil, loBound("Int"))),
    ))
  }

  test("T")(assertTpe("T")(TypeName("T")))

  test("F[T]")(assertTpe("F[T]")(Apply(TypeName("F"), ArgClause(TypeName("T") :: Nil))))

  test("F#T")(assertTpe("F#T")(Project(TypeName("F"), TypeName("T"))))

  test("A \\/ B")(assertTpe("A \\/ B")(ApplyInfix(TypeName("A"), TypeName("\\/"), TypeName("B"))))

  test("A * B")(assertTpe("A * B")(ApplyInfix(TypeName("A"), TypeName("*"), TypeName("B"))))

  test("A * B + C")(assertTpe("A * B + C")(pinfix(pinfix("A", "*", pname("B")), "+", pname("C"))))

  test("A + B * C")(assertTpe("A + B * C")(pinfix("A", "+", pinfix("B", "*", pname("C")))))

  test("A * B + C / D")(
    assertTpe("A * B + C / D")(pinfix(pinfix("A", "*", pname("B")), "+", pinfix("C", "/", pname("D")))),
  )

  test("f.T")(assertTpe("f.T")(pselect("f", "T")))

  test("f.type")(assertTpe("f.type")(Singleton(TermName("f"))))

  test("super.T")(assertTpe("super.T")(Select(Super(Anonymous(), Anonymous()), TypeName("T"))))

  test("this.T")(assertTpe("this.T")(pselect(Term.This(Anonymous()), "T")))

  test("(A, B)")(assertTpe("(A, B)")(Tuple(TypeName("A") :: TypeName("B") :: Nil)))

  test("(A, B) => C")(
    assertTpe("(A, B) => C")(Function(TypeName("A") :: TypeName("B") :: Nil, TypeName("C"))),
  )

  test("T @foo")(assertTpe("T @foo")(Annotate(TypeName("T"), Mod.Annot(init("foo")) :: Nil)))

  test("A with B")(assertTpe("A with B")(With(TypeName("A"), TypeName("B"))))

  test("A & B is not a special type")(
    assertTpe("A & B")(ApplyInfix(TypeName("A"), TypeName("&"), TypeName("B"))),
  )

  test("A with B {}")(assertTpe("A with B {}")(Refine(Some(With(TypeName("A"), TypeName("B"))), Nil)))

  test("{}")(assertTpe("{}")(Refine(None, Nil)))

  test("A { def x: A; val y: B; type C }")(assertTpe("A { def x: Int; val y: B; type C }")(Refine(
    Some(TypeName("A")),
    Decl.Def(Nil, TermName("x"), Nil, Nil, TypeName("Int")) ::
      Decl.Val(Nil, List(patvar("y")), TypeName("B")) ::
      Decl.Type(Nil, TypeName("C"), Nil, noBounds) :: Nil,
  )))

  test("F[_ >: lo <: hi]") {
    implicit val dialect: Dialect = dialects.Scala31
    val expected =
      Apply(TypeName("F"), Wildcard(Bounds(Some(TypeName("lo")), Some(TypeName("hi")))) :: Nil)
    assertTpe("F[_ >: lo <: hi]")(expected)
    assertTpe("F[? >: lo <: hi]")(expected)
  }

  test("F[_ >: lo") {
    implicit val dialect: Dialect = dialects.Scala31
    val expected = Apply(TypeName("F"), Wildcard(Bounds(Some(TypeName("lo")), None)) :: Nil)
    assertTpe("F[_ >: lo]")(expected)
    assertTpe("F[? >: lo]")(expected)
  }

  test("F[_ <: hi]") {
    implicit val dialect: Dialect = dialects.Scala31
    val expected = Apply(TypeName("F"), Wildcard(Bounds(None, Some(TypeName("hi")))) :: Nil)
    assertTpe("F[_ <: hi]")(expected)
    assertTpe("F[? <: hi]")(expected)
  }

  test("F[? <: G[_]]") {
    val expected = papply("F", pwildcard(hiBound(AnonymousLambda(papply("G", AnonymousParam(None))))))
    assertTpe("F[? <: G[_]]")(expected)(dialects.Scala3)
    assertTpe("F[? <: G[_]]")(expected)(dialects.Scala3Future)
  }

  test("F[?]") {
    implicit val dialect: Dialect = dialects.Scala31
    val expected = Apply(TypeName("F"), List(Wildcard(Bounds(None, None))))
    assertTpe("F[?]")(expected)
    assertTpe("F[_]")(expected)
  }

  test("F[_]") {
    implicit val dialect: Dialect = dialects.Scala3Future
    assertTpe("F[_]")(AnonymousLambda(Apply(TypeName("F"), List(AnonymousParam(None)))))
    assertTpe("F[+_]")(AnonymousLambda(Apply(TypeName("F"), List(AnonymousParam(Some(Mod.Covariant()))))))
    assertTpe("F[-_]")(AnonymousLambda(
      Apply(TypeName("F"), List(AnonymousParam(Some(Mod.Contravariant())))),
    ))
    runTestError[Stat](
      "F[`+`_]",
      """|<input>:1: error: `]` expected but `_` found
         |F[`+`_]
         |     ^""".stripMargin,
    )
    runTestError[Stat](
      "F[`-`_]",
      """|<input>:1: error: `]` expected but `_` found
         |F[`-`_]
         |     ^""".stripMargin,
    )
  }

  test("F[*]") {
    // will be deprecated in later versions
    implicit val dialect: Dialect = dialects.Scala31
    assertTpe("F[*]")(AnonymousLambda(Apply(TypeName("F"), List(AnonymousParam(None)))))
    assertTpe("F[+*]")(AnonymousLambda(Apply(TypeName("F"), List(AnonymousParam(Some(Mod.Covariant()))))))
    assertTpe("F[-*]")(AnonymousLambda(
      Apply(TypeName("F"), List(AnonymousParam(Some(Mod.Contravariant())))),
    ))
  }

  private val anonParam = AnonymousParam(None)
  private val anonApply = AnonymousLambda(papply("F", anonParam))
  private val anonFunc = AnonymousLambda(pfunc("A")(anonParam))
  private def anonInfix(op: String) = AnonymousLambda(pinfix("A", op, anonParam))

  test("type lambda in parens: infix lhs, right-associative") {
    val tree = pinfix(anonInfix("*:"), "*:", "B")
    runTestAssert[Type]("(A *: *) *: B")(tree)
  }

  test("type lambda in parens: infix rhs, right-associative") {
    val tree = pinfix("B", "*:", anonInfix("*:"))
    runTestAssert[Type]("B *: (A *: *)")(tree)
  }

  test("type lambda in parens: infix lhs, higher precedence") {
    val tree = pinfix(anonInfix("&"), "|", "B")
    runTestAssert[Type]("(A & *) | B")(tree)
  }

  test("type lambda in parens: infix lhs, lower precedence") {
    val tree = pinfix(anonInfix("|"), "&", "B")
    runTestAssert[Type]("(A | *) & B")(tree)
  }

  test("type lambda in parens: infix rhs, higher precedence") {
    val tree = pinfix("B", "|", anonInfix("&"))
    runTestAssert[Type]("B | (A & *)")(tree)
  }

  test("type lambda in parens: infix lhs, type arguments") {
    val tree = pinfix(anonApply, "&", "B")
    runTestAssert[Type]("(F[*]) & B")(tree)
  }

  test("type lambda in parens: infix rhs, type arguments") {
    val tree = pinfix("A", "~>", anonApply)
    runTestAssert[Type]("A ~> (F[*])")(tree)
  }

  test("type lambda in parens: infix lhs, function") {
    val tree = pinfix(anonFunc, "&", "B")
    runTestAssert[Type]("(A => *) & B")(tree)
  }

  test("type lambda in parens: with lhs") {
    val tree = With(anonApply, "B")
    runTestAssert[Type]("(F[*]) with B")(tree)
  }

  test("type lambda in parens: with rhs") {
    val tree = With("A", anonApply)
    runTestAssert[Type]("A with (F[*])")(tree)
  }

  test("type lambda in parens: apply") {
    val tree = papply(anonApply, "A")
    runTestAssert[Type]("(F[*])[A]")(tree)
  }

  test("type lambda in parens: project") {
    val tree = Project(anonApply, pname("T"))
    runTestAssert[Type]("(F[*])#T")(tree)
  }

  test("type lambda in parens: annotate") {
    val tree = Annotate(anonApply, List(Mod.Annot(init("a"))))
    runTestAssert[Type]("(F[*]) @a")(tree)
  }

  test("type lambda in parens: function parameter") {
    val tree = pfunc(anonApply)("B")
    runTestAssert[Type]("(F[*]) => B", "F[*] => B")(tree)
  }

  test("type lambda in parens: function") {
    val tree = anonFunc
    runTestAssert[Type]("(A => *)")(tree)
  }

  test("type lambda in parens: type argument") {
    val tree = papply("G", anonApply)
    runTestAssert[Type]("G[(F[*])]", "G[F[*]]")(tree)
  }

  test("type lambda in parens: type argument, function") {
    val tree = papply("G", anonFunc)
    runTestAssert[Type]("G[(A => *)]")(tree)
  }

  test("type lambda in parens: function result, function") {
    val tree = pfunc("B")(anonFunc)
    runTestAssert[Type]("B => (A => *)")(tree)
  }

  test("type lambda in parens: refinement") {
    val layout =
      """|(F[*]) {
         |  type T
         |}
         |""".stripMargin
    val tree = Refine(Some(anonApply), List(Decl.Type(Nil, pname("T"), Nil, noBounds)))
    runTestAssert[Type]("(F[*]) { type T }", layout)(tree)
  }

  test("type lambda in parens: infix, with `_` as a placeholder") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val tree = pinfix(anonInfix("*:"), "*:", "B")
    runTestAssert[Type]("(A *: _) *: B")(tree)
  }

  test("type lambda in parens: typed pattern") {
    val tree = Pat.Typed(patvar("x"), anonApply)
    runTestAssert[Pat]("x: (F[*])")(tree)
  }

  test("type lambda in parens: tuple element, function") {
    val tree = papply("G", Tuple(List(anonFunc, pname("B"))))
    runTestAssert[Type]("G[((A => *), B)]")(tree)
  }

  private val anonArg = papply("F", anonParam)
  private val tupleAB = Tuple(List(pname("A"), pname("B")))
  private def tupleInfix(op: String) = pinfix(tupleAB, op, anonArg)

  test("type that starts with parens: infix") {
    val tree = AnonymousLambda(pinfix("A", "&", anonArg))
    runTestAssert[Type]("(A) & F[*]", "A & F[*]")(tree)
  }

  test("type that starts with parens: infix, positions") {
    val positions =
      """|Type.AnonymousLambda (A) & F[*]
         |Type.ApplyInfix (A) & F[*]
         |Type.Apply F[*]
         |Type.ArgClause [*]
         |Type.AnonymousParam *
         |""".stripMargin
    assertPositions(tpe("(A) & F[*]"), positions, skipFullTree = false)
  }

  test("type that starts with a tuple: infix, right-associative") {
    val tree = AnonymousLambda(tupleInfix("*:"))
    runTestAssert[Type]("(A, B) *: F[*]")(tree)
  }

  test("type that starts with parens: infix, type lambda in parens as rhs") {
    val tree = pinfix("A", "&", anonApply)
    runTestAssert[Type]("(A) & (F[*])", "A & (F[*])")(tree)
  }

  test("type that starts with parens: infix, `*` in the last of three operands") {
    val tree = AnonymousLambda(pinfix(pinfix("A", "&", "B"), "|", anonArg))
    runTestAssert[Type]("(A) & B | F[*]", "A & B | F[*]")(tree)
  }

  test("type that starts with a tuple: infix, `*` in the middle of three operands") {
    val tree = AnonymousLambda(pinfix(tupleAB, "|", pinfix(anonArg, "&", "C")))
    runTestAssert[Type]("(A, B) | F[*] & C")(tree)
  }

  test("type that starts with parens: infix, `*` as rhs") {
    val tree = AnonymousLambda(pinfix("A", "&", anonParam))
    runTestAssert[Type]("(A) & *", "A & *")(tree)
  }

  test("type that starts with parens: infix, `*` as lhs") {
    val tree = AnonymousLambda(pinfix(anonParam, "&", "A"))
    runTestAssert[Type]("(*) & A", "* & A")(tree)
  }

  test("type that starts with a tuple: infix, `*` as a tuple element") {
    val tree = AnonymousLambda(pinfix(Tuple(List(pname("A"), anonParam)), "&", "B"))
    runTestAssert[Type]("(A, *) & B")(tree)
  }

  test("type that starts with a tuple: infix, with `_` as a placeholder") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val tree = AnonymousLambda(tupleInfix("&"))
    runTestAssert[Type]("(A, B) & F[_]")(tree)
  }

  test("type that starts with parens: apply") {
    val tree = AnonymousLambda(anonArg)
    runTestAssert[Type]("(F)[*]", "F[*]")(tree)
  }

  test("type that starts with parens: with") {
    val tree = AnonymousLambda(With("A", anonArg))
    runTestAssert[Type]("(A) with F[*]", "A with F[*]")(tree)
  }

  test("tuple type, `*` as an element") {
    val tree = AnonymousLambda(Tuple(List(pname("A"), anonParam)))
    runTestAssert[Type]("(A, *)")(tree)
  }

  test("tuple type, `*` as an element, annotated") {
    val tree = Annotate(Tuple(List(pname("A"), anonParam)), List(Mod.Annot(init("a"))))
    runTestAssert[Type]("(A, *) @a")(tree)
  }

  test("type arguments with `*`, annotated") {
    val tree = Annotate(anonArg, List(Mod.Annot(init("a"))))
    runTestAssert[Type]("F[*] @a")(tree)
  }

  test("tuple type, `*` in type arguments of an element") {
    val tree = Tuple(List(pname("A"), anonApply))
    runTestAssert[Type]("(A, F[*])")(tree)
  }

  test("tuple type, `*` as an element of a nested tuple") {
    val tree = Tuple(List(pname("A"), AnonymousLambda(Tuple(List(pname("B"), anonParam)))))
    runTestAssert[Type]("(A, (B, *))")(tree)
  }

  test("named tuple type, `*` as an element") {
    val tree = Tuple(List(TypedParam("a", "A", Nil), TypedParam("b", anonParam, Nil)))
    runTestAssert[Type]("(a: A, b: *)")(tree)
  }

  test("named tuple type, `*` as the only element") {
    val tree = Tuple(List(TypedParam("a", anonParam, Nil)))
    runTestAssert[Type]("(a: *)")(tree)
  }

  test("type that starts with a tuple: infix, right side of a type") {
    val tree = Defn.Type(Nil, pname("T"), Nil, AnonymousLambda(tupleInfix("&")), noBounds)
    runTestAssert[Stat]("type T = (A, B) & F[*]")(tree)
  }

  test("type that starts with a tuple: infix, type bound") {
    val tree = Decl.Type(Nil, pname("T"), Nil, hiBound(AnonymousLambda(tupleInfix("&"))))
    runTestAssert[Stat]("type T <: (A, B) & F[*]")(tree)
  }

  test("type that starts with a tuple: infix, type of a val") {
    val tree = Decl.Val(Nil, List(patvar("x")), AnonymousLambda(tupleInfix("&")))
    runTestAssert[Stat]("val x: (A, B) & F[*]")(tree)
  }

  test("type that starts with a tuple: infix, parameter type") {
    val params = List(tparam("x", AnonymousLambda(tupleInfix("&"))))
    val tree = Decl.Def(Nil, tname("f"), Nil, List(params), "C")
    runTestAssert[Stat]("def f(x: (A, B) & F[*]): C")(tree)
  }

  test("type that starts with a tuple: infix, type argument") {
    val tree = papply("G", AnonymousLambda(tupleInfix("&")))
    runTestAssert[Type]("G[(A, B) & F[*]]")(tree)
  }

  test("type that starts with a tuple: infix, tuple element") {
    val tree = Tuple(List(AnonymousLambda(tupleInfix("&")), pname("C")))
    runTestAssert[Type]("((A, B) & F[*], C)")(tree)
  }

  test("type that starts with parens: infix, function parameter") {
    val tree = pfunc(AnonymousLambda(pinfix("A", "&", anonArg)))("B")
    runTestAssert[Type]("(A) & F[*] => B", "A & F[*] => B")(tree)
  }

  test("type that starts with parens: function, `*` as the result") {
    val tree = pfunc("A")(anonParam)
    runTestAssert[Type]("(A) => *", "A => *")(tree)
  }

  test("function type, `*` as an element of a tuple result") {
    val tree = pfunc("A")(AnonymousLambda(Tuple(List(pname("B"), anonParam))))
    runTestAssert[Type]("A => (B, *)")(tree)
  }

  test("type that starts with a tuple: function, `*` in the result") {
    val tree = pfunc("A", "B")(anonApply)
    runTestAssert[Type]("(A, B) => F[*]")(tree)
  }

  test("type that starts with a tuple: function, `*` as a parameter") {
    val tree = pfunc("A", anonParam)("B")
    runTestAssert[Type]("(A, *) => B")(tree)
  }

  test("type that starts with parens: function, `*` as an element of a tuple parameter") {
    val tree = pfunc(AnonymousLambda(Tuple(List(pname("A"), anonParam))))("B")
    runTestAssert[Type]("((A, *)) => B")(tree)
  }

  test("type lambda in parens: type arguments") {
    val tree = anonApply
    runTestAssert[Type]("(F[*])", "F[*]")(tree)
  }

  test("type lambda in parens: infix, tuple as lhs") {
    val tree = AnonymousLambda(tupleInfix("&"))
    runTestAssert[Type]("((A, B) & F[*])", "(A, B) & F[*]")(tree)
  }

  test("type lambda in parens: infix lhs, tuple") {
    val tree = pinfix(AnonymousLambda(Tuple(List(pname("A"), anonParam))), "&", "B")
    runTestAssert[Type]("((A, *)) & B")(tree)
  }

  test("nested type arguments with `_`: tuple") {
    val tree = papply("List", papply("Option", AnonymousLambda(Tuple(List(pname("A"), anonParam)))))
    runTestAssert[Type]("List[Option[(A, _)]]")(tree)
  }

  test("nested type arguments with `_`: infix, tuple as lhs") {
    val tree = papply("List", papply("Option", AnonymousLambda(tupleInfix("&"))))
    runTestAssert[Type]("List[Option[(A, B) & F[_]]]")(tree)
  }

  test("nested type arguments with `_`: function, tuple as a parameter") {
    val param = AnonymousLambda(Tuple(List(pname("A"), anonParam)))
    val tree = papply("List", papply("Option", pfunc(param)("B")))
    runTestAssert[Type]("List[Option[((A, _)) => B]]")(tree)
  }

  test("type that starts with parens: infix, no placeholder") {
    val tree = pinfix("A", "&", "B")
    runTestAssert[Type]("(A) & B", "A & B")(tree)
  }

  test("tuple type, no placeholder") {
    val tree = tupleAB
    runTestAssert[Type]("(A, B)")(tree)
  }

  test("F[`*`]") {
    // will be deprecated in later versions
    implicit val dialect: Dialect = dialects.Scala31
    runTestAssert[Type]("F[`*`]")(Apply(pname("F"), List(pname("*"))))
    runTestAssert[Type]("F[`+*`]")(Apply(pname("F"), List(pname("+*"))))
    runTestAssert[Type]("F[`-*`]")(Apply(pname("F"), List(pname("-*"))))
  }

  test("F[T] forSome { type T }")(assertTpe("F[T] forSome { type T }")(Existential(
    Apply(TypeName("F"), TypeName("T") :: Nil),
    Decl.Type(Nil, TypeName("T"), Nil, noBounds) :: Nil,
  )))

  test("a.T forSome { val a: A }")(assertTpe("a.T forSome { val a: A }")(
    Existential(pselect("a", "T"), Decl.Val(Nil, patvar("a") :: Nil, TypeName("A")) :: Nil),
  ))

  test("A | B is not a special type")(
    assertTpe("A | B")(ApplyInfix(TypeName("A"), TypeName("|"), TypeName("B"))),
  )

  private def test42(implicit dialect: Dialect): Unit = test(s"42.type [$dialect]") {

    assertTpe("42")(int(42))
    assertTpe("-42")(int(-42))
    assertTpe("42L")(lit(42L))
    matchSubStructure[Type]("42.0f", { case Lit(42.0f) => () })
    matchSubStructure[Type]("-42.0f", { case Lit(-42.0f) => () })
    matchSubStructure[Type]("42.0d", { case Lit(42.0d) => () })
    matchSubStructure[Type]("-42.0d", { case Lit(-42.0d) => () })
    assertTpe("\"42\"")(str("42"))
    assertTpe("true")(bool(true))
    assertTpe("false")(bool(false))

    val exceptionScala3 = intercept[ParseException](tpe("() => ()"))
    assertNoDiff(exceptionScala3.shortMessage, "illegal literal type (), use Unit instead")

    val exceptionScala2 = intercept[ParseException] {
      implicit val dialect: Dialect = dialects.Scala213
      tpe("() => ()")
    }
    assertNoDiff(exceptionScala2.shortMessage, "illegal literal type (), use Unit instead")

  }

  test42(dialects.Scala3)
  test42(dialects.Scala211)

  test("plus-minus-then-underscore-source3") {
    implicit val dialect: Dialect = dialects.Scala213Source3
    implicit val parser: String => Type = parseType
    matchSubStructure(
      "+_ => Int",
      { case Type.Function(List(Type.Name("+_")), Type.Name("Int")) => () },
    )
    assertTpe("Option[- _]")(papply(pname("Option"), pname("-_")))
  }

  test("[scala213] (x: Int, y)") {
    implicit val dialect: Dialect = dialects.Scala213
    val err = intercept[ParseException](tpe("(x: Int, y)"))
    assertNoDiff(err.shortMessage, "can't mix function type and dependent function type syntaxes")
  }

  test("[scala213] (x: Int, y: Int)(z: String)") {
    implicit val dialect: Dialect = dialects.Scala213
    val err = intercept[ParseException](tpe("(x: Int, y: Int)(z: String)"))
    assertNoDiff(err.shortMessage, "dependent function types are not supported")
  }

  test("[scala3] (x: Int, y: Int)(z: String)") {
    implicit val dialect: Dialect = dialects.Scala3
    val err = intercept[ParseException](tpe("(x: Int, y: Int)(z: String)"))
    assertNoDiff(err.shortMessage, "can't have multiple parameter lists in function types")
  }

  test("#3162 [scala30] higher-kinded is not wildcard 1") {
    implicit val dialect: Dialect = dialects.Scala30
    runTestAssert[Stat]("def foo[A <: C[_]] = bar.baz[_, F[_]]")(Defn.Def(
      Nil,
      tname("foo"),
      pparam("A", hiBound(Type.AnonymousLambda(papply("C", Type.AnonymousParam(None))))) :: Nil,
      Nil,
      None,
      tapplytype(
        tselect("bar", "baz"),
        pwildcard,
        Type.AnonymousLambda(papply("F", Type.AnonymousParam(None))),
      ),
    ))
  }

  test("#3162 [scala3+] higher-kinded is not wildcard 1") {
    implicit val dialect: Dialect = dialects.Scala3.withAllowUnderscoreAsTypePlaceholder(true)
    runTestAssert[Stat]("def foo[A <: C[_]] = bar.baz[_, F[_]]")(Defn.Def(
      Nil,
      tname("foo"),
      pparam("A", hiBound(Type.AnonymousLambda(papply("C", Type.AnonymousParam(None))))) :: Nil,
      Nil,
      None,
      tapplytype(
        tselect("bar", "baz"),
        Type.AnonymousParam(None),
        Type.AnonymousLambda(papply("F", Type.AnonymousParam(None))),
      ),
    ))
  }

  test("#3162 [scala30] higher-kinded is not wildcard 2") {
    implicit val dialect: Dialect = dialects.Scala30
    runTestAssert[Stat]("gr.pure[Resource[F, _]]")(tapplytype(
      tselect("gr", "pure"),
      Type.AnonymousLambda(papply("Resource", "F", Type.AnonymousParam(None))),
    ))
  }

  test("#3162 [scala3+] higher-kinded is not wildcard 2") {
    implicit val dialect: Dialect = dialects.Scala3.withAllowUnderscoreAsTypePlaceholder(true)
    runTestAssert[Stat]("gr.pure[Resource[F, _]]")(tapplytype(
      tselect("gr", "pure"),
      Type.AnonymousLambda(papply("Resource", "F", Type.AnonymousParam(None))),
    ))
  }

  test("star-dot") {

    runTestAssert[Stat](
      """|
         |given Conversion[*.type, List[*.type]] with
         |  def apply(ast: *.type) = ast :: Nil
         |""".stripMargin,
      Some("given Conversion[*.type, List[*.type]] with { def apply(ast: *.type) = ast :: Nil }"),
    )(Defn.Given(
      Nil,
      anon,
      None,
      tpl(
        init(
          papply("Conversion", Type.Singleton(tname("*")), papply("List", Type.Singleton(tname("*")))),
        ) :: Nil,
        List(Defn.Def(
          Nil,
          tname("apply"),
          Nil,
          List(List(tparam("ast", Type.Singleton(tname("*"))))),
          None,
          tinfix(tname("ast"), "::", tname("Nil")),
        )),
      ),
    ))
  }

  test("#3672 [scala3] ***")(runTestAssert[Type]("***")(pname("***")))

  // Into modifier according to the SIP-71
  // https://docs.scala-lang.org/sips/71.html#syntax-changes

  test("into-trait") {
    implicit val dialect: Dialect = dialects.Scala38
    val code = "into trait T"
    val tree = Defn.Trait(List(Mod.Into()), pname("T"), Nil, ctor, tplNoBody())
    runTestAssert[Stat](code)(tree)
  }

  test("into-class") {
    implicit val dialect: Dialect = dialects.Scala38
    val code = "into class Test"
    val tree = Defn.Class(List(Mod.Into()), pname("Test"), Nil, ctor, tplNoBody())
    runTestAssert[Stat](code)(tree)
  }

  test("into-case-class") {
    implicit val dialect: Dialect = dialects.Scala38
    val code = "into case class B(a: Int)"
    val tree = Defn
      .Class(List(Mod.Into(), Mod.Case()), pname("B"), Nil, ctorp(tparam("a", "Int")), tplNoBody())
    runTestAssert[Stat](code)(tree)
  }

  // https://github.com/scalameta/scalameta/issues/4561
  test("into-enum") {
    implicit val dialect: Dialect = dialects.Scala38
    val code =
      """|into enum Foo:
         |  case Bar
         |""".stripMargin
    val tree = Defn.Enum(
      List(Mod.Into()),
      pname("Foo"),
      Nil,
      ctor,
      tpl(Defn.EnumCase(Nil, tname("Bar"), Nil, ctor, Nil)),
    )
    runTestAssert[Stat](code, assertLayout = Some("into enum Foo { case Bar }"))(tree)
  }

  test("into-object") {
    implicit val dialect: Dialect = dialects.Scala38
    val code = "into object Test"
    runTestError[Stat](code, "error: `;` expected but `object` found")
  }

  test("into-def") {
    implicit val dialect: Dialect = dialects.Scala38
    val code =
      """|object Test:
         |  into def foo = 22
         |""".stripMargin
    runTestError[Stat](code, "error: `;` expected but `def` found")
  }

  test("into-val") {
    implicit val dialect: Dialect = dialects.Scala38
    val code =
      """|object Test:
         |  into val foo = 22
         |""".stripMargin
    runTestError[Stat](code, "error: `;` expected but `val` found")
  }

  test("into-type") {
    implicit val dialect: Dialect = dialects.Scala38
    val code =
      """|object Test:
         |  into opaque type U = Int
         |""".stripMargin
    val tree = Defn.Object(
      Nil,
      tname("Test"),
      Template(
        None,
        Nil,
        Template.Body(
          None,
          List(Defn.Type(
            List(Mod.Into(), Mod.Opaque()),
            pname("U"),
            Type.ParamClause(Nil),
            pname("Int"),
            noBounds,
          )),
        ),
        Nil,
      ),
    )
    runTestAssert[Stat](code, assertLayout = Some("object Test { into opaque type U = Int }"))(tree)
  }

  test("#3998") {
    val code = "val xs1 = construct[Coll = List, Elem = Int](1, 2, 3)"
    val tree = Defn.Val(
      Nil,
      List(patvar("xs1")),
      None,
      tapply(
        tapplytype(
          tname("construct"),
          Type.Assign(pname("Coll"), pname("List")),
          Type.Assign(pname("Elem"), pname("Int")),
        ),
        lit(1),
        lit(2),
        lit(3),
      ),
    )
    runTestAssert[Stat](code)(tree)
  }

  // https://dotty.epfl.ch/docs/reference/experimental/cc.html

  test("#3996 capture checking: 1") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "class Logger(fs: FileSystem^)"
    val layout = "class Logger(fs: FileSystem^)"
    val tree = Defn
      .Class(Nil, pname("Logger"), Nil, ctorp(tparam("fs", pcap("FileSystem"))), tplNoBody())
    runTestAssert[Stat](code, layout)(tree)
  }

  test("#3996 capture checking: 2") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "val l: Logger^{fs} = Logger(fs)"
    val layout = "val l: Logger^{fs} = Logger(fs)"
    val tree = Defn.Val(Nil, List(patvar("l")), Some(pcap("Logger", "fs")), tapply("Logger", "fs"))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("#3996 capture checking: 3") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def tail: LazyList[A]^{this}"
    val layout = "def tail: LazyList[A]^{this}"
    val tree = Decl.Def(Nil, "tail", Nil, pcap(papply("LazyList", "A"), Term.This(anon)))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("#3996 capture checking: 4") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def p: Pair[Int ->{ct} String, Logger^{fs}] = Pair(x, y)"
    val layout = "def p: Pair[Int ->{ct} String, Logger^{fs}] = Pair(x, y)"
    val tree = Defn.Def(
      Nil,
      "p",
      Nil,
      Some(papply("Pair", pcap(purefunc("Int")("String"), "ct"), pcap("Logger", "fs"))),
      tapply("Pair", "x", "y"),
    )

    runTestAssert[Stat](code, layout)(tree)
  }

  test("#3996 capture checking: 5") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def foo[A](t: NThread)(fn: Foo^{t} ?->{this} A^{this}): A^{this} = ???"
    val layout = "def foo[A](t: NThread)(fn: Foo^{t} ?->{this} A^{this}): A^{this} = ???"
    val anonThis = Term.This(Name.Anonymous())
    val aCapThis = pcap("A", anonThis)
    val tree = Defn.Def(
      Nil,
      "foo",
      List(pparam("A")),
      List(
        List(tparam("t", "NThread")),
        List(tparam("fn", pcap(purectxfunc(pcap("Foo", "t"))(aCapThis), anonThis))),
      ),
      Some(aCapThis),
      "???",
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("#3996 capture checking: 6 polymorphism") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def apply[B^](a: Foo^{B^}): Foo^{B^} = a"
    val layout = "def apply[B^](a: Foo^{B^}): Foo^{B^} = a"
    val fooCapB = pcap("Foo", "B^")
    val tree = Defn
      .Def(Nil, "apply", List(pparam("B^")), List(List(tparam("a", fooCapB))), Some(fooCapB), "a")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("#4385 capture checking: empty") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def foo(a: A^{}): Unit"
    val layout = "def foo(a: A^{}): Unit"
    val tree = Decl.Def(Nil, "foo", Nil, List(List(tparam("a", Some(pcap("A", Nil*))))), "Unit")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: read-only capability") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f(x: A^): B^{x.rd}"
    val layout = "def f(x: A^): B^{x.rd}"
    val tree = Decl
      .Def(Nil, "f", Nil, List(List(tparam("x", pcap("A")))), pcap(pname("B"), tselect("x", "rd")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: restricted capability") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def map[U](f: T => U): Try[U]^{this, f.only[Control]}"
    val layout = "def map[U](f: T => U): Try[U]^{this, f.only[Control]}"
    val tree = Decl.Def(
      Nil,
      "map",
      List(pparam("U")),
      List(List(tparam("f", pfunc(pname("T"))(pname("U"))))),
      pcap(papply("Try", "U"), Term.This(anon), tapplytype(tselect("f", "only"), pname("Control"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: capability with an excluded classifier") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f(x: A^): B^{x.except[Control]}"
    val layout = "def f(x: A^): B^{x.except[Control]}"
    val tree = Decl.Def(
      Nil,
      "f",
      Nil,
      List(List(tparam("x", pcap("A")))),
      pcap(pname("B"), tapplytype(tselect("x", "except"), pname("Control"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: restricted capability with an excluded classifier") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f(x: A^): B^{x.only[caps.Control].except[D]}"
    val layout = "def f(x: A^): B^{x.only[caps.Control].except[D]}"
    val tree = Decl.Def(
      Nil,
      "f",
      Nil,
      List(List(tparam("x", pcap("A")))),
      pcap(
        pname("B"),
        tapplytype(
          tselect(tapplytype(tselect("x", "only"), pselect("caps", "Control")), "except"),
          pname("D"),
        ),
      ),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: restricted capability after a pure arrow") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f(x: A^): B ->{x.only[C]} D"
    val layout = "def f(x: A^): B ->{x.only[C]} D"
    val tree = Decl.Def(
      Nil,
      "f",
      Nil,
      List(List(tparam("x", pcap("A")))),
      pcap(purefunc(pname("B"))(pname("D")), tapplytype(tselect("x", "only"), pname("C"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: read-only restricted capability") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f(x: A^): B^{x.only[C].rd}"
    val layout = "def f(x: A^): B^{x.only[C].rd}"
    val tree = Decl.Def(
      Nil,
      "f",
      Nil,
      List(List(tparam("x", pcap("A")))),
      pcap(pname("B"), tselect(tapplytype(tselect("x", "only"), pname("C")), "rd")),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: two excluded classifiers") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f(x: A^): B^{x.except[C].except[D]}"
    val layout = "def f(x: A^): B^{x.except[C].except[D]}"
    val tree = Decl.Def(
      Nil,
      "f",
      Nil,
      List(List(tparam("x", pcap("A")))),
      pcap(
        pname("B"),
        tapplytype(tselect(tapplytype(tselect("x", "except"), pname("C")), "except"), pname("D")),
      ),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: root capability with an excluded classifier") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f: A ->{any.except[Control]} B"
    val layout = "def f: A ->{any.except[Control]} B"
    val tree = Decl.Def(
      Nil,
      "f",
      Nil,
      Nil,
      pcap(purefunc(pname("A"))(pname("B")), tapplytype(tselect("any", "except"), pname("Control"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: a member named only") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f(x: A^): B^{x.only}"
    val layout = "def f(x: A^): B^{x.only}"
    val tree = Decl
      .Def(Nil, "f", Nil, List(List(tparam("x", pcap("A")))), pcap(pname("B"), tselect("x", "only")))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: an excluded classifier before a restriction") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f(x: A^): B^{x.except[A].only[B]}"
    val layout = "def f(x: A^): B^{x.except[A].only[B]}"
    val tree = Decl.Def(
      Nil,
      "f",
      Nil,
      List(List(tparam("x", pcap("A")))),
      pcap(
        pname("B"),
        tapplytype(tselect(tapplytype(tselect("x", "except"), pname("A")), "only"), pname("B")),
      ),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: an excluded classifier without brackets") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f(x: A^): B^{x.only[C].except}"
    val layout = "def f(x: A^): B^{x.only[C].except}"
    val tree = Decl.Def(
      Nil,
      "f",
      Nil,
      List(List(tparam("x", pcap("A")))),
      pcap(pname("B"), tselect(tapplytype(tselect("x", "only"), pname("C")), "except")),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking: a classifier with type arguments") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code = "def f(x: A^): B^{x.only[List[A]]}"
    val layout = "def f(x: A^): B^{x.only[List[A]]}"
    val tree = Decl.Def(
      Nil,
      "f",
      Nil,
      List(List(tparam("x", pcap("A")))),
      pcap(pname("B"), tapplytype(tselect("x", "only"), papply("List", "A"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("capture checking without the pure functions flag: restricted capability") {
    implicit val dialect: Dialect = dialects.Scala3.withAllowCaptureChecking(true)
    val code = "def f(x: A^): B^{x.only[C]}"
    val layout = "def f(x: A^): B^{x.only[C]}"
    val tree = Decl.Def(
      Nil,
      "f",
      Nil,
      List(List(tparam("x", pcap("A")))),
      pcap(pname("B"), tapplytype(tselect("x", "only"), pname("C"))),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("scala36 type member context bounds 1") {
    val code =
      """|trait Foo:
         |  type Key : cats.Show
         |""".stripMargin
    val layout = "trait Foo { type Key: cats.Show }"
    val tree = Defn.Trait(
      Nil,
      pname("Foo"),
      Nil,
      ctor,
      tpl(Decl.Type(Nil, pname("Key"), Nil, bounds(cb = List(pselect("cats", "Show"))))),
    )

    runTestAssert[Stat](code, layout)(tree)
  }

  test("scala36 type member context bounds 2") {
    val code =
      """|trait Foo:
         |  type Value : {cats.Show, cats.Traverse}
         |""".stripMargin
    val layout = "trait Foo { type Value: {cats.Show, cats.Traverse} }"
    val tree = Defn.Trait(
      Nil,
      pname("Foo"),
      Nil,
      ctor,
      tpl(Decl.Type(
        Nil,
        pname("Value"),
        Nil,
        bounds(cb = List(pselect("cats", "Show"), pselect("cats", "Traverse"))),
      )),
    )

    runTestAssert[Stat](code, layout)(tree)
  }

  test("scalaz folded/unfolded refined type") {
    val layout =
      """|def foldStep(onGosub: ~>[({
         |  type l[a] = (S[a], a => Free[S, A])
         |})#l, ({
         |  type l[a] = B
         |})#l]): B = ???
         |""".stripMargin
    val tree = Defn.Def(
      Nil,
      "foldStep",
      Nil,
      List(List(tparam(
        "onGosub",
        papply(
          "~>",
          Type.Project(
            Type.Refine(
              None,
              Stat.Block(List(Defn.Type(
                Nil,
                "l",
                List(pparam("a")),
                Type.Tuple(List(papply("S", "a"), pfunc("a")(papply("Free", "S", "A")))),
              ))),
            ),
            "l",
          ),
          Type.Project(
            Type.Refine(None, Stat.Block(List(Defn.Type(Nil, "l", List(pparam("a")), pname("B"))))),
            "l",
          ),
        ),
      ))),
      Some("B"),
      "???",
    )

    val codeFolded =
      """|def foldStep(
         |    onGosub: ~>[
         |      ({ type l[a] = (S[a], a => Free[S, A]) })#l,
         |      ({ type l[a] = B })#l
         |    ]
         |): B = ???
         |""".stripMargin
    runTestAssert[Stat](codeFolded, layout)(tree)

    val codeUnfolded =
      """|def foldStep(
         |    onGosub: ~>[
         |      (
         |        {
         |          type l[a] = (S[a], a => Free[S, A])
         |        }
         |      )#l,
         |      (
         |        {
         |          type l[a] = B
         |        }
         |      )#l
         |    ]
         |): B = ???
         |""".stripMargin
    runTestAssert[Stat](codeUnfolded, layout)(tree)
  }

}
