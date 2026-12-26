package scala.meta.tests.parsers.dotty

import scala.meta.*

class NamedTuplesSuite extends BaseDottySuite {

  test("simple-named-term")(runTestAssert[Stat]("(a = 123, b = \"123\")")(Term.Tuple(
    List(Term.Assign(tname("a"), lit(123)), Term.Assign(tname("b"), lit("123"))),
  )))

  test("complex-named-term")(
    runTestAssert[Stat]("(a = 123, b = \"123\", c = (a = 123, d = 2.01d))")(Term.Tuple(List(
      Term.Assign(tname("a"), lit(123)),
      Term.Assign(tname("b"), lit("123")),
      Term.Assign(
        tname("c"),
        Term.Tuple(List(Term.Assign(tname("a"), lit(123)), Term.Assign(tname("d"), lit(2.01d)))),
      ),
    ))),
  )

  test("simple-named-type")(runTestAssert[Type]("(a: Int, b: String)")(Type.Tuple(List(
    Type.TypedParam(pname("a"), pname("Int"), Nil),
    Type.TypedParam(pname("b"), pname("String"), Nil),
  ))))

  test("simple-named-type-assign")(runTestAssert[Stat]("type T = (a: Int, b: String)")(Defn.Type(
    Nil,
    pname("T"),
    Nil,
    Type.Tuple(List(
      Type.TypedParam(pname("a"), pname("Int"), Nil),
      Type.TypedParam(pname("b"), pname("String"), Nil),
    )),
    noBounds,
  )))

  test("named-tuple-summon") {
    val code =
      """|val y = summon[Tuple2[Int, String] <:< (x: Int, y: String)]
         |""".stripMargin
    runTestAssert[Stat](code)(Defn.Val(
      Nil,
      List(patvar("y")),
      None,
      tapplytype(
        tname("summon"),
        pinfix(
          papply("Tuple2", "Int", "String"),
          "<:<",
          Type.Tuple(List(
            Type.TypedParam(pname("x"), pname("Int"), Nil),
            Type.TypedParam(pname("y"), pname("String"), Nil),
          )),
        ),
      ),
    ))
  }

  test("complex-named-type")(
    runTestAssert[Type]("(a: Int, b: String, c: (a: Int, d: Double))")(Type.Tuple(List(
      Type.TypedParam(pname("a"), pname("Int"), Nil),
      Type.TypedParam(pname("b"), pname("String"), Nil),
      Type.TypedParam(
        pname("c"),
        Type.Tuple(List(
          Type.TypedParam(pname("a"), pname("Int"), Nil),
          Type.TypedParam(pname("d"), pname("Double"), Nil),
        )),
        Nil,
      ),
    ))),
  )

  test("simple-named-pattern")(
    runTestAssert[Stat](
      """|a match {
         |  case (a = 123, b = "123") =>
         |}
         |""".stripMargin,
    )(tmatch(
      tname("a"),
      Case(
        Pat.Tuple(List(Pat.Assign(tname("a"), lit(123)), Pat.Assign(tname("b"), lit("123")))),
        None,
        blk(),
      ),
    )),
  )

  test("complex-named-pattern")(
    runTestAssert[Stat](
      """|a match {
         |  case (a = 123, b = (c = "123", d = 123)) =>
         |}
         |""".stripMargin,
    )(tmatch(
      tname("a"),
      Case(
        Pat.Tuple(List(
          Pat.Assign(tname("a"), lit(123)),
          Pat.Assign(
            tname("b"),
            Pat.Tuple(List(Pat.Assign(tname("c"), lit("123")), Pat.Assign(tname("d"), lit(123)))),
          ),
        )),
        None,
        blk(),
      ),
    )),
  )

  test("extractor with named fields: all") {
    val code =
      """|a match {
         |  case Foo(name = nme, id = 123) =>
         |}
         |""".stripMargin
    val tree = tmatch(
      "a",
      Case(
        patextract(tname("Foo"), Pat.Assign("name", patvar("nme")), Pat.Assign("id", lit(123))),
        None,
        blk(),
      ),
    )
    runTestAssert[Stat](code)(tree)
  }

  test("extractor with named fields: some, with varargs") {
    val code =
      """|a match {
         |  case Foo(x = y, z, rest*) =>
         |}
         |""".stripMargin
    val tree = tmatch(
      "a",
      Case(
        patextract(tname("Foo"), Pat.Assign("x", patvar("y")), patvar("z"), Pat.Repeated("rest")),
        None,
        blk(),
      ),
    )
    runTestAssert[Stat](code)(tree)
  }

  test("extractor with named fields: assignment") {
    val code = """val Foo(name = name, id = id) = Foo(name = "123", id = 456)"""
    val tree = Defn.Val(
      Nil,
      List(patextract("Foo", Pat.Assign("name", patvar("name")), Pat.Assign("id", patvar("id")))),
      None,
      tapply("Foo", Term.Assign("name", lit("123")), Term.Assign("id", lit(456))),
    )
    runTestAssert[Stat](code)(tree)
  }

  test("extractor with named fields: case clause only") {
    val code = """case (a = 123, b = (c = "123", d = 123)) =>"""
    val tree = Case(
      Pat.Tuple(List(
        Pat.Assign("a", lit(123)),
        Pat.Assign("b", Pat.Tuple(List(Pat.Assign("c", lit("123")), Pat.Assign("d", lit(123))))),
      )),
      None,
      blk(),
    )
    runTestAssert[Case](code)(tree)
  }

  test("sfmt#4948 single-value named tuple: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "(age = 2)"
    val layout = "age = 2"
    val tree = Term.Assign("age", lit(2))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("sfmt#4948 single-value named tuple: scala37") {
    implicit val dialect: Dialect = dialects.Scala37
    val code = "(age = 2)"
    val layout = "(age = 2)"
    val tree = Term.Tuple(List(Term.Assign("age", lit(2))))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("sfmt#4948 single-value named tuple in val rhs: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|{
         |  val _ = (age = 2)
         |}""".stripMargin
    val layout =
      """|{
         |  val _ = age = 2
         |}
         |""".stripMargin
    val tree = blk(Defn.Val(Nil, List(Pat.Wildcard()), None, Term.Assign("age", lit(2))))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("sfmt#4948 single-value named tuple in val rhs: scala37") {
    implicit val dialect: Dialect = dialects.Scala37
    val code =
      """|{
         |  val _ = (age = 2)
         |}""".stripMargin
    val layout =
      """|{
         |  val _ = (age = 2)
         |}
         |""".stripMargin
    val tree =
      blk(Defn.Val(Nil, List(Pat.Wildcard()), None, Term.Tuple(List(Term.Assign("age", lit(2))))))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("sfmt#4948 single-value named tuple extractor: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = """case (a = 123, b = (c = 123)) =>"""
    val layout = """case (a = 123, b = c = 123) =>"""
    val tree = Case(
      Pat.Tuple(List(Pat.Assign("a", lit(123)), Pat.Assign("b", Pat.Assign("c", lit(123))))),
      None,
      blk(),
    )
    runTestAssert[Case](code, layout)(tree)
  }

  test("sfmt#4948 single-value named tuple extractor: scala37") {
    implicit val dialect: Dialect = dialects.Scala37
    val code = """case (a = 123, b = (c = 123)) =>"""
    val layout = """case (a = 123, b = (c = 123)) =>"""
    val tree = Case(
      Pat.Tuple(
        List(Pat.Assign("a", lit(123)), Pat.Assign("b", Pat.Tuple(List(Pat.Assign("c", lit(123)))))),
      ),
      None,
      blk(),
    )
    runTestAssert[Case](code, layout)(tree)
  }

  test("sfmt#4948 single-value named tuple type: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = """type A = (a: Int)"""
    val layout = """type A = (a: Int)"""
    val tree = Defn.Type(Nil, pname("A"), Nil, Type.TypedParam("a", "Int", Nil), noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("sfmt#4948 single-value named tuple type: scala37") {
    implicit val dialect: Dialect = dialects.Scala37
    val code = """type A = (a: Int)"""
    val layout = """type A = (a: Int)"""
    val tree = Defn
      .Type(Nil, pname("A"), Nil, Type.Tuple(List(Type.TypedParam("a", "Int", Nil))), noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type of a val: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "val x: (a: Int) = ???"
    val layout = "val x: (a: Int) = ???"
    val tree = Defn.Val(Nil, List(patvar("x")), Some(Type.TypedParam("a", "Int", Nil)), "???")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple result type of a def: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "def f: (a: Int) = ???"
    val layout = "def f: (a: Int) = ???"
    val tree = Defn.Def(Nil, "f", Nil, Nil, Some(Type.TypedParam("a", "Int", Nil)), "???")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type of a parameter: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "def f(x: (a: Int)) = ???"
    val layout = "def f(x: (a: Int)) = ???"
    val tree = Defn
      .Def(Nil, "f", Nil, List(List(tparam("x", Type.TypedParam("a", "Int", Nil)))), None, "???")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type argument: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "val x: List[(a: Int)] = ???"
    val layout = "val x: List[(a: Int)] = ???"
    val tpe = papply("List", Type.TypedParam("a", "Int", Nil))
    val tree = Defn.Val(Nil, List(patvar("x")), Some(tpe), "???")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type, left of a type infix: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "type A = (a: Int) | B"
    val layout = "type A = (a: Int) | B"
    val tpe = pinfix(Type.TypedParam("a", "Int", Nil), "|", "B")
    val tree = Defn.Type(Nil, pname("A"), Nil, tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type, right of a type infix: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "type A = B | (a: Int)"
    val layout = "type A = B | (a: Int)"
    val tpe = pinfix("B", "|", Type.TypedParam("a", "Int", Nil))
    val tree = Defn.Type(Nil, pname("A"), Nil, tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type, result of a function type: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "type A = Int => (a: Int)"
    val layout = "type A = Int => (a: Int)"
    val tpe = pfunc("Int")(Type.TypedParam("a", "Int", Nil))
    val tree = Defn.Type(Nil, pname("A"), Nil, tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type inside a named tuple type: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "type A = (a: Int, b: (c: Int))"
    val layout = "type A = (a: Int, b: (c: Int))"
    val tpe = Type.Tuple(List(
      Type.TypedParam("a", "Int", Nil),
      Type.TypedParam("b", Type.TypedParam("c", "Int", Nil), Nil),
    ))
    val tree = Defn.Type(Nil, pname("A"), Nil, tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type inside a named tuple type: scala37") {
    implicit val dialect: Dialect = dialects.Scala37
    val code = "type A = (a: Int, b: (c: Int))"
    val layout = "type A = (a: Int, b: (c: Int))"
    val tpe = Type.Tuple(List(
      Type.TypedParam("a", "Int", Nil),
      Type.TypedParam("b", Type.Tuple(List(Type.TypedParam("c", "Int", Nil))), Nil),
    ))
    val tree = Defn.Type(Nil, pname("A"), Nil, tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type in an ascription: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "x: (a: Int)"
    val layout = "x: (a: Int)"
    val tree = Term.Ascribe("x", Type.TypedParam("a", "Int", Nil))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type in a typed pattern: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "case x: (a: Int) =>"
    val layout = "case x: (a: Int) =>"
    val tree = Case(Pat.Typed(patvar("x"), Type.TypedParam("a", "Int", Nil)), None, blk())
    runTestAssert[Case](code, layout)(tree)
  }

  test("single-value named tuple type as an upper bound: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "type A <: (a: Int)"
    val layout = "type A <: (a: Int)"
    val tree = Decl.Type(Nil, pname("A"), Nil, hiBound(Type.TypedParam("a", "Int", Nil)))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type as a lower bound: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "type A >: (a: Int)"
    val layout = "type A >: (a: Int)"
    val tree = Decl.Type(Nil, pname("A"), Nil, loBound(Type.TypedParam("a", "Int", Nil)))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type as a bound of a type parameter: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "def f[T <: (a: Int)] = ???"
    val layout = "def f[T <: (a: Int)] = ???"
    val tparams = List(pparam("T", hiBound(Type.TypedParam("a", "Int", Nil))))
    val tree = Defn.Def(Nil, "f", tparams, Nil, None, "???")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type of a repeated parameter: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "def f(xs: (a: Int)*) = ???"
    val layout = "def f(xs: (a: Int)*) = ???"
    val param = tparam("xs", Type.Repeated(Type.TypedParam("a", "Int", Nil)))
    val tree = Defn.Def(Nil, "f", Nil, List(List(param)), None, "???")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type of a by-name parameter: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "def f(x: => (a: Int)) = ???"
    val layout = "def f(x: => (a: Int)) = ???"
    val param = tparam("x", Type.ByName(Type.TypedParam("a", "Int", Nil)))
    val tree = Defn.Def(Nil, "f", Nil, List(List(param)), None, "???")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type, case body of a match type: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|type M[X] = X match {
         |  case Int => (a: Int)
         |}
         |""".stripMargin
    val layout =
      """|type M[X] = X match {
         |  case Int => (a: Int)
         |}
         |""".stripMargin
    val tpe = Type.Match(pname("X"), List(TypeCase("Int", Type.TypedParam("a", "Int", Nil))))
    val tree = Defn.Type(Nil, pname("M"), List(pparam("X")), tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type, body of a type lambda: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "type L = [X] =>> (a: X)"
    val layout = "type L = [X] =>> (a: X)"
    val tpe = Type.Lambda(List(pparam("X")), Type.TypedParam("a", "X", Nil))
    val tree = Defn.Type(Nil, pname("L"), Nil, tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type of an abstract val: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "val x: (a: Int)"
    val layout = "val x: (a: Int)"
    val tree = Decl.Val(Nil, List(patvar("x")), Type.TypedParam("a", "Int", Nil))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple result type of an abstract def: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "def f: (a: Int)"
    val layout = "def f: (a: Int)"
    val tree = Decl.Def(Nil, "f", Nil, Nil, Type.TypedParam("a", "Int", Nil))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type of a var: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "var x: (a: Int) = ???"
    val layout = "var x: (a: Int) = ???"
    val tree = Defn.Var(Nil, List(patvar("x")), Some(Type.TypedParam("a", "Int", Nil)), Some("???"))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type of an abstract var: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "var x: (a: Int)"
    val layout = "var x: (a: Int)"
    val tree = Decl.Var(Nil, List(patvar("x")), Type.TypedParam("a", "Int", Nil))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type of an abstract given: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "given x: (b: Int)"
    val tree = Decl.Given(Nil, "x", Nil, Type.TypedParam("b", "Int", Nil))
    runTestAssert[Stat](code)(tree)
  }

  test("single-value named tuple type, case pattern of a match type: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|type M[X] = X match {
         |  case (a: Int) => Int
         |}
         |""".stripMargin
    val layout =
      """|type M[X] = X match {
         |  case (a: Int) => Int
         |}
         |""".stripMargin
    val tpe = Type.Match(pname("X"), List(TypeCase(Type.TypedParam("a", "Int", Nil), "Int")))
    val tree = Defn.Type(Nil, pname("M"), List(pparam("X")), tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type of an anonymous using parameter: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "def f(using (a: Int)) = ???"
    val layout = "def f(using (a: Int)) = ???"
    val param = tparam(List(Mod.Using()), "", Type.TypedParam("a", "Int", Nil))
    val tree = Defn.Def(Nil, "f", Nil, List(List(param)), None, "???")
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type in a quote: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "'[(a: Int)]"
    val layout = "'[ (a: Int) ]"
    val tree = Term.QuotedMacroType(Type.TypedParam("a", "Int", Nil))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("single-value named tuple type of a given: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "given (b: Int) = b"
    val tree = Defn.GivenAlias(Nil, "", Nil, Type.TypedParam("b", "Int", Nil), "b")
    runTestAssert[Stat](code)(tree)
  }

  test("single-value named tuple type of a named given: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "given x: (b: Int) = ???"
    val tree = Defn.GivenAlias(Nil, "x", Nil, Type.TypedParam("b", "Int", Nil), "???")
    runTestAssert[Stat](code)(tree)
  }

  test("named tuple type of two values: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "type A = (a: Int, b: String)"
    val tpe = Type.Tuple(List(Type.TypedParam("a", "Int", Nil), Type.TypedParam("b", "String", Nil)))
    val tree = Defn.Type(Nil, pname("A"), Nil, tpe, noBounds)
    runTestAssert[Stat](code)(tree)
  }

  test("dependent function type: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code = "type A = (a: Int) => a.T"
    val tpe = pfunc(Type.TypedParam("a", "Int", Nil))(pselect("a", "T"))
    val tree = Defn.Type(Nil, pname("A"), Nil, tpe, noBounds)
    runTestAssert[Stat](code)(tree)
  }

  test("placeholder as a value of a named tuple") {
    implicit val dialect: Dialect = dialects.Scala37
    val args = List(Term.Assign("a", Term.Placeholder()), Term.Assign("b", lit(1)))
    val tree = Term.AnonymousFunction(Term.Tuple(args))
    runTestAssert[Stat]("(a = _, b = 1)")(tree)
  }

  test("placeholder as the value of a single-value named tuple") {
    implicit val dialect: Dialect = dialects.Scala37
    val assign = Term.Assign("a", Term.Placeholder())
    val layout = "(a = _)"
    val tree = Term.AnonymousFunction(Term.Tuple(List(assign)))
    runTestAssert[Stat]("(a = _)", layout)(tree)
  }

  test("placeholder in a value of a named tuple") {
    implicit val dialect: Dialect = dialects.Scala37
    val value = Term.AnonymousFunction(tselect(Term.Placeholder(), "foo"))
    val tree = Term.Tuple(List(Term.Assign("a", value), Term.Assign("b", lit(1))))
    runTestAssert[Stat]("(a = _.foo, b = 1)")(tree)
  }

  test("placeholder as a value of a named tuple, infix argument") {
    implicit val dialect: Dialect = dialects.Scala37
    val args = List(Term.Assign("a", Term.Placeholder()), Term.Assign("b", lit(1)))
    val tree = Term.AnonymousFunction(tinfix("x", "op", args*))
    runTestAssert[Stat]("x op (a = _, b = 1)")(tree)
  }

  test("placeholder as the value of a single-value named tuple, infix argument") {
    implicit val dialect: Dialect = dialects.Scala37
    val assign = Term.Assign("a", Term.Placeholder())
    val tree = Term.AnonymousFunction(tinfix("x", "op", Term.Tuple(List(assign))))
    runTestAssert[Stat]("x op (a = _)")(tree)
  }

  test("placeholder in the left side of an assignment in parentheses") {
    implicit val dialect: Dialect = dialects.Scala37
    val tree = Term.AnonymousFunction(Term.Assign(tselect(Term.Placeholder(), "a"), lit(1)))
    runTestAssert[Stat]("(_.a = 1)", "_.a = 1")(tree)
  }

  test("placeholder as the value of a single-value named tuple, after a condition") {
    implicit val dialect: Dialect = dialects.Scala37
    val assign = Term.Assign("x", Term.Placeholder())
    val layout =
      """|if (a) (x = _)
         |else b""".stripMargin
    val tree = Term.If("a", Term.AnonymousFunction(Term.Tuple(List(assign))), "b", Nil)
    runTestAssert[Stat]("if (a) (x = _) else b", layout)(tree)
  }

  test("placeholder as the value of an assignment in a tuple: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val assign = Term.Assign("a", Term.Placeholder())
    val tree = Term.Tuple(List(Term.AnonymousFunction(assign), lit(1)))
    runTestAssert[Stat]("(a = _, 1)")(tree)
  }

}
