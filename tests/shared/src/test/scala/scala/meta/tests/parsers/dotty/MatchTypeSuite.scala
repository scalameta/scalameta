package scala.meta.tests.parsers.dotty

import scala.meta.*

class MatchTypeSuite extends BaseDottySuite {

  implicit def parseBlock(code: String, dialect: Dialect): Stat = blockStat(code)(dialect)

  test("simple")(
    runTestAssert[Stat](
      """|type Elem[X] = X match {
         |  case String => Char
         |  case Array[t] => t
         |}
         |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("Elem"),
      List(pparam("X")),
      Type.Match(
        pname("X"),
        List(TypeCase(pname("String"), pname("Char")), TypeCase(papply("Array", "t"), pname("t"))),
      ),
    )),
  )

  test("simple-indentation") {
    runTestAssert[Stat](
      """|type Elem[X] = 
         |  X match
         |    case String => 
         |      Char
         |    case Array[t] => t
         |""".stripMargin,
      assertLayout = Some(
        """|type Elem[X] = X match {
           |  case String => Char
           |  case Array[t] => t
           |}
           |""".stripMargin,
      ),
    )(Defn.Type(
      Nil,
      pname("Elem"),
      List(pparam("X")),
      Type.Match(
        pname("X"),
        List(TypeCase(pname("String"), pname("Char")), TypeCase(papply("Array", "t"), pname("t"))),
      ),
    ))
  }

  test("tuple")(
    runTestAssert[Stat](
      """|type Head[X <: Tuple] = X match {
         |  case (x1, ?) => x1
         |}
         |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("Head"),
      List(pparam("X", hiBound("Tuple"))),
      Type.Match(pname("X"), List(TypeCase(Type.Tuple(List(pname("x1"), pwildcard)), pname("x1")))),
    )),
  )

  test("recursive")(
    runTestAssert[Stat](
      """|type Len[X] <: Int = X match {
         |  case Unit => 0
         |  case x *: xs => S[Len[xs]]
         |}
         |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("Len"),
      List(pparam("X")),
      Type.Match(
        pname("X"),
        List(
          TypeCase(pname("Unit"), int(0)),
          TypeCase(pinfix("x", "*:", pname("xs")), papply("S", papply("Len", "xs"))),
        ),
      ),
      hiBound("Int"),
    )),
  )

  test("concat") {
    runTestAssert[Stat](
      """|type Concat[X <: Tuple, Y <: Tuple] <: Tuple = X match {
         |  case Unit => Y
         |  case x1 *: xs1 => x1 *: Concat[xs1, Y]
         |}
         |""".stripMargin,
    )(Defn.Type(
      Nil,
      pname("Concat"),
      List(pparam("X", hiBound("Tuple")), pparam("Y", hiBound("Tuple"))),
      Type.Match(
        pname("X"),
        List(
          TypeCase(pname("Unit"), pname("Y")),
          TypeCase(pinfix("x1", "*:", pname("xs1")), pinfix("x1", "*:", papply("Concat", "xs1", "Y"))),
        ),
      ),
      hiBound("Tuple"),
    ))
  }

  test("indent") {
    runTestAssert[Stat](
      """|type Elem[X] = X match
         |  case String => Char
         |  case Array[t] => t
         |
         |""".stripMargin,
      assertLayout = Some(
        """|type Elem[X] = X match {
           |  case String => Char
           |  case Array[t] => t
           |}
           |""".stripMargin,
      ),
    )(Defn.Type(
      Nil,
      pname("Elem"),
      List(pparam("X")),
      Type.Match(
        pname("X"),
        List(TypeCase(pname("String"), pname("Char")), TypeCase(papply("Array", "t"), pname("t"))),
      ),
    ))
  }

  test("double-newline") {
    runTestAssert[Stat](
      """|object match_types:
         |
         |  type Combine[Left, Right] = Left match
         |    case Unit => Right
         |
         |    case ? => Left
         |""".stripMargin,
      assertLayout = Some(
        """|object match_types {
           |  type Combine[Left, Right] = Left match {
           |    case Unit => Right
           |    case ? => Left
           |  }
           |}
           |""".stripMargin,
      ),
    )(Defn.Object(
      Nil,
      tname("match_types"),
      tpl(Defn.Type(
        Nil,
        pname("Combine"),
        List(pparam("Left"), pparam("Right")),
        Type.Match(
          pname("Left"),
          List(TypeCase(pname("Unit"), pname("Right")), TypeCase(pwildcard, pname("Left"))),
        ),
        noBounds,
      )),
    ))
  }

  test("wildcard") {
    implicit val dialect: Dialect = dialects.Scala3Future
    runTestAssert[Stat](
      """|object match_types:
         |  type Combine[L, R] = L match
         |    case Foo[_] => L
         |    case Bar[?] => L
         |    case _ => R
         |    case ? => L
         |""".stripMargin,
      assertLayout = Some(
        """|object match_types {
           |  type Combine[L, R] = L match {
           |    case Foo[?] => L
           |    case Bar[?] => L
           |    case _ => R
           |    case ? => L
           |  }
           |}
           |""".stripMargin,
      ),
    )(Defn.Object(
      Nil,
      tname("match_types"),
      tpl(Defn.Type(
        Nil,
        pname("Combine"),
        List(pparam("L"), pparam("R")),
        Type.Match(
          pname("L"),
          List(
            TypeCase(papply("Foo", pwildcard), pname("L")),
            TypeCase(papply("Bar", pwildcard), pname("L")),
            TypeCase(Type.PatWildcard(), pname("R")),
            TypeCase(pwildcard, pname("L")),
          ),
        ),
        noBounds,
      )),
    ))
  }

  test("#4015") {
    val code =
      """|type T1 = A[[T] =>> T match
         |    case _ => Int]
         |""".stripMargin
    val layout =
      """|type T1 = A[[T] =>> T match {
         |  case _ => Int
         |}]
         |""".stripMargin
    val tree = Defn.Type(
      Nil,
      pname("T1"),
      Nil,
      papply(
        "A",
        Type
          .Lambda(List(pparam("T")), Type.Match(pname("T"), List(TypeCase(Type.PatWildcard(), "Int")))),
      ),
      noBounds,
    )

    runTestAssert[Stat](code, layout)(tree)
  }

  test("function type in parens as a case pattern") {
    val code =
      """|type M[X] = X match {
         |  case (Int => Int) => Int
         |}
         |""".stripMargin
    val layout =
      """|type M[X] = X match {
         |  case (Int => Int) => Int
         |}
         |""".stripMargin
    val tpe = Type.Match(pname("X"), List(TypeCase(pfunc("Int")("Int"), "Int")))
    val tree = Defn.Type(Nil, pname("M"), List(pparam("X")), tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("wildcards in an infix type as a case pattern") {
    val code =
      """|type M[X] = X match {
         |  case A *: _ => Int
         |  case A *: ? => Int
         |  case ? *: A => Int
         |  case (A, B) *: _ => Int
         |  case (A, B) *: ? => Int
         |}
         |""".stripMargin
    val ab = Type.Tuple(List(pname("A"), pname("B")))
    val tpe = Type.Match(
      pname("X"),
      List(
        TypeCase(pinfix("A", "*:", pwildcard), "Int"),
        TypeCase(pinfix("A", "*:", pwildcard), "Int"),
        TypeCase(pinfix(pwildcard, "*:", "A"), "Int"),
        TypeCase(pinfix(ab, "*:", pwildcard), "Int"),
        TypeCase(pinfix(ab, "*:", pwildcard), "Int"),
      ),
    )
    val tree = Defn.Type(Nil, pname("M"), List(pparam("X")), tpe, noBounds)
    runTestAssert[Stat](code)(tree)
  }

  test("wildcard after a tuple as a case pattern, with `_` as a placeholder") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|type M[X] = X match {
         |  case (A, B) *: _ => Int
         |}
         |""".stripMargin
    val layout =
      """|type M[X] = X match {
         |  case (A, B) *: ? => Int
         |}
         |""".stripMargin
    val ab = Type.Tuple(List(pname("A"), pname("B")))
    val cases = List(TypeCase(pinfix(ab, "*:", pwildcard), "Int"))
    val tpe = Type.Match(pname("X"), cases)
    val tree = Defn.Type(Nil, pname("M"), List(pparam("X")), tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  private def checkCasePattern(pat: String, layout: String, tree: Type)(implicit
      loc: munit.Location,
      dialect: Dialect,
  ): Unit = {
    def code(pat: String) =
      s"""|type M[X] = X match {
          |  case $pat => Int
          |}
          |""".stripMargin
    val tpe = Type.Match(pname("X"), List(TypeCase(tree, "Int")))
    runTestAssert[Stat](code(pat), code(layout))(
      Defn.Type(Nil, pname("M"), List(pparam("X")), tpe, noBounds),
    )
  }

  /**
   * @param scala3
   *   the layout and the tree in `Scala3`
   * @param future
   *   the layout and the tree in `Scala3Future`
   */
  private def testCasePattern(pat: String)(scala3: (String, Type), future: (String, Type))(implicit
      loc: munit.Location,
  ): Unit = test(s"case pattern, $pat") {
    checkCasePattern(pat, scala3._1, scala3._2)(loc, dialects.Scala3)
    checkCasePattern(pat, future._1, future._2)(loc, dialects.Scala3Future)
  }

  private val placeholder = Type.AnonymousParam(None)
  private val tupleAB = Type.Tuple(List(pname("A"), pname("B")))

  private def namedTuple(b: Type) = Type
    .Tuple(List(Type.TypedParam("a", "A", Nil), Type.TypedParam("b", b, Nil)))

  testCasePattern("(A *: _)")(
    "A *: _" -> pinfix("A", "*:", pwildcard),
    "A *: ?" -> pinfix("A", "*:", pwildcard),
  )

  testCasePattern("(A *: ?)")(
    "A *: ?" -> pinfix("A", "*:", pwildcard),
    "A *: ?" -> pinfix("A", "*:", pwildcard),
  )

  testCasePattern("(A *: _) *: B")(
    "(A *: _) *: B" -> pinfix(pinfix("A", "*:", pwildcard), "*:", "B"),
    "(A *: ?) *: B" -> pinfix(pinfix("A", "*:", pwildcard), "*:", "B"),
  )

  testCasePattern("A *: (B *: _)")(
    "A *: B *: _" -> pinfix("A", "*:", pinfix("B", "*:", pwildcard)),
    "A *: B *: ?" -> pinfix("A", "*:", pinfix("B", "*:", pwildcard)),
  )

  testCasePattern("(A, _)")(
    "(A, _)" -> Type.Tuple(List(pname("A"), pwildcard)),
    "(A, ?)" -> Type.Tuple(List(pname("A"), pwildcard)),
  )

  testCasePattern("((A, _), B)")(
    "((A, _), B)" -> Type.Tuple(List(Type.Tuple(List(pname("A"), pwildcard)), pname("B"))),
    "((A, ?), B)" -> Type.Tuple(List(Type.Tuple(List(pname("A"), pwildcard)), pname("B"))),
  )

  testCasePattern("(A, B *: _)")(
    "(A, B *: _)" -> Type.Tuple(List(pname("A"), pinfix("B", "*:", pwildcard))),
    "(A, B *: ?)" -> Type.Tuple(List(pname("A"), pinfix("B", "*:", pwildcard))),
  )

  testCasePattern("A *: (B, _)")(
    "A *: (B, _)" -> pinfix("A", "*:", Type.Tuple(List(pname("B"), pwildcard))),
    "A *: (B, ?)" -> pinfix("A", "*:", Type.Tuple(List(pname("B"), pwildcard))),
  )

  testCasePattern("(a: A, b: _)")(
    "(a: A, b: _)" -> namedTuple(pwildcard),
    "(a: A, b: ?)" -> namedTuple(pwildcard),
  )

  testCasePattern("(_ => B)")(
    "(_ => B)" -> pfunc(pwildcard)("B"),
    "(? => B)" -> pfunc(pwildcard)("B"),
  )

  testCasePattern("(A => _)")(
    "(A => _)" -> pfunc("A")(pwildcard),
    "(A => ?)" -> pfunc("A")(pwildcard),
  )

  testCasePattern("((A, B) => C)")(
    "((A, B) => C)" -> pfunc("A", "B")("C"),
    "((A, B) => C)" -> pfunc("A", "B")("C"),
  )

  testCasePattern("((A, B) => _)")(
    "((A, B) => _)" -> pfunc("A", "B")(pwildcard),
    "((A, B) => ?)" -> pfunc("A", "B")(pwildcard),
  )

  testCasePattern("A *: ((B, C) => D)")(
    "A *: ((B, C) => D)" -> pinfix("A", "*:", pfunc("B", "C")("D")),
    "A *: ((B, C) => D)" -> pinfix("A", "*:", pfunc("B", "C")("D")),
  )

  testCasePattern("A *: (a: A, b: _)")(
    "A *: (a: A, b: _)" -> pinfix("A", "*:", namedTuple(pwildcard)),
    "A *: (a: A, b: ?)" -> pinfix("A", "*:", namedTuple(pwildcard)),
  )

  testCasePattern("(Foo[_], B)")(
    "(Foo[_], B)" -> Type.Tuple(List(papply("Foo", pwildcard), pname("B"))),
    "(Foo[?], B)" -> Type.Tuple(List(papply("Foo", pwildcard), pname("B"))),
  )

  testCasePattern("_")("_" -> Type.PatWildcard(), "_" -> Type.PatWildcard())

  testCasePattern("_ *: _")(
    "_ *: _" -> pinfix(pwildcard, "*:", pwildcard),
    "? *: ?" -> pinfix(pwildcard, "*:", pwildcard),
  )

  testCasePattern("A & _")(
    "A & _" -> pinfix("A", "&", pwildcard),
    "A & ?" -> pinfix("A", "&", pwildcard),
  )

  testCasePattern("OK[_, r]")(
    "OK[_, r]" -> papply("OK", pwildcard, "r"),
    "OK[?, r]" -> papply("OK", pwildcard, "r"),
  )

  testCasePattern("Two[Foo[_], _]")(
    "Two[Foo[_], _]" -> papply("Two", papply("Foo", pwildcard), pwildcard),
    "Two[Foo[?], ?]" -> papply("Two", papply("Foo", pwildcard), pwildcard),
  )

  testCasePattern("Foo[_] *: B")(
    "Foo[_] *: B" -> pinfix(papply("Foo", pwildcard), "*:", "B"),
    "Foo[?] *: B" -> pinfix(papply("Foo", pwildcard), "*:", "B"),
  )

  testCasePattern("Foo[(A, _)]")(
    "Foo[(A, _)]" -> papply("Foo", Type.Tuple(List(pname("A"), pwildcard))),
    "Foo[(A, ?)]" -> papply("Foo", Type.Tuple(List(pname("A"), pwildcard))),
  )

  testCasePattern("Foo[A *: _]")(
    "Foo[A *: _]" -> papply("Foo", pinfix("A", "*:", pwildcard)),
    "Foo[A *: ?]" -> papply("Foo", pinfix("A", "*:", pwildcard)),
  )

  testCasePattern("List[? <: Foo[_]]")(
    "List[? <: Foo[_]]" -> papply("List", pwildcard(hiBound(papply("Foo", pwildcard)))),
    "List[? <: Foo[?]]" -> papply("List", pwildcard(hiBound(papply("Foo", pwildcard)))),
  )

  testCasePattern("Foo[*]")(
    "Foo[*]" -> Type.AnonymousLambda(papply("Foo", placeholder)),
    "Foo[*]" -> Type.AnonymousLambda(papply("Foo", placeholder)),
  )

  testCasePattern("(A, B) & Foo[*]")(
    "(A, B) & Foo[*]" -> Type.AnonymousLambda(pinfix(tupleAB, "&", papply("Foo", placeholder))),
    "(A, B) & Foo[*]" -> Type.AnonymousLambda(pinfix(tupleAB, "&", papply("Foo", placeholder))),
  )

  test("scrutinee of a match type that starts with a tuple") {
    val code =
      """|type M = (A, B) & Foo[*] match {
         |  case C => Int
         |}
         |""".stripMargin
    val scrutinee = Type.AnonymousLambda(pinfix(tupleAB, "&", papply("Foo", placeholder)))
    val tpe = Type.Match(scrutinee, List(TypeCase("C", "Int")))
    runTestAssert[Stat](code)(Defn.Type(Nil, pname("M"), Nil, tpe, noBounds))
  }

  test("wildcard with bounds in a tuple as a case pattern") {
    val code =
      """|type M[X] = X match {
         |  case (A, _ <: B) => Int
         |}
         |""".stripMargin
    val pat = Type.Tuple(List(pname("A"), pwildcard(hiBound("B"))))
    val tpe = Type.Match(pname("X"), List(TypeCase(pat, "Int")))
    val tree = Defn.Type(Nil, pname("M"), List(pparam("X")), tpe, noBounds)
    runTestAssert[Stat](code)(tree)
  }

  test("`?` in parens as a case pattern") {
    val code =
      """|type M[X] = X match {
         |  case (A, B *: ?) => Int
         |  case (? => B) => Int
         |  case (A => ?) => Int
         |  case (a: A, b: ?) => Int
         |}
         |""".stripMargin
    val cases = List(
      TypeCase(Type.Tuple(List(pname("A"), pinfix("B", "*:", pwildcard))), "Int"),
      TypeCase(pfunc(pwildcard)("B"), "Int"),
      TypeCase(pfunc("A")(pwildcard), "Int"),
      TypeCase(namedTuple(pwildcard), "Int"),
    )
    val tree = Defn.Type(Nil, pname("M"), List(pparam("X")), Type.Match(pname("X"), cases), noBounds)
    runTestAssert[Stat](code)(tree)
  }

  test("wildcard with bounds in a tuple as a case pattern, with `_` as a placeholder") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|type M[X] = X match {
         |  case (A, _ <: B) => Int
         |}
         |""".stripMargin
    val layout =
      """|type M[X] = X match {
         |  case (A, ? <: B) => Int
         |}
         |""".stripMargin
    val pat = Type.Tuple(List(pname("A"), pwildcard(hiBound("B"))))
    val tpe = Type.Match(pname("X"), List(TypeCase(pat, "Int")))
    val tree = Defn.Type(Nil, pname("M"), List(pparam("X")), tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("wildcard in a tuple as a case pattern, in nested type arguments") {
    val code =
      """|type M = F[G[[X] =>> X match {
         |  case (A, _) => Int
         |}]]
         |""".stripMargin
    val pat = Type.Tuple(List(pname("A"), pwildcard))
    val lambda = Type.Lambda(List(pparam("X")), Type.Match(pname("X"), List(TypeCase(pat, "Int"))))
    val tree = Defn.Type(Nil, pname("M"), Nil, papply("F", papply("G", lambda)), noBounds)
    runTestAssert[Stat](code)(tree)
  }

  test("wildcard with a bound in type arguments as a case pattern") {
    val code =
      """|type M[X] = X match {
         |  case List[_ <: B] => Int
         |}
         |""".stripMargin
    val pat = papply("List", pwildcard(hiBound("B")))
    val tpe = Type.Match(pname("X"), List(TypeCase(pat, "Int")))
    val tree = Defn.Type(Nil, pname("M"), List(pparam("X")), tpe, noBounds)
    runTestAssert[Stat](code)(tree)
  }

  test("wildcard with a bound in type arguments as a case pattern, with `_` as a placeholder") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|type M[X] = X match {
         |  case List[_ <: B] => Int
         |}
         |""".stripMargin
    val layout =
      """|type M[X] = X match {
         |  case List[? <: B] => Int
         |}
         |""".stripMargin
    val pat = papply("List", pwildcard(hiBound("B")))
    val tpe = Type.Match(pname("X"), List(TypeCase(pat, "Int")))
    val tree = Defn.Type(Nil, pname("M"), List(pparam("X")), tpe, noBounds)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("wildcards in the scrutinee and the body of a match type") {
    val code =
      """|type M = Foo[_] match {
         |  case Foo[_] => Bar[_]
         |}
         |""".stripMargin
    val cases = List(TypeCase(papply("Foo", pwildcard), papply("Bar", pwildcard)))
    val tpe = Type.Match(papply("Foo", pwildcard), cases)
    runTestAssert[Stat](code)(Defn.Type(Nil, pname("M"), Nil, tpe, noBounds))
  }

  test("wildcards in the scrutinee and the body of a match type, with `_` as a placeholder") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|type M = Foo[_] match {
         |  case Foo[_] => Bar[_]
         |}
         |""".stripMargin
    val layout =
      """|type M = Foo[_] match {
         |  case Foo[?] => Bar[_]
         |}
         |""".stripMargin
    def lambda(name: String) = Type.AnonymousLambda(papply(name, placeholder))
    val cases = List(TypeCase(papply("Foo", pwildcard), lambda("Bar")))
    val tpe = Type.Match(lambda("Foo"), cases)
    runTestAssert[Stat](code, layout)(Defn.Type(Nil, pname("M"), Nil, tpe, noBounds))
  }

}
