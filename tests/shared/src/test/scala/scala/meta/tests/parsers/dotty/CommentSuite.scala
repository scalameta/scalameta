package scala.meta.tests.parsers.dotty

import scala.meta.*
import scala.meta.internal.prettyprinters.TreeSyntax

class CommentSuite extends BaseDottySuite {

  test("class: comment after name, extends on the next line") {
    val code =
      """|class A // c
         |  extends B
         |""".stripMargin
    val layout =
      """|class A // c
         |  extends B
         |""".stripMargin
    val tree = Defn.Class(
      Nil,
      Type.Name.newBuilder("A").endComment(Seq("// c")).result(),
      Type.ParamClause(Nil),
      EmptyCtor(),
      tpl(List(init("B")), Nil),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("if: comment after thenp") {
    val code =
      """|if (a) b // c
         |else d
         |""".stripMargin
    val layout =
      """|if (a) b // c
         |else d
         |""".stripMargin
    val tree = Term.If(tname("a"), tnameComments("b")()("// c"), tname("d"))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("try: comment after expr") {
    val code =
      """|try a // c
         |catch { case _ => b }
         |""".stripMargin
    val layout =
      """|try a // c
         |catch {
         |  case _ => b
         |}
         |""".stripMargin
    val tree = Term
      .Try(tnameComments("a")()("// c"), List(Case(Pat.Wildcard(), None, tname("b"))), None)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("try: comment after catch block") {
    val code =
      """|try a
         |catch { case _ => b } // c
         |finally d
         |""".stripMargin
    val layout =
      """|try a
         |catch {
         |  case _ => b
         |} // c
         |finally d
         |""".stripMargin
    val tree = Term.Try(
      tname("a"),
      Some(
        Term.CasesBlock.newBuilder(List(Case(Pat.Wildcard(), None, tname("b"))))
          .endComment(Seq("// c")).result(),
      ),
      Some(tname("d")),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("try: same-line catch case in a match case, semicolon, DSLC, next case") {
    val code =
      """|def f = x match
         |  case 1 => try a catch case e => b; // c
         |  case 2 => d
         |""".stripMargin
    val layout =
      """|def f = x match {
         |  case 1 =>
         |    try a
         |    catch {
         |      case e => b // c
         |    }
         |  case 2 =>
         |    d
         |}
         |""".stripMargin
    checkComments(code, layout)("end Term.Name: // c")
  }

  test("try: same-line catch case in a match case, semicolon, MLC, next case") {
    val code =
      """|def f = x match
         |  case 1 => try a catch case e => b; /* c */
         |  case 2 => d
         |""".stripMargin
    val layout =
      """|def f = x match {
         |  case 1 =>
         |    try a
         |    catch {
         |      case e => b /* c */
         |    }
         |  case 2 =>
         |    d
         |}
         |""".stripMargin
    checkComments(code, layout)("end Term.Name: /* c */")
  }

  test("do: comment after body") {
    val code =
      """|do a // c
         |while (b)
         |""".stripMargin
    val layout =
      """|do a // c
         |while (b)
         |""".stripMargin
    val tree = Term.Do(tnameComments("a")()("// c"), tname("b"))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("match: comment after expr") {
    val code =
      """|foo // c
         |  match { case _ => 1 }
         |""".stripMargin
    val layout =
      """|foo // c
         |match {
         |  case _ => 1
         |}
         |""".stripMargin
    val tree = tmatch(tnameComments("foo")()("// c"), Case(Pat.Wildcard(), None, int(1)))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("type infix: comment after op") {
    val code =
      """|type T = A & // c
         |  B
         |""".stripMargin
    val layout =
      """|type T = A & // c
         |  B
         |""".stripMargin
    val tree = Defn.Type(
      Nil,
      pname("T"),
      Nil,
      Type.ApplyInfix(
        pname("A"),
        Type.Name.newBuilder("&").endComment(Seq("// c")).result(),
        pname("B"),
      ),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("val: comment after =") {
    val code =
      """|val x = // c
         |  1
         |""".stripMargin
    val layout =
      """|val x = // c
         |  1
         |""".stripMargin
    val tree = Defn
      .Val(Nil, List(patvar("x")), None, Lit.Int.newBuilder(1).begComment(Seq("// c")).result())
    runTestAssert[Stat](code, layout)(tree)
  }

  test("throw: comment after keyword") {
    val code =
      """|def f = throw // c
         |  e
         |""".stripMargin
    val layout =
      """|def f = throw // c
         |  e
         |""".stripMargin
    val tree = Defn.Def(Nil, tname("f"), Nil, Nil, None, Term.Throw(tnameComments("e")("// c")()))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("function: comment after arrow") {
    val code =
      """|(x: Int) => // c
         |  x
         |""".stripMargin
    val layout =
      """|(x: Int) => // c
         |  x
         |""".stripMargin
    val tree = tfunc(tparam("x", "Int"))(tnameComments("x")("// c")())
    runTestAssert[Stat](code, layout)(tree)
  }

  test("case: comment after arrow, one-liner") {
    val code =
      """|x match {
         |  case 1 => // c
         |    2
         |}
         |""".stripMargin
    val layout =
      """|x match {
         |  case 1 => // c
         |    2
         |}
         |""".stripMargin
    val tree =
      tmatch(tname("x"), Case(int(1), None, Lit.Int.newBuilder(2).begComment(Seq("// c")).result()))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("return: comment after keyword, expr on the next line") {
    val code =
      """|def f = return // c
         |  1
         |""".stripMargin
    val layout =
      """|def f = return // c
         |  1
         |""".stripMargin
    val body = Term.Return(Lit.Int.newBuilder(1).begComment(Seq("// c")).result())
    val tree = Defn.Def(Nil, tname("f"), Nil, Nil, None, body)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("return: comment after keyword, expr on the same line") {
    val code = "def f = return /* c */ 1"
    val layout =
      """|def f = return /* c */ 1
         |""".stripMargin
    val body = Term.Return(Lit.Int.newBuilder(1).begComment(Seq("/* c */")).result())
    val tree = Defn.Def(Nil, tname("f"), Nil, Nil, None, body)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("if: block comment after cond, body on the same line") {
    val code = "if (a) /* c */ b"
    val layout =
      """|if (a) /* c */ b
         |""".stripMargin
    val tree = Term.If(tname("a"), tnameComments("b")("/* c */")(), Lit.Unit())
    runTestAssert[Stat](code, layout)(tree)
  }

  test("while: block comment after cond, body on the same line") {
    val code = "while (a) /* c */ b"
    val layout =
      """|while (a) /* c */ b
         |""".stripMargin
    val tree = Term.While(tname("a"), tnameComments("b")("/* c */")())
    runTestAssert[Stat](code, layout)(tree)
  }

  test("if: block comment after cond, body with a placeholder in a tuple") {
    val code = "if (a) /* c */ (_, 1) else b"
    val layout =
      """|if (a) /* c */ (_, 1)
         |else b
         |""".stripMargin
    val args = List(Term.Placeholder(), lit(1))
    val tuple = Term.Tuple.newBuilder(args).begComment(Seq("/* c */")).result()
    val thenp = Term.AnonymousFunction.newBuilder(tuple).begComment(tuple.begComment).result()
    val tree = Term.If(tname("a"), thenp, tname("b"))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("if: comment after cond, body on the next line") {
    val code =
      """|if (a) // c
         |  b
         |else d
         |""".stripMargin
    val layout =
      """|if (a) // c
         |  b
         |else d
         |""".stripMargin
    val tree = Term.If(tname("a"), tnameComments("b")("// c")(), tname("d"))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("while: comment after cond, body on the next line") {
    val code =
      """|while (a) // c
         |  b
         |""".stripMargin
    val layout =
      """|while (a) // c
         |  b
         |""".stripMargin
    val tree = Term.While(tname("a"), tnameComments("b")("// c")())
    runTestAssert[Stat](code, layout)(tree)
  }

  test("line comment at end of input") {
    val x = term("x // X")
    assertEquals(x.endComment.get.values.last.newlinesAfter, 1)
    assertSyntax("func(\n  x // X\n)")(Term.Apply(tname("func"), Term.ArgClause(List(x))))
  }

  test("block comment at end of input") {
    val x = term("x /* X */")
    assertEquals(x.endComment.get.values.last.newlinesAfter, 1)
    assertSyntax("func(\n  x /* X */\n)")(Term.Apply(tname("func"), Term.ArgClause(List(x))))
  }

  test("line comment at start of input") {
    val x = term("// X\nx")
    assertEquals(x.begComment.get.newlinesBefore, 0)
    assertSyntax("val y = // X\n  x")(Defn.Val(Nil, List(patvar("y")), None, x))
  }

  test("block comment at start of input") {
    val x = term("/* X */ x")
    assertEquals(x.begComment.get.newlinesBefore, 0)
    assertSyntax("val y = /* X */ x")(Defn.Val(Nil, List(patvar("y")), None, x))
  }

  test("infix: comment on its own line after op") {
    val code =
      """|a op
         |  // foo
         |  b
         |""".stripMargin
    val layout =
      """|a op
         |  // foo
         |  b
         |""".stripMargin
    val tree = Term.ApplyInfix(
      tname("a"),
      tname("op"),
      Type.ArgClause(Nil),
      Term.ArgClause.newBuilder(List(tname("b"))).begComment(detachedComments("// foo")).result(),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("infix: block comment on its own line after op") {
    val code =
      """|a op
         |  /* foo */ b
         |""".stripMargin
    val layout =
      """|a op
         |  /* foo */ b
         |""".stripMargin
    val tree = Term.ApplyInfix(
      tname("a"),
      tname("op"),
      Type.ArgClause(Nil),
      Term.ArgClause.newBuilder(List(tname("b"))).begComment(detachedComments("/* foo */")).result(),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("infix: comment inside parens after op") {
    val code =
      """|a op (
         |  // foo
         |  b
         |)
         |""".stripMargin
    val layout =
      """|a op
         |  // foo
         |  b
         |""".stripMargin
    val tree = Term.ApplyInfix(tname("a"), tname("op"), Nil, List(tnameComments("b")("// foo")()))
    parseAndCheckTree[Stat](code, layout)(tree)
    val reparsed = Term.ApplyInfix(
      tname("a"),
      tname("op"),
      Type.ArgClause(Nil),
      Term.ArgClause.newBuilder(List(tname("b"))).begComment(detachedComments("// foo")).result(),
    )
    runTestAssert[Stat](layout)(reparsed)
  }

  test("infix: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f =
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  a
         |  /* x
         |
         |     y */
         |  +b
         |}
         |""".stripMargin,
    )(
      """|beg Term.ApplyUnary, Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix: MLC without a blank line, leading operator on the next line") {
    val code =
      """|def f =
         |  a
         |  /* x
         |     y */
         |  + b
         |""".stripMargin
    checkComments(
      code,
      """|def f = a
         |  /* x
         |     y */
         |  + b
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |     y */""".stripMargin,
    )
  }

  test("infix: MLC with a line of spaces, leading operator on the next line") {
    val code =
      """|def f =
         |  a
         |  /* x
         |~~
         |     y */
         |  + b
         |""".stripMargin.replace("~", " ")
    checkComments(
      code,
      """|def f = {
         |  a
         |  /* x
         |~~
         |     y */
         |  +b
         |}
         |""".stripMargin.replace("~", " "),
    )(
      """|beg Term.ApplyUnary, Term.Name: /* x
         |~~
         |     y */""".stripMargin.replace("~", " "),
    )
  }

  test("infix: MLC with a line of `*`, leading operator on the next line") {
    val code =
      """|def f =
         |  a
         |  /*
         |   * x
         |   *
         |   * y
         |   */
         |  + b
         |""".stripMargin
    checkComments(
      code,
      """|def f = a
         |  /*
         |   * x
         |   *
         |   * y
         |   */
         |  + b
         |""".stripMargin,
    )(
      """|beg Term.Name: /*
         |   * x
         |   *
         |   * y
         |   */""".stripMargin,
    )
  }

  test("infix: MLC that opens with `//`, with a blank line, leading operator on the next line") {
    val code =
      """|def f =
         |  a
         |  /*// x
         |
         |     y */
         |  + b
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  a
         |  /*// x
         |
         |     y */
         |  +b
         |}
         |""".stripMargin,
    )(
      """|beg Term.ApplyUnary, Term.Name: /*// x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix: MLC with a blank line after the operand, leading operator on the next line") {
    val code =
      """|def f =
         |  a /* x
         |
         |     y */
         |  + b
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  a /* x
         |
         |     y */
         |  +b
         |}
         |""".stripMargin,
    )(
      """|end Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix: MLC with a blank line, leading operator on its last line") {
    val code =
      """|def f =
         |  a
         |  /* x
         |
         |     y */ + b
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  a
         |  /* x
         |
         |     y */ +b
         |}
         |""".stripMargin,
    )(
      """|beg Term.ApplyUnary, Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix: MLC with a blank line after the operand, leading operator on its last line") {
    val code =
      """|def f =
         |  a /* x
         |
         |     y */ + b
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  a /* x
         |
         |     y */
         |  +b
         |}
         |""".stripMargin,
    )(
      """|end Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = (
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (a
         |  /* x
         |
         |     y */
         |  + b)
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("anonymous type parameter in a type infix chain: DSLC after the operand, operator on the next line") {
    val code =
      """|type T = H[
         |  G[F[_ op B // c
         |  op2 C]]
         |]
         |""".stripMargin
    checkComments(
      code,
      """|type T = H[
         |  G[
         |    F[
         |      _ op B // c
         |        op2 C
         |    ]
         |  ]
         |]
         |""".stripMargin,
    )("end Type.ApplyInfix, Type.Name: // c")
  }

  test("type lambda in parens: DSLC before an alphanumeric operator") {
    val code =
      """|type T = (*
         |  // c
         |  op B)
         |""".stripMargin
    checkComments(
      code,
      """|type T = (*
         |  // c
         |  op B)
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("lambda in parens: MLC with a blank line, leading operator on the next line") {
    val code =
      """|val g: Int => Int = (_
         |  /* x
         |
         |     y */
         |  + 1)
         |""".stripMargin
    checkComments(code)(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("lambda chain in parens: MLC with a blank line, leading operators on the next lines") {
    val code =
      """|val g: Int => Int = (_
         |  /* x
         |
         |     y */
         |  + 1
         |  + 2)
         |""".stripMargin
    checkComments(
      code,
      """|val g: Int => Int = _
         |  /* x
         |
         |     y */
         |  + 1 + 2
         |""".stripMargin,
      reprintError = "illegal start of definition `identifier`",
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("apply: MLC with a blank line, deeper paren on the next line") {
    val code =
      """|def f =
         |  foo
         |  /* x
         |
         |     y */
         |    (z)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (foo
         |/* x
         |
         |     y */
         |  (z))
         |""".stripMargin,
    )(
      """|beg Term.ArgClause: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("apply: MLC without a blank line, deeper paren on the next line") {
    val code =
      """|def f =
         |  foo
         |  /* x
         |     y */
         |    (z)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo
         |/* x
         |     y */
         |  (z)
         |""".stripMargin,
    )(
      """|beg Term.ArgClause: /* x
         |     y */""".stripMargin,
    )
  }

  test("apply: MLC with a blank line, deeper brace on the next line") {
    val code =
      """|def f =
         |  foo
         |  /* x
         |
         |     y */
         |    { z }
         |""".stripMargin
    checkComments(
      code,
      """|def f = (foo
         |  /* x
         |
         |     y */
         |  {
         |    z
         |  })
         |""".stripMargin,
    )(
      """|beg Term.ArgClause, Term.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("apply: MLC without a blank line, deeper brace on the next line") {
    val code =
      """|def f =
         |  foo
         |  /* x
         |     y */
         |    { z }
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo
         |  /* x
         |     y */
         |  {
         |    z
         |  }
         |""".stripMargin,
    )(
      """|beg Term.ArgClause, Term.Block: /* x
         |     y */""".stripMargin,
    )
  }

  test("apply with a block in parens: MLC with a blank line after the brace, leading operator after the parens") {
    val code =
      """|def f = foo({ z } /* x
         |
         |   y */) + c
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo({
         |  z
         |} /* x
         |
         |   y */ ) + c
         |""".stripMargin,
    )(
      """|end Term.Block: /* x
         |
         |   y */""".stripMargin,
    )
  }

  test("new: MLC with a blank line, brace on the next line") {
    val code =
      """|def f =
         |  new A
         |  /* x
         |
         |     y */
         |  { def g = 1 }
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  new A
         |  /* x
         |
         |     y */
         |  {
         |    def g = 1
         |  }
         |}
         |""".stripMargin,
    )(
      """|beg Term.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("new: MLC without a blank line, brace on the next line") {
    val code =
      """|def f =
         |  new A
         |  /* x
         |     y */
         |  { def g = 1 }
         |""".stripMargin
    checkComments(
      code,
      """|def f = new A
         |/* x
         |     y */
         |{
         |  def g = 1
         |}
         |""".stripMargin,
    )(
      """|beg Template.Body: /* x
         |     y */""".stripMargin,
    )
  }

  test("template: MLC with a blank line, brace on the next line") {
    val code =
      """|object A:
         |  class B extends C
         |  /* x
         |
         |     y */
         |  { def g = 1 }
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  class B extends C
         |  /* x
         |
         |     y */
         |  {
         |    def g = 1
         |  }
         |}
         |""".stripMargin,
    )(
      """|beg Term.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("template: MLC without a blank line, brace on the next line") {
    val code =
      """|object A:
         |  class B extends C
         |  /* x
         |     y */
         |  { def g = 1 }
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  class B extends C
         |  /* x
         |     y */
         |  {
         |    def g = 1
         |  }
         |}
         |""".stripMargin,
    )(
      """|beg Template.Body: /* x
         |     y */""".stripMargin,
    )
  }

  test("stat: MLC with a blank line, statement on the next line") {
    val code =
      """|def f =
         |  a
         |  /* x
         |
         |     y */
         |  b
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  a
         |  /* x
         |
         |     y */
         |  b
         |}
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("case: MLC with a blank line, case on the next line") {
    val code =
      """|def f = x match
         |  case 1 => a
         |  /* x
         |
         |     y */
         |  case 2 => b
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case 1 => a
         |  /* x
         |
         |     y */
         |  case 2 => b
         |}
         |""".stripMargin,
    )(
      """|beg Case: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("outdent: MLC with a blank line, outdented statement on the next line") {
    val code =
      """|object A:
         |  def f =
         |    a
         |  /* x
         |
         |     y */
         |  def g = 1
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f = a
         |  /* x
         |
         |     y */
         |  def g = 1
         |}
         |""".stripMargin,
    )(
      """|beg Defn.Def: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens: MLC with a blank line after the operand, leading operator on the next line") {
    val code =
      """|def f = (
         |  a /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (a /* x
         |
         |     y */
         |) + b
         |""".stripMargin,
    )(
      """|end Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens: MLC with a blank line, leading operator on its last line") {
    val code =
      """|def f = (
         |  a
         |  /* x
         |
         |     y */ + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (a
         |  /* x
         |
         |     y */ + b)
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens: MLC with a blank line after the operand, leading operator on its last line") {
    val code =
      """|def f = (
         |  a /* x
         |
         |     y */ + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (a /* x
         |
         |     y */ ) + b
         |""".stripMargin,
    )(
      """|end Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens: MLC with a blank line after a trailing operator") {
    val code =
      """|def f = (
         |  a + /* x
         |
         |     y */
         |  b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (a + /* x
         |
         |     y */
         |  b)
         |""".stripMargin,
    )(
      """|end Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens: MLC with a blank line on the line after a trailing operator") {
    val code =
      """|def f = (
         |  a +
         |  /* x
         |
         |     y */
         |  b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (a +
         |  /* x
         |
         |     y */
         |  b)
         |""".stripMargin,
    )(
      """|beg Term.ArgClause, Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test(
    "infix in parens: MLC after the operand, then a blank line, leading operator on the next line",
  ) {
    val code =
      """|def f = (
         |  a
         |  /* c */
         |
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (a
         |  /* c */
         |
         |  + b)
         |""".stripMargin,
    )("beg Term.Name: /* c */")
  }

  test("infix in parens: MLC after the operand, then a blank line, leading operator, ASLC after the paren") {
    val code =
      """|def f = (
         |  a
         |  /* c */
         |
         |  + b
         |) // d
         |""".stripMargin
    checkComments(
      code,
      """|def f = (a
         |  /* c */
         |
         |  + b) // d
         |""".stripMargin,
    )("end Defn.Def, Term.ApplyInfix, Term.ArgClause, Term.Name: // d", "beg Term.Name: /* c */")
  }

  test("infix in parens: MLC after the operand, then a blank line, leading operator, ASLC before the paren") {
    val code =
      """|def f = (
         |  a
         |  /* c */
         |
         |  + b // d
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (a
         |  /* c */
         |
         |  + b) // d
         |""".stripMargin,
      reprinted = Seq(
        "end Defn.Def, Term.ApplyInfix, Term.ArgClause, Term.Name: // d",
        "beg Term.Name: /* c */",
      ),
    )("end Term.ApplyInfix, Term.ArgClause, Term.Name: // d", "beg Term.Name: /* c */")
  }

  test("infix arg in parens: MLC with a blank line before the operand") {
    val code =
      """|object A {
         |  def f = a + (
         |    /* x
         |
         |       y */
         |    b
         |  )
         |}
         |""".stripMargin
    checkComments(code)(
      """|beg Term.Name: /* x
         |
         |       y */""".stripMargin,
    )
  }

  test("infix arg in parens: MLC with a blank line after the operand, leading operator after the parens") {
    val code =
      """|def f =
         |  a + (b /* x
         |
         |     y */) + c
         |""".stripMargin
    checkComments(
      code,
      """|def f = a + (b /* x
         |
         |     y */ ) + c
         |""".stripMargin,
    )(
      """|end Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("type infix in parens: MLC with a blank line, leading operator on the next line") {
    val code =
      """|type T = (
         |  A
         |  /* x
         |
         |     y */
         |  | B
         |)
         |""".stripMargin
    checkComments(
      code,
      """|type T = (A
         |  /* x
         |
         |     y */
         |  | B)
         |""".stripMargin,
    )(
      """|beg Type.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("type infix in parens: MLC with a blank line on the line after a trailing operator") {
    val code =
      """|type T = (
         |  A |
         |  /* x
         |
         |     y */
         |  B
         |)
         |""".stripMargin
    checkComments(
      code,
      """|type T = (A |
         |  /* x
         |
         |     y */
         |  B)
         |""".stripMargin,
    )(
      """|beg Type.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("pattern infix: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = x match
         |  case a
         |    /* x
         |
         |       y */
         |    :: b =>
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case (a
         |    /* x
         |
         |       y */
         |    :: b) =>
         |}
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |       y */""".stripMargin,
    )
  }

  test("for: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = for (
         |  x <- a
         |  /* x
         |
         |     y */
         |  + b
         |) yield x
         |""".stripMargin
    checkComments(
      code,
      """|def f = for {
         |    x <- (a
         |      /* x
         |
         |     y */
         |      + b)
         |  }
         |  yield x
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("new in parens: MLC with a blank line, brace on the next line") {
    val code =
      """|def f = (
         |  new A
         |  /* x
         |
         |     y */
         |  { def g = 1 }
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (new A
         |/* x
         |
         |     y */
         |{
         |  def g = 1
         |})
         |""".stripMargin,
    )(
      """|beg Template.Body: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("new in parens: MLC with a blank line after the type, brace on the next line") {
    val code =
      """|def f = (
         |  new A /* x
         |
         |     y */
         |  { def g = 1 }
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (new A /* x
         |
         |     y */
         |  { def g = 1 })
         |""".stripMargin,
    )(
      """|end Init, Type.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("refinement in parens: MLC with a blank line, brace on the next line") {
    val code =
      """|type T = (
         |  A
         |  /* x
         |
         |     y */
         |  { def g: Int }
         |)
         |""".stripMargin
    checkComments(
      code,
      """|type T = (A
         |  /* x
         |
         |     y */
         |  {
         |    def g: Int
         |  })
         |""".stripMargin,
    )(
      """|beg Stat.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("refinement in parens: MLC with a blank line after the type, brace on the next line") {
    val code =
      """|type T = (
         |  A /* x
         |
         |     y */
         |  { def g: Int }
         |)
         |""".stripMargin
    checkComments(
      code,
      """|type T = (A /* x
         |
         |     y */
         |  {
         |    def g: Int
         |  })
         |""".stripMargin,
    )(
      """|end Type.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix: MLC with a blank line of CRLFs, leading operator on the next line") {
    val code =
      """|def f =
         |  a
         |  /* x~
         |~
         |     y */
         |  + b
         |""".stripMargin.replace("~", "\r")
    checkComments(
      code,
      """|def f = {
         |  a
         |  /* x
         |
         |     y */
         |  +b
         |}
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.ApplyUnary, Term.Name: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.ApplyUnary, Term.Name: /* x
         |
         |     y */""".stripMargin.replace("\n", "\r\n"),
    )
  }

  test("infix: MLC with two lone CRs, leading operator on the next line") {
    val code =
      """|def f =
         |  a
         |  /* x~~     y */
         |  + b
         |""".stripMargin.replace("~", "\r")
    checkComments(
      code,
      """|def f = {
         |  a
         |  /* x
         |
         |     y */
         |  +b
         |}
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.ApplyUnary, Term.Name: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.ApplyUnary, Term.Name: /* x
         |
         |     y */""".stripMargin.replace("\n", "\r"),
    )
  }

  test("infix: MLC with one lone CR, leading operator on the next line") {
    val code =
      """|def f =
         |  a
         |  /* x~     y */
         |  + b
         |""".stripMargin.replace("~", "\r")
    checkComments(
      code,
      """|def f = a
         |  /* x
         |     y */
         |  + b
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.Name: /* x
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.Name: /* x
         |     y */""".stripMargin.replace("\n", "\r"),
    )
  }

  test("infix: MLC with a line feed and a lone CR, leading operator on the next line") {
    val code =
      """|def f =
         |  a
         |  /* x
         |~     y */
         |  + b
         |""".stripMargin.replace("~", "\r")
    checkComments(
      code,
      """|def f = {
         |  a
         |  /* x
         |
         |     y */
         |  +b
         |}
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.ApplyUnary, Term.Name: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.ApplyUnary, Term.Name: /* x
         |
         |     y */""".stripMargin.replace("\n\n", "\n\r"),
    )
  }

  test("infix in parens: MLC with two lone CRs, leading operator on the next line") {
    val code =
      """|def f = (
         |  a
         |  /* x~~     y */
         |  + b
         |)
         |""".stripMargin.replace("~", "\r")
    checkComments(
      code,
      """|def f = (a
         |  /* x
         |
         |     y */
         |  + b)
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.Name: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin.replace("\n", "\r"),
    )
  }

  test("infix: MLC with a lone CR and a CRLF, leading operator on the next line") {
    val code =
      """|def f =
         |  a
         |  /* x~~
         |     y */
         |  + b
         |""".stripMargin.replace("~", "\r")
    checkComments(
      code,
      """|def f = {
         |  a
         |  /* x
         |
         |     y */
         |  +b
         |}
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.ApplyUnary, Term.Name: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.ApplyUnary, Term.Name: /* x
         |
         |     y */""".stripMargin.replace("\n\n", "\r\r\n"),
    )
  }

  test("infix in parens: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = (
         |  // c
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (
         |  // c
         |  a
         |    /* x
         |
         |     y */
         |    + b)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens: MLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = (/* c */ a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = ( /* c */ a
         |  /* x
         |
         |     y */
         |  + b)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: /* c */""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test(
    "type infix in parens: DSLC, operand, MLC with a blank line, leading operator on the next line",
  ) {
    val code =
      """|type T = (
         |  // c
         |  A
         |  /* x
         |
         |     y */
         |  | B
         |)
         |""".stripMargin
    checkComments(
      code,
      """|type T = (
         |  // c
         |  A
         |    /* x
         |
         |     y */
         |    | B)
         |""".stripMargin,
    )(
      """|beg Type.ApplyInfix, Type.Name: // c""".stripMargin,
      """|beg Type.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("pattern infix in parens: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = x match
         |  case (
         |    // c
         |    a
         |    /* x
         |
         |       y */
         |    :: b
         |  ) =>
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case (
         |    // c
         |    a
         |      /* x
         |
         |       y */
         |      :: b) =>
         |}
         |""".stripMargin,
    )(
      """|beg Pat.ExtractInfix, Pat.Var, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |       y */""".stripMargin,
    )
  }

  test("infix in args: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = foo(
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  (a
         |    /* x
         |
         |     y */
         |    + b)
         |)
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in args: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = foo(
         |  // c
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  (
         |    // c
         |    a
         |      /* x
         |
         |     y */
         |      + b)
         |)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in args: DSLC indented under the operand, blank line, leading operator") {
    val code =
      """|def f = foo(
         |  a
         |    // c
         |
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  (a
         |    // c
         |
         |  ) + b
         |)
         |""".stripMargin,
    )("end Term.Name: // c")
  }

  test("infix in args: blank line, DSLC indented under the operand, leading operator") {
    val code =
      """|def f = foo(
         |  a
         |
         |    // c
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  (a
         |
         |    // c
         |  ) + b
         |)
         |""".stripMargin,
    )("end Term.Name: // c")
  }

  test("infix in args: ASLC, blank line, DSLC indented under the operand, leading operator") {
    val code =
      """|def f = foo(
         |  a // x
         |
         |    // c
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  a // x
         |
         |    // c
         |    + b
         |)
         |""".stripMargin,
      reprinted = Seq("end Term.Name: // x", "beg Term.Name: // c"),
    )(
      """|end Term.Name: // x
         |
         |    // c""".stripMargin,
    )
  }

  test("infix in args: DSLC indented under the operand, blank line, DSLC, leading operator") {
    val code =
      """|def f = foo(
         |  a
         |    // c
         |
         |    // d
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  a
         |    // c
         |
         |    // d
         |    + b
         |)
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.Name: // c
           |
           |    // d""".stripMargin,
      ),
    )(
      """|end Term.Name: // c
         |
         |    // d""".stripMargin,
    )
  }

  test("infix in args: parenthesized operand, DSLC indented under it, blank line, leading operator") {
    val code =
      """|def f = foo(
         |  (a || x)
         |    // c
         |
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  (a || x
         |    // c
         |
         |  ) + b
         |)
         |""".stripMargin,
      reprinted = Seq("end Term.ApplyInfix, Term.ArgClause, Term.Name: // c"),
    )("end Term.ApplyInfix, Term.ArgClause, Term.Name: // c")
  }

  test("infix in args: ASLC, DSLC indented under the operand, blank line, leading operator") {
    val code =
      """|def f = foo(
         |  a // x
         |    // c
         |
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  (a // x
         |    // c
         |
         |  ) + b
         |)
         |""".stripMargin,
    )(
      """|end Term.Name: // x
         |    // c""".stripMargin,
    )
  }

  test("nested infix in args: DSLC indented under the operand, blank line, leading operator") {
    val code =
      """|def f = foo(
         |  a + x
         |    // c
         |
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  (a + x
         |    // c
         |
         |  ) + b
         |)
         |""".stripMargin,
    )("end Term.ApplyInfix, Term.ArgClause, Term.Name: // c")
  }

  test("type infix in type args: DSLC indented under the operand, blank line, leading operator") {
    val code =
      """|type T = F[
         |  A
         |    // c
         |
         |  | B
         |]
         |""".stripMargin
    checkComments(
      code,
      """|type T = F[
         |  (A
         |    // c
         |
         |  ) | B
         |]
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("pattern infix in parens: DSLC indented under the operand, blank line, leading operator") {
    val code =
      """|def f = x match {
         |  case (
         |    a
         |      // c
         |
         |    :: b
         |  ) => 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case (a
         |    // c
         |
         |  ) :: b => 1
         |}
         |""".stripMargin,
    )("end Pat.Var, Term.Name: // c")
  }

  test("infix in parens in the first arg: MLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = foo((/* c */ a
         |  /* x
         |
         |     y */
         |  + b
         |))
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  ( /* c */ a
         |    /* x
         |
         |     y */
         |    + b)
         |)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: /* c */""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens in the second arg: MLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = foo(x, (/* c */ a
         |  /* x
         |
         |     y */
         |  + b
         |))
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  x, ( /* c */ a
         |    /* x
         |
         |     y */
         |    + b)
         |)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: /* c */""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in args: MLC with a blank line after a trailing operator") {
    val code =
      """|def f = foo(
         |  a + /* x
         |
         |     y */
         |  b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  (a + /* x
         |
         |     y */
         |    b)
         |)
         |""".stripMargin,
    )(
      """|end Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in a tuple: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = (
         |  a
         |  /* x
         |
         |     y */
         |  + b,
         |  c
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (
         |  (a
         |    /* x
         |
         |     y */
         |    + b), c
         |)
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("type infix in type args: MLC with a blank line, leading operator on the next line") {
    val code =
      """|type T = F[
         |  A
         |  /* x
         |
         |     y */
         |  | B
         |]
         |""".stripMargin
    checkComments(
      code,
      """|type T = F[
         |  (A
         |    /* x
         |
         |     y */
         |    | B)
         |]
         |""".stripMargin,
    )(
      """|beg Type.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("type infix in params: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f(
         |  x: A
         |  /* x
         |
         |     y */
         |  | B
         |) = x
         |""".stripMargin
    checkComments(
      code,
      """|def f(
         |  x: (A
         |    /* x
         |
         |     y */
         |    | B)
         |) = x
         |""".stripMargin,
    )(
      """|beg Type.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("apply in args: MLC with a blank line, brace on the next line") {
    val code =
      """|def f = foo(
         |  bar
         |  /* x
         |
         |     y */
         |  { z }
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  (bar
         |    /* x
         |
         |     y */
         |    {
         |      z
         |    })
         |)
         |""".stripMargin,
    )(
      """|beg Term.ArgClause, Term.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("new in args: MLC with a blank line, brace on the next line") {
    val code =
      """|def f = foo(
         |  new A
         |  /* x
         |
         |     y */
         |  { def g = 1 }
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  (new A
         |  /* x
         |
         |     y */
         |  {
         |    def g = 1
         |  })
         |)
         |""".stripMargin,
    )(
      """|beg Template.Body: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("apply in parens: DSLC, MLC with a blank line, brace on the next line") {
    val code =
      """|def f = (
         |  // c
         |  foo
         |  /* x
         |
         |     y */
         |  { z }
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (
         |  // c
         |  foo
         |    /* x
         |
         |     y */
         |    {
         |      z
         |    })
         |""".stripMargin,
    )(
      """|beg Term.Apply, Term.Name: // c""".stripMargin,
      """|beg Term.ArgClause, Term.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("refinement in parens: DSLC, MLC with a blank line, brace on the next line") {
    val code =
      """|type T = (
         |  // c
         |  A
         |  /* x
         |
         |     y */
         |  { def g: Int }
         |)
         |""".stripMargin
    checkComments(
      code,
      """|type T = (
         |  // c
         |  A
         |    /* x
         |
         |     y */
         |    {
         |      def g: Int
         |    })
         |""".stripMargin,
    )(
      """|beg Type.Refine, Type.Name: // c""".stripMargin,
      """|beg Stat.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("refinement in a tuple: MLC with a blank line, brace on the next line") {
    val code =
      """|type T = (
         |  A
         |  /* x
         |
         |     y */
         |  { def g: Int },
         |  B
         |)
         |""".stripMargin
    checkComments(
      code,
      """|type T = (
         |  (A
         |    /* x
         |
         |     y */
         |    {
         |      def g: Int
         |    }), B
         |)
         |""".stripMargin,
    )(
      """|beg Stat.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in a condition: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = if (
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |) c else d
         |""".stripMargin
    checkComments(
      code,
      """|def f = if ((a
         |    /* x
         |
         |     y */
         |    + b)) c
         |  else d
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in a case guard: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = x match
         |  case y if a
         |    /* x
         |
         |       y */
         |    + b =>
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case y if (a
         |    /* x
         |
         |       y */
         |    + b) =>
         |}
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |       y */""".stripMargin,
    )
  }

  test("infix in parens in a for guard: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = for {
         |  x <- y
         |  if (
         |    a
         |    /* x
         |
         |       y */
         |    + b
         |  )
         |} yield x
         |""".stripMargin
    checkComments(
      code,
      """|def f = for {
         |    x <- y
         |    if (a
         |      /* x
         |
         |       y */
         |      + b)
         |  }
         |  yield x
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |       y */""".stripMargin,
    )
  }

  test("infix in parens in a case body: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = x match
         |  case y =>
         |    (
         |      a
         |      /* x
         |
         |         y */
         |      + b
         |    )
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case y =>
         |    (a
         |      /* x
         |
         |         y */
         |      + b)
         |}
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |         y */""".stripMargin,
    )
  }

  test("right-associative infix in parens: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = (
         |  a :: b
         |  /* x
         |
         |     y */
         |  :: c
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = a :: (b
         |  /* x
         |
         |     y */
         |  :: c)
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens after else: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = if (c) d else (
         |  // e
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (c) d
         |  else (
         |    // e
         |    a
         |      /* x
         |
         |     y */
         |      + b)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // e""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens after else: MLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = if (c) d else (/* e */ a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (c) d
         |  else ( /* e */ a
         |    /* x
         |
         |     y */
         |    + b)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: /* e */""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens after else: MLC before else, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f =
         |  if (c) d
         |  // e
         |  else (
         |    a
         |    /* x
         |
         |     y */
         |    + b
         |  )
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (c) d
         |  // e
         |  else (a
         |    /* x
         |
         |     y */
         |    + b)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix: // e""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix after else in args: DSLC before else, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = foo(
         |  if (c) d
         |  // e
         |  else a
         |    /* x
         |
         |       y */
         |    + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo(
         |  if (c) d
         |  else (
         |    // e
         |    a
         |      /* x
         |
         |       y */
         |      + b)
         |)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // e""".stripMargin,
      """|beg Term.Name: /* x
         |
         |       y */""".stripMargin,
    )
  }

  test("infix in parens after yield: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = for (x <- y) yield (
         |  // e
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = for (x <- y)
         |  yield (
         |    // e
         |    a
         |      /* x
         |
         |     y */
         |      + b)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // e""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens after finally: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = try g finally (
         |  // e
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = try g
         |  finally (
         |    // e
         |    a
         |      /* x
         |
         |     y */
         |      + b)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // e""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens after catch: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = try g catch (
         |  // e
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = try g
         |  catch (
         |    // e
         |    a
         |      /* x
         |
         |     y */
         |      + b)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // e""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("nested infix in parens: DSLC, operand, MLC with a blank line, leading operators on the next lines") {
    val code =
      """|def f = (
         |  // c
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |  - c
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f =
         |  // c
         |  (a
         |    /* x
         |
         |     y */
         |    + b) - c
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.ApplyInfix, Term.ApplyInfix: // c""".stripMargin,
        """|beg Term.Name: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.ApplyInfix, Term.ApplyInfix, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("nested infix in parens: DSLC, operand, MLCs with a blank line, leading operators on the next lines") {
    val code =
      """|def f = (
         |  // c
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |  /* x
         |
         |     y */
         |  - c
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (
         |  // c
         |  (a
         |    /* x
         |
         |     y */
         |    + b)
         |    /* x
         |
         |     y */
         |    - c)
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.ApplyInfix, Term.ApplyInfix: // c""".stripMargin,
        """|beg Term.Name: /* x
           |
           |     y */""".stripMargin,
        """|beg Term.Name: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.ApplyInfix, Term.ApplyInfix, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("nested infix in parens after else: DSLC, operand, MLC with a blank line, leading operators on the next lines") {
    val code =
      """|def f = if (c) d else (
         |  // e
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |  - c
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (c) d
         |  else
         |    // e
         |    (a
         |      /* x
         |
         |     y */
         |      + b) - c
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.ApplyInfix, Term.ApplyInfix: // e""".stripMargin,
        """|beg Term.Name: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.ApplyInfix, Term.ApplyInfix, Term.Name: // e""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("select on infix in parens: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = (
         |  // c
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |).g
         |""".stripMargin
    checkComments(
      code,
      """|def f = (
         |  // c
         |  a
         |    /* x
         |
         |     y */
         |    + b).g
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("apply on infix in parens: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = (
         |  // c
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |)(x)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (
         |  // c
         |  a
         |    /* x
         |
         |     y */
         |    + b)(x)
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("ascription of infix in parens: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = (
         |  // c
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |): Int
         |""".stripMargin
    checkComments(
      code,
      """|def f = (
         |  // c
         |  a
         |    /* x
         |
         |     y */
         |    + b): Int
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("assignment to a select on infix in parens: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = (
         |  // c
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |).g = 1
         |""".stripMargin
    checkComments(
      code,
      """|def f = (
         |  // c
         |  a
         |    /* x
         |
         |     y */
         |    + b).g = 1
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("select on an apply in parens: DSLC, MLC with a blank line, brace on the next line") {
    val code =
      """|def f = (
         |  // c
         |  foo
         |  /* x
         |
         |     y */
         |  { z }.g
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f =
         |  // c
         |  (foo
         |    /* x
         |
         |     y */
         |    {
         |      z
         |    }).g
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.Select, Term.Apply: // c""".stripMargin,
        """|beg Term.ArgClause, Term.Block: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.Select, Term.Apply, Term.Name: // c""".stripMargin,
      """|beg Term.ArgClause, Term.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("apply on an apply in parens: DSLC, MLC with a blank line, brace on the next line") {
    val code =
      """|def f = (
         |  // c
         |  foo
         |  /* x
         |
         |     y */
         |  { z }(x)
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f =
         |  // c
         |  (foo
         |    /* x
         |
         |     y */
         |    {
         |      z
         |    })(x)
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.Apply, Term.Apply: // c""".stripMargin,
        """|beg Term.ArgClause, Term.Block: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.Apply, Term.Apply, Term.Name: // c""".stripMargin,
      """|beg Term.ArgClause, Term.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test(
    "ascription in parens: DSLC, operand, MLC with a blank line, leading operator on the next line",
  ) {
    val code =
      """|def f = (
         |  // c
         |  a
         |  /* x
         |
         |     y */
         |  + b: Int
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f =
         |  // c
         |  (a
         |    /* x
         |
         |     y */
         |    + b): Int
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.Ascribe, Term.ApplyInfix: // c""".stripMargin,
        """|beg Term.Name: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.Ascribe, Term.ApplyInfix, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("assignment in parens: DSLC, MLC with a blank line, brace on the next line") {
    val code =
      """|def f = (
         |  // c
         |  foo
         |  /* x
         |
         |     y */
         |  { z }.g = 1
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = (
         |  // c
         |  (foo
         |    /* x
         |
         |     y */
         |    {
         |      z
         |    }).g = 1
         |)
         |""".stripMargin,
      reprinted = Seq(
        """|beg Term.Assign, Term.Select, Term.Apply: // c""".stripMargin,
        """|beg Term.ArgClause, Term.Block: /* x
           |
           |     y */""".stripMargin,
      ),
    )(
      """|beg Term.Assign, Term.Select, Term.Apply, Term.Name: // c""".stripMargin,
      """|beg Term.ArgClause, Term.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens in a for guard: DSLC, operand, MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = for {
         |  x <- y
         |  if (
         |    // c
         |    a
         |    /* x
         |
         |     y */
         |    + b
         |  )
         |} yield x
         |""".stripMargin
    checkComments(
      code,
      """|def f = for {
         |    x <- y
         |    if (
         |      // c
         |      a
         |        /* x
         |
         |     y */
         |        + b)
         |  }
         |  yield x
         |""".stripMargin,
    )(
      """|beg Term.ApplyInfix, Term.Name: // c""".stripMargin,
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("function type: MLC with a blank line in its parameter, leading operator on the next line") {
    val code =
      """|type T = (
         |  A
         |  /* x
         |
         |     y */
         |  | B
         |) => C
         |""".stripMargin
    checkComments(
      code,
      """|type T = (A
         |  /* x
         |
         |     y */
         |  | B) => C
         |""".stripMargin,
    )(
      """|beg Type.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("function type: MLC with a blank line in its parameter, brace on the next line") {
    val code =
      """|type T = (
         |  A
         |  /* x
         |
         |     y */
         |  { def g: Int }
         |) => C
         |""".stripMargin
    checkComments(
      code,
      """|type T = (A
         |  /* x
         |
         |     y */
         |  {
         |    def g: Int
         |  }) => C
         |""".stripMargin,
    )(
      """|beg Stat.Block: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("pattern infix in parens in a val: MLC with a blank line, operator on the next line") {
    val code =
      """|val (a
         |  /* x
         |
         |     y */
         |  :: b) = x
         |""".stripMargin
    checkComments(code)(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in annotation args: MLC with a blank line, leading operator on the next line") {
    val code =
      """|@ann(
         |  a
         |  /* x
         |
         |     y */
         |  + b
         |)
         |def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|@ann(
         |  (a
         |    /* x
         |
         |     y */
         |    + b)
         |) def f = 1
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens in a lambda body in braces: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = foo { x =>
         |  (
         |    a
         |    /* x
         |
         |     y */
         |    + b
         |  )
         |}
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo {
         |  x => (a
         |    /* x
         |
         |     y */
         |    + b)
         |}
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("infix in parens in a block arg: MLC with a blank line, leading operator on the next line") {
    val code =
      """|def f = foo({
         |  (
         |    a
         |    /* x
         |
         |     y */
         |    + b
         |  )
         |})
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo {
         |  (a
         |    /* x
         |
         |     y */
         |    + b)
         |}
         |""".stripMargin,
    )(
      """|beg Term.Name: /* x
         |
         |     y */""".stripMargin,
    )
  }

  test("comment before a blank line at the start of input") {
    val code =
      """|// c
         |
         |x
         |""".stripMargin
    val tree = tnameComments("x")("// c")()
    val layout =
      """|// c
         |
         |x
         |""".stripMargin
    runTestAssert[Stat](code, layout)(tree)
  }

  test("comment before a brace body") {
    val code =
      """|def f = // c
         |  {
         |    x
         |  }
         |""".stripMargin
    val layout =
      """|def f = // c
         |  {
         |    x
         |  }
         |""".stripMargin
    val body = Term.Block.newBuilder(List(tname("x"))).begComment(Seq("// c")).result()
    val tree = Defn.Def(Nil, tname("f"), Nil, None, body)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("comment inside a parameter clause") {
    val code =
      """|def f(
         |  // c
         |  x: Int
         |) = 1
         |""".stripMargin
    val layout =
      """|def f(
         |  // c
         |  x: Int
         |) = 1
         |""".stripMargin
    val tree = Defn.Def(
      Nil,
      tname("f"),
      List(Member.ParamClauseGroup(
        Type.ParamClause(Nil),
        List(List(tparam("x", "Int").toBuilder.begComment(Seq("// c")).result())),
      )),
      None,
      int(1),
    )
    runTestAssert[Stat](code, layout)(tree)
  }

  test("braceless def body: DSLC at the body's indentation, definition follows") {
    val code =
      """|def f =
         |  x
         |  // c
         |def g = 1
         |""".stripMargin
    val layout =
      """|def f = {
         |  x
         |  // c
         |}
         |def g = 1
         |""".stripMargin
    val tree = Source(List(
      Defn.Def(Nil, tname("f"), Nil, Nil, None, blk(tnameComments("x")()("// c"))),
      Defn.Def(Nil, tname("g"), Nil, Nil, None, int(1)),
    ))
    runTestAssert[Source](code, layout)(tree)
  }

  test("colon template body: DSLC at the body's indentation, definition follows") {
    val code =
      """|object O:
         |  x
         |  // c
         |object P
         |""".stripMargin
    val layout =
      """|object O {
         |  x
         |  // c
         |}
         |object P
         |""".stripMargin
    val tree = Source(List(
      Defn.Object(Nil, tname("O"), tpl(List(tnameComments("x")()("// c")))),
      Defn.Object(Nil, tname("P"), tplNoBody()),
    ))
    runTestAssert[Source](code, layout)(tree)
  }

  test("colon template body: DSLC at the outer indentation, definition follows") {
    val code =
      """|object O:
         |  x
         |// c
         |object P
         |""".stripMargin
    val layout =
      """|object O { x }
         |// c
         |object P
         |""".stripMargin
    val tree = Source(List(
      Defn.Object(Nil, tname("O"), tpl(List(tname("x")))),
      Defn.Object.newBuilder(Nil, tname("P"), tplNoBody()).begComment(Seq("// c")).result(),
    ))
    runTestAssert[Source](code, layout)(tree)
  }

  test("colon template body: DSLC at the body's indentation, blank line, definition") {
    val code =
      """|object O:
         |  x
         |  // c
         |
         |object P
         |""".stripMargin
    val layout =
      """|object O {
         |  x
         |  // c
         |
         |}
         |object P
         |""".stripMargin
    val tree = Source(List(
      Defn.Object(Nil, tname("O"), tpl(List(tnameComments("x")()("// c")))),
      Defn.Object(Nil, tname("P"), tplNoBody()),
    ))
    runTestAssert[Source](code, layout)(tree)
  }

  test("colon template body: class without a body, DSLC at the body's indentation, outdent") {
    val code =
      """|object O:
         |  class B
         |  // c
         |object P
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  class B
         |  // c
         |}
         |object P
         |""".stripMargin,
    )("end Defn.Class, Type.Name: // c")
  }

  test("colon template body: class without a body, deeper DSLC, outdent") {
    val code =
      """|object O:
         |  class B
         |    // c
         |object P
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  class B
         |  // c
         |}
         |object P
         |""".stripMargin,
    )("end Defn.Class, Type.Name: // c")
  }

  test("colon template body: class without a body, ASLC, DSLC at the body's indentation, outdent") {
    val code =
      """|object O:
         |  class B // c1
         |  // c2
         |object P
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  class B // c1
         |  // c2
         |}
         |object P
         |""".stripMargin,
    )(
      """|end Defn.Class, Type.Name: // c1
         |  // c2""".stripMargin,
    )
  }

  test("braceless def body: if-then without else, DSLC at the body's indentation, outdent") {
    val code =
      """|def f =
         |  if c then h()
         |  // c
         |val z = 1
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  if (c) h()
         |  // c
         |}
         |val z = 1
         |""".stripMargin,
    )("end Term.If, Term.Apply, Term.ArgClause: // c")
  }

  test("braceless def body: return without expr, DSLC at the body's indentation, outdent") {
    val code =
      """|def f =
         |  g()
         |  return
         |  // c
         |val z = 1
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  g()
         |  return
         |  // c
         |}
         |val z = 1
         |""".stripMargin,
    )("end Term.Return: // c")
  }

  test("braceless match: empty last case body, DSLC at the case indentation, outdent") {
    val code =
      """|def f =
         |  x match
         |    case 1 => b
         |    case _ =>
         |    // c
         |val z = 1
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case 1 => b
         |  case _ =>
         |  // c
         |}
         |val z = 1
         |""".stripMargin,
    )("end Case: // c")
  }

  test("import: ASLC, then a DSLC at the end of input") {
    val code =
      """|import p3.a3 // ct3
         |// ct4
         |""".stripMargin
    val src = source(code)
    val imp = src.stats.head.asInstanceOf[Import]
    val importer = imp.importers.head
    assertEquals(imp.endComment.get.values.map(_.syntax), List("// ct3", "// ct4"))
    assertEquals(importer.endComment.get.values.map(_.syntax), List("// ct3"))
    assertNotEquals(importer.endComment.get, imp.endComment.get)
    assertEquals(importer.endComment.get.values.head, imp.endComment.get.values.head)
    assertEquals(imp.endComment.get.values.head.parent, None)
    assertSyntax(
      """|import p3.a3 // ct3
         |// ct4
         |""".stripMargin,
    )(Source(src.stats))
  }

  test("block: ASLC on a select, then a DSLC before the closing brace") {
    val code =
      """|{
         |  a.b // c1
         |  // c2
         |}
         |""".stripMargin
    val block = stat(code).asInstanceOf[Term.Block]
    val select = block.stats.head.asInstanceOf[Term.Select]
    assertEquals(select.endComment.get.values.map(_.syntax), List("// c1", "// c2"))
    assertEquals(select.name.endComment.get.values.map(_.syntax), List("// c1", "// c2"))
    assertEquals(select.name.endComment.get, select.endComment.get)
    assertEquals(select.name.endComment.get.values.head, select.endComment.get.values.head)
    assertSyntax(
      """|{
         |  a.b // c1
         |  // c2
         |}
         |""".stripMargin,
    )(Term.Block(block.stats))
  }

  test("block: DSLC before an infix statement") {
    val code =
      """|{
         |  // c
         |  a + b
         |}
         |""".stripMargin
    val block = stat(code).asInstanceOf[Term.Block]
    val infix = block.stats.head.asInstanceOf[Term.ApplyInfix]
    assertEquals(infix.begComment.get.values.map(_.syntax), List("// c"))
    assertEquals(infix.lhs.begComment.get, infix.begComment.get)
  }

  test("block: MLC then the infix statement on its line") {
    val code =
      """|{
         |  /* c */ a + b
         |}
         |""".stripMargin
    val block = stat(code).asInstanceOf[Term.Block]
    val infix = block.stats.head.asInstanceOf[Term.ApplyInfix]
    assertEquals(infix.begComment.get.values.map(_.syntax), List("/* c */"))
    assertEquals(infix.lhs.begComment.get, infix.begComment.get)
  }

  test("block: DSLC after a statement, blank line, statement") {
    val code =
      """|{
         |  x
         |  // c
         |
         |  y
         |}
         |""".stripMargin
    val layout =
      """|{
         |  x
         |  // c
         |
         |  y
         |}
         |""".stripMargin
    runTestAssert[Stat](code, layout)(blk(tnameComments("x")()("// c"), tname("y")))
  }

  test("block: DSLCs between two statements, separated by blank lines") {
    val code =
      """|{
         |  s1
         |  // c1
         |
         |  // c2
         |
         |  // c3
         |  s2
         |}
         |""".stripMargin
    val layout =
      """|{
         |  s1
         |  // c1
         |
         |  // c2
         |
         |  // c3
         |  s2
         |}
         |""".stripMargin
    val tree = blk(tnameComments("s1")()("// c1"), tnameComments("s2")("// c2", "// c3")())
    runTestAssert[Stat](code, layout)(tree)
  }

  test("source: DSLC, blank line, first statement") {
    val code =
      """|// c
         |
         |import a.b
         |""".stripMargin
    val layout =
      """|// c
         |
         |import a.b
         |""".stripMargin
    val imp = Import.newBuilder(List(Importer("a", "b"))).begComment(Seq("// c")).result()
    val tree = Source(List(imp))
    runTestAssert[Source](code, layout)(tree)
  }

  test("source: last statement, blank line, DSLC") {
    val code =
      """|import a.b
         |
         |// c
         |""".stripMargin
    val layout =
      """|import a.b
         |
         |// c
         |""".stripMargin
    val imp = Import.newBuilder(List(Importer("a", "b"))).endComment(Seq("// c")).result()
    val tree = Source(List(imp))
    runTestAssert[Source](code, layout)(tree)
  }

  test("block: DSLC, blank line, first statement") {
    val code =
      """|{
         |  // c
         |
         |  x
         |}
         |""".stripMargin
    val layout =
      """|{
         |  // c
         |
         |  x
         |}
         |""".stripMargin
    val tree = blk(tnameComments("x")("// c")())
    runTestAssert[Stat](code, layout)(tree)
  }

  test("block: last statement, blank line, DSLC") {
    val code =
      """|{
         |  x
         |
         |  // c
         |}
         |""".stripMargin
    val layout =
      """|{
         |  x
         |
         |  // c
         |}
         |""".stripMargin
    val tree = blk(tnameComments("x")()("// c"))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("empty template: ASLC after the brace") {
    val code =
      """|class A { // c
         |}
         |""".stripMargin
    val layout =
      """|class A { // c
         |}
         |""".stripMargin
    val body = Template.Body.newBuilder(None, Nil).endComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(Nil, body)))
  }

  test("empty block: ASLC after the brace") {
    val code =
      """|val x = { // c
         |}
         |""".stripMargin
    val layout =
      """|val x = { // c
         |}
         |""".stripMargin
    val body = Term.Block.newBuilder(Nil).endComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(Defn.Val(Nil, List(Pat.Var(tname("x"))), None, body))
  }

  test("empty package body: ASLC after the brace") {
    val code =
      """|package p { // c
         |}
         |""".stripMargin
    val layout =
      """|package p { // c
         |}
         |""".stripMargin
    val body = Pkg.Body.newBuilder(Nil).endComment(Seq("// c")).result()
    runTestAssert[Source](code, layout)(Source(List(Pkg(tname("p"), body))))
  }

  test("package with braces: DSLC before the brace") {
    val code =
      """|package p
         |// c
         |{
         |  object O
         |}
         |""".stripMargin
    val layout =
      """|package p
         |// c
         |{
         |  object O
         |}
         |""".stripMargin
    val obj = Defn.Object(Nil, tname("O"), tplNoBody())
    val body = Pkg.Body.newBuilder(List(obj)).begComment(detachedComments("// c")).result()
    runTestAssert[Source](code, layout)(Source(List(Pkg(tname("p"), body))))
  }

  test("def: ASLC after =, brace body on the next line") {
    val code =
      """|def f = // c
         |  {
         |    x
         |  }
         |""".stripMargin
    val layout =
      """|def f = // c
         |  {
         |    x
         |  }
         |""".stripMargin
    val body = Term.Block.newBuilder(List(tname("x"))).begComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(Defn.Def(Nil, tname("f"), Nil, None, body))
  }

  test("block: ASLC after a semicolon") {
    val code =
      """|{
         |  x; // c
         |}
         |""".stripMargin
    val layout =
      """|{
         |  x // c
         |}
         |""".stripMargin
    runTestAssert[Stat](code, layout)(blk(tnameComments("x")()("// c")))
  }

  test("block: semicolon, then a DSLC") {
    val code =
      """|{
         |  x;
         |  // c
         |}
         |""".stripMargin
    val layout =
      """|{
         |  x
         |  // c
         |}
         |""".stripMargin
    runTestAssert[Stat](code, layout)(blk(tnameComments("x")()("// c")))
  }

  test("args: trailing comma, then a DSLC before the paren") {
    val code =
      """|f(
         |  a,
         |  b,
         |  // c
         |)
         |""".stripMargin
    val layout =
      """|f(
         |  a, b
         |  // c
         |)
         |""".stripMargin
    runTestAssert[Stat](code, layout)(tapply(tname("f"), tname("a"), tnameComments("b")()("// c")))
  }

  test("args: last arg, then a DSLC before the paren") {
    val code =
      """|f(
         |  a,
         |  b
         |  // c
         |)
         |""".stripMargin
    val layout =
      """|f(
         |  a, b
         |  // c
         |)
         |""".stripMargin
    runTestAssert[Stat](code, layout)(tapply(tname("f"), tname("a"), tnameComments("b")()("// c")))
  }

  test("args: last arg, blank line, DSLC before the paren") {
    val code =
      """|f(
         |  a,
         |  b
         |
         |  // c
         |)
         |""".stripMargin
    val layout =
      """|f(
         |  a, b
         |
         |  // c
         |)
         |""".stripMargin
    runTestAssert[Stat](code, layout)(tapply(tname("f"), tname("a"), tnameComments("b")()("// c")))
  }

  test("args: DSLC, blank line, first arg") {
    val code =
      """|f(
         |  // c
         |
         |  a,
         |  b
         |)
         |""".stripMargin
    val layout =
      """|f(
         |  // c
         |
         |  a, b
         |)
         |""".stripMargin
    runTestAssert[Stat](code, layout)(tapply(tname("f"), tnameComments("a")("// c")(), tname("b")))
  }

  test("args: DSLC after an arg, blank line, arg") {
    val code =
      """|f(
         |  a,
         |  // c
         |
         |  b
         |)
         |""".stripMargin
    val layout =
      """|f(
         |  a,
         |  // c
         |
         |  b
         |)
         |""".stripMargin
    runTestAssert[Stat](code, layout)(tapply(tname("f"), tnameComments("a")()("// c"), tname("b")))
  }

  test("tuple: last element, then a DSLC before the paren") {
    val code =
      """|(
         |  a,
         |  b
         |  // c
         |)
         |""".stripMargin
    val layout =
      """|(
         |  a, b
         |  // c
         |)
         |""".stripMargin
    runTestAssert[Stat](code, layout)(Term.Tuple(List(tname("a"), tnameComments("b")()("// c"))))
  }

  test("tuple: last element, blank line, DSLC before the paren") {
    val code =
      """|(
         |  a,
         |  b
         |
         |  // c
         |)
         |""".stripMargin
    val layout =
      """|(
         |  a, b
         |
         |  // c
         |)
         |""".stripMargin
    runTestAssert[Stat](code, layout)(Term.Tuple(List(tname("a"), tnameComments("b")()("// c"))))
  }

  test("tuple: DSLC, blank line, first element") {
    val code =
      """|(
         |  // c
         |
         |  a,
         |  b
         |)
         |""".stripMargin
    val layout =
      """|(
         |  // c
         |
         |  a, b
         |)
         |""".stripMargin
    runTestAssert[Stat](code, layout)(Term.Tuple(List(tnameComments("a")("// c")(), tname("b"))))
  }

  test("params: last param, then a DSLC before the paren") {
    val code =
      """|def f(
         |  a: Int,
         |  b: Int
         |  // c
         |) = a
         |""".stripMargin
    val layout =
      """|def f(
         |  a: Int, b: Int
         |  // c
         |) = a
         |""".stripMargin
    val b = tparam("b", "Int").toBuilder.endComment(Seq("// c")).result()
    val params = List(tparam("a", "Int"), b)
    runTestAssert[Stat](code, layout)(Defn.Def(Nil, tname("f"), Nil, List(params), None, tname("a")))
  }

  test("params: last param, blank line, DSLC before the paren") {
    val code =
      """|def f(
         |  a: Int,
         |  b: Int
         |
         |  // c
         |) = a
         |""".stripMargin
    val layout =
      """|def f(
         |  a: Int, b: Int
         |
         |  // c
         |) = a
         |""".stripMargin
    val b = tparam("b", "Int").toBuilder.endComment(Seq("// c")).result()
    val params = List(tparam("a", "Int"), b)
    runTestAssert[Stat](code, layout)(Defn.Def(Nil, tname("f"), Nil, List(params), None, tname("a")))
  }

  test("params: DSLC, blank line, first param") {
    val code =
      """|def f(
         |  // c
         |
         |  a: Int,
         |  b: Int
         |) = a
         |""".stripMargin
    val layout =
      """|def f(
         |  // c
         |
         |  a: Int, b: Int
         |) = a
         |""".stripMargin
    val a = tparam("a", "Int").toBuilder.begComment(Seq("// c")).result()
    val params = List(a, tparam("b", "Int"))
    runTestAssert[Stat](code, layout)(Defn.Def(Nil, tname("f"), Nil, List(params), None, tname("a")))
  }

  test("source: import, DSLC, blank line, object") {
    val code =
      """|import y.Y
         |// c
         |
         |object O
         |""".stripMargin
    val layout =
      """|import y.Y
         |// c
         |
         |object O
         |""".stripMargin
    val tree = Source(List(
      Import.newBuilder(List(Importer("y", "Y"))).endComment(Seq("// c")).result(),
      Defn.Object(Nil, tname("O"), tplNoBody()),
    ))
    runTestAssert[Source](code, layout)(tree)
  }

  test("package: DSLC between blank lines before the first statement") {
    val code =
      """|package p
         |
         |// c
         |
         |object O
         |""".stripMargin
    val layout =
      """|package p
         |
         |// c
         |
         |object O
         |""".stripMargin
    val obj = Defn.Object.newBuilder(Nil, tname("O"), tplNoBody()).begComment(Seq("// c")).result()
    val body = Pkg.Body(List(obj))
    val tree = Source(List(Pkg(tname("p"), body)))
    runTestAssert[Source](code, layout)(tree)
  }

  test("colon body: DSLC after a statement, blank line, statement") {
    val code =
      """|object O:
         |  x
         |  // c
         |
         |  y
         |""".stripMargin
    val layout =
      """|object O {
         |  x
         |  // c
         |
         |  y
         |}
         |""".stripMargin
    val tree =
      Source(List(Defn.Object(Nil, tname("O"), tpl(List(tnameComments("x")()("// c"), tname("y"))))))
    runTestAssert[Source](code, layout)(tree)
  }

  test("colon body: last statement, blank line, DSLC, outdent") {
    val code =
      """|object O:
         |  x
         |
         |  // c
         |object P
         |""".stripMargin
    val layout =
      """|object O {
         |  x
         |
         |  // c
         |}
         |object P
         |""".stripMargin
    val body = tplBody(tnameComments("x")()("// c"))
    val tree = Source(
      List(Defn.Object(Nil, tname("O"), tpl(Nil, body)), Defn.Object(Nil, tname("P"), tplNoBody())),
    )
    runTestAssert[Source](code, layout)(tree)
  }

  test("colon body: DSLC, blank line, first statement") {
    val code =
      """|object O:
         |  // c
         |
         |  x
         |""".stripMargin
    val layout =
      """|object O {
         |  // c
         |
         |  x
         |}
         |""".stripMargin
    val body = tplBody(tnameComments("x")("// c")())
    runTestAssert[Source](code, layout)(Source(List(Defn.Object(Nil, tname("O"), tpl(Nil, body)))))
  }

  test("template: last statement, blank line, DSLC") {
    val code =
      """|class A {
         |  x
         |
         |  // c
         |}
         |""".stripMargin
    val layout =
      """|class A {
         |  x
         |
         |  // c
         |}
         |""".stripMargin
    val body = tplBody(tnameComments("x")()("// c"))
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(Nil, body))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("template: DSLC, blank line, first statement") {
    val code =
      """|class A {
         |  // c
         |
         |  x
         |}
         |""".stripMargin
    val layout =
      """|class A {
         |  // c
         |
         |  x
         |}
         |""".stripMargin
    val body = tplBody(tnameComments("x")("// c")())
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(Nil, body))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("package with braces: last statement, blank line, DSLC") {
    val code =
      """|package p {
         |  object O
         |
         |  // c
         |}
         |""".stripMargin
    val layout =
      """|package p
         |object O
         |
         |// c
         |""".stripMargin
    val obj = Defn.Object.newBuilder(Nil, tname("O"), tplNoBody()).endComment(Seq("// c")).result()
    val body = Pkg.Body(List(obj))
    val tree = Source(List(Pkg(tname("p"), body)))
    runTestAssert[Source](code, layout)(tree)
  }

  test("braceless package: last statement, blank line, DSLC") {
    val code =
      """|package p
         |object O
         |
         |// c
         |""".stripMargin
    val layout =
      """|package p
         |object O
         |
         |// c
         |""".stripMargin
    val obj = Defn.Object.newBuilder(Nil, tname("O"), tplNoBody()).endComment(Seq("// c")).result()
    runTestAssert[Source](code, layout)(Source(List(Pkg(tname("p"), Pkg.Body(List(obj))))))
  }

  test("block: ASLC after a semicolon, statement follows") {
    val code =
      """|{
         |  x; // c
         |  y
         |}
         |""".stripMargin
    val layout =
      """|{
         |  x // c
         |  y
         |}
         |""".stripMargin
    runTestAssert[Stat](code, layout)(blk(tnameComments("x")()("// c"), tname("y")))
  }

  test("block: semicolon, MLC, statement on the same line") {
    val code =
      """|{
         |  x; /* c */ y
         |}
         |""".stripMargin
    val layout =
      """|{
         |  x
         |  /* c */ y
         |}
         |""".stripMargin
    runTestAssert[Stat](code, layout)(blk(tname("x"), tnameComments("y")("/* c */")()))
  }

  test("source: a DSLC only") {
    val code =
      """|// c
         |""".stripMargin
    val layout =
      """|// c
         |""".stripMargin
    runTestAssert[Source](code, layout)(Source.newBuilder(Nil).begComment(Seq("// c")).result())
  }

  test("args: MLC between an arg and the comma") {
    val code = "f(a /* c */, b)"
    runTestAssert[Stat](code, "f(a /* c */ , b)")(
      tapply(tname("f"), tnameComments("a")()("/* c */"), tname("b")),
    )
  }

  test("params: MLC between a param and the comma") {
    val code = "def f(a: Int /* c */, b: Int) = a"
    val a = tparam("a", "Int").toBuilder.endComment(Seq("/* c */")).result()
    val params = List(a, tparam("b", "Int"))
    runTestAssert[Stat](code, "def f(a: Int /* c */ , b: Int) = a")(
      Defn.Def(Nil, tname("f"), Nil, List(params), None, tname("a")),
    )
  }

  test("empty refinement: ASLC after the brace") {
    val code =
      """|type T = A { // c
         |}
         |""".stripMargin
    val layout =
      """|type T = A { // c
         |}
         |""".stripMargin
    val body = Stat.Block.newBuilder(Nil).endComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(
      Defn.Type(Nil, pname("T"), Nil, Type.Refine(Some(pname("A")), body)),
    )
  }

  test("template: self, DSLC, blank line, first statement") {
    val code =
      """|class A { self =>
         |  // c
         |
         |  x
         |}
         |""".stripMargin
    val layout =
      """|class A {
         |  self =>
         |  // c
         |
         |  x
         |}
         |""".stripMargin
    val x = tname("x")
    val commentedSelf = Self.newBuilder(tname("self"), None).endComment(Seq("// c")).result()
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(Nil, commentedSelf, x))
    runTestAssert[Stat](code, layout)(tree)
  }

  test("built self with an end comment, printed and parsed again") {
    val commentedSelf = Self.newBuilder(tname("self"), None).endComment(Seq("// c")).result()
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(Nil, commentedSelf, tname("x")))
    val printed = tree.reprint
    assertNoDiff(
      printed,
      """|class A { self => // c
         |  x
         |}
         |""".stripMargin,
    )
    assertEquals(templStat(printed).structure, tree.structure)
  }

  test("secondary ctor: statement, DSLC, blank line, statement") {
    val code =
      """|class A {
         |  def this() = {
         |    this()
         |    // c
         |
         |    x
         |  }
         |}
         |""".stripMargin
    val ctor = templStat(code).collect { case t: Ctor.Block => t }.head
    assertEquals(ctor.stats.head.begComment.map(_.values.map(_.syntax)), None)
  }

  test("braceless def body: DSLC, blank line, first statement") {
    val code =
      """|def f =
         |  // c
         |
         |  x
         |  y
         |""".stripMargin
    val layout =
      """|def f = {
         |  // c
         |
         |  x
         |  y
         |}
         |""".stripMargin
    val body = blk(tnameComments("x")("// c")(), tname("y"))
    runTestAssert[Stat](code, layout)(Defn.Def(Nil, tname("f"), Nil, None, body))
  }

  test("empty block: MLC inside the braces") {
    val code = "val x = { /* c */ }"
    val body = Term.Block.newBuilder(Nil).endComment(Seq("/* c */")).result()
    runTestAssert[Stat](code)(Defn.Val(Nil, List(Pat.Var(tname("x"))), None, body))
  }

  test("empty template: DSLC inside the braces") {
    val code =
      """|class A {
         |  // c
         |}
         |""".stripMargin
    val layout =
      """|class A {
         |  // c
         |}
         |""".stripMargin
    val body = Template.Body.newBuilder(None, Nil).endComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(Nil, body)))
  }

  test("empty block: DSLC inside the braces") {
    val code =
      """|val x = {
         |  // c
         |}
         |""".stripMargin
    val layout =
      """|val x = {
         |  // c
         |}
         |""".stripMargin
    val body = Term.Block.newBuilder(Nil).endComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(Defn.Val(Nil, List(Pat.Var(tname("x"))), None, body))
  }

  test("empty package body: DSLC inside the braces") {
    val code =
      """|package p {
         |  // c
         |}
         |""".stripMargin
    val layout =
      """|package p {
         |  // c
         |}
         |""".stripMargin
    val body = Pkg.Body.newBuilder(Nil).endComment(Seq("// c")).result()
    runTestAssert[Source](code, layout)(Source(List(Pkg(tname("p"), body))))
  }

  test("block: statement, blank line, DSLC, statement") {
    val code =
      """|{
         |  x
         |
         |  // c
         |  y
         |}
         |""".stripMargin
    val layout =
      """|{
         |  x
         |
         |  // c
         |  y
         |}
         |""".stripMargin
    runTestAssert[Stat](code, layout)(blk(tname("x"), tnameComments("y")("// c")()))
  }

  test("type args: ASLC after a comma") {
    val code =
      """|f[
         |  A, // c
         |  B
         |]
         |""".stripMargin
    val layout =
      """|f[
         |  A, // c
         |  B
         |]
         |""".stripMargin
    val a = Type.Name.newBuilder("A").endComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(Term.ApplyType(tname("f"), List(a, pname("B"))))
  }

  test("type params: ASLC after a comma") {
    val code =
      """|class C[
         |  A, // c
         |  B
         |]
         |""".stripMargin
    val layout =
      """|class C[
         |  A, // c
         |  B
         |]
         |""".stripMargin
    val a = pparam("A").toBuilder.endComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(
      Defn.Class(Nil, pname("C"), List(a, pparam("B")), EmptyCtor(), tplNoBody()),
    )
  }

  test("type args: wildcard, DSLC after the comma, blank line, next arg") {
    val code =
      """|type T = Map[
         |  ?,
         |  // c
         |
         |  B
         |]
         |""".stripMargin
    checkComments(code)("end Type.Wildcard: // c")
  }

  test("type args: wildcard, DSLC after the comma, next arg") {
    val code =
      """|type T = Map[
         |  ?,
         |  // c
         |  B
         |]
         |""".stripMargin
    checkComments(code)("beg Type.Name: // c")
  }

  test("type args: wildcard, ASLC after the comma") {
    val code =
      """|type T = Map[
         |  ?, // c
         |  B
         |]
         |""".stripMargin
    checkComments(code)("end Type.Wildcard: // c")
  }

  test("type args: wildcard, an indented DSLC after the comma") {
    val code =
      """|type T = Map[
         |  ?,
         |    // c
         |  B
         |]
         |""".stripMargin
    checkComments(
      code,
      """|type T = Map[
         |  ?,
         |  // c
         |  B
         |]
         |""".stripMargin,
      reprinted = Seq("beg Type.Name: // c"),
    )("end Type.Wildcard: // c")
  }

  test("match type: wildcard in a tuple as a case pattern, ASLC after the comma") {
    val code =
      """|type M[X] = X match {
         |  case (
         |    _, // c
         |    B
         |  ) => Int
         |}
         |""".stripMargin
    checkComments(code)("end Type.Wildcard: // c")
  }

  test("match type: wildcard after an operator as a case pattern, ASLC, arrow on the next line") {
    val code =
      """|type M[X] = X match {
         |  case A *: _ // c
         |    => Int
         |}
         |""".stripMargin
    checkComments(code)("end Type.ApplyInfix, Type.Wildcard: // c")
  }

  test("match type: wildcard as a case pattern, ASLC, arrow on the next line") {
    val code =
      """|type M[X] = X match {
         |  case _ // c
         |    => Int
         |}
         |""".stripMargin
    checkComments(code)("end Type.PatWildcard: // c")
  }

  test("for: ASLC after an enumerator") {
    val code =
      """|for {
         |  a <- b // c
         |  d <- e
         |} yield a
         |""".stripMargin
    val layout =
      """|for {
         |  a <- b // c
         |  d <- e
         |}
         |yield a
         |""".stripMargin
    val enums = List(
      Enumerator.Generator.newBuilder(patvar("a"), tname("b")).endComment(Seq("// c")).result(),
      Enumerator.Generator(patvar("d"), tname("e")),
    )
    runTestAssert[Stat](code, layout)(Term.ForYield(enums, tname("a")))
  }

  test("import: ASLC after an importer's comma") {
    val code =
      """|import a.b, // c
         |  d.e
         |""".stripMargin
    val layout =
      """|import a.b, // c
         |  d.e
         |""".stripMargin
    val ab = Importer("a", "b").toBuilder.endComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(Import(List(ab, Importer("d", "e"))))
  }

  test("export: ASLC after a selector's comma, DSLC, next selector") {
    val code =
      """|object O {
         |  export a.{
         |    b, // c1
         |    // c2
         |    c
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  export a.{
         |    b, // c1
         |    // c2
         |    c
         |  }
         |}
         |""".stripMargin,
    )("end Importee.Name, Name.Indeterminate: // c1", "beg Importee.Name, Name.Indeterminate: // c2")
  }

  test("enum case params: DSLC indented after a comma, next param") {
    val code =
      """|enum E {
         |  case C(
         |    a: A,
         |      // c
         |    b: B
         |  )
         |}
         |""".stripMargin
    checkComments(
      code,
      """|enum E {
         |  case C(
         |    a: A,
         |    // c
         |    b: B
         |  )
         |}
         |""".stripMargin,
      reprinted = Seq("beg Term.Param, Term.Name: // c"),
    )("end Term.Param, Type.Name: // c")
  }

  test("block: last statement, then an MLC and a SLC on one line") {
    val code =
      """|{
         |  x
         |  /* c */ // d
         |}
         |""".stripMargin
    val layout =
      """|{
         |  x
         |  /* c */ // d
         |}
         |""".stripMargin
    runTestAssert[Stat](code, layout)(blk(tnameComments("x")()("/* c */", "// d")))
  }

  test("block: semicolon, then an MLC before the brace") {
    val code = "{ x; /* c */ }"
    val layout =
      """|{
         |  x /* c */
         |}
         |""".stripMargin
    runTestAssert[Stat](code, layout)(blk(tnameComments("x")()("/* c */")))
  }

  test("select chain: DSLC before the dot") {
    val code =
      """|x.foo(a)
         |  // c
         |  .bar(b)
         |""".stripMargin
    val layout =
      """|x.foo(a)
         |// c
         |.bar(b)
         |""".stripMargin
    val sel = Term.Select(tapply(tselect("x", "foo"), tname("a")), tnameComments("bar")("// c")())
    runTestAssert[Stat](code, layout)(tapply(sel, tname("b")))
  }

  test("if: DSLC before else") {
    val code =
      """|if (a) b
         |// c
         |else d
         |""".stripMargin
    val layout =
      """|if (a) b
         |// c
         |else d
         |""".stripMargin
    runTestAssert[Stat](code, layout)(Term.If(tname("a"), tname("b"), tnameComments("d")("// c")()))
  }

  test("class: ASLC after extends, DSLC before with") {
    val code =
      """|class A extends B // c1
         |  // c2
         |  with C
         |""".stripMargin
    val layout =
      """|class A extends B // c1
         |  // c2
         |  with C
         |""".stripMargin
    val b = init("B").toBuilder.endComment(Seq("// c1")).result()
    val c = init("C").toBuilder.begComment(Seq("// c2")).result()
    runTestAssert[Stat](code, layout)(Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tplNoBody(b, c)))
  }

  test("class: MLC after extends") {
    val code =
      """|class A extends /* c1 */ B
         |""".stripMargin
    checkComments(code)("beg Template, Init, Type.Name: /* c1 */")
  }

  test("class: DSLC before extends") {
    val code =
      """|class A
         |  // c1
         |  extends B
         |""".stripMargin
    checkComments(code)("beg Template, Init, Type.Name: // c1")
  }

  test("secondary ctor: DSLC, blank line, init") {
    val code =
      """|class A {
         |  def this() = {
         |    // c
         |
         |    this()
         |  }
         |}
         |""".stripMargin
    val ctor = templStat(code).collect { case t: Ctor.Block => t }.head
    assertEquals(ctor.endComment, None)
  }

  test("try: DSLC before catch") {
    val code =
      """|try x
         |// c
         |catch { case _ => y }
         |""".stripMargin
    val layout =
      """|try x
         |// c
         |catch {
         |  case _ => y
         |}
         |""".stripMargin
    val cases = Term.CasesBlock.newBuilder(List(Case(Pat.Wildcard(), None, tname("y"))))
      .begComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(Term.Try(tname("x"), Some(cases), None))
  }

  test("try: DSLC before finally") {
    val code =
      """|try x
         |// c
         |finally y
         |""".stripMargin
    val layout =
      """|try x
         |// c
         |finally y
         |""".stripMargin
    runTestAssert[Stat](code, layout)(Term.Try(tname("x"), Nil, Some(tnameComments("y")("// c")())))
  }

  test("braceless try: DSLC at the outer indentation, catch") {
    val code =
      """|def f =
         |  try
         |    x
         |  // c
         |  catch
         |    case _ => y
         |""".stripMargin
    val layout =
      """|def f = try x
         |  // c
         |  catch {
         |    case _ => y
         |  }
         |""".stripMargin
    val cases = Term.CasesBlock.newBuilder(List(Case(Pat.Wildcard(), None, tname("y"))))
      .begComment(Seq("// c")).result()
    val body = Term.Try(tname("x"), Some(cases), None)
    runTestAssert[Stat](code, layout)(Defn.Def(Nil, tname("f"), Nil, None, body))
  }

  test("braceless try: DSLC at the indentation of the try body, catch") {
    val code =
      """|def f =
         |  try
         |    x
         |    // c
         |  catch
         |    case _ => y
         |""".stripMargin
    val layout =
      """|def f = try {
         |    x
         |    // c
         |  }
         |  catch {
         |    case _ => y
         |  }
         |""".stripMargin
    val body = Term
      .Try(blk(tnameComments("x")()("// c")), List(Case(Pat.Wildcard(), None, tname("y"))), None)
    runTestAssert[Stat](code, layout)(Defn.Def(Nil, tname("f"), Nil, None, body))
  }

  test("braceless if: DSLC after the outdent, else") {
    val code =
      """|def f =
         |  if a then
         |    b
         |// c
         |  else d
         |""".stripMargin
    val layout =
      """|def f = if (a) b
         |// c
         |  else d
         |""".stripMargin
    val body = Term.If(tname("a"), tname("b"), tnameComments("d")("// c")())
    runTestAssert[Stat](code, layout)(Defn.Def(Nil, tname("f"), Nil, None, body))
  }

  test("infix: DSLC at column 0, leading operator on the next line") {
    val code =
      """|def f =
         |  z
         |// c
         |  && w
         |""".stripMargin
    checkComments(
      code,
      """|def f = z
         |// c
         |  && w
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("colon argument: DSLC at column 0, leading operator on the next line") {
    val code =
      """|def f =
         |  foo:
         |    z
         |// c
         |  && w
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo {
         |  z
         |}
         |// c
         |  && w
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("colon body: DSLC at column 0 between statements") {
    val code =
      """|object O:
         |  x
         |// c
         |  y
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x
         |// c
         |  y
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("colon body: MLC at column 0 between statements") {
    val code =
      """|object O:
         |  x
         |/* c
         | * d */
         |  y
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x
         |  /* c
         | * d */
         |  y
         |}
         |""".stripMargin,
    )("beg Term.Name: /* c\n * d */")
  }

  test("def: DSLC at column 0, body on the next line") {
    val code =
      """|object O:
         |  def f =
         |// c
         |    z
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f =
         |// c
         |    z
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("braceless if in a def: DSLC at column 0 before an outdented else") {
    val code =
      """|object O:
         |  def f =
         |    if a then
         |      b
         |// c
         |    else d
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = if (a) b
         |// c
         |    else d
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("def body: DSLC at column 0, outdent to the next def") {
    val code =
      """|object O:
         |  def f =
         |    a
         |// c
         |  def g = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = a
         |// c
         |  def g = 1
         |}
         |""".stripMargin,
    )("beg Defn.Def: // c")
  }

  test("case body: DSLC, blank line, first statement") {
    val code =
      """|x match {
         |  case 1 =>
         |    // c
         |
         |    a
         |    b
         |}
         |""".stripMargin
    val layout =
      """|x match {
         |  case 1 =>
         |    // c
         |
         |    a
         |    b
         |}
         |""".stripMargin
    val body = blk(tnameComments("a")("// c")(), tname("b"))
    val tree = Term.Match(tname("x"), List(Case(int(1), None, body)), Nil)
    runTestAssert[Stat](code, layout)(tree)
  }

  test("braceless if: DSLC before else, block body") {
    val code =
      """|def f =
         |  if a then b
         |  // c
         |  else
         |    d
         |    e
         |""".stripMargin
    val layout =
      """|def f = if (a) b
         |  // c
         |  else {
         |    d
         |    e
         |  }
         |""".stripMargin
    val elsep = Term.Block.newBuilder(List(tname("d"), tname("e"))).begComment(Seq("// c")).result()
    val body = Term.If(tname("a"), tname("b"), elsep)
    runTestAssert[Stat](code, layout)(Defn.Def(Nil, tname("f"), Nil, None, body))
  }

  test("braceless if: DSLC before else, statement on its own line") {
    val code =
      """|def f =
         |  if a then
         |    b
         |  // c
         |  else
         |    d
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a) b
         |  // c
         |  else {
         |    d
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("braceless if: DSLC, MLC before else on its line, statement on its own line") {
    val code =
      """|def f =
         |  if a then
         |    b
         |  // c1
         |  /* c2 */ else
         |    d
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a) b
         |  // c1
         |  /* c2 */ else {
         |    d
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c1\n  /* c2 */")
  }

  test("braceless if: DSLC under the then branch, else, statement on its own line") {
    val code =
      """|def f =
         |  if a then
         |    b
         |    // c
         |  else
         |    d
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a) {
         |    b
         |    // c
         |  }
         |  else d
         |""".stripMargin,
    )("end Term.Name: // c")
  }

  test("braceless if: DSLC, blank line, else, statement on its own line") {
    val code =
      """|def f =
         |  if a then
         |    b
         |  // c
         |
         |  else
         |    d
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a) b
         |  // c
         |
         |  else {
         |    d
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("braceless try: DSLC before finally, statement on its own line") {
    val code =
      """|def f =
         |  try
         |    b
         |  // c
         |  finally
         |    d
         |""".stripMargin
    checkComments(
      code,
      """|def f = try b
         |  // c
         |  finally {
         |    d
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("braceless for: DSLC before yield, statement on its own line") {
    val code =
      """|def f =
         |  for
         |    x <- xs
         |  // c
         |  yield
         |    f(x)
         |""".stripMargin
    checkComments(
      code,
      """|def f = for (x <- xs)
         |  // c
         |  yield {
         |    f(x)
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("for in parens: DSLC before yield, statement on its own line") {
    val code =
      """|def f =
         |  for (x <- xs)
         |  // c
         |  yield
         |    f(x)
         |""".stripMargin
    checkComments(
      code,
      """|def f = for (x <- xs)
         |  // c
         |  yield {
         |    f(x)
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("braceless if: DSLC before else, two statements on their own lines") {
    val code =
      """|def f =
         |  if a then
         |    b
         |  // c
         |  else
         |    d
         |    e
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a) b
         |  // c
         |  else {
         |    d
         |    e
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("braceless if: DSLC before else, DSLC, two statements on their own lines") {
    val code =
      """|def f =
         |  if a then
         |    b
         |  // c1
         |  else
         |    // c2
         |    d
         |    e
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a) b
         |  // c1
         |  else {
         |    // c2
         |    d
         |    e
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c1", "beg Term.Name: // c2")
  }

  test("braceless try: DSLC before catch on its own line") {
    val code =
      """|def f =
         |  try b
         |  // c
         |  catch
         |    case _ => c
         |""".stripMargin
    checkComments(
      code,
      """|def f = try b
         |  // c
         |  catch {
         |    case _ => c
         |  }
         |""".stripMargin,
    )("beg Term.CasesBlock: // c")
  }

  test("braceless try: DSLC before catch on its own line, DSLC before the case") {
    val code =
      """|def f =
         |  try b
         |  // c1
         |  catch
         |    // c2
         |    case _ => c
         |""".stripMargin
    checkComments(
      code,
      """|def f = try b
         |  // c1
         |  catch {
         |    // c2
         |    case _ => c
         |  }
         |""".stripMargin,
    )("beg Term.CasesBlock: // c1", "beg Case: // c2")
  }

  test("braceless match: DSLC before match on its own line") {
    val code =
      """|def f =
         |  x
         |  // c
         |  match
         |    case _ => c
         |""".stripMargin
    checkComments(
      code,
      """|def f = x
         |// c
         |match {
         |  case _ => c
         |}
         |""".stripMargin,
    )("beg Term.CasesBlock: // c")
  }

  test("braceless match: DSLC before match on its own line, DSLC before the case") {
    val code =
      """|def f =
         |  x
         |  // c1
         |  match
         |    // c2
         |    case _ => c
         |""".stripMargin
    checkComments(
      code,
      """|def f = x
         |// c1
         |match {
         |  // c2
         |  case _ => c
         |}
         |""".stripMargin,
    )("beg Term.CasesBlock: // c1", "beg Case: // c2")
  }

  test("braceless if: DSLC before then, statement on the same line") {
    val code =
      """|def f =
         |  if a
         |  // c
         |  then b
         |  else d
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a)
         |    // c
         |    b
         |  else d
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("braceless if: DSLC before then, statement on its own line") {
    val code =
      """|def f =
         |  if a
         |  // c
         |  then
         |    b
         |  else d
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a)
         |    // c
         |    {
         |      b
         |    }
         |  else d
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("braceless while: DSLC before do, statement on the same line") {
    val code =
      """|def f =
         |  while a
         |  // c
         |  do b
         |""".stripMargin
    checkComments(
      code,
      """|def f = while (a)
         |  // c
         |  b
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("braceless while: DSLC before do, statement on its own line") {
    val code =
      """|def f =
         |  while a
         |  // c
         |  do
         |    b
         |""".stripMargin
    checkComments(
      code,
      """|def f = while (a)
         |  // c
         |  {
         |    b
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("braceless for: DSLC before do, statement on the same line") {
    val code =
      """|def f =
         |  for x <- xs
         |  // c
         |  do f(x)
         |""".stripMargin
    checkComments(
      code,
      """|def f = for (x <- xs)
         |  // c
         |  f(x)
         |""".stripMargin,
    )("beg Term.Apply, Term.Name: // c")
  }

  test("braceless match: DSLC before the guard") {
    val code =
      """|def f =
         |  x match
         |    case y
         |    // c
         |    if y > 0 => 1
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case y
         |  // c
         |  if y > 0 => 1
         |}
         |""".stripMargin,
    )("beg Term.ApplyInfix, Term.Name: // c")
  }

  test("braceless match: DSLC before .match") {
    val code =
      """|def f =
         |  x
         |    // c
         |    .match
         |      case _ => 1
         |""".stripMargin
    checkComments(
      code,
      """|def f = x
         |// c
         |.match {
         |  case _ => 1
         |}
         |""".stripMargin,
    )("beg Term.CasesBlock: // c")
  }

  test("braceless if: DSLC before then, DSLC, statement on its own line") {
    val code =
      """|def f =
         |  if a
         |  // c1
         |  then
         |    // c2
         |    b
         |  else d
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a)
         |    // c1
         |    {
         |      // c2
         |      b
         |    }
         |  else d
         |""".stripMargin,
    )("beg Term.Block: // c1", "beg Term.Name: // c2")
  }

  test("braceless while: DSLC before do, DSLC, statement on its own line") {
    val code =
      """|def f =
         |  while a
         |  // c1
         |  do
         |    // c2
         |    b
         |""".stripMargin
    checkComments(
      code,
      """|def f = while (a)
         |  // c1
         |  {
         |    // c2
         |    b
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c1", "beg Term.Name: // c2")
  }

  test("braceless match: DSLC before .match, DSLC before the case") {
    val code =
      """|def f =
         |  x
         |    // c1
         |    .match
         |      // c2
         |      case _ => 1
         |""".stripMargin
    checkComments(
      code,
      """|def f = x
         |// c1
         |.match {
         |  // c2
         |  case _ => 1
         |}
         |""".stripMargin,
    )("beg Term.CasesBlock: // c1", "beg Case: // c2")
  }

  test("braceless if: MLC before else on its line") {
    val code =
      """|def f =
         |  if a then b
         |  /* c */ else d
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a) b
         |  /* c */ else d
         |""".stripMargin,
    )("beg Term.Name: /* c */")
  }

  test("braceless if: MLC before then on its line") {
    val code =
      """|def f =
         |  if a
         |  /* c */ then b
         |  else d
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (a)
         |    /* c */ b
         |  else d
         |""".stripMargin,
    )("beg Term.Name: /* c */")
  }

  test("braceless try: MLC before catch on its line") {
    val code =
      """|def f =
         |  try b
         |  /* c */ catch
         |    case _ => c
         |""".stripMargin
    checkComments(
      code,
      """|def f = try b
         |  /* c */ catch {
         |    case _ => c
         |  }
         |""".stripMargin,
    )("beg Term.CasesBlock: /* c */")
  }

  test("braceless try: MLC before finally on its line") {
    val code =
      """|def f =
         |  try b
         |  /* c */ finally d
         |""".stripMargin
    checkComments(
      code,
      """|def f = try b
         |  /* c */ finally d
         |""".stripMargin,
    )("beg Term.Name: /* c */")
  }

  test("braceless for: MLC before yield on its line") {
    val code =
      """|def f =
         |  for x <- xs
         |  /* c */ yield f(x)
         |""".stripMargin
    checkComments(
      code,
      """|def f = for (x <- xs)
         |  /* c */ yield f(x)
         |""".stripMargin,
    )("beg Term.Apply, Term.Name: /* c */")
  }

  test("braceless match: MLC before match on its line") {
    val code =
      """|def f =
         |  x
         |  /* c */ match
         |    case _ => 1
         |""".stripMargin
    checkComments(
      code,
      """|def f = x
         |/* c */ match {
         |  case _ => 1
         |}
         |""".stripMargin,
    )("beg Term.CasesBlock: /* c */")
  }

  test("braceless if: DSLC before else, ASLC after else") {
    val code =
      """|def f =
         |  if foo then
         |    bar
         |  // c2
         |  else // c3
         |    baz
         |""".stripMargin
    checkComments(
      code,
      """|def f = if (foo) bar
         |  // c2
         |  else {
         |    // c3
         |    baz
         |  }
         |""".stripMargin,
    )("beg Term.Block: // c2", "beg Term.Name: // c3")
  }

  test("braceless class: modifier, DSLC on the next line, definition") {
    val code =
      """|class A:
         |  inline
         |  // c1
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|class A {
         |  inline
         |  // c1
         |  def f = 1
         |}
         |""".stripMargin,
    )("end Mod.Inline: // c1")
  }

  test("colon argument: braces at both ends, ASLC after the last") {
    val code =
      """|def f =
         |  foo:
         |    { bar }.baz { qux } // c
         |""".stripMargin
    val layout =
      """|def f = foo {
         |  {
         |    bar
         |  }.baz {
         |    qux
         |  } // c
         |}
         |""".stripMargin
    val stat = tapply(tselect(blk(tname("bar")), "baz"), blk(tname("qux"))).toBuilder
      .endComment(Seq("// c")).result()
    runTestAssert[Stat](code, layout)(
      Defn.Def(Nil, tname("f"), Nil, None, tapply(tname("foo"), blk(stat))),
    )
  }

  test("colon argument: braces at both ends, DSLC after the last") {
    val code =
      """|def f =
         |  foo:
         |    { bar }.baz { qux }
         |    // c
         |""".stripMargin
    val layout =
      """|def f = foo {
         |  {
         |    bar
         |  }.baz {
         |    qux
         |  }
         |  // c
         |}
         |""".stripMargin
    val stat = tapply(tselect(blk(tname("bar")), "baz"), blk(tname("qux"))).toBuilder
      .endComment(detachedComments("// c")).result()
    runTestAssert[Stat](code, layout)(
      Defn.Def(Nil, tname("f"), Nil, None, tapply(tname("foo"), blk(stat))),
    )
  }

  test("match type: DSLC before the first case") {
    val code =
      """|type T[X] = X match
         |  // c1
         |  case Int => A
         |""".stripMargin
    checkComments(
      code,
      """|type T[X] = X match {
         |  // c1
         |  case Int => A
         |}
         |""".stripMargin,
    )("beg TypeCase: // c1")
  }

  test("braceless for: DSLC before the first enumerator") {
    val code =
      """|def f =
         |  for
         |    // c1
         |    x <- xs
         |  do g(x)
         |""".stripMargin
    checkComments(
      code,
      """|def f = for {
         |  // c1
         |  x <- xs
         |} g(x)
         |""".stripMargin,
    )("beg Enumerator.Generator, Pat.Var, Term.Name: // c1")
  }

  test("braceless secondary ctor: DSLC before the self call") {
    val code =
      """|class A:
         |  def this(x: Int) =
         |    // c1
         |    this()
         |    f
         |""".stripMargin
    checkComments(
      code,
      """|class A {
         |  def this(x: Int) = {
         |    // c1
         |    this()
         |    f
         |  }
         |}
         |""".stripMargin,
    )("beg Init, Type.Singleton, Term.This: // c1")
  }

  test("given with: DSLC before the first statement") {
    val code =
      """|given A with
         |  // c1
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|given A with {
         |  // c1
         |  def f = 1
         |}
         |""".stripMargin,
    )("beg Defn.Def: // c1")
  }

  test("refinement with: DSLC before the first declaration") {
    val code =
      """|type T = A with
         |  // c1
         |  def f: Int
         |""".stripMargin
    checkComments(
      code,
      """|type T = A {
         |  // c1
         |  def f: Int
         |}
         |""".stripMargin,
    )("beg Decl.Def: // c1")
  }

  test("braceless match: empty case body, ASLC, next case") {
    val code =
      """|def f =
         |  x match
         |    case 1 => // c1
         |    case 2 => b
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case 1 => // c1
         |  case 2 => b
         |}
         |""".stripMargin,
    )("end Case: // c1")
  }

  test("braceless match: empty case body, DSLC indented under it, next case") {
    val code =
      """|def f =
         |  x match
         |    case 1 =>
         |      // c1
         |    case 2 => b
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case 1 =>
         |    // c1
         |  case 2 => b
         |}
         |""".stripMargin,
    )("end Case: // c1")
  }

  test("braceless match: case body, DSLC indented under it, next case") {
    val code =
      """|def f =
         |  foo match
         |    case a =>
         |      x
         |      // a1
         |    case b => y
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo match {
         |  case a =>
         |    x
         |    // a1
         |  case b =>
         |    y
         |}
         |""".stripMargin,
    )("end Term.Name: // a1")
  }

  test("braceless class: def body, DSLC indented under it, next def") {
    val code =
      """|class A:
         |  def f =
         |    x
         |    // c
         |  def g = 1
         |""".stripMargin
    checkComments(
      code,
      """|class A {
         |  def f = {
         |    x
         |    // c
         |  }
         |  def g = 1
         |}
         |""".stripMargin,
    )("end Term.Name: // c")
  }

  test("match: case body in braces, DSLC before and after it, next case") {
    val code =
      """|def f =
         |  foo match {
         |    case a =>
         |      // c1
         |      foo
         |      // c2
         |    case b =>
         |  }
         |""".stripMargin
    checkComments(
      code,
      """|def f = foo match {
         |  case a =>
         |    // c1
         |    foo
         |    // c2
         |  case b =>
         |}
         |""".stripMargin,
    )("beg Term.Name: // c1", "end Term.Name: // c2")
  }

  test("braceless match: two-statement case body, DSLC indented under it, next case") {
    val code =
      """|def f =
         |  x match
         |    case 1 =>
         |      a
         |      b
         |      // c1
         |    case 2 => c
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case 1 =>
         |    a
         |    b
         |    // c1
         |  case 2 =>
         |    c
         |}
         |""".stripMargin,
    )("end Term.Name: // c1")
  }

  test("params: DSLC before using") {
    val code =
      """|def f(a: Int)(
         |    // c1
         |    using b: B,
         |) = 1
         |""".stripMargin
    checkComments(
      code,
      """|def f(a: Int)(
         |  // c1
         |  using b: B
         |) = 1
         |""".stripMargin,
    )("beg Mod.Using, Mod.Using: // c1")
  }

  test("params: MLC before using") {
    val code =
      """|def f(a: Int)(/* c1 */ using b: B) = 1
         |""".stripMargin
    checkComments(
      code,
      """|def f(a: Int)( /* c1 */ using b: B) = 1
         |""".stripMargin,
    )("beg Mod.Using, Mod.Using: /* c1 */")
  }

  test("given: MLC before the name") {
    val code =
      """|object O {
         |  given /* c1 */ x: Int = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given /* c1 */ x: Int = 1 }
         |""".stripMargin,
    )("beg Term.Name: /* c1 */")
  }

  test("derives: MLC before the class") {
    val code =
      """|case class A(x: Int) derives /* c1 */ Eq
         |""".stripMargin
    checkComments(
      code,
      """|case class A(x: Int) derives /* c1 */ Eq
         |""".stripMargin,
    )("beg Type.Name: /* c1 */")
  }

  test("derives: DSLC before derives") {
    val code =
      """|class A extends B
         |  // c1
         |  derives C
         |""".stripMargin
    checkComments(code)("beg Type.Name: // c1")
  }

  test("derives: ASLC before derives") {
    val code =
      """|class A extends B // c1
         |  derives C
         |""".stripMargin
    checkComments(code)("end Init, Type.Name: // c1")
  }

  test("derives: DSLC before derives, no extends") {
    val code =
      """|class A
         |  // c1
         |  derives C
         |""".stripMargin
    checkComments(code)("beg Template, Type.Name: // c1")
  }

  test("given with: DSLC before with") {
    val code =
      """|given intOrd: Ord[Int]
         |  // c1
         |  with {
         |  def f = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|given intOrd: Ord[Int]
         |  // c1
         |  with { def f = 1 }
         |""".stripMargin,
    )("beg Template.Body: // c1")
  }

  test("given with: ASLC before with") {
    val code =
      """|given intOrd: Ord[Int] // c1
         |  with {
         |  def f = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|given intOrd: Ord[Int] // c1
         |  with { def f = 1 }
         |""".stripMargin,
    )("end Init, Type.Apply, Type.ArgClause: // c1")
  }

  test("given with: MLC after with") {
    val code =
      """|given intOrd: Ord[Int] with /* c1 */ {
         |  def f = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|given intOrd: Ord[Int] with /* c1 */ { def f = 1 }
         |""".stripMargin,
    )("beg Template.Body: /* c1 */")
  }

  test("given with: MLC before an empty body") {
    val code =
      """|given intOrd: Ord[Int] with /* c1 */ {}
         |""".stripMargin
    checkComments(code)("beg Template.Body: /* c1 */")
  }

  test("given with: DSLC before with, empty body") {
    val code =
      """|given intOrd: Ord[Int]
         |  // c1
         |  with {}
         |""".stripMargin
    checkComments(code)("beg Template.Body: // c1")
  }

  test("given: parameter clause, MLC, arrow") {
    val code =
      """|object O {
         |  given f: (x: Int) /* c1 */ => Foo = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given f: (x: Int) /* c1 */ => Foo = ??? }
         |""".stripMargin,
    )("end Term.ParamClause: /* c1 */")
  }

  test("given: MLC before and after a type argument") {
    val code =
      """|object O {
         |  given A[/* c1 */ B /* c2 */] = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given A[ /* c1 */ B /* c2 */ ] = 1 }
         |""".stripMargin,
    )("beg Type.Name: /* c1 */", "end Type.Name: /* c2 */")
  }

  test("given: MLC around a type in parens") {
    val code =
      """|object O {
         |  given x: /* c1 */ (/* c2 */ A & B /* c3 */) /* c4 */ = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given x: ( /* c1 */ /* c2 */ A & B /* c3 */ /* c4 */ ) = 1 }
         |""".stripMargin,
      reprinted = Seq(
        "beg Type.ApplyInfix, Type.Name: /* c1 */ /* c2 */",
        "end Type.ApplyInfix, Type.Name: /* c3 */ /* c4 */",
      ),
    )(
      "beg Type.ApplyInfix, Type.Name: /* c1 */ (/* c2 */",
      "end Type.ApplyInfix, Type.Name: /* c3 */) /* c4 */",
    )
  }

  test("given: MLC before a parent in parens") {
    val code =
      """|object O {
         |  given n: /* c */ (A) with { def f = 1 }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given n: /* c */ A with { def f = 1 } }
         |""".stripMargin,
    )("beg Template, Init, Type.Name: /* c */")
  }

  test("given: MLC around the operands of an infix type") {
    val code =
      """|object O {
         |  given A[B] /* c1 */ & /* c2 */ C = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given (A[B] /* c1 */ & /* c2 */ C) = 1 }
         |""".stripMargin,
    )("end Type.Apply, Type.ArgClause: /* c1 */", "end Type.Name: /* c2 */")
  }

  test("import: given, MLC, type") {
    val code =
      """|object O {
         |  import a.{given /* c1 */ Int}
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { import a.{given /* c1 */ Int} }
         |""".stripMargin,
    )("beg Type.Name: /* c1 */")
  }

  test("match: given pattern, MLC, type") {
    val code =
      """|object O {
         |  x match {
         |    case given /* c1 */ Int => 1
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x match {
         |    case given /* c1 */ Int => 1
         |  }
         |}
         |""".stripMargin,
    )("beg Type.Name: /* c1 */")
  }

  test("braceless trait: only a DSLC, end marker") {
    val code =
      """|trait T extends B:
         |  // c
         |end T
         |""".stripMargin
    checkComments(
      code,
      """|trait T extends B
         |// c
         |end T
         |""".stripMargin,
    )("beg Term.EndMarker: // c")
  }

  test("braceless cases: DSLC before the first case") {
    val code =
      """|object A:
         |  val p: Receive =
         |    // c
         |    case 1 => a
         |    case 2 => b
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  val p: Receive = {
         |    // c
         |    case 1 => a
         |    case 2 => b
         |  }
         |}
         |""".stripMargin,
    )("beg Case: // c")
  }

  test("braceless try: DSLC after the body, catch") {
    val code =
      """|object A:
         |  def f =
         |    try
         |      a
         |    // c
         |    catch case _: E => ()
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f = try a
         |    catch {
         |      // c
         |      case _: E => ()
         |    }
         |}
         |""".stripMargin,
    )("beg Case: // c")
  }

  test("extension: ASLC after the clause, DSLC, def") {
    val code =
      """|object A:
         |  extension (x: Int) // c1
         |    // c2
         |    def double = x * 2
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  extension (x: Int) // c1
         |    {
         |      // c2
         |      def double = x * 2
         |    }
         |}
         |""".stripMargin,
      reprinted = Seq("beg Term.Block: // c1", "beg Defn.Def: // c2"),
    )("end Member.ParamClauseGroup, Term.ParamClause: // c1", "beg Defn.Def: // c2")
  }

  test("extension: DSLC, one def, printed without comments") {
    val code =
      """|object A:
         |  extension (x: Int)
         |    // c
         |    def double = x * 2
         |""".stripMargin
    val printed = TreeSyntax.reprint(source(code), comments = false).toString
    assertNoDiff(
      printed,
      """|object A {
         |  extension (x: Int) {
         |    def double = x * 2
         |  }
         |}
         |""".stripMargin,
    )
    val bodies = source(printed).collect { case t: Defn.ExtensionGroup => t.body.productPrefix }
    assertEquals(bodies, List("Term.Block"))
  }

  test("braceless try: DSLC, body, finally") {
    val code =
      """|object A:
         |  def f: Unit =
         |    try
         |      // c
         |      g
         |    finally h
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f: Unit = try
         |      // c
         |      g
         |    finally h
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("inline match: ASLC after the equals") {
    val code =
      """|object A:
         |  inline def f = // c
         |    inline x match
         |      case 1 => a
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  inline def f = // c
         |    inline x match {
         |      case 1 => a
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Match, Mod.Inline: // c")
  }

  test("inline match: DSLC before it") {
    val code =
      """|object A:
         |  def f =
         |    g
         |    // c
         |    inline x match
         |      case 1 => a
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f = {
         |    g
         |    // c
         |    inline x match {
         |      case 1 => a
         |    }
         |  }
         |}
         |""".stripMargin,
    )("beg Term.Match, Mod.Inline: // c")
  }

  test("inline match: inline at the end of the line, DSLC, scrutinee") {
    val code =
      """|object A:
         |  def f =
         |    inline
         |    // c
         |    x match
         |      case 1 => a
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f =
         |    // c
         |    inline x match {
         |      case 1 => a
         |    }
         |}
         |""".stripMargin,
      reprinted = Seq("beg Term.Match, Mod.Inline: // c"),
    )("beg Term.Match, Term.Name: // c")
  }

  test("if: DSLC before the thenp, else if, ASLC after its condition") {
    val code =
      """|object A {
         |  def f = {
         |    if (a)
         |      // t
         |      x
         |    else if (b) // c
         |      y
         |    else z
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f = {
         |    if (a)
         |      // t
         |      x
         |    else if (b) // c
         |      y
         |    else z
         |  }
         |}
         |""".stripMargin,
    )("beg Term.Name: // t", "beg Term.Name: // c")
  }

  test("if: ASLC after the condition, else if, DSLC before its thenp") {
    val code =
      """|object A {
         |  def f = {
         |    if (a) // c
         |      x
         |    else if (b)
         |      // t
         |      y
         |    else z
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f = {
         |    if (a) // c
         |      x
         |    else if (b)
         |      // t
         |      y
         |    else z
         |  }
         |}
         |""".stripMargin,
    )("beg Term.Name: // c", "beg Term.Name: // t")
  }

  test("if: else if mid-line, ASLC after its condition, thenp at the column of the line") {
    val code =
      """|object A {
         |  if (a)
         |    f() else if (b) // c
         |    g()
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  if (a) f()
         |  else if (b) // c
         |    g()
         |}
         |""".stripMargin,
    )("beg Term.Apply, Term.Name: // c")
  }

  test("braceless def body: DSLC under the body, DSLC at the def's indentation") {
    val code =
      """|object A:
         |  def f =
         |    a
         |    // c1
         |  // c2
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f = {
         |    a
         |    // c1
         |  }
         |  // c2
         |}
         |""".stripMargin,
      reprinted = Seq("end Defn.Def, Term.Block: // c2", "end Term.Name: // c1"),
    )("end Defn.Def: // c2", "end Term.Name: // c1")
  }

  test("braceless nested class: DSLC at the outer body's indentation") {
    val code =
      """|class A:
         |  class B:
         |    def f = 1
         |  // c2
         |""".stripMargin
    checkComments(
      code,
      """|class A {
         |  class B { def f = 1 }
         |  // c2
         |}
         |""".stripMargin,
      reprinted = Seq("end Defn.Class, Template, Template.Body: // c2"),
    )("end Defn.Class: // c2")
  }

  test("lambda in braces: DSLC between the params and the arrow") {
    val code =
      """|object A:
         |  xs.map { (x: Int)
         |    // c1
         |    =>
         |      b
         |  }
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  xs.map {
         |    (x: Int)
         |      // c1
         |      => b
         |  }
         |}
         |""".stripMargin,
    )("end Term.ParamClause, Term.Param: // c1")
  }

  test("lambda in braces: DSLC between the params and the arrow, body on the arrow's line") {
    val code =
      """|object A:
         |  xs.map { (x: Int)
         |    // c1
         |    => b
         |  }
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  xs.map {
         |    (x: Int)
         |      // c1
         |      => b
         |  }
         |}
         |""".stripMargin,
    )("end Term.ParamClause, Term.Param: // c1")
  }

  test("lambda in braces: two DSLCs between the params and the arrow") {
    val code =
      """|object A:
         |  xs.map { (x: Int)
         |    // c1
         |    // c2
         |    =>
         |      b
         |  }
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  xs.map {
         |    (x: Int)
         |      // c1
         |      // c2
         |      => b
         |  }
         |}
         |""".stripMargin,
      reprinted = Seq("end Term.ParamClause, Term.Param: // c1\n      // c2"),
    )("end Term.ParamClause, Term.Param: // c1\n    // c2")
  }

  test("case: DSLC between the pattern and the arrow") {
    val code =
      """|object A:
         |  x match
         |    case 1
         |      // c1
         |      =>
         |        b
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case 1
         |      // c1
         |      => b
         |  }
         |}
         |""".stripMargin,
    )("end Lit.Int: // c1")
  }

  test("case: DSLC between the pattern and the arrow, body on the arrow's line") {
    val code =
      """|object A:
         |  x match
         |    case 1
         |      // c1
         |      => b
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case 1
         |      // c1
         |      => b
         |  }
         |}
         |""".stripMargin,
    )("end Lit.Int: // c1")
  }

  test("case: DSLC between the guard and the arrow") {
    val code =
      """|object A:
         |  x match
         |    case 1 if c
         |      // c1
         |      =>
         |        b
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case 1 if c
         |      // c1
         |      => b
         |  }
         |}
         |""".stripMargin,
    )("end Term.Name: // c1")
  }

  test("case: fewer-braces lambda in the guard, if-then match, DSLC before the arrow") {
    val code =
      """|def f = x match
         |  case y if xs.exists: z =>
         |    try g(z) catch case e => if p then e match
         |      case X => true
         |    // c
         |    => 1
         |""".stripMargin
    checkComments(
      code,
      """|def f = x match {
         |  case y if xs.exists {
         |    z => try g(z)
         |      catch {
         |        case e =>
         |          if (p) e match {
         |            case X =>
         |              true
         |              // c
         |          }
         |      }
         |  } => 1
         |}
         |""".stripMargin,
    )("end Lit.Boolean: // c")
  }

  test("fewer-braces lambda: if-then match, DSLC at the indentation of the body, outdent") {
    val code =
      """|def f =
         |  xs.foreach: z =>
         |    if p then z match
         |      case X => true
         |    // c
         |  g
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  xs.foreach {
         |    z => {
         |      if (p) z match {
         |        case X => true
         |      }
         |      // c
         |    }
         |  }
         |  g
         |}
         |""".stripMargin,
      reprinted = Seq("end Term.If, Term.Match, Term.CasesBlock: // c"),
    )("end Term.If: // c")
  }

  test("try: same-line catch case, if-then match, DSLC at the indentation of the try, statement") {
    val code =
      """|def f =
         |  try g catch case e => if p then e match
         |    case X => true
         |  // c
         |  h
         |""".stripMargin
    checkComments(
      code,
      """|def f = {
         |  try g
         |  catch {
         |    case e =>
         |      if (p) e match {
         |        case X => true
         |      }
         |    // c
         |  }
         |  h
         |}
         |""".stripMargin,
    )("end Case: // c")
  }

  test("braceless try: if-then match, DSLC at the outer indentation, catch") {
    val code =
      """|def f =
         |  try
         |    if p then x match
         |      case X => true
         |  // c
         |  catch case e => h
         |""".stripMargin
    checkComments(
      code,
      """|def f = try if (p) x match {
         |    case X => true
         |  }
         |  catch {
         |    // c
         |    case e => h
         |  }
         |""".stripMargin,
    )("beg Case: // c")
  }

  test("braceless try: if-then match, DSLC at the outer indentation, finally") {
    val code =
      """|def f =
         |  try
         |    if p then x match
         |      case X => true
         |  // c
         |  finally h
         |""".stripMargin
    checkComments(
      code,
      """|def f = try if (p) x match {
         |    case X => true
         |  }
         |  // c
         |  finally h
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("match type: DSLC between the pattern and the arrow") {
    val code =
      """|object A:
         |  type T[X] = X match
         |    case Int
         |      // c1
         |      => String
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  type T[X] = X match {
         |    case Int
         |      // c1
         |      => String
         |  }
         |}
         |""".stripMargin,
    )("end Type.Name: // c1")
  }

  test("type lambda: DSLC between the params and the arrow") {
    val code =
      """|object A:
         |  type T = [X]
         |    // c1
         |    =>> List[X]
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  type T = [X]
         |    // c1
         |    =>> List[X]
         |}
         |""".stripMargin,
    )("end Type.ParamClause: // c1")
  }

  test("context function type: DSLC between the param type and the arrow") {
    val code =
      """|object A:
         |  type T = A
         |    // c1
         |    ?=> B
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  type T = A
         |    // c1
         |    ?=> B
         |}
         |""".stripMargin,
    )("end Type.FuncParamClause, Type.Name: // c1")
  }

  test("context lambda: DSLC between the params and the arrow") {
    val code =
      """|object A:
         |  val f = {
         |    (x: Int)
         |      // c1
         |      ?=> x
         |  }
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  val f = {
         |    (x: Int)
         |      // c1
         |      ?=> x
         |  }
         |}
         |""".stripMargin,
    )("end Term.ParamClause, Term.Param: // c1")
  }

  test("val: DSLC between the pattern and the equals") {
    val code =
      """|object A:
         |  val x
         |    // c1
         |    = 1
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  val x
         |    // c1
         |    = 1
         |}
         |""".stripMargin,
    )("end Pat.Var, Term.Name: // c1")
  }

  test("given alias: DSLC between the type and the equals") {
    val code =
      """|object A:
         |  given x: Int
         |    // c1
         |    = 1
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  given x: Int
         |    // c1
         |    = 1
         |}
         |""".stripMargin,
    )("end Type.Name: // c1")
  }

  test("class: DSLC between the name and derives") {
    val code =
      """|object A:
         |  case class C(x: Int)
         |    // c1
         |    derives Eq
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  case class C(x: Int)
         |    // c1
         |    derives Eq
         |}
         |""".stripMargin,
    )("beg Template, Type.Name: // c1")
  }

  test("infix: MLC after a parenthesized operand") {
    val code =
      """|object A {
         |  val x = (a + b) /* c1 */ * c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { val x = (a + b /* c1 */ ) * c }
         |""".stripMargin,
      reprinted = Seq("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */"),
    )("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */")
  }

  test("infix: MLC after an argument in parens, colon, lambda arrow at end of line") {
    val code =
      """|object A {
         |  val y = x op (a) /* c */: z =>
         |    z
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  val y = x op a /* c */ {
         |    z => z
         |  }
         |}
         |""".stripMargin,
    )("end Term.Name: /* c */")
  }

  test("infix: MLC inside and after an argument in parens, ascription") {
    val code =
      """|object A {
         |  val y = x op (a /* c1 */) /* c2 */: B
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { val y = x op a /* c1 */ /* c2 */ : B }
         |""".stripMargin,
      reprinted = Seq("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */ /* c2 */"),
    )("end Term.ApplyInfix, Term.ArgClause: /* c2 */", "end Term.Name: /* c1 */")
  }

  test("infix: MLC after an argument in parens, colon lambda") {
    val code =
      """|object A {
         |  val y = x op (a) /* c */: z => z
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  val y = x op a /* c */ {
         |    z => z
         |  }
         |}
         |""".stripMargin,
    )("end Term.Name: /* c */")
  }

  test("infix: MLC after an infix argument in parens, colon lambda") {
    val code =
      """|object A {
         |  val y = x op (a + b) /* c */: z => z
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  val y = x op (a + b /* c */ ) {
         |    z => z
         |  }
         |}
         |""".stripMargin,
    )("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c */")
  }

  test("if: MLC between the condition and a brace body") {
    val code =
      """|object A {
         |  if (x) /* c1 */ { a }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  if (x) /* c1 */ {
         |    a
         |  }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c1 */")
  }

  test("apply: MLC after a parenthesized argument") {
    val code =
      """|object A {
         |  f((a + b) /* c1 */)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { f(a + b /* c1 */ ) }
         |""".stripMargin,
      reprinted = Seq("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */"),
    )("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */")
  }

  test("val: MLC after a parenthesized type") {
    val code =
      """|object A {
         |  val x: (Int) /* c1 */ = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { val x: Int /* c1 */ = 1 }
         |""".stripMargin,
    )("end Type.Name: /* c1 */")
  }

  test("case: MLC after a parenthesized guard") {
    val code =
      """|object A {
         |  x match {
         |    case a if (a > 0) /* c1 */ => b
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case a if a > 0 /* c1 */ => b
         |  }
         |}
         |""".stripMargin,
    )("end Term.ApplyInfix, Term.ArgClause, Lit.Int: /* c1 */")
  }

  test("while: MLC between the condition and a brace body") {
    val code =
      """|object A {
         |  while (x) /* c1 */ { a }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  while (x) /* c1 */ {
         |    a
         |  }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c1 */")
  }

  test("if: MLC between the condition and a brace body, else") {
    val code =
      """|object A {
         |  if (x) /* c1 */ { a } else b
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  if (x) /* c1 */ {
         |    a
         |  }
         |  else b
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c1 */")
  }

  test("if: MLC between the condition and then") {
    val code =
      """|object A {
         |  if (x) /* c1 */ then a else b
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  if (x /* c1 */ ) a
         |  else b
         |}
         |""".stripMargin,
    )("end Term.Name: /* c1 */")
  }

  test("if: ASLC after the condition, then on the next line") {
    val code =
      """|object A:
         |  if (x) // c1
         |  then a
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  if (x // c1
         |  ) a
         |}
         |""".stripMargin,
    )("end Term.Name: // c1")
  }

  test("while: MLC between the condition and do") {
    val code =
      """|object A {
         |  while (x) /* c1 */ do a
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { while (x /* c1 */ ) a }
         |""".stripMargin,
    )("end Term.Name: /* c1 */")
  }

  test("quoted type pattern: type definition, type, DSLC before the bracket") {
    val code =
      """|object A:
         |  def f(x: Type[?]) = x match
         |    case '[
         |      type t
         |      List[t]
         |      // c
         |    ] => 1
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f(x: Type[?]) = x match {
         |    case '[ type t; List[t]
         |    // c
         |    ] => 1
         |  }
         |}
         |""".stripMargin,
      reprinted = Seq("end Type.Apply: // c"),
    )("end Type.Apply, Type.ArgClause: // c")
  }

  test("quoted type: type, DSLC before the bracket") {
    val code =
      """|object A {
         |  val t = '[
         |    List[Int]
         |    // c
         |  ]
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  val t = '[ List[Int]
         |  // c
         |  ]
         |}
         |""".stripMargin,
      reprinted = Seq("end Type.Apply: // c"),
    )("end Type.Apply, Type.ArgClause: // c")
  }

  test("import: MLC after as") {
    val code =
      """|import a.{d as /* c1 */ e}
         |""".stripMargin
    checkComments(
      code,
      """|import a.{d as /* c1 */ e}
         |""".stripMargin,
    )("beg Name.Indeterminate: /* c1 */")
  }

  test("import: MLC after as, no braces") {
    val code =
      """|import a.d as /* c1 */ e
         |""".stripMargin
    checkComments(
      code,
      """|import a.d as /* c1 */ e
         |""".stripMargin,
    )("beg Name.Indeterminate: /* c1 */")
  }

  test("import: MLC after as, wildcard") {
    val code =
      """|import a.{d as /* c1 */ _}
         |""".stripMargin
    checkComments(
      code,
      """|import a.{d as _ /* c1 */ }
         |""".stripMargin,
    )("end Importee.Unimport: /* c1 */")
  }

  test("import: MLC after the arrow") {
    val code =
      """|import a.{d => /* c1 */ e}
         |""".stripMargin
    checkComments(
      code,
      """|import a.{d as /* c1 */ e}
         |""".stripMargin,
    )("beg Name.Indeterminate: /* c1 */")
  }

  test("export: MLC after as") {
    val code =
      """|object A {
         |  export a.{d as /* c1 */ e}
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { export a.{d as /* c1 */ e} }
         |""".stripMargin,
    )("beg Name.Indeterminate: /* c1 */")
  }

  test("extension: MLC after the keyword") {
    val code =
      """|object A:
         |  extension /* c1 */ (x: Int) def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|object A { extension /* c1 */ (x: Int) def f = 1 }
         |""".stripMargin,
    )("beg Member.ParamClauseGroup, Term.ParamClause: /* c1 */")
  }

  test("super: MLC before the qualifier") {
    val code =
      """|object A {
         |  super /* c1 */ [A].f
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { super[ /* c1 */ A].f }
         |""".stripMargin,
    )("beg Name.Indeterminate: /* c1 */")
  }

  test("for: MLC after the generator, do, MLC") {
    val code =
      """|object A:
         |  for x <- xs /* c1 */ do /* c2 */ a
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  for {
         |    x <- xs /* c1 */
         |  }
         |    /* c2 */ a
         |}
         |""".stripMargin,
    )("end Enumerator.Generator, Term.Name: /* c1 */", "beg Term.Name: /* c2 */")
  }

  test("case body: DSLC under a one-stat body, the tree after the reprint") {
    val code =
      """|object A:
         |  x match
         |    case 1 =>
         |      a
         |      // c1
         |    case 2 => b
         |""".stripMargin
    def bodies(tree: Tree) = tree.collect { case c: Case => c.body.productPrefix }
    val parsed = source(code)
    assertEquals(bodies(parsed), List("Term.Block", "Term.Name"))
    val printed = TreeSyntax.reprint(parsed).toString
    assertEquals(bodies(source(printed)), List("Term.Name", "Term.Name"))
    assertNoDiff(TreeSyntax.reprint(source(printed)).toString, printed)
  }

  test("case body: DSLC at the body's indentation, DSLC at the case's indentation") {
    val code =
      """|object A:
         |  x match
         |    case 1 =>
         |      a
         |      // c1
         |    // c2
         |    case 2 => b
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case 1 =>
         |      a
         |      // c1
         |    // c2
         |    case 2 =>
         |      b
         |  }
         |}
         |""".stripMargin,
    )("end Term.Name: // c1", "beg Case: // c2")
  }

  test("if: DSLC before else on its own line, parsed without comments") {
    val code =
      """|object A:
         |  if x then a
         |  // c1
         |  else
         |    b
         |""".stripMargin
    val options = scala.meta.parsers.ParserOptions.default.withCaptureComments(false)
    val tree = implicitly[scala.meta.parsers.Parse[Source]]
      .apply(Input.String(code))(dialect, options).get
    val elsep = tree.collect { case t: Term.If => t.elsep.productPrefix }
    assertEquals(elsep, List("Term.Name"))
  }

  test("then, do, yield, finally, =, =>: DSLC before it on its own line, parsed without comments") {
    val options = scala.meta.parsers.ParserOptions.default.withCaptureComments(false)
    def body(code: String)(f: PartialFunction[Tree, Tree]) =
      implicitly[scala.meta.parsers.Parse[Source]].apply(Input.String(code))(dialect, options).get
        .collect(f).map(_.productPrefix).mkString(",")
    val bodies = List(
      body(
        """|object A:
           |  if x
           |  // c1
           |  then
           |    a
           |""".stripMargin,
      ) { case t: Term.If => t.thenp },
      body(
        """|object A:
           |  while x
           |  // c1
           |  do
           |    a
           |""".stripMargin,
      ) { case t: Term.While => t.body },
      body(
        """|object A:
           |  for x <- xs
           |  // c1
           |  yield
           |    a
           |""".stripMargin,
      ) { case t: Term.ForYield => t.body },
      body(
        """|object A:
           |  try a
           |  // c1
           |  finally
           |    b
           |""".stripMargin,
      ) { case t: Term.Try => t.finallyp.get },
      body(
        """|object A:
           |  def f: Int
           |  // c1
           |  =
           |    a
           |""".stripMargin,
      ) { case t: Defn.Def => t.body },
      body(
        """|object A:
           |  xs.map: x
           |  // c1
           |  =>
           |    a
           |""".stripMargin,
      ) { case t: Term.Function => t.body },
    )
    assertEquals(bodies, List.fill(6)("Term.Name"))
  }

  test("extension: clause, DSLC indented under it, def") {
    val code =
      """|extension (x: Int)
         |  // c1
         |  def f = x
         |""".stripMargin
    checkComments(
      code,
      """|extension (x: Int) {
         |  // c1
         |  def f = x
         |}
         |""".stripMargin,
    )("beg Defn.Def: // c1")
  }

  test("lambda in braces: multi-line body, DSLC at the body's indentation") {
    val code =
      """|object A {
         |  xs.foreach { x =>
         |    if (x > 0)
         |      println(x)
         |    // c
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  xs.foreach {
         |    x => {
         |      if (x > 0) println(x)
         |      // c
         |    }
         |  }
         |}
         |""".stripMargin,
      reprinted = Seq("end Term.If, Term.Apply, Term.ArgClause: // c"),
    )("end Term.If: // c")
  }

  test("braceless match: last case, body on its own line, DSLC at the case's indentation") {
    val code =
      """|object O:
         |  x match
         |    case 1 =>
         |      b
         |    // c1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x match {
         |    case 1 =>
         |      b
         |    // c1
         |  }
         |}
         |""".stripMargin,
    )("end Case: // c1")
  }

  test("braceless try: ASLC after try, body, catch") {
    val code =
      """|object O:
         |  try // c1
         |    a
         |  catch
         |    case _ => b
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  try // c1
         |    a
         |  catch {
         |    case _ => b
         |  }
         |}
         |""".stripMargin,
    )("beg Term.Name: // c1")
  }

  test("if then: nested if, ASLC after then, else") {
    val code =
      """|object O:
         |  if a then
         |    if b then // c1
         |      c
         |    else d
         |  else e
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) if (b) // c1
         |      c
         |    else d
         |  else e
         |}
         |""".stripMargin,
    )("beg Term.Name: // c1")
  }

  test("if then: nested while, ASLC after do, else") {
    val code =
      """|object O:
         |  if a then
         |    while b do // c1
         |      c
         |  else e
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) while (b) // c1
         |    c
         |  else e
         |}
         |""".stripMargin,
    )("beg Term.Name: // c1")
  }

  test("while: DSLC, blank line, do") {
    val code =
      """|object O:
         |  while a
         |  // c1
         |
         |  do b
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  while (a)
         |    // c1
         |
         |    b
         |}
         |""".stripMargin,
    )("beg Term.Name: // c1")
  }

  test("end marker: MLC after end") {
    val code =
      """|object O:
         |  def f =
         |    1
         |  end /* c1 */ f
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = 1
         |  end /* c1 */ f
         |}
         |""".stripMargin,
    )("beg Term.Name: /* c1 */")
  }

  test("dependent function type: param, MLC, colon") {
    val code =
      """|object O:
         |  type F = (x /* c1 */ : Int) => x.type
         |""".stripMargin
    checkComments(
      code,
      """|object O { type F = (x /* c1 */ : Int) => x.type }
         |""".stripMargin,
    )("end Type.Name: /* c1 */")
  }

  test("case class: param, DSLC, colon") {
    val code =
      """|case class C(
         |  x
         |  // c1
         |  : Int)
         |""".stripMargin
    checkComments(
      code,
      """|case class C(
         |  x
         |    // c1
         |    : Int
         |)
         |""".stripMargin,
    )("end Term.Name: // c1")
  }

  test("quote: MLC after the quote") {
    val code =
      """|object O:
         |  def f(using Quotes) = ' /* c1 */ x
         |""".stripMargin
    checkComments(
      code,
      """|object O { def f(using Quotes) = /* c1 */ 'x }
         |""".stripMargin,
    )("beg Term.QuotedMacroExpr: /* c1 */")
  }

  test("annotation: DSLC, blank line, modifier, def") {
    val code =
      """|object O:
         |  @deprecated
         |  // c1
         |
         |  final def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  @deprecated
         |  // c1
         |
         |  final def f = 1
         |}
         |""".stripMargin,
    )("end Mod.Annot: // c1")
  }

  test("annotation: ASLC, DSLC, def") {
    val code =
      """|object O:
         |  @deprecated // c1
         |  // c2
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  @deprecated // c1
         |  // c2
         |  def f = 1
         |}
         |""".stripMargin,
    )("end Mod.Annot, Init, Type.Name: // c1\n  // c2")
  }

  test("source: line comment at the start") {
    val code =
      """|// c1
         |trait A
         |""".stripMargin
    val first = source(code).reprint
    val second = source(first).reprint
    val expected =
      """|// c1
         |trait A""".stripMargin.lf2nl
    assertEquals((first, second), (expected, expected))
  }

  test("object: procedure syntax, blank line, MLC, call") {
    val code =
      """|object A {
         |  def f() {}
         |
         |  /* c1 */ f()
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f(): Unit = {}
         |
         |  /* c1 */ f()
         |}
         |""".stripMargin,
      reprinted = Seq("beg Term.Apply, Term.Name: /* c1 */"),
    )("beg Term.Apply, Term.Name: /* c1 */")
  }

  test("object: procedure syntax, MLC, call") {
    val code =
      """|object A {
         |  def f() {}
         |  /* c1 */ f()
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f(): Unit = {}
         |  /* c1 */ f()
         |}
         |""".stripMargin,
      reprinted = Seq("beg Term.Apply, Term.Name: /* c1 */"),
    )("beg Term.Apply, Term.Name: /* c1 */")
  }

  test("object: procedure syntax, blank line, DSLC, call") {
    val code =
      """|object A {
         |  def f() {}
         |
         |  // c1
         |  f()
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f(): Unit = {}
         |
         |  // c1
         |  f()
         |}
         |""".stripMargin,
      reprinted = Seq("beg Term.Apply, Term.Name: // c1"),
    )("beg Term.Apply, Term.Name: // c1")
  }

  test("object: procedure syntax, blank line, MLC, symbolic call") {
    val code =
      """|object A {
         |  def f() {}
         |
         |  /* c1 */ + 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f(): Unit = {}
         |
         |  /* c1 */ 1
         |}
         |""".stripMargin,
      reprinted = Seq("beg Lit.Int: /* c1 */"),
    )("beg Lit.Int: /* c1 */")
  }

  test("object: block, blank line, MLC, call") {
    val code =
      """|object A {
         |  val x = {}
         |
         |  /* c1 */ f()
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  val x = {}
         |
         |  /* c1 */ f()
         |}
         |""".stripMargin,
    )("beg Term.Apply, Term.Name: /* c1 */")
  }

  test("if then: DSLC before else, colon lambda body, printed without comments") {
    val code =
      """|object A:
         |  def f =
         |    if a then
         |      b
         |    // c1
         |    else
         |      c.so:
         |        d
         |""".stripMargin
    val printed = scala.meta.internal.prettyprinters.TreeSyntax
      .reprint(source(code), comments = false)
    val uncommented = code.replace("    // c1\n", "")
    assertNoDiff(
      printed.toString,
      """|object A {
         |  def f = if (a) b
         |    else {
         |      c.so {
         |        d
         |      }
         |    }
         |}
         |""".stripMargin,
    )
    assertNoDiff(
      scala.meta.internal.prettyprinters.TreeSyntax.reprint(source(uncommented), comments = false)
        .toString,
      """|object A {
         |  def f = if (a) b
         |    else c.so {
         |      d
         |    }
         |}
         |""".stripMargin,
    )
  }

  test("if then: MLC after each parenthesized group of the condition") {
    val code =
      """|object A:
         |  if (a op b) /* c1 */ (c op d) /* c2 */ (e op f) /* c3 */ then g
         |""".stripMargin
    val first = checkComments(
      code,
      """|object A { if ((a op b /* c1 */ )(c op d) /* c2 */ (e op f) /* c3 */ ) g }
         |""".stripMargin,
      reprinted = Seq(
        "end Term.Apply, Term.ArgClause: /* c3 */",
        "end Term.Apply, Term.ArgClause: /* c2 */",
        "end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */",
      ),
    )(
      "end Term.Apply, Term.ArgClause: /* c3 */",
      "end Term.Apply, Term.ArgClause: /* c2 */",
      "end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */",
    ).reprint
    assertNoDiff(
      source(first).reprint,
      "object A { if ((a op b /* c1 */ )(c op d) /* c2 */ (e op f) /* c3 */ ) g }",
    )
  }

  test("while do: MLC after each parenthesized group of the condition") {
    val code =
      """|object A:
         |  while (a op b) /* c1 */ (c op d) /* c2 */ (e op f) /* c3 */ do g
         |""".stripMargin
    val first = checkComments(
      code,
      """|object A { while ((a op b /* c1 */ )(c op d) /* c2 */ (e op f) /* c3 */ ) g }
         |""".stripMargin,
      reprinted = Seq(
        "end Term.Apply, Term.ArgClause: /* c3 */",
        "end Term.Apply, Term.ArgClause: /* c2 */",
        "end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */",
      ),
    )(
      "end Term.Apply, Term.ArgClause: /* c3 */",
      "end Term.Apply, Term.ArgClause: /* c2 */",
      "end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */",
    ).reprint
    assertNoDiff(
      source(first).reprint,
      "object A { while ((a op b /* c1 */ )(c op d) /* c2 */ (e op f) /* c3 */ ) g }",
    )
  }

  test("if: MLC after each parenthesized group, then a body") {
    val code =
      """|object A:
         |  if (a op b) /* c1 */ (c op d) /* c2 */ (e op f) /* c3 */ g
         |""".stripMargin
    val first = checkComments(
      code,
      """|object A { if (a op b) /* c1 */ (c op d /* c2 */ )(e op f) /* c3 */ g }
         |""".stripMargin,
      reprinted = Seq(
        "beg Term.SelectPostfix, Term.Apply, Term.ApplyInfix: /* c1 */",
        "end Term.Apply, Term.ArgClause: /* c3 */",
        "end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c2 */",
      ),
    )(
      "beg Term.SelectPostfix, Term.Apply, Term.ApplyInfix: /* c1 */",
      "end Term.Apply, Term.ArgClause: /* c3 */",
      "end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c2 */",
    ).reprint
    assertNoDiff(
      source(first).reprint,
      "object A { if (a op b) /* c1 */ (c op d /* c2 */ )(e op f) /* c3 */ g }",
    )
  }

  test("if: MLC after each parenthesized group, then a brace body") {
    val code =
      """|object A:
         |  if (a op b) /* c1 */ (c op d) /* c2 */ (e op f) /* c3 */ { g }
         |""".stripMargin
    val first = checkComments(
      code,
      """|object A {
         |  if (a op b) /* c1 */ (c op d /* c2 */ )(e op f) /* c3 */ {
         |    g
         |  }
         |}
         |""".stripMargin,
      reprinted = Seq(
        "beg Term.Apply, Term.Apply, Term.ApplyInfix: /* c1 */",
        "end Term.Apply, Term.ArgClause: /* c3 */",
        "end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c2 */",
      ),
    )(
      "beg Term.Apply, Term.Apply, Term.ApplyInfix: /* c1 */",
      "end Term.Apply, Term.ArgClause: /* c3 */",
      "end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c2 */",
    ).reprint
    assertNoDiff(
      source(first).reprint,
      """|object A {
         |  if (a op b) /* c1 */ (c op d /* c2 */ )(e op f) /* c3 */ {
         |    g
         |  }
         |}
         |""".stripMargin,
    )
  }

  test("if then: MLC after a tuple that starts the condition") {
    val code =
      """|object A:
         |  if (a, b) /* c1 */ == x then g
         |""".stripMargin
    val first = checkComments(
      code,
      """|object A { if ((a, b) /* c1 */ == x) g }
         |""".stripMargin,
    )("end Term.Tuple: /* c1 */").reprint
    assertNoDiff(source(first).reprint, "object A { if ((a, b) /* c1 */ == x) g }")
  }

  test("while do: MLC after a tuple that starts the condition") {
    val code =
      """|object A:
         |  while (a, b) /* c1 */ == x do g
         |""".stripMargin
    val first = checkComments(
      code,
      """|object A { while ((a, b) /* c1 */ == x) g }
         |""".stripMargin,
    )("end Term.Tuple: /* c1 */").reprint
    assertNoDiff(source(first).reprint, "object A { while ((a, b) /* c1 */ == x) g }")
  }

  test("if then: MLC after an infix operand that starts the condition") {
    val code =
      """|object A:
         |  if (a op b) /* c1 */ == x then g
         |""".stripMargin
    val first = checkComments(
      code,
      """|object A { if ((a op b /* c1 */ ) == x) g }
         |""".stripMargin,
      reprinted = Seq("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */"),
    )("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */").reprint
    assertNoDiff(source(first).reprint, "object A { if ((a op b /* c1 */ ) == x) g }")
  }

  test("if then: MLC after an infix operand that starts the condition, then on its line") {
    val code =
      """|object A:
         |  if (a op b) /* c1 */ == x
         |  then g
         |""".stripMargin
    val first = checkComments(
      code,
      """|object A { if ((a op b /* c1 */ ) == x) g }
         |""".stripMargin,
      reprinted = Seq("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */"),
    )("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */").reprint
    assertNoDiff(source(first).reprint, "object A { if ((a op b /* c1 */ ) == x) g }")
  }

  test("if then: MLC before a select on a group that starts the condition") {
    val code =
      """|object A:
         |  if (a op b) /* c1 */ .c then g
         |""".stripMargin
    val first = checkComments(
      code,
      """|object A { if ((a op b /* c1 */ ).c) g }
         |""".stripMargin,
      reprinted = Seq("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */"),
    )("end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */").reprint
    assertNoDiff(source(first).reprint, "object A { if ((a op b /* c1 */ ).c) g }")
  }

  test("if then: MLC before and after a group that starts the condition") {
    val code =
      """|object A:
         |  if /* c0 */ (a op b) /* c1 */ (c op d) then g
         |""".stripMargin
    val first = checkComments(
      code,
      """|object A { if ( /* c0 */ (a op b /* c1 */ )(c op d)) g }
         |""".stripMargin,
      reprinted = Seq(
        "beg Term.Apply, Term.ApplyInfix: /* c0 */",
        "end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */",
      ),
    )(
      "beg Term.Apply, Term.ApplyInfix, Term.Name: /* c0 */",
      "end Term.ApplyInfix, Term.ArgClause, Term.Name: /* c1 */",
    ).reprint
    assertNoDiff(source(first).reprint, "object A { if ( /* c0 */ (a op b /* c1 */ )(c op d)) g }")
  }

  test("if: MLC after a tuple condition, body on the same line") {
    val code =
      """|object A:
         |  if (a, b) /* c */ b
         |""".stripMargin
    checkComments(
      code,
      """|object A { if ((a, b)) /* c */ b }
         |""".stripMargin,
    )("beg Term.Name: /* c */")
  }

  test("if then: semicolon, MLC, else on the same line") {
    val code =
      """|object A {
         |  if a then b; /* c1 */ else c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  if (a) b
         |  /* c1 */ else c
         |}
         |""".stripMargin,
    )("beg Term.Name: /* c1 */")
  }

  test("if then: semicolon, ASLC, else on the next line") {
    val code =
      """|object A {
         |  if a then b; // c1
         |  else c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  if (a) b // c1
         |  else c
         |}
         |""".stripMargin,
    )("end Term.Name: // c1")
  }

  test("if: newline, DSLC, condition") {
    val code =
      """|object A {
         |  if
         |  // c
         |  (a) b
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  if (
         |  // c
         |  a) b
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("args: last arg, DSLC, blank line, its args") {
    val code =
      """|object A {
         |  f(a
         |  // c
         |
         |  (b))
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  f(
         |    a
         |    // c
         |
         |      (b)
         |  )
         |}
         |""".stripMargin,
    )("beg Term.ArgClause: // c")
  }

  test("block: statement, DSLC, blank line, infix operator") {
    val code =
      """|object A {
         |  {
         |    a
         |    // c
         |
         |    && b
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  {
         |    a
         |    // c
         |
         |    &&b
         |  }
         |}
         |""".stripMargin,
    )("end Term.Name: // c")
  }

  test("def body: outdent, DSLC, blank line, DSLC, statement") {
    val code =
      """|object A:
         |  def f =
         |    a
         |  // c1
         |
         |  // c2
         |  b
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f = a
         |  // c1
         |
         |  // c2
         |  b
         |}
         |""".stripMargin,
    )("end Defn.Def: // c1", "beg Term.Name: // c2")
  }

  test("if block: outdent, DSLC, blank line, DSLC, statement") {
    val code =
      """|object A:
         |  if x then
         |    a
         |  // c1
         |
         |  // c2
         |  b
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  if (x) a
         |  // c1
         |
         |  // c2
         |  b
         |}
         |""".stripMargin,
    )("end Term.If: // c1", "beg Term.Name: // c2")
  }

  test("match: outdent, DSLC, blank line, DSLC, statement") {
    val code =
      """|object A:
         |  x match
         |    case 1 => a
         |  // c1
         |
         |  // c2
         |  b
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case 1 => a
         |  }
         |  // c1
         |
         |  // c2
         |  b
         |}
         |""".stripMargin,
    )("end Term.Match: // c1", "beg Term.Name: // c2")
  }

  test("class body: outdent, DSLC, blank line, DSLC, statement") {
    val code =
      """|class A:
         |  def f = a
         |// c1
         |
         |// c2
         |val b = 1
         |""".stripMargin
    checkComments(
      code,
      """|class A { def f = a }
         |// c1
         |
         |// c2
         |val b = 1
         |""".stripMargin,
    )("end Defn.Class: // c1", "beg Defn.Val: // c2")
  }

  test("splice: MLC between the dollar and the block") {
    val code =
      """|object A {
         |  def f = '{ $ /* c */ { a } }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { def f = '{ /* c */ ${ a } } }
         |""".stripMargin,
    )("beg Term.SplicedMacroExpr: /* c */")
  }

  test("splice: MLC between the dollar and the name") {
    val code =
      """|object A {
         |  def f = '{ $ /* c */ a }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { def f = '{ /* c */ $a } }
         |""".stripMargin,
      reprinted = Seq("beg Term.SplicedMacroExpr, Term.Name: /* c */"),
    )("beg Term.SplicedMacroExpr: /* c */")
  }

  test("type quote: MLC between the quote and the bracket") {
    val code =
      """|object A {
         |  def f = ' /* c */ [ T ]
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { def f = /* c */ '[ T ] }
         |""".stripMargin,
    )("beg Term.QuotedMacroType: /* c */")
  }

  test("type splice: MLC between the dollar and the block") {
    val code =
      """|object A {
         |  def f = '[ List[$ /* c */ { t }] ]
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { def f = '[ List[ /* c */ ${ t }] ] }
         |""".stripMargin,
      reprinted = Seq("beg Type.Macro, Term.SplicedMacroExpr: /* c */"),
    )("beg Term.SplicedMacroExpr: /* c */")
  }

  test("quote: MLC between the quote and the name") {
    val code =
      """|object A {
         |  def f = ' /* c */ a
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { def f = /* c */ 'a }
         |""".stripMargin,
    )("beg Term.QuotedMacroExpr: /* c */")
  }

  test("quote: MLC between the quote and the block") {
    val code =
      """|object A {
         |  def f = ' /* c */ { a }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { def f = /* c */ '{ a } }
         |""".stripMargin,
    )("beg Term.QuotedMacroExpr: /* c */")
  }

  test("object: blank line, DSLC, blank line, colon body") {
    val code =
      """|object A
         |
         |// c
         |
         |:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|object A
         |// c
         |{
         |  def f = 1
         |}
         |""".stripMargin,
    )("beg Template, Template.Body: // c")
  }

  test("object: blank line, MLC, colon body") {
    val code =
      """|object A
         |
         |/* c */ :
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|object A
         |/* c */
         |{
         |  def f = 1
         |}
         |""".stripMargin,
    )("beg Template, Template.Body: /* c */")
  }

  test("class: blank line, DSLC, blank line, colon body") {
    val code =
      """|class A
         |
         |// c
         |
         |:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|class A
         |// c
         |{
         |  def f = 1
         |}
         |""".stripMargin,
    )("beg Template, Template.Body: // c")
  }

  test("trait: blank line, DSLC, blank line, colon body") {
    val code =
      """|trait A
         |
         |// c
         |
         |:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|trait A
         |// c
         |{
         |  def f = 1
         |}
         |""".stripMargin,
    )("beg Template, Template.Body: // c")
  }

  test("enum derives: blank line, DSLC, blank line, colon body") {
    val code =
      """|enum A derives Eq
         |
         |// c
         |
         |:
         |  case B
         |""".stripMargin
    checkComments(
      code,
      """|enum A derives Eq
         |// c
         |{
         |  case B
         |}
         |""".stripMargin,
    )("beg Template.Body: // c")
  }

  test("package: blank line, DSLC, blank line, colon body") {
    val code =
      """|package a
         |
         |// c
         |
         |:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|package a
         |// c
         |{
         |  def f = 1
         |}
         |""".stripMargin,
      reprinted = Seq("beg Pkg.Body: // c"),
    )("beg Pkg.Body: // c")
  }

  test("object: DSLC, colon body") {
    val code =
      """|object A
         |// c
         |:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|object A
         |// c
         |{
         |  def f = 1
         |}
         |""".stripMargin,
      reprinted = Seq("beg Template, Template.Body: // c"),
    )("beg Template, Template.Body: // c")
  }

  test("if then: DSLC, two blank lines, else") {
    val code =
      """|object O {
         |  def f =
         |    if a then
         |      b
         |    // c
         |
         |
         |    else
         |      c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = if (a) b
         |    // c
         |
         |    else {
         |      c
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("if then: DSLC, one blank line, else") {
    val code =
      """|object O {
         |  def f =
         |    if a then
         |      b
         |    // c
         |
         |    else
         |      c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = if (a) b
         |    // c
         |
         |    else {
         |      c
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("if: DSLC, two blank lines, then") {
    val code =
      """|object O {
         |  def f =
         |    if a
         |    // c
         |
         |
         |    then
         |      b
         |    else
         |      c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = if (a)
         |      // c
         |
         |      {
         |        b
         |      }
         |    else c
         |}
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("try: DSLC, two blank lines, catch") {
    val code =
      """|object O {
         |  def f =
         |    try
         |      b
         |    // c
         |
         |
         |    catch
         |      case _ => c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = try b
         |    // c
         |
         |    catch {
         |      case _ => c
         |    }
         |}
         |""".stripMargin,
    )("beg Term.CasesBlock: // c")
  }

  test("for: DSLC, two blank lines, yield") {
    val code =
      """|object O {
         |  def f =
         |    for
         |      x <- xs
         |    // c
         |
         |
         |    yield
         |      x
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = for (x <- xs)
         |    // c
         |
         |    yield {
         |      x
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("for: DSLC, two blank lines, do") {
    val code =
      """|object O {
         |  def f =
         |    for
         |      x <- xs
         |    // c
         |
         |
         |    do
         |      g(x)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = for (x <- xs)
         |    // c
         |
         |    {
         |      g(x)
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("match: DSLC, two blank lines, match") {
    val code =
      """|object O {
         |  def f =
         |    x
         |    // c
         |
         |
         |    match
         |      case _ => c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = x
         |  // c
         |
         |  match {
         |    case _ => c
         |  }
         |}
         |""".stripMargin,
    )("beg Term.CasesBlock: // c")
  }

  test("if then: DSLC, three blank lines, else") {
    val code =
      """|object O {
         |  def f =
         |    if a then
         |      b
         |    // c
         |
         |
         |
         |    else
         |      c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = if (a) b
         |    // c
         |
         |    else {
         |      c
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("for: condition in parens, blank line, DSLC, blank line, body") {
    val code =
      """|object O {
         |  for (x <- xs)
         |
         |    // c
         |
         |    println(x)
         |}
         |""".stripMargin
    checkComments(code)("beg Term.Apply, Term.Name: // c")
  }

  test("if: condition in parens, blank line, DSLC, blank line, body") {
    val code =
      """|object O {
         |  if (a)
         |
         |    // c
         |
         |    println(x)
         |}
         |""".stripMargin
    checkComments(code)("beg Term.Apply, Term.Name: // c")
  }

  test("extension: params, blank line, DSLC, blank line, def") {
    val code =
      """|object O {
         |  extension (x: Int)
         |
         |    // c
         |
         |    def f = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  extension (x: Int) {
         |
         |    // c
         |
         |    def f = 1
         |  }
         |}
         |""".stripMargin,
    )("beg Defn.Def: // c")
  }

  test("annotation: args, blank line, DSLC, blank line, def") {
    val code =
      """|object O {
         |  @deprecated("x")
         |
         |  // c
         |
         |  def f = 1
         |}
         |""".stripMargin
    checkComments(code)("end Mod.Annot: // c")
  }

  test("pattern: MLC between the wildcard and the star") {
    val code =
      """|object O {
         |  x match { case B(_ /* c */ *) => 1 }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x match {
         |    case B(_* /* c */ ) => 1
         |  }
         |}
         |""".stripMargin,
    )("end Pat.SeqWildcard: /* c */")
  }

  test("pattern: MLC between the name and the star") {
    val code =
      """|object O {
         |  x match { case B(xs /* c */ *) => 1 }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x match {
         |    case B(xs /* c */ *) => 1
         |  }
         |}
         |""".stripMargin,
    )("end Term.Name: /* c */")
  }

  test("args: MLC between the name and the star") {
    val code =
      """|object O {
         |  f(xs /* c */ *)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { f(xs /* c */ *) }
         |""".stripMargin,
    )("end Term.Name: /* c */")
  }

  test("try: DSLC, two blank lines, finally") {
    val code =
      """|object O {
         |  def f =
         |    try
         |      b
         |    // c
         |
         |
         |    finally
         |      c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = try b
         |    // c
         |
         |    finally {
         |      c
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("while: DSLC, two blank lines, do") {
    val code =
      """|object O {
         |  def f =
         |    while
         |      a
         |    // c
         |
         |
         |    do
         |      c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = while (a)
         |    // c
         |
         |    {
         |      c
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("inline match: blank line, DSLC, blank line, scrutinee") {
    val code =
      """|object O {
         |  inline def f(x: Int) =
         |    inline
         |
         |    // c
         |
         |    x match { case _ => 1 }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  inline def f(x: Int) =
         |
         |    // c
         |
         |    inline x match {
         |      case _ => 1
         |    }
         |}
         |""".stripMargin,
      reprinted = Seq("beg Term.Match, Mod.Inline: // c"),
    )("beg Term.Match, Term.Name: // c")
  }

  test("inline match: DSLC, scrutinee") {
    val code =
      """|object O {
         |  inline def f(x: Int) =
         |    inline
         |    // c
         |    x match { case _ => 1 }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  inline def f(x: Int) =
         |    // c
         |    inline x match {
         |      case _ => 1
         |    }
         |}
         |""".stripMargin,
      reprinted = Seq("beg Term.Match, Mod.Inline: // c"),
    )("beg Term.Match, Term.Name: // c")
  }

  test("inline match: MLC, scrutinee") {
    val code =
      """|object O {
         |  inline def f(x: Int) =
         |    inline /* c */ x match { case _ => 1 }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  inline def f(x: Int) = inline /* c */ x match {
         |    case _ => 1
         |  }
         |}
         |""".stripMargin,
    )("end Mod.Inline: /* c */")
  }

  test("inline match: DSLC before inline") {
    val code =
      """|object O {
         |  inline def f(x: Int) =
         |    // c
         |    inline x match { case _ => 1 }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  inline def f(x: Int) =
         |    // c
         |    inline x match {
         |      case _ => 1
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Match, Mod.Inline: // c")
  }

  test("inline if: blank line, DSLC, blank line, if") {
    val code =
      """|object O {
         |  inline def f(x: Int) =
         |    inline
         |
         |    // c
         |
         |    if x > 0 then 1 else 2
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  inline def f(x: Int) = {
         |    inline
         |
         |    // c
         |
         |    if (x > 0) 1
         |    else 2
         |  }
         |}
         |""".stripMargin,
    )("beg Term.If: // c")
  }

  test("inline if: MLC, if") {
    val code =
      """|object O {
         |  inline def f(x: Int) =
         |    inline /* c */ if x > 0 then 1 else 2
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  inline def f(x: Int) = inline /* c */ if (x > 0) 1
         |    else 2
         |}
         |""".stripMargin,
    )("end Mod.Inline: /* c */")
  }

  test("function type: using, blank line, DSLC, blank line, type") {
    val code =
      """|object O {
         |  type F = (using
         |
         |  // c
         |
         |  Int) ?=> Int
         |}
         |""".stripMargin
    runTestError[Source](code, "`identifier` expected but `)` found")
  }

  test("class param: val, blank line, DSLC, blank line, name") {
    val code =
      """|class A(val
         |
         |// c
         |
         | x: Int)
         |""".stripMargin
    checkComments(
      code,
      """|class A(
         |  val
         |
         |// c
         |
         |    x: Int
         |)
         |""".stripMargin,
    )("end Mod.ValParam: // c")
  }

  test("enum param: val, blank line, DSLC, blank line, name") {
    val code =
      """|enum E(val
         |
         |// c
         |
         | x: Int):
         |  case A extends E(1)
         |""".stripMargin
    checkComments(
      code,
      """|enum E(
         |  val
         |
         |// c
         |
         |    x: Int
         |) { case A extends E(1) }
         |""".stripMargin,
    )("end Mod.ValParam: // c")
  }

  test("extends: comma, blank line, DSLC, blank line, parent") {
    val code =
      """|class C extends B,
         |
         |  // c
         |
         |  D:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|class C extends B with
         |
         |  // c
         |
         |  D { def f = 1 }
         |""".stripMargin,
    )("beg Init, Type.Name: // c")
  }

  test("derives: comma, blank line, DSLC, blank line, type class") {
    val code =
      """|class C derives A,
         |
         |  // c
         |
         |  B:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|class C derives A,
         |
         |  // c
         |
         |  B { def f = 1 }
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("enum: case comma, blank line, DSLC, blank line, case") {
    val code =
      """|enum E:
         |  case A,
         |
         |    // c
         |
         |    B
         |""".stripMargin
    checkComments(
      code,
      """|enum E {
         |  case A,
         |
         |    // c
         |
         |    B
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("args: comma, blank line, DSLC, blank line, arg") {
    val code =
      """|object O {
         |  f(
         |    a,
         |
         |    // c
         |
         |    b
         |  )
         |}
         |""".stripMargin
    checkComments(code)("beg Term.Name: // c")
  }

  test("extends: comma, DSLC, parent") {
    val code =
      """|class C extends B,
         |  // c
         |  D:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|class C extends B with
         |  // c
         |  D { def f = 1 }
         |""".stripMargin,
    )("beg Init, Type.Name: // c")
  }

  test("enum case: extends comma, blank line, DSLC, blank line, parent") {
    val code =
      """|enum E:
         |  case A extends B,
         |
         |    // c
         |
         |    C
         |""".stripMargin
    checkComments(
      code,
      """|enum E {
         |  case A extends B,
         |
         |    // c
         |
         |    C
         |}
         |""".stripMargin,
    )("beg Init, Type.Name: // c")
  }

  test("enum case: extends comma, DSLC, parent") {
    val code =
      """|enum E:
         |  case A extends B,
         |    // c
         |    C
         |""".stripMargin
    checkComments(
      code,
      """|enum E {
         |  case A extends B,
         |    // c
         |    C
         |}
         |""".stripMargin,
    )("beg Init, Type.Name: // c")
  }

  test("derives: comma, DSLC, type class") {
    val code =
      """|class C derives A,
         |  // c
         |  B:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|class C derives A,
         |  // c
         |  B { def f = 1 }
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("enum: case comma, DSLC, case") {
    val code =
      """|enum E:
         |  case A,
         |    // c
         |    B
         |""".stripMargin
    checkComments(
      code,
      """|enum E {
         |  case A,
         |    // c
         |    B
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("given alias: DSLC before the closing bracket") {
    val code =
      """|object O {
         |  given Ord[Int
         |  // c
         |  ] = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given Ord[
         |    Int
         |    // c
         |  ] = ???
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("given: colon body, DSLC before the closing bracket") {
    val code =
      """|object O {
         |  given Ord[Int
         |  // c
         |  ]:
         |    def f = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given Ord[
         |    Int
         |    // c
         |  ] { def f = 1 }
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("given: named, DSLC before the closing bracket") {
    val code =
      """|object O {
         |  given x: Ord[Int
         |  // c
         |  ] with {}
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given x: Ord[
         |    Int
         |    // c
         |  ] with {}
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("type args: DSLC before the closing bracket") {
    val code =
      """|object O {
         |  val x: Ord[Int
         |  // c
         |  ] = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val x: Ord[
         |    Int
         |    // c
         |  ] = ???
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("given: tuple type, DSLC before the closing paren") {
    val code =
      """|object O {
         |  given (Int, String
         |  // c
         |  ) = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given (
         |    Int, String
         |    // c
         |  ) = ???
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("given: arrow, tuple type, DSLC before the closing paren") {
    val code =
      """|object O {
         |  given (Int, String
         |  // c
         |  ) => Ord[Int] = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given (
         |    Int, String
         |    // c
         |  ) => Ord[Int] = ???
         |}
         |""".stripMargin,
    )("end Term.Param, Type.Name: // c")
  }

  test("given: arrow, type params, DSLC before the closing bracket") {
    val code =
      """|object O {
         |  given [T
         |  // c
         |  ] => Ord[T] = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given [
         |    T
         |    // c
         |  ]: Ord[T] = ???
         |}
         |""".stripMargin,
      reprinted = Seq("end Type.Param, Type.Name: // c"),
    )("end Type.Param: // c")
  }

  test("given: type args, MLC before the closing bracket") {
    val code =
      """|object O {
         |  given Ord[Int /* c */ ] with {}
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given Ord[Int /* c */ ] with {} }
         |""".stripMargin,
    )("end Type.Name: /* c */")
  }

  test("if: condition in parens, MLC, args, then") {
    val code =
      """|object O {
         |  if (a) /* c */ (b) then 1 else 2
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a /* c */ (b)) 1
         |  else 2
         |}
         |""".stripMargin,
    )("end Term.Name: /* c */")
  }

  test("if: condition in parens, MLC, body in parens") {
    val code =
      """|object O {
         |  if (a) /* c */ (b) else c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) /* c */ b
         |  else c
         |}
         |""".stripMargin,
    )("beg Term.Name: /* c */")
  }

  test("if: condition in parens, DSLC, body in braces") {
    val code =
      """|object O {
         |  if (a) // c
         |  { b } else c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) // c
         |    {
         |      b
         |    }
         |  else c
         |}
         |""".stripMargin,
    )("beg Term.Block: // c")
  }

  test("while: condition in parens, MLC, body in parens") {
    val code =
      """|object O {
         |  while (a) /* c */ (b)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { while (a) /* c */ b }
         |""".stripMargin,
    )("beg Term.Name: /* c */")
  }

  test("while: condition in parens, MLC, args, do") {
    val code =
      """|object O {
         |  while (a) /* c */ (b) do c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { while (a /* c */ (b)) c }
         |""".stripMargin,
    )("end Term.Name: /* c */")
  }

  test("for: tuple pattern in parens, MLC, generator") {
    val code =
      """|object O {
         |  for (a, b) /* c */ <- xs yield a
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  for ((a, b) /* c */ <- xs)
         |  yield a
         |}
         |""".stripMargin,
    )("end Pat.Tuple: /* c */")
  }

  test("for: tuple pattern in parens, MLC inside") {
    val code =
      """|object O {
         |  for (a, /* c */ b) <- xs yield a
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  for ((a, /* c */ b) <- xs)
         |  yield a
         |}
         |""".stripMargin,
    )("beg Pat.Var, Term.Name: /* c */")
  }

  test("for: enumerators in parens, DSLC, body") {
    val code =
      """|object O {
         |  for (x <- xs) // c
         |    f(x)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  for (x <- xs)
         |    // c
         |    f(x)
         |}
         |""".stripMargin,
    )("beg Term.Apply, Term.Name: // c")
  }

  test("pattern: wildcard, star, MLC, infix argument") {
    val code =
      """|object O {
         |  x match { case _ * /* c */ y => 1 }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x match {
         |    case _ * /* c */ y => 1
         |  }
         |}
         |""".stripMargin,
    )("end Term.Name: /* c */")
  }

  test("pattern: wildcard, star, DSLC, infix argument") {
    val code =
      """|object O {
         |  x match {
         |    case _ *
         |      // c
         |      y => 1
         |  }
         |}
         |""".stripMargin
    checkComments(code)("beg Pat.ArgClause, Pat.Var, Term.Name: // c")
  }

  test("pattern: ASLCs around a middle infix operand in parens") {
    val code =
      """|object A {
         |  x match {
         |    case a :: // c1
         |    ( // c2
         |      b // c3
         |      // c4
         |    ) // c5
         |    :: d =>
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case a :: // c1
         |      // c2
         |      b // c3
         |        // c4
         |        // c5
         |        :: d =>
         |  }
         |}
         |""".stripMargin,
      reprinted = Seq(
        "end Term.Name: // c1",
        "beg Pat.ArgClause, Pat.ExtractInfix, Pat.Var, Term.Name: // c2",
        "end Pat.Var, Term.Name: // c3",
        "beg Term.Name: // c4\n        // c5",
      ),
    )(
      "end Term.Name: // c1",
      "beg Pat.Var, Term.Name: // c2",
      "end Pat.Var, Term.Name: // c3\n      // c4\n    ) // c5",
    )
  }

  test("pattern: ASLC after the paren of a middle infix operand") {
    val code =
      """|object A {
         |  x match {
         |    case a ::
         |    ( // c2
         |      b
         |    )
         |    :: d =>
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case a :: // c2
         |      b :: d =>
         |  }
         |}
         |""".stripMargin,
      reprinted = Seq("end Term.Name: // c2"),
    )("beg Pat.Var, Term.Name: // c2")
  }

  test("pattern: ASLCs after the paren and a middle infix operand") {
    val code =
      """|object A {
         |  x match {
         |    case a ::
         |    ( // c2
         |      b // c3
         |    )
         |    :: d =>
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case a :: // c2
         |      b // c3
         |        :: d =>
         |  }
         |}
         |""".stripMargin,
      reprinted = Seq("end Term.Name: // c2", "end Pat.Var, Term.Name: // c3"),
    )("beg Pat.Var, Term.Name: // c2", "end Pat.Var, Term.Name: // c3")
  }

  test("pattern: ASLC after the paren, DSLC after a middle infix operand") {
    val code =
      """|object A {
         |  x match {
         |    case a ::
         |    ( // c2
         |      b
         |      // c4
         |    )
         |    :: d =>
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case a :: // c2
         |      b
         |        // c4
         |        :: d =>
         |  }
         |}
         |""".stripMargin,
      reprinted = Seq("end Term.Name: // c2", "beg Term.Name: // c4"),
    )("beg Pat.Var, Term.Name: // c2", "end Pat.Var, Term.Name: // c4")
  }

  test("pattern: ASLCs after both parens of a middle infix operand") {
    val code =
      """|object A {
         |  x match {
         |    case a ::
         |    ( // c2
         |      b
         |    ) // c5
         |    :: d =>
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case a :: // c2
         |      b // c5
         |        :: d =>
         |  }
         |}
         |""".stripMargin,
      reprinted = Seq("end Term.Name: // c2", "end Pat.Var, Term.Name: // c5"),
    )("beg Pat.Var, Term.Name: // c2", "end Pat.Var: // c5")
  }

  test("infix: ASLCs after the paren and a middle operand") {
    val code =
      """|object A {
         |  val y = a ::
         |    ( // c2
         |      b // c3
         |    )
         |    :: d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  val y = a :: // c2
         |    b // c3
         |      :: d
         |}
         |""".stripMargin,
      reprinted = Seq("end Term.Name: // c2", "end Term.Name: // c3"),
    )("beg Term.Name: // c2", "end Term.Name: // c3")
  }

  test("infix: ASLCs after the paren and a first operand") {
    val code =
      """|object A {
         |  val y = ( // c2
         |      b // c3
         |    )
         |    :: d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  val y = // c2
         |    b // c3
         |      :: d
         |}
         |""".stripMargin,
      reprinted = Seq("beg Term.ApplyInfix, Term.Name: // c2", "end Term.Name: // c3"),
    )("beg Term.Name: // c2", "end Term.Name: // c3")
  }

  test("pattern: ASLCs after the paren and a first infix operand") {
    val code =
      """|object A {
         |  x match {
         |    case ( // c2
         |      b // c3
         |    )
         |    :: d =>
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  x match {
         |    case // c2
         |      b // c3
         |        :: d =>
         |  }
         |}
         |""".stripMargin,
      reprinted =
        Seq("beg Pat.ExtractInfix, Pat.Var, Term.Name: // c2", "end Pat.Var, Term.Name: // c3"),
    )("beg Pat.Var, Term.Name: // c2", "end Pat.Var, Term.Name: // c3")
  }

  test("type infix: ASLCs after the paren and a middle operand") {
    val code =
      """|object A {
         |  type T = A ::
         |    ( // c2
         |      B // c3
         |    )
         |    :: D
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  type T = A :: // c2
         |    B // c3
         |      :: D
         |}
         |""".stripMargin,
      reprinted = Seq("end Type.Name: // c2", "end Type.Name: // c3"),
    )("beg Type.ApplyInfix, Type.Name: // c2", "end Type.Name: // c3")
  }

  test("MLC after a spread arg in parens") {
    val code =
      """|object A {
         |  f((xs) /* c */ *)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { f(xs /* c */ *) }
         |""".stripMargin,
    )("end Term.Name: /* c */")
  }

  test("case: ASLC after the keyword, ASLC, infix pattern") {
    val code =
      """|object A {
         |  x match {
         |    case // o
         |      // i
         |      a :: b =>
         |  }
         |}
         |""".stripMargin
    checkComments(code)("beg Pat.ExtractInfix, Pat.Var, Term.Name: // o\n      // i")
  }

  test("given: named, type in parens, DSLC before the closing paren") {
    val code =
      """|object O {
         |  given x: (Int
         |  // c
         |  ) = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given x: Int
         |    // c
         |    = ???
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("given: named, type in parens, MLC before the closing paren") {
    val code =
      """|object O {
         |  given x: (Int /* c */ ) = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given x: Int /* c */ = ??? }
         |""".stripMargin,
    )("end Type.Name: /* c */")
  }

  test("given: named, tuple type, DSLC before the closing paren") {
    val code =
      """|object O {
         |  given x: (Int, String
         |  // c
         |  ) = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given x: (
         |    Int, String
         |    // c
         |  ) = ???
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("given: named, typed param in parens, DSLC before the closing paren") {
    val code =
      """|object O {
         |  given x: (a: Int
         |  // c
         |  ) = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given x: (
         |    a: Int
         |    // c
         |  ) = ???
         |}
         |""".stripMargin,
    )("end Type.TypedParam, Type.Name: // c")
  }

  test("given: named, typed param in parens, DSLC before the closing paren: scala36") {
    implicit val dialect: Dialect = dialects.Scala36
    val code =
      """|object O {
         |  given x: (a: Int
         |  // c
         |  ) = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given x: (a: Int
         |    // c
         |  ) = ???
         |}
         |""".stripMargin,
    )("end Type.TypedParam, Type.Name: // c")
  }

  test("given: type params, arrow, type in parens, DSLC before the closing paren") {
    val code =
      """|object O {
         |  given [T] => (Int
         |  // c
         |  ) = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given [T]: Int
         |    // c
         |    = ???
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("given: type params, arrow, type in parens, MLC before the closing paren") {
    val code =
      """|object O {
         |  given [T] => (Int /* c */ ) = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given [T]: Int /* c */ = ??? }
         |""".stripMargin,
    )("end Type.Name: /* c */")
  }

  test("context bounds in braces: MLC after a comma") {
    val code =
      """|object O {
         |  def f[T: {A, /* c */ B}] = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { def f[T: {A, /* c */ B}] = 1 }
         |""".stripMargin,
    )("beg Type.Name: /* c */")
  }

  test("context bounds in braces: comma, DSLC, bound") {
    val code =
      """|object O {
         |  def f[T: {A,
         |    // c
         |    B}] = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f[
         |    T: {A,
         |      // c
         |      B}
         |  ] = 1
         |}
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("context bounds in braces: comma, blank line, DSLC, blank line, bound") {
    val code =
      """|object O {
         |  def f[T: {A,
         |
         |    // c
         |
         |    B}] = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f[
         |    T: {A,
         |
         |      // c
         |
         |      B}
         |  ] = 1
         |}
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("context bounds: MLC before the second colon") {
    val code =
      """|object O {
         |  def f[T: A /* c */ : B] = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { def f[T: A /* c */: B] = 1 }
         |""".stripMargin,
    )("end Type.Name: /* c */")
  }

  test("context bounds: DSLC after the second colon") {
    val code =
      """|object O {
         |  def f[T: A: // c
         |    B] = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f[
         |    T: A: // c
         |      B
         |  ] = 1
         |}
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("capture set: MLC after a comma") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|object O {
         |  val l: Logger^{fs, /* c */ io} = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { val l: Logger^{fs, /* c */ io} = ??? }
         |""".stripMargin,
    )("beg Term.Name: /* c */")
  }

  test("capture set: comma, DSLC, capability") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|object O {
         |  val l: Logger^{fs,
         |    // c
         |    io} = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val l: Logger^{fs,
         |    // c
         |    io} = ???
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("capture set: comma, blank line, DSLC, blank line, capability") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|object O {
         |  val l: Logger^{fs,
         |
         |    // c
         |
         |    io} = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val l: Logger^{fs,
         |
         |    // c
         |
         |    io} = ???
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("capture set: empty, MLC on its own line") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|object O {
         |  val l: Logger^{
         |    /* c */
         |  } = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val l: Logger^{
         |    /* c */
         |  } = ???
         |}
         |""".stripMargin,
    )("end Type.CapturesSet: /* c */")
  }

  test("capture set: empty, MLC inside") {
    implicit val dialect: Dialect = dialects.Scala3Future
    val code =
      """|object O {
         |  val l: Logger^{/* c */} = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { val l: Logger^{ /* c */ } = ??? }
         |""".stripMargin,
    )("end Type.CapturesSet: /* c */")
  }

  test("quoted type block: MLC after a semicolon") {
    val code =
      """|object O {
         |  '[ type t = Int; /* c */ List[t] ]
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { '[ type t = Int; /* c */ List[t] ] }
         |""".stripMargin,
    )("beg Type.Apply, Type.Name: /* c */")
  }

  test("quoted type block: semicolon, DSLC, type") {
    val code =
      """|object O {
         |  '[ type t = Int;
         |    // c
         |    List[t] ]
         |}
         |""".stripMargin
    checkComments(code)("beg Type.Apply, Type.Name: // c")
  }

  test("end marker: if, DSLC, blank line, statement") {
    val code =
      """|object O:
         |  if a then
         |    b
         |  end if // c
         |
         |  val x = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b
         |  end if // c
         |
         |  val x = 1
         |}
         |""".stripMargin,
    )("end Term.EndMarker, Term.Name: // c")
  }

  test("end marker: if, DSLC, statement") {
    val code =
      """|object O:
         |  if a then
         |    b
         |  end if // c
         |  val x = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b
         |  end if // c
         |  val x = 1
         |}
         |""".stripMargin,
    )("end Term.EndMarker, Term.Name: // c")
  }

  test("end marker: if, MLC, statement") {
    val code =
      """|object O:
         |  if a then
         |    b
         |  end if /* c */
         |  val x = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b
         |  end if /* c */
         |  val x = 1
         |}
         |""".stripMargin,
    )("end Term.EndMarker, Term.Name: /* c */")
  }

  test("end marker: while, DSLC, blank line, statement") {
    val code =
      """|object O:
         |  while a do
         |    b
         |  end while // c
         |
         |  val x = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  while (a) b
         |  end while // c
         |
         |  val x = 1
         |}
         |""".stripMargin,
    )("end Term.EndMarker, Term.Name: // c")
  }

  test("end marker: match, DSLC, blank line, statement") {
    val code =
      """|object O:
         |  x match
         |    case _ => 1
         |  end match // c
         |
         |  val y = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x match {
         |    case _ => 1
         |  }
         |  end match // c
         |
         |  val y = 1
         |}
         |""".stripMargin,
    )("end Term.EndMarker, Term.Name: // c")
  }

  test("end marker: try, DSLC, blank line, statement") {
    val code =
      """|object O:
         |  try
         |    b
         |  finally
         |    c
         |  end try // c
         |
         |  val x = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  try b
         |  finally c
         |  end try // c
         |
         |  val x = 1
         |}
         |""".stripMargin,
    )("end Term.EndMarker, Term.Name: // c")
  }

  test("end marker: for, DSLC, blank line, statement") {
    val code =
      """|object O:
         |  for
         |    x <- xs
         |  do
         |    f(x)
         |  end for // c
         |
         |  val y = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  for (x <- xs) f(x)
         |  end for // c
         |
         |  val y = 1
         |}
         |""".stripMargin,
    )("end Term.EndMarker, Term.Name: // c")
  }

  test("end marker: extension, DSLC, blank line, statement") {
    val code =
      """|object O:
         |  extension (x: Int)
         |    def f = 1
         |  end extension // c
         |
         |  val y = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  extension (x: Int) def f = 1
         |  end extension // c
         |
         |  val y = 1
         |}
         |""".stripMargin,
    )("end Term.EndMarker, Term.Name: // c")
  }

  test("end marker: def, DSLC, blank line, statement") {
    val code =
      """|object O:
         |  def f =
         |    1
         |  end f // c
         |
         |  val y = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = 1
         |  end f // c
         |
         |  val y = 1
         |}
         |""".stripMargin,
    )("end Term.EndMarker, Term.Name: // c")
  }

  test("match type: MLC before the brace") {
    val code =
      """|object O {
         |  type M[X] = X match /* c */ { case Int => String }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  type M[X] = X match /* c */ {
         |    case Int => String
         |  }
         |}
         |""".stripMargin,
    )("beg Type.CasesBlock: /* c */")
  }

  test("match type: MLC on its own line before the brace") {
    val code =
      """|object O {
         |  type M[X] = X match
         |  /* c */ {
         |    case Int => String
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  type M[X] = X match
         |    /* c */ {
         |      case Int => String
         |    }
         |}
         |""".stripMargin,
    )("beg Type.CasesBlock: /* c */")
  }

  test("return: DSLC, blank line, deeper expression") {
    val code =
      """|object O {
         |  def f: Int = {
         |    return // c
         |
         |      1
         |  }
         |}
         |""".stripMargin
    checkComments(code)("beg Lit.Int: // c")
  }

  test("context function type: MLC on the next line") {
    val code =
      """|object O {
         |  val f: Int ?=>
         |  /* c */  Int = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val f: Int ?=>
         |  /* c */ Int = ???
         |}
         |""".stripMargin,
    )("beg Type.Name: /* c */")
  }

  test("function type: MLC on the next line") {
    val code =
      """|object O {
         |  val f: Int =>
         |  /* c */  Int = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val f: Int =>
         |  /* c */ Int = ???
         |}
         |""".stripMargin,
    )("beg Type.Name: /* c */")
  }

  test("import: rename arrow, MLC on the next line") {
    val code =
      """|import a.{x =>
         |/* c */  y}
         |""".stripMargin
    checkComments(
      code,
      """|import a.{x =>
         |/* c */ y}
         |""".stripMargin,
    )("beg Name.Indeterminate: /* c */")
  }

  test("for: generator, DSLC, guard") {
    val code =
      """|object O {
         |  for {
         |    x <- // c
         |      xs
         |    if x > 1
         |  } yield x
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  for {
         |    x <- // c
         |      xs
         |    if x > 1
         |  }
         |  yield x
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("object: DSLC, blank line, colon body") {
    val code =
      """|object O // c
         |
         |:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|object O // c
         |  { def f = 1 }
         |""".stripMargin,
    )("end Term.Name: // c")
  }

  test("given: using, colon, MLC on the next line, type") {
    val code =
      """|object O {
         |  given [T](using Ord[T]):
         |  /* c */  Ord[List[T]] = ???
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given [T](using Ord[T]):
         |  /* c */ Ord[List[T]] = ???
         |}
         |""".stripMargin,
    )("beg Type.Apply, Type.Name: /* c */")
  }

  test("given: named, colon, MLC on the next line, type with body") {
    val code =
      """|object O {
         |  given intOrd:
         |  /* c */  Ord[Int] with
         |    def compare = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given intOrd:
         |  /* c */ Ord[Int] with { def compare = 1 }
         |}
         |""".stripMargin,
    )("beg Template, Init, Type.Apply, Type.Name: /* c */")
  }

  test("by-name param: MLC on the next line, type") {
    val code =
      """|object O {
         |  def f(x: =>
         |  /* c */  Int) = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f(
         |    x: =>
         |    /* c */ Int
         |  ) = 1
         |}
         |""".stripMargin,
    )("beg Type.Name: /* c */")
  }

  test("by-name param: type on the next line") {
    val code =
      """|object O {
         |  def f(x: =>
         |    Int) = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { def f(x: => Int) = 1 }
         |""".stripMargin,
    )()
  }

  test("extends: blank line, DSLC, blank line, comma, parent") {
    val code =
      """|class A extends B
         |
         |// c
         |
         |, C
         |""".stripMargin
    checkComments(
      code,
      """|class A extends B
         |
         |// c
         |
         |  with C
         |""".stripMargin,
    )("beg Init, Type.Name: // c")
  }

  test("extends: comma, DSLC, blank line, parent") {
    val code =
      """|class A extends B,
         |// c
         |
         |  C
         |""".stripMargin
    checkComments(
      code,
      """|class A extends B
         |// c
         |
         |  with C
         |""".stripMargin,
      reprinted = Seq("beg Init, Type.Name: // c"),
    )("end Init: // c")
  }

  test("derives: blank line, DSLC, blank line, comma") {
    val code =
      """|case class A(x: Int) derives Eq
         |
         |// c
         |
         |, Show
         |""".stripMargin
    checkComments(
      code,
      """|case class A(x: Int) derives Eq,
         |
         |// c
         |
         |  Show
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("enum: case, blank line, DSLC, blank line, comma, case") {
    val code =
      """|enum E {
         |  case A
         |
         |// c
         |
         |, B
         |}
         |""".stripMargin
    checkComments(
      code,
      """|enum E {
         |  case A,
         |
         |// c
         |
         |    B
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("context bounds in braces: blank line, DSLC, blank line, comma") {
    val code =
      """|object O {
         |  def f[T: {A
         |
         |// c
         |
         |, B}] = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f[
         |    T: {A,
         |
         |// c
         |
         |      B}
         |  ] = 1
         |}
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("args: DSLC before the colon and the wildcard") {
    val code =
      """|object O {
         |  g(xs
         |    // c
         |    : _*)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  g(
         |    xs
         |    // c
         |    *
         |  )
         |}
         |""".stripMargin,
      reprinted = Seq("end Term.Repeated: // c"),
      twice =
        """|object O {
           |  g(
           |    xs*
           |    // c
           |  )
           |}
           |""".stripMargin,
    )("end Term.Name: // c")
  }

  test("args: DSLC before the star") {
    val code =
      """|object O {
         |  def g(xs: Int
         |  // c
         |  *) = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def g(
         |    xs: Int*
         |    // c
         |  ) = 1
         |}
         |""".stripMargin,
      reprinted = Seq("end Term.Param, Type.Repeated: // c"),
    )("end Type.Repeated: // c")
  }

  test("import: given, blank line, DSLC, blank line, comma, wildcard") {
    val code =
      """|import a.{given
         |
         |// c
         |
         |, *}
         |""".stripMargin
    checkComments(
      code,
      """|import a.{
         |  given,
         |
         |// c
         |
         |  *
         |}
         |""".stripMargin,
    )("beg Importee.Wildcard: // c")
  }

  test("import: rename arrow, DSLC, new name") {
    val code =
      """|import a.{x => // c
         |  y}
         |""".stripMargin
    checkComments(code)("beg Name.Indeterminate: // c")
  }

  test("import: unimport arrow, MLC on the next line") {
    val code =
      """|import a.{x =>
         |/* c */  _}
         |""".stripMargin
    checkComments(
      code,
      """|import a.{x as _
         |/* c */ }
         |""".stripMargin,
    )("end Importee.Unimport: /* c */")
  }

  test("select match: MLC before the brace") {
    val code =
      """|object O {
         |  x.match /* c */ { case _ => 1 }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x.match /* c */ {
         |    case _ => 1
         |  }
         |}
         |""".stripMargin,
    )("beg Term.CasesBlock: /* c */")
  }

  test("select match: MLC on its own line before the brace") {
    val code =
      """|object O {
         |  x.match
         |  /* c */ {
         |    case _ => 1
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x.match
         |    /* c */ {
         |      case _ => 1
         |    }
         |}
         |""".stripMargin,
    )("beg Term.CasesBlock: /* c */")
  }

  test("match: MLC before the brace") {
    val code =
      """|object O {
         |  x match /* c */ { case _ => 1 }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  x match /* c */ {
         |    case _ => 1
         |  }
         |}
         |""".stripMargin,
    )("beg Term.CasesBlock: /* c */")
  }

  test("derives: DSLC after the last parent, blank line, derives") {
    val code =
      """|class A extends B
         |  // c
         |
         |  derives C
         |""".stripMargin
    checkComments(code)("beg Type.Name: // c")
  }

  test("derives: last parent, DSLC on its own line, derives") {
    val code =
      """|class A extends B
         |// c
         |derives C
         |""".stripMargin
    checkComments(
      code,
      """|class A extends B
         |// c
         |  derives C
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("derives: comma, DSLC, blank line, type class") {
    val code =
      """|class C derives A,
         |// c
         |
         |  B:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|class C derives A,
         |// c
         |
         |  B { def f = 1 }
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("enum: case comma, DSLC, blank line, case") {
    val code =
      """|enum E:
         |  case A,
         |  // c
         |
         |    B
         |""".stripMargin
    checkComments(
      code,
      """|enum E {
         |  case A,
         |  // c
         |
         |    B
         |}
         |""".stripMargin,
    )("end Term.Name: // c")
  }

  test("context bounds in braces: comma, DSLC, blank line, bound") {
    val code =
      """|object O {
         |  def f[T: {A,
         |  // c
         |
         |    B}] = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f[
         |    T: {A,
         |    // c
         |
         |      B}
         |  ] = 1
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("enum case: extends comma, DSLC, blank line, parent") {
    val code =
      """|enum E:
         |  case A extends B,
         |  // c
         |
         |    C
         |""".stripMargin
    checkComments(
      code,
      """|enum E {
         |  case A extends B,
         |  // c
         |
         |    C
         |}
         |""".stripMargin,
    )("end Init: // c")
  }

  test("given alias: DSLC after the equals, body") {
    val code =
      """|object O {
         |  given A = // c
         |    a
         |}
         |""".stripMargin
    checkComments(code)("beg Term.Name: // c")
  }

  test("given alias: equals, DSLC on its own line, body") {
    val code =
      """|object O {
         |  given A =
         |    // c
         |    a
         |}
         |""".stripMargin
    checkComments(code)("beg Term.Name: // c")
  }

  test("given alias: equals, MLC on its own line, body") {
    val code =
      """|object O {
         |  given A =
         |    /* c */
         |    a
         |}
         |""".stripMargin
    checkComments(code)("beg Term.Name: /* c */")
  }

  test("braceless if: MLC at the start of the line before else, body on the next line") {
    val code =
      """|object O:
         |  def f =
         |    if a then b
         |    /* c */ else
         |      x
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = if (a) b
         |    /* c */ else {
         |      x
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c */")
  }

  test("braceless if: two MLCs at the start of the line before else, body on the next line") {
    val code =
      """|object O:
         |  def f =
         |    if a then b
         |    /* c */ /* d */ else
         |      x
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = if (a) b
         |    /* c */ /* d */ else {
         |      x
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c */ /* d */")
  }

  test("braceless if: MLC at the start of the line before then, body on the next line") {
    val code =
      """|object O:
         |  def f =
         |    if a
         |    /* c */ then
         |      x
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = if (a)
         |    /* c */ {
         |      x
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c */")
  }

  test("braceless while: MLC at the start of the line before do, body on the next line") {
    val code =
      """|object O:
         |  def f =
         |    while a
         |    /* c */ do
         |      x
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = while (a)
         |    /* c */ {
         |      x
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c */")
  }

  test("braceless for: MLC at the start of the line before do, body on the next line") {
    val code =
      """|object O:
         |  def f =
         |    for x <- xs
         |    /* c */ do
         |      x
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = for (x <- xs)
         |    /* c */ {
         |      x
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c */")
  }

  test("braceless for: MLC at the start of the line before yield, body on the next line") {
    val code =
      """|object O:
         |  def f =
         |    for x <- xs
         |    /* c */ yield
         |      x
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = for (x <- xs)
         |    /* c */ yield {
         |      x
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c */")
  }

  test("braceless try: MLC at the start of the line before finally, body on the next line") {
    val code =
      """|object O:
         |  def f =
         |    try a
         |    /* c */ finally
         |      x
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = try a
         |    /* c */ finally {
         |      x
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c */")
  }

  test("braceless if: parens, MLC at the start of the line before else, body on the next line") {
    val code =
      """|object O:
         |  def f =
         |    if (a) b
         |    /* c */ else
         |      x
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = if (a) b
         |    /* c */ else {
         |      x
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c */")
  }

  test("braceless while: block condition, MLC at the start of the line before do") {
    val code =
      """|object O:
         |  def w(): Unit =
         |    while
         |      val done = poll()
         |      !done
         |    /* p3 */ do
         |      Thread.sleep(10)
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def w(): Unit = while ({
         |    val done = poll()
         |    !done
         |  })
         |    /* p3 */ {
         |      Thread.sleep(10)
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* p3 */")
  }

  test("braceless if: MLC at the start of the line before else, two statements") {
    val code =
      """|object O:
         |  def f =
         |    if a then b
         |    /* c */ else
         |      x
         |      y
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f = if (a) b
         |    /* c */ else {
         |      x
         |      y
         |    }
         |}
         |""".stripMargin,
    )("beg Term.Block: /* c */")
  }

  test("package object: MLC between package and object") {
    val code =
      """|package /* c */ object util:
         |  type Id[A] = A
         |""".stripMargin
    checkComments(
      code,
      """|package object util { type Id[A] = A }
         |""".stripMargin,
    )()
  }

  test("given: DSLC before the closing bracket") {
    val code =
      """|object O {
         |  given Ord[Int
         |  // c
         |  ] with {}
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given Ord[
         |    Int
         |    // c
         |  ] with {}
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("class: DSLC before extends, DSLC before the colon") {
    val code =
      """|class A
         |  // c1
         |  extends B
         |// c2
         |:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|class A
         |  // c1
         |  extends B
         |// c2
         |  {
         |    def f = 1
         |  }
         |""".stripMargin,
    )("beg Template, Init, Type.Name: // c1", "beg Template.Body: // c2")
  }

  test("class: DSLC before derives, DSLC before the colon") {
    val code =
      """|class A extends B
         |  // c1
         |  derives D
         |// c2
         |:
         |  def f = 1
         |""".stripMargin
    checkComments(
      code,
      """|class A extends B
         |  // c1
         |  derives D
         |// c2
         |{
         |  def f = 1
         |}
         |""".stripMargin,
    )("beg Type.Name: // c1", "beg Template.Body: // c2")
  }

  test("val: DSLC, colon at the end of its line, type") {
    val code =
      """|object O {
         |  val x
         |  // c
         |  :
         |    Int = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val x:
         |    // c
         |    Int = 1
         |}
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("def: DSLC, colon at the end of its line, type") {
    val code =
      """|object O {
         |  def f
         |  // c
         |  :
         |    Int = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f:
         |    // c
         |    Int = 1
         |}
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("decl: DSLC, colon at the end of its line, type") {
    val code =
      """|trait O {
         |  def f
         |  // c
         |  :
         |    Int
         |}
         |""".stripMargin
    checkComments(
      code,
      """|trait O {
         |  def f:
         |    // c
         |    Int
         |}
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("param: DSLC, colon at the end of its line, type") {
    val code =
      """|class O(x
         |  // c
         |  :
         |    Int)
         |""".stripMargin
    checkComments(
      code,
      """|class O(
         |  x:
         |    // c
         |    Int
         |)
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("ascription: DSLC, colon at the end of its line, fewer braces") {
    val code =
      """|object O {
         |  val y = (x
         |  // c
         |  :
         |    Int)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val y = x
         |    // c
         |    {
         |      Int
         |    }
         |}
         |""".stripMargin,
    )("beg Term.ArgClause, Term.Block: // c")
  }

  test("fewer braces: DSLC, colon at the end of its line, lambda") {
    val code =
      """|object O {
         |  xs.foreach
         |  // c
         |  :
         |    x => println(x)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  xs.foreach
         |    // c
         |    {
         |      x => println(x)
         |    }
         |}
         |""".stripMargin,
    )("beg Term.ArgClause, Term.Block: // c")
  }

  test("fewer braces: DSLC before a curried lambda body in parens, body at the indent of the colon") {
    val code =
      """|def f = bar(
         |  xs.map: x => y =>
         |    // c
         |  x
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = bar(
         |  xs.map: (x => y =>
         |  // c
         |  x)
         |)
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test(
    "fewer braces: DSLC before a curried lambda body in parens, body past the indent of the colon",
  ) {
    val code =
      """|def f = bar(
         |  xs.map: x => y =>
         |  // c
         |    x
         |)
         |""".stripMargin
    checkComments(
      code,
      """|def f = bar(xs.map {
         |  x => y =>
         |    // c
         |    x
         |})
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("given: DSLC, colon at the end of its line, body") {
    val code =
      """|object O {
         |  given A
         |  // c
         |  :
         |    def f = 1
         |}
         |""".stripMargin
    checkComments(code)("beg Template.Body: // c")
  }

  test("val: DSLC, colon and type on one line") {
    val code =
      """|object O {
         |  val x
         |  // c
         |  : Int = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val x
         |    // c
         |    : Int = 1
         |}
         |""".stripMargin,
    )("end Pat.Var, Term.Name: // c")
  }

  test("given: parameters, DSLC, colon at the end of its line, body") {
    val code =
      """|object O {
         |  given [T] => C[T]
         |  // c
         |  :
         |    def f = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  given [T]: C[T] with
         |    // c
         |    { def f = 1 }
         |}
         |""".stripMargin,
    )("beg Template.Body: // c")
  }

  test("given: named, DSLC, colon at the end of its line, body") {
    val code =
      """|object O {
         |  given x: A
         |  // c
         |  :
         |    def f = 1
         |}
         |""".stripMargin
    checkComments(code)("beg Template.Body: // c")
  }

  test("given: ASLC before the brace") {
    val code =
      """|object O {
         |  given A /* c */ {
         |    def f = 1
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given A /* c */ { def f = 1 } }
         |""".stripMargin,
    )("end Init, Type.Name: /* c */")
  }

  test("given: parameters, ASLC before the brace") {
    val code =
      """|object O {
         |  given [T] => C[T] /* c */ {
         |    def f = 1
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given [T]: C[T] /* c */ with { def f = 1 } }
         |""".stripMargin,
    )("end Init, Type.Apply, Type.ArgClause: /* c */")
  }

  test("given: ASLC before an empty body") {
    val code =
      """|object O {
         |  given A /* c */ {}
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O { given A /* c */ {} }
         |""".stripMargin,
    )("end Init, Type.Name: /* c */")
  }

  test("given: DSLC before the brace") {
    val code =
      """|object O {
         |  given A // c
         |  {
         |    def f = 1
         |  }
         |}
         |""".stripMargin
    checkComments(code)("end Decl.GivenAnonymous, Type.Name: // c")
  }

  test("object: ASLC before the brace") {
    val code =
      """|object O /* c */ {
         |  def f = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O /* c */ { def f = 1 }
         |""".stripMargin,
    )("end Term.Name: /* c */")
  }

  test("object: ASLC before an empty body") {
    val code =
      """|object O /* c */ {}
         |""".stripMargin
    checkComments(
      code,
      """|object O /* c */
         |""".stripMargin,
      reprinted = Seq("end Defn.Object, Term.Name: /* c */"),
    )("end Term.Name: /* c */")
  }

  test("given: context parameters, DSLC, colon at the end of its line, body") {
    val code =
      """|object O {
         |  given [T] => (o: Ord[T]) => C[T]
         |  // c
         |  :
         |    def f = 1
         |}
         |""".stripMargin
    checkComments(code)("beg Template.Body: // c")
  }

  test("given: using clause, DSLC, colon at the end of its line, body") {
    val code =
      """|object O {
         |  given [T](using o: Ord[T]): C[T]
         |  // c
         |  :
         |    def f = 1
         |}
         |""".stripMargin
    runTestError[Source](code, "`;` expected but `:` found")
  }

  test("given: DSLC, colon at the end of its line, self, body") {
    val code =
      """|object O {
         |  given A
         |  // c
         |  :
         |    self =>
         |    def f = 1
         |}
         |""".stripMargin
    checkComments(code)("beg Template.Body: // c")
  }

  test("given: DSLC, colon at the end of its line, self") {
    val code =
      """|object O {
         |  given A
         |  // c
         |  :
         |    self =>
         |}
         |""".stripMargin
    checkComments(code)("beg Template.Body: // c")
  }

  test("if: inline if with ASLC before its elsep, as thenp") {
    val code =
      """|object O {
         |  if (a) inline if (b) c else // c
         |    d
         |  else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) inline if (b) c
         |    else // c
         |      d
         |  else e
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: if without elsep in parens, ASLC before its thenp, as thenp") {
    val code =
      """|object O {
         |  if (a) (if (b) // c
         |    c)
         |  else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) (if (b) // c
         |    c)
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: match with MLC before its first case, as thenp") {
    val code =
      """|object O {
         |  if (a) b match { /* c */ case c => d } else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b match {
         |    /* c */ case c => d
         |  }
         |  else e
         |}
         |""".stripMargin,
    )("beg Case: /* c */")
  }

  test("if: ASLC at the end of a nested else if, as thenp") {
    val code =
      """|object O:
         |  if a then
         |    if b then c
         |    else if d then x // c
         |  else e
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) (if (b) c
         |    else if (d) x // c
         |  )
         |  else e
         |}
         |""".stripMargin,
    )("end Term.If, Term.If, Term.Name: // c")
  }

  test("if: ASLC at the end of an assignment that ends in an if, as thenp") {
    val code =
      """|object O:
         |  if a then
         |    b = if c then d // c
         |  else e
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) {
         |    b = if (c) d // c
         |  }
         |  else e
         |}
         |""".stripMargin,
    )("end Term.Assign, Term.If, Term.Name: // c")
  }

  test("if: DSLC before a while that ends in an if, as thenp") {
    val code =
      """|object O {
         |  if (a)
         |    // c
         |    (while (b) if (c) d)
         |  else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) (
         |  // c
         |  while (b) if (c) d)
         |  else e
         |}
         |""".stripMargin,
    )("beg Term.While: // c")
  }

  test("if: inline match with MLC before its first case, as thenp") {
    val code =
      """|object O {
         |  if (a) inline b match { /* c */ case c => d } else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) inline b match {
         |    /* c */ case c => d
         |  }
         |  else e
         |}
         |""".stripMargin,
    )("beg Case: /* c */")
  }

  test("if: call with DSLC before its argument, as thenp") {
    val code =
      """|object O {
         |  if (a) f(
         |    // c
         |    b) else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) f(
         |    // c
         |    b
         |  )
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: call with using, DSLC after it, as thenp") {
    val code =
      """|object O {
         |  if (a) f(using
         |    // c
         |    b) else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) f(
         |    using
         |      // c
         |      b
         |  )
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: call with using, DSLC before it, as thenp") {
    val code =
      """|object O {
         |  if (a) f(
         |    // c
         |    using b) else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) f(
         |    // c
         |    using b
         |  )
         |  else d
         |}
         |""".stripMargin,
    )("beg Mod.Using: // c")
  }

  test("if: new with using, DSLC after it, as thenp") {
    val code =
      """|object O {
         |  if (a) new B(using
         |    // c
         |    b) else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) new B(
         |    using
         |      // c
         |      b
         |  )
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: infix with DSLC before its operand, as thenp") {
    val code =
      """|object O {
         |  if (a) b +
         |    // c
         |    c else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b +
         |    // c
         |    c
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.ArgClause, Term.Name: // c")
  }

  test("if: interpolation with DSLC before its argument, as thenp") {
    val code =
      """|object O {
         |  if (a) s"${
         |    // c
         |    b}" else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) s"${
         |  // c
         |  b}"
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: match with DSLC before its first case, as thenp") {
    val code =
      """|object O {
         |  if (a) b match {
         |    // c
         |    case c => d
         |  } else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b match {
         |    // c
         |    case c => d
         |  }
         |  else e
         |}
         |""".stripMargin,
    )("beg Case: // c")
  }

  test("if: partial function with MLC before its first case, as thenp") {
    val code =
      """|object O {
         |  if (a) { /* c */ case b => c } else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) {
         |    /* c */ case b => c
         |  }
         |  else d
         |}
         |""".stripMargin,
    )("beg Case: /* c */")
  }

  test("if: new with a body, MLC before its first statement, as thenp") {
    val code =
      """|object O {
         |  if (a) new B { /* c */ b; c } else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) new B {
         |    /* c */ b
         |    c
         |  }
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.Name: /* c */")
  }

  test("if: new with a body, DSLC before its only statement, as thenp") {
    val code =
      """|object O {
         |  if (a) new B {
         |    // c
         |    b
         |  } else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) new B {
         |    // c
         |    b
         |  }
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: inline if, elsep a match with MLC before its first case, as thenp") {
    val code =
      """|object O {
         |  if (a) inline if (b) c else d match { /* c */ case f => g } else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) inline if (b) c
         |    else d match {
         |      /* c */ case f => g
         |    }
         |  else e
         |}
         |""".stripMargin,
    )("beg Case: /* c */")
  }

  test("if: inline if, elsep a partial function with MLC before its first case, as thenp") {
    val code =
      """|object O {
         |  if (a) inline if (b) c else { /* c */ case f => g } else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) inline if (b) c
         |    else {
         |      /* c */ case f => g
         |    }
         |  else e
         |}
         |""".stripMargin,
    )("beg Case: /* c */")
  }

  test("if: inline if, elsep an infix with DSLC after its operator, as thenp") {
    val code =
      """|object O {
         |  if (a) inline if (b) c else d op
         |      // c
         |    e else f
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) inline if (b) c
         |    else d op
         |      // c
         |      e
         |  else f
         |}
         |""".stripMargin,
      reprinted = Seq("beg Term.ArgClause, Term.Name: // c"),
    )("end Term.Name: // c")
  }

  test("if: new with a type alias, ASLC before its body, as thenp") {
    val code =
      """|object O {
         |  if (a) new B {
         |    type T = // c
         |      C
         |  } else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) new B {
         |    type T = // c
         |      C
         |  }
         |  else d
         |}
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("if: refinement with a type alias, ASLC before its body, as thenp") {
    val code =
      """|object O {
         |  if (a) b: A {
         |    type T = // c
         |      C
         |  } else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b: A {
         |    type T = // c
         |      C
         |  }
         |  else d
         |}
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("if: new with a match type, MLC before its first case, as thenp") {
    val code =
      """|object O {
         |  if (a) new B { type T = C match { /* c */ case D => E } } else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) new B {
         |    type T = C match {
         |      /* c */ case D => E
         |    }
         |  }
         |  else d
         |}
         |""".stripMargin,
    )("beg TypeCase: /* c */")
  }

  test("if: ascription to a match type, MLC before its first case, as thenp") {
    val code =
      """|object O {
         |  if (a) b: C match { /* c */ case D => E } else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b: (C match {
         |    /* c */ case D => E
         |  })
         |  else d
         |}
         |""".stripMargin,
    )("beg TypeCase: /* c */")
  }

  test("if: tuple with DSLC before its first value, as thenp") {
    val code =
      """|object O {
         |  if (a) (
         |    // c
         |    b, c) else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) (
         |    // c
         |    b, c
         |  )
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: infix with two operands in parens, DSLC before the last one, as thenp") {
    val code =
      """|object O {
         |  if (a) b op (c,
         |    // c
         |    d) else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b op (
         |    c,
         |    // c
         |    d
         |  )
         |  else e
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: type arguments with DSLC before the first one, as thenp") {
    val code =
      """|object O {
         |  if (a) b[
         |    // c
         |    C] else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b[
         |    // c
         |    C
         |  ]
         |  else d
         |}
         |""".stripMargin,
    )("beg Type.Name: // c")
  }

  test("if: quoted block with ASLC after its brace, as thenp") {
    val code =
      """|object O {
         |  if (a) '{ // c
         |    b } else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) '{ // c
         |    b }
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: select on an infix in parens, DSLC before its operand, as thenp") {
    val code =
      """|object O {
         |  if (a) (b +
         |    // c
         |    c).d else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) (b +
         |    // c
         |    c).d
         |  else e
         |}
         |""".stripMargin,
    )("beg Term.ArgClause, Term.Name: // c")
  }

  test("if: ASLC before its condition") {
    val code =
      """|object O {
         |  if ( // c
         |    a) b else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if ( // c
         |    a) b
         |  else d
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: MLC of two lines after its thenp") {
    val code =
      """|object O {
         |  if (a) b /* c
         |    d */ else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b /* c
         |    d */
         |  else e
         |}
         |""".stripMargin,
    )("end Term.Name: /* c\n    d */")
  }

  test("if: else in a line that starts after ASLC") {
    val code =
      """|object O {
         |  f( // c
         |    a, if (b) c else d)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  f( // c
         |    a, if (b) c
         |      else d
         |  )
         |}
         |""".stripMargin,
    )("beg Term.Name: // c")
  }

  test("if: lambda with DSLC before its body, as thenp") {
    val code =
      """|object O {
         |  if (a) x =>
         |    // c
         |    y
         |  else z
         |}
         |""".stripMargin
    checkComments(code)("beg Term.Name: // c")
  }

  test("if: after a val type with ASLC, on a line of its own") {
    val code =
      """|object O {
         |  val v: B // c
         |    = if (a) b else z
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val v: B // c
         |    = if (a) b
         |    else z
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("keyword after a value: ASLC before else, catch, finally, yield, while, match") {
    val code =
      """|object O {
         |  val v1 = if (a) b // 1
         |  else c
         |  val v2 = try a // 2
         |  catch { case b => c } // 3
         |  finally d
         |  val v3 = for (a <- b) // 4
         |    yield c
         |  val v4 = do a // 5
         |  while (b)
         |  val v5 = a // 6
         |  match { case b => c }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  val v1 = if (a) b // 1
         |    else c
         |  val v2 = try a // 2
         |    catch {
         |      case b => c
         |    } // 3
         |    finally d
         |  val v3 = for (a <- b) // 4
         |    yield c
         |  val v4 = do a // 5
         |    while (b)
         |  val v5 = a // 6
         |  match {
         |    case b => c
         |  }
         |}
         |""".stripMargin,
    )(
      "end Term.Name: // 1",
      "end Term.Name: // 2",
      "end Term.CasesBlock: // 3",
      "end Term.EnumeratorsBlock: // 4",
      "end Term.Name: // 5",
      "end Term.Name: // 6",
    )
  }

  test("try, for, do: MLC before catch, finally, yield and while, as a statement and an argument") {
    val code =
      """|object O {
         |  try a /* 1 */ catch { case b => c }
         |  f(try a /* 2 */ catch { case b => c })
         |  f(try a /* 3 */ finally { b; c })
         |  f(try a catch { case b => c } /* 4 */ finally d)
         |  f(for (a <- b) /* 5 */ yield { c; d })
         |  f(do { a; b } /* 6 */ while (c))
         |  for (a <- b // 7
         |  ) yield c
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  try a /* 1 */
         |  catch {
         |    case b => c
         |  }
         |  f(try a /* 2 */
         |    catch {
         |      case b => c
         |    })
         |  f(try a /* 3 */
         |    finally {
         |      b
         |      c
         |    })
         |  f(try a
         |    catch {
         |      case b => c
         |    } /* 4 */
         |    finally d)
         |  f(for (a <- b) /* 5 */
         |    yield {
         |      c
         |      d
         |    })
         |  f(do {
         |      a
         |      b
         |    } /* 6 */
         |    while (c))
         |  for {
         |    a <- b // 7
         |  }
         |  yield c
         |}
         |""".stripMargin,
    )(
      "end Term.Name: /* 1 */",
      "end Term.Name: /* 2 */",
      "end Term.Name: /* 3 */",
      "end Term.CasesBlock: /* 4 */",
      "end Term.EnumeratorsBlock: /* 5 */",
      "end Term.Block: /* 6 */",
      "end Enumerator.Generator, Term.Name: // 7",
    )
  }

  test("if, try, for, do: MLC before it on its line, as a statement and after `=`") {
    val code =
      """|object O {
         |  /* 1 */ if (a) { b; c } else d
         |  /* 2 */ try { a; b } finally c
         |  /* 3 */ for (a <- b) yield { c; d }
         |  /* 4 */ do { a; b } while (c)
         |  val v1 = /* 5 */ if (a) { b; c } else d
         |  val v2 =
         |    /* 6 */ if (a) { b; c } else d
         |  val v3 = // 7
         |    if (a) { b; c } else d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  /* 1 */ if (a) {
         |    b
         |    c
         |  }
         |  else d
         |  /* 2 */ try {
         |    a
         |    b
         |  }
         |  finally c
         |  /* 3 */ for (a <- b)
         |  yield {
         |    c
         |    d
         |  }
         |  /* 4 */ do {
         |    a
         |    b
         |  }
         |  while (c)
         |  val v1 = /* 5 */ if (a) {
         |      b
         |      c
         |    }
         |    else d
         |  val v2 =
         |    /* 6 */ if (a) {
         |      b
         |      c
         |    }
         |    else d
         |  val v3 = // 7
         |    if (a) {
         |      b
         |      c
         |    }
         |    else d
         |}
         |""".stripMargin,
    )(
      "beg Term.If: /* 1 */",
      "beg Term.Try: /* 2 */",
      "beg Term.ForYield: /* 3 */",
      "beg Term.Do: /* 4 */",
      "beg Term.If: /* 5 */",
      "beg Term.If: /* 6 */",
      "beg Term.If: // 7",
    )
  }

  test("if: comments at the end of its elsep in parens, as a statement, a value, an argument, two levels deep") {
    val code =
      """|object O {
         |  if (a) b else (
         |    c // 1
         |  )
         |  val v1 = if (a) b else (
         |    c // 2
         |    /* 3
         |     */
         |  )
         |  f(if (a) b else (
         |    c // 4
         |  ))
         |  if (a) x = if (b) { c; d } else (
         |    e // 5
         |    // 6
         |  ) else f
         |  val v2 = if (a) b else x = if (c) { d; e } else (
         |    f // 7
         |    // 8
         |  )
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b
         |  else c // 1
         |  val v1 = if (a) b
         |    else c // 2
         |  /* 3
         |     */
         |  f(
         |    if (a) b
         |    else c // 4
         |  )
         |  if (a) x = if (b) {
         |      c
         |      d
         |    }
         |    else e // 5
         |  // 6
         |  else f
         |  val v2 = if (a) b
         |    else x = if (c) {
         |        d
         |        e
         |      }
         |      else f // 7
         |  // 8
         |}
         |""".stripMargin,
      reprinted = Seq(
        "end Term.If, Term.Name: // 1",
        "end Defn.Val, Term.If, Term.Name: // 2",
        "beg Term.Apply, Term.Name: /* 3\n     */",
        "end Term.If, Term.Name: // 4",
        "end Term.Assign, Term.If, Term.Name: // 5",
        "beg Term.Name: // 6",
        "end Defn.Val, Term.If, Term.Assign, Term.If, Term.Name: // 7\n  // 8",
      ),
    )(
      "end Term.Name: // 1",
      "end Term.Name: // 2\n    /* 3\n     */",
      "end Term.Name: // 4",
      "end Term.Name: // 5\n    // 6",
      "end Term.Name: // 7\n    // 8",
    )
  }

  test("if: an argument on a line of its own, ASLC before its else") {
    val code =
      """|object O {
         |  f(a, if (b) c // 1
         |    else d)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  f(
         |    a, if (b) c // 1
         |      else d
         |  )
         |}
         |""".stripMargin,
    )("end Term.Name: // 1")
  }

  test("if: an argument, its thenp a call with a partial function, then MLC") {
    val code =
      """|object O {
         |  f(if (a) g { case b => c } /* 1 */ else z)
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  f(if (a) g {
         |      case b => c
         |    } /* 1 */
         |    else z)
         |}
         |""".stripMargin,
    )("end Term.Apply, Term.ArgClause, Term.PartialFunction: /* 1 */")
  }

  test("if: two comments in its thenp") {
    val code =
      """|object O {
         |  if (a) b match {
         |    // c1
         |    case c => d // c2
         |  } else e
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  if (a) b match {
         |    // c1
         |    case c => d // c2
         |  }
         |  else e
         |}
         |""".stripMargin,
    )("beg Case: // c1", "end Term.Name: // c2")
  }

  test("argument clause: DSLC after the last argument") {
    val code =
      """|object O {
         |  f(
         |    a, b
         |    // c
         |  )
         |}
         |""".stripMargin
    checkComments(code)("end Term.Name: // c")
  }

  test("argument clause with using: DSLC after the last argument") {
    val code =
      """|object O {
         |  f(
         |    using a, b
         |    // c
         |  )
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  f(
         |    using a, b
         |    // c
         |  )
         |}
         |""".stripMargin,
    )("end Term.Name: // c")
  }

  test("class with derives: DSLC after the body, at the end of the file") {
    val code =
      """|class A derives B { a }
         |  // c
         |""".stripMargin
    checkComments(
      code,
      """|class A derives B { a }
         |// c
         |""".stripMargin,
      reprinted = Seq("end Defn.Class: // c"),
    )("end Defn.Class, Template, Template.Body: // c")
  }

  test("class with a parent: DSLC after the body, at the end of the file") {
    val code =
      """|class A extends B { a }
         |  // c
         |""".stripMargin
    checkComments(
      code,
      """|class A extends B { a }
         |// c
         |""".stripMargin,
      reprinted = Seq("end Defn.Class: // c"),
    )("end Defn.Class, Template, Template.Body: // c")
  }

  test("parameter clause with using: DSLC after the last parameter") {
    val code =
      """|object O {
         |  def f(
         |      using a: A, b: B
         |      // c
         |  ): C = d
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f(
         |    using a: A, b: B
         |    // c
         |  ): C = d
         |}
         |""".stripMargin,
    )("end Term.Param, Type.Name: // c")
  }

  test("type alias with a bound: DSLC before the equals sign") {
    val code =
      """|object O {
         |  type A <: B
         |    // c
         |    = C
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  type A <: B
         |    // c
         |    = C
         |}
         |""".stripMargin,
    )("end Type.Bounds, Type.Name: // c")
  }

  test("class with derives: DSLC before the body") {
    val code =
      """|object O {
         |  class A derives B, C
         |    // c
         |  {
         |    a
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  class A derives B, C
         |    // c
         |    { a }
         |}
         |""".stripMargin,
      reprinted = Seq("beg Template.Body: // c"),
      twice =
        """|object O {
           |  class A derives B, C
           |  // c
           |  {
           |    a
           |  }
           |}
           |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("pattern interpolation: DSLC after an argument") {
    val code =
      """|object O {
         |  a match {
         |    case s"b${c
         |      // c
         |    }d" | e => f
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  a match {
         |    case s"b${c
         |      // c
         |    }d" | e => f
         |  }
         |}
         |""".stripMargin,
    )("end Pat.Var, Term.Name: // c")
  }

  test("case without a body: DSLC after the pattern") {
    val code =
      """|object O {
         |  a match {
         |    case b
         |      // c
         |      =>
         |    case c =>
         |  }
         |}
         |""".stripMargin
    checkComments(code)("end Pat.Var, Term.Name: // c")
  }

  test("self type with a refinement: AMLC after its last statement") {
    val code =
      """|class A { self: B { def c: D /* c */ } => x }
         |""".stripMargin
    checkComments(
      code,
      """|class A { self: B {
         |  def c: D /* c */
         |} => x }
         |""".stripMargin,
      twice =
        """|class A { self: B {
           |  def c: D /* c */
           |} =>
           |  x
           |}
           |""".stripMargin,
    )("end Decl.Def, Type.Name: /* c */")
  }

  test("pattern with a refinement: AMLC after its last statement, DSLC before the second bar") {
    val code =
      """|object O {
         |  a match {
         |    case b: C { def d: E /* c1 */ } | d
         |      // c2
         |      | e => f
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  a match {
         |    case b: C {
         |      def d: E /* c1 */
         |    } | d
         |      // c2
         |      | e => f
         |  }
         |}
         |""".stripMargin,
      twice =
        """|object O {
           |  a match {
           |    case b: C {
           |      def d: E /* c1 */
           |    } | d
           |    // c2
           |    | e => f
           |  }
           |}
           |""".stripMargin,
    )("end Decl.Def, Type.Name: /* c1 */", "end Pat.Var: // c2")
  }

  test("extractor pattern: DSLC after its last argument, and before the second bar") {
    val code =
      """|object O {
         |  a match {
         |    case B(
         |      c
         |      // c1
         |    ) | d
         |      // c2
         |      | e => f
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  a match {
         |    case B(
         |      c
         |      // c1
         |    ) | d
         |    // c2
         |    | e => f
         |  }
         |}
         |""".stripMargin,
    )("end Pat.Var, Term.Name: // c1", "end Pat.Var: // c2")
  }

  test("type parameter with a view bound: DSLC before the context bound") {
    val code =
      """|object O {
         |  def f[A <% B
         |    // c
         |    : C]: D
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  def f[
         |    A <% B
         |      // c
         |      : C
         |  ]: D
         |}
         |""".stripMargin,
    )("end Type.Name: // c")
  }

  test("pattern interpolation: DSLC after its last argument, then two alternatives") {
    val code =
      """|object O {
         |  a match {
         |    case s"${b
         |      // c
         |    }" | d | e => f
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  a match {
         |    case s"${b
         |      // c
         |    }" | d | e => f
         |  }
         |}
         |""".stripMargin,
    )("end Pat.Var, Term.Name: // c")
  }

  test("pattern interpolation: DSLC after its last argument, and before the second bar") {
    val code =
      """|object O {
         |  a match {
         |    case s"${b
         |      // c1
         |    }" | d
         |      // c2
         |      | e => f
         |  }
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object O {
         |  a match {
         |    case s"${b
         |      // c1
         |    }" | d
         |      // c2
         |      | e => f
         |  }
         |}
         |""".stripMargin,
    )("end Pat.Var, Term.Name: // c1", "end Pat.Var: // c2")
  }

  test("lambda with an implicit parameter: DSLC before it, after a statement") {
    val code =
      """|object O {
         |  def f = {
         |    a
         |    // c
         |    implicit x => b
         |  }
         |}
         |""".stripMargin
    checkComments(code)(
      "beg Term.Function, Term.ParamClause, Mod.Implicit, Term.Param, Mod.Implicit: // c",
    )
  }

  test("class without a body, built: SLC after the last type it derives") {
    val derives = List(pname("B"), Type.Name.newBuilder("C").endComment(Seq("// c")).result())
    val templ = Template(None, Nil, Template.Body(None, Nil), derives)
    val tree = Defn.Class(Nil, pname("A"), Type.ParamClause(Nil), EmptyCtor(), templ)
    assertNoDiff(tree.reprint, "class A derives B, C // c")
  }

  test("class without a body, built: SLC after its parent") {
    val parent = Type.Name.newBuilder("B").endComment(Seq("// c")).result()
    val tree = Defn
      .Class(Nil, pname("A"), Type.ParamClause(Nil), EmptyCtor(), tpl(List(init(parent)), Nil))
    assertNoDiff(tree.reprint, "class A extends B // c")
  }

  test("enum: case comma, an indented DSLC, blank line, case") {
    val code =
      """|enum A {
         |  case B,
         |      // c
         |
         |    C
         |}
         |""".stripMargin
    checkComments(
      code,
      """|enum A {
         |  case B,
         |  // c
         |
         |    C
         |}
         |""".stripMargin,
    )("end Term.Name: // c")
  }

  test("statement in parens: infix in a braceless body, DSLC, blank line, statement") {
    val code =
      """|object A:
         |  (a + b)
         |  // c
         |
         |  z
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  a + b
         |  // c
         |
         |  z
         |}
         |""".stripMargin,
    )("end Term.ApplyInfix: // c")
  }

  test("statement in parens: infix as the last statement of a braceless body, DSLC, blank line, outdent") {
    val code =
      """|object A:
         |  def f =
         |    z
         |    (a + b)
         |    // c
         |
         |  val y = 1
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  def f = {
         |    z
         |    a + b
         |    // c
         |
         |  }
         |  val y = 1
         |}
         |""".stripMargin,
    )("end Term.ApplyInfix, Term.ArgClause, Term.Name: // c")
  }

  test("if: infix condition in parens, ASLC, body on the next line") {
    val code =
      """|object A:
         |  if (x > 0) // c
         |    foo()
         |""".stripMargin
    checkComments(
      code,
      """|object A {
         |  if (x > 0) // c
         |    foo()
         |}
         |""".stripMargin,
    )("beg Term.Apply, Term.Name: // c")
  }

  test("context bound with a name: MLC after as") {
    val code =
      """|def f[A: F[X] as /* c */ m]: Int
         |""".stripMargin
    checkComments(
      code,
      """|def f[A: F[X] as /* c */ m]: Int
         |""".stripMargin,
    )("beg Type.Name: /* c */")
  }

  test("context bound with a name: MLC before as") {
    val code =
      """|def f[A: F[X] /* c */ as m]: Int
         |""".stripMargin
    checkComments(
      code,
      """|def f[A: F[X] /* c */ as m]: Int
         |""".stripMargin,
    )("end Type.Apply, Type.ArgClause: /* c */")
  }

  test("context bound with a name, plain type: MLC after as") {
    val code =
      """|def f[A: B as /* c */ m]: Int
         |""".stripMargin
    checkComments(
      code,
      """|def f[A: B as /* c */ m]: Int
         |""".stripMargin,
    )("beg Type.Name: /* c */")
  }

}
