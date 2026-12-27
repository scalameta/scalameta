package scala.meta.tests
package parsers

import scala.meta.*
import scala.meta.parsers.Parse

import scala.util.{Failure, Success, Try}

class QuasiquoteSuite extends ParseSuite {

  private def reprintTitle(code: String)(implicit dialect: Dialect): String = {
    val kind = if (dialect.allowPatUnquotes) "pattern" else "term"
    s"reprint, $dialect $kind: $code"
  }

  /** Checks a reprint that parses back to the same structure. */
  private def checkReprint(code: String, parse: String => Tree)(
      expected: String,
  )(implicit loc: munit.Location, dialect: Dialect): Unit = test(reprintTitle(code)) {
    val tree = parse(code)
    val reprint = tree.reprint
    assertNoDiff(reprint, expected)
    assertNoDiff(parse(reprint).structure, tree.structure)
  }

  private def checkReprint(code: String)(
      expected: String,
  )(implicit loc: munit.Location, dialect: Dialect): Unit = checkReprint(code, stat(_))(expected)

  /** Checks that the printer throws, or that its text does not parse to the same structure. */
  private def checkWrongReprint(code: String, parse: String => Tree)(
      expected: String,
  )(implicit loc: munit.Location, dialect: Dialect): Unit = test(reprintTitle(code)) {
    val tree = parse(code)
    Try(tree.reprint) match {
      case Success(reprint) =>
        assertNoDiff(reprint, expected)
        assertNotEquals(Try(parse(reprint).structure).toOption, Option(tree.structure))
      case Failure(ex) => assertNoDiff(ex.getMessage, expected)
    }
  }

  private def checkWrongReprint(
      code: String,
  )(expected: String)(implicit loc: munit.Location, dialect: Dialect): Unit =
    checkWrongReprint(code, stat(_))(expected)

  locally {
    implicit val dialect = dialects.Scala211.unquoteTerm(multiline = false)

    test("single-line disallow normal escaping")(assertTree(term("\\n"))(tpostfix("\\", "n")))

    test("single-line allow unicode escaping")(assertTree(term("\\u0061"))(tname("a")))

    test("single-line disallow line breaks")(
      interceptMessage[ParseException](
        """|<input>:1: error: line breaks are not allowed in single-line quasiquotes
           |foo + 
           |      ^""".stripMargin.lf2nl,
      )(term("foo + \n bar")),
    )

    test("single-line disallow double quote strings")(
      interceptMessage[ParseException](
        """|<input>:1: error: double quotes are not allowed in single-line quasiquotes
           |"a"
           |^""".stripMargin.lf2nl,
      )(term("\"a\"")),
    )

    test("single-line disallow double quote interpolations")(
      interceptMessage[ParseException](
        """|<input>:1: error: double quotes are not allowed in single-line quasiquotes
           |s"a"
           | ^""".stripMargin.lf2nl,
      )(term("s\"a\"")),
    )

    test("single-line disallow char literal unquote")(
      interceptMessage[ParseException](
        """|<input>:1: error: can't unquote into character literals
           | '$x' 
           |  ^""".stripMargin.lf2nl,
      )(term(" '$x' ")),
    )
  }

  locally {
    implicit val dialect = dialects.Scala211.unquoteTerm(multiline = true)

    test("multi-line disallow do normal escaping")(assertTree(term("\\n"))(tpostfix("\\", "n")))

    test("multi-line allow unicode escaping")(assertTree(term("\\u0061"))(tname("a")))

    test("multi-line allow line breaks")(
      assertTree(term("foo + \n bar"))(tinfix(tname("foo"), "+", tname("bar"))),
    )

    test("multi-line allow double quotes")(assertTree(term("\"a\""))(str("a")))

    test("multi-line disallow single-line unquote")(
      interceptMessage[ParseException](
        """|<input>:2: error: can't unquote into string literals
           |" $x "
           |  ^""".stripMargin.lf2nl,
      )(term(
        """|
           |" $x "
           |""".stripMargin,
      )),
    )

    test("multi-line disallow multi-line unquote")(
      interceptMessage[ParseException](
        """|<input>:2: error: can't unquote into multi-line string literals
           |QQQ $x QQQ
           |    ^""".stripMargin.tq().lf2nl,
      )(term(
        """|
           |QQQ $x QQQ
           |""".stripMargin.tq(),
      )),
    )
  }

  locally {
    implicit val dialect = dialects.Scala3.unquoteTerm(multiline = true)

    test("unquote colon, lambda on the same line")(assertTree(term("$f: y => y"))(
      tapply(Term.Quasi(0, tname("f")), blk(tfunc(tparam("y"))(tname("y")))),
    ))

    test("refinement: type alias, unquote colon, declaration on the next line") {
      val code =
        """|type T = $e:
           |  def f: Int
           |""".stripMargin
      val tree = Defn.Type(
        Nil,
        pname("T"),
        Nil,
        Type.Refine(Some(Type.Quasi(0, tname("e"))), List(Decl.Def(Nil, tname("f"), Nil, pname("Int")))),
        noBounds,
      )
      assertTree(stat(code))(tree)
    }

    test("case guard, unquote colon, name on the next line") {
      val code =
        """|x match {
           |  case y if $p:
           |      z
           |    => 1
           |}
           |""".stripMargin
      val guard = tapply(Term.Quasi(0, tname("p")), blk(tname("z")))
      assertTree(term(code))(tmatch(tname("x"), Case(patvar("y"), Some(guard), int(1))))
    }

    test("case guard, name, colon at line end, case arrow on the argument's line, unquote before the colon") {
      val code =
        """|def f = x match
           |  case y if $p:
           |    Boolean => 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        Nil,
        None,
        tmatch(
          tname("x"),
          Case(patvar("y"), Some(tapply(Term.Quasi(0, tname("p")), blk(tname("Boolean")))), int(1)),
        ),
      ))
    }

    test("case guard, name, colon at line end, case arrow on the argument's line, unquote in the argument") {
      val code =
        """|def f = x match
           |  case y if p:
           |    $b => 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        Nil,
        None,
        tmatch(
          tname("x"),
          Case(patvar("y"), Some(tapply(tname("p"), blk(Stat.Quasi(0, tname("b"))))), int(1)),
        ),
      ))
    }

    test("case guard after a typed pattern, colon at line end, case arrow at a smaller indent, unquote before the colon") {
      val code =
        """|def f(x: Any) = x match
           |  case s: String if $g:
           |    s.length > 4
           |  => s
           |  case x => x.toString
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(tparam("x", pname("Any"))))),
        None,
        tmatch(
          tname("x"),
          Case(
            Pat.Typed(patvar("s"), pname("String")),
            Some(tapply(Term.Quasi(0, tname("g")), blk(tinfix(tselect("s", "length"), ">", int(4))))),
            tname("s"),
          ),
          Case(patvar("x"), None, tselect("x", "toString")),
        ),
      ))
    }

    test("case guard after a typed pattern, colon at line end, case arrow at a smaller indent, unquote in the argument") {
      val code =
        """|def f(x: Any) = x match
           |  case s: String if g:
           |    $s.length > 4
           |  => s
           |  case x => x.toString
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(tparam("x", pname("Any"))))),
        None,
        tmatch(
          tname("x"),
          Case(
            Pat.Typed(patvar("s"), pname("String")),
            Some(
              tapply(tname("g"), blk(tinfix(tselect(Term.Quasi(0, tname("s")), "length"), ">", int(4)))),
            ),
            tname("s"),
          ),
          Case(patvar("x"), None, tselect("x", "toString")),
        ),
      ))
    }

    test("case guard, no indents in match, colon lambda, case arrow on a line of its own, unquote before the colon") {
      val code =
        """|a match
           |case n
           |if $foo: b =>
           |  true
           |=>
           |  2
           |""".stripMargin
      assertTree(stat(code))(tmatch(
        tname("a"),
        Case(
          patvar("n"),
          Some(tapply(Term.Quasi(0, tname("foo")), blk(tfunc(tparam("b"))(bool(true))))),
          int(2),
        ),
      ))
    }

    test("case guard, no indents in match, colon lambda, case arrow on a line of its own, unquote in the argument") {
      val code =
        """|a match
           |case n
           |if foo: b =>
           |  $t
           |=>
           |  2
           |""".stripMargin
      assertTree(stat(code))(tmatch(
        tname("a"),
        Case(
          patvar("n"),
          Some(tapply(tname("foo"), blk(tfunc(tparam("b"))(blk(Stat.Quasi(0, tname("t"))))))),
          int(2),
        ),
      ))
    }

    test("case guard, infix operand, colon lambda, case arrow on the body's line, unquote before the colon") {
      val code =
        """|def f = x match
           |  case y if a && xs.$m: x =>
           |    x => 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        Nil,
        None,
        tmatch(
          tname("x"),
          Case(
            patvar("y"),
            Some(tinfix(
              tname("a"),
              "&&",
              tapply(
                Term.Select(tname("xs"), Term.Name.Quasi(0, tname("m"))),
                blk(tfunc(tparam("x"))(tname("x"))),
              ),
            )),
            int(1),
          ),
        ),
      ))
    }

    test("case guard, infix operand, colon lambda, case arrow on the body's line, unquote in the argument") {
      val code =
        """|def f = x match
           |  case y if a && xs.map: x =>
           |    $b => 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        Nil,
        None,
        tmatch(
          tname("x"),
          Case(
            patvar("y"),
            Some(tinfix(
              tname("a"),
              "&&",
              tapply(tselect("xs", "map"), blk(tfunc(tparam("x"))(blk(Stat.Quasi(0, tname("b")))))),
            )),
            int(1),
          ),
        ),
      ))
    }

    test("case guard, colon lambda, case arrow at a smaller indent, unquote before the colon") {
      val code =
        """|def f = x match
           |  case y if xs.$m: z =>
           |    z
           |  => 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        Nil,
        None,
        tmatch(
          tname("x"),
          Case(
            patvar("y"),
            Some(tapply(
              Term.Select(tname("xs"), Term.Name.Quasi(0, tname("m"))),
              blk(tfunc(tparam("z"))(tname("z"))),
            )),
            int(1),
          ),
        ),
      ))
    }

    test("case guard, colon lambda, case arrow at a smaller indent, unquote in the argument") {
      val code =
        """|def f = x match
           |  case y if xs.exists: z =>
           |    $b
           |  => 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        Nil,
        None,
        tmatch(
          tname("x"),
          Case(
            patvar("y"),
            Some(tapply(tselect("xs", "exists"), blk(tfunc(tparam("z"))(blk(Stat.Quasi(0, tname("b"))))))),
            int(1),
          ),
        ),
      ))
    }

    test("case guard after if at line end, colon lambda, case arrow at the case's indent, unquote before the colon") {
      val code =
        """|def f = x match
           |  case y if
           |      xs.$m: z =>
           |        z
           |  => 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        Nil,
        None,
        tmatch(
          tname("x"),
          Case(
            patvar("y"),
            Some(tapply(
              Term.Select(tname("xs"), Term.Name.Quasi(0, tname("m"))),
              blk(tfunc(tparam("z"))(tname("z"))),
            )),
            int(1),
          ),
        ),
      ))
    }

    test("case guard after if at line end, colon lambda, case arrow at the case's indent, unquote in the argument") {
      val code =
        """|def f = x match
           |  case y if
           |      xs.exists: z =>
           |        $b
           |  => 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        Nil,
        None,
        tmatch(
          tname("x"),
          Case(
            patvar("y"),
            Some(tapply(tselect("xs", "exists"), blk(tfunc(tparam("z"))(blk(Stat.Quasi(0, tname("b"))))))),
            int(1),
          ),
        ),
      ))
    }

    test("unquote, colon at line end, name on the next line") {
      val code =
        """|$f:
           |  y
           |""".stripMargin
      assertTree(stat(code))(tapply(Term.Quasi(0, tname("f")), blk(tname("y"))))
    }

    test("unquote, colon at line end, unquote on the next line") {
      val code =
        """|$f:
           |  $y
           |""".stripMargin
      assertTree(stat(code))(tapply(Term.Quasi(0, tname("f")), blk(Stat.Quasi(0, tname("y")))))
    }

    test("unquote, colon at line end, two statements") {
      val code =
        """|{
           |  $f:
           |    y
           |    z
           |}
           |""".stripMargin
      assertTree(term(code))(blk(tapply(Term.Quasi(0, tname("f")), blk(tname("y"), tname("z")))))
    }

    test("unquote, colon at line end, select after the argument") {
      val code =
        """|$f:
           |  y
           |.g
           |""".stripMargin
      assertTree(stat(code))(tselect(tapply(Term.Quasi(0, tname("f")), blk(tname("y"))), "g"))
    }

    test("unquote, colon at line end, case on the next line") {
      val code =
        """|$f:
           |  case 1 => 2
           |""".stripMargin
      val pf = Term.PartialFunction(List(Case(int(1), None, int(2))))
      assertTree(stat(code))(tapply(Term.Quasi(0, tname("f")), pf))
    }

    test("unquote as a method, colon at line end, name on the next line") {
      val code =
        """|xs.$m:
           |  y
           |""".stripMargin
      val fun = Term.Select(tname("xs"), Term.Name.Quasi(0, tname("m")))
      assertTree(stat(code))(tapply(fun, blk(tname("y"))))
    }

    test("unquote as an infix operator, colon at line end, name on the next line") {
      val code =
        """|a $m:
           |  y
           |""".stripMargin
      val op = Term.Name.Quasi(0, tname("m"))
      assertTree(stat(code))(tinfix(tname("a"), op, blk(tname("y"))))
    }

    test("unquote as an infix operand, colon at line end, name on the next line") {
      val code =
        """|a + $f:
           |  y
           |""".stripMargin
      val infix = tinfix(tname("a"), "+", tapply(Term.Quasi(0, tname("f")), blk(tname("y"))))
      assertTree(stat(code))(infix)
    }

    test("unquote as a macro splice, colon at line end, name on the next line") {
      val code =
        """|'{
           |  $$$f:
           |    y
           |}
           |""".stripMargin
      val splice = Term.SplicedMacroExpr(Term.Name.Quasi(0, tname("f")))
      assertTree(stat(code))(Term.QuotedMacroExpr(blk(tapply(splice, blk(tname("y"))))))
    }

    test("argument, unquote, colon at line end, name on the next line") {
      val code =
        """|g($f:
           |  y)
           |""".stripMargin
      assertTree(stat(code))(tapply(tname("g"), tapply(Term.Quasi(0, tname("f")), blk(tname("y")))))
    }

    test("if condition, unquote, colon at line end, name on the next line") {
      val code =
        """|if $f:
           |    y
           |  then 1 else 2
           |""".stripMargin
      val cond = tapply(Term.Quasi(0, tname("f")), blk(tname("y")))
      assertTree(stat(code))(Term.If(cond, int(1), int(2), Nil))
    }

    test("template, unquote, colon at line end, name on the next line") {
      val code =
        """|class A:
           |  $f:
           |    y
           |""".stripMargin
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(tapply(Term.Quasi(0, tname("f")), blk(tname("y"))))))
    }

    test("unquote, colon, case on the same line") {
      val code = "$f: case 1 => 2"
      val pf = Term.PartialFunction(List(Case(int(1), None, int(2))))
      assertTree(stat(code))(tapply(Term.Quasi(0, tname("f")), pf))
    }

    test("unquote as a method, colon, lambda on the same line, select on the next line") {
      val code =
        """|xs.$m: x => x
           |  .b
           |""".stripMargin
      val fun = Term.Select(tname("xs"), Term.Name.Quasi(0, tname("m")))
      assertTree(stat(code))(tselect(tapply(fun, blk(tfunc(tparam("x"))(tname("x")))), "b"))
    }

    test("argument, unquote, colon, function type on the same line")(
      assertTree(stat("g($f: A => B)"))(tapply(
        tname("g"),
        Term.Ascribe(
          Term.Quasi(0, tname("f")),
          Type.Function(Type.FuncParamClause(List(pname("A"))), pname("B")),
        ),
      )),
    )

    test("val, unquote, colon at line end, type on the next line") {
      val code =
        """|val $x:
           |  Int = 1
           |""".stripMargin
      val pat = Pat.Quasi(0, tname("x"))
      assertTree(stat(code))(Defn.Val(Nil, List(pat), Some(pname("Int")), int(1)))
    }

    test("parameter of a method, unquote, colon at line end, type on the next line") {
      val code =
        """|def f($x:
           |  Int) = 1
           |""".stripMargin
      val param = Term.Param(Nil, Name.Quasi(0, tname("x")), Some(pname("Int")), None)
      assertTree(stat(code))(Defn.Def(Nil, tname("f"), List(pcg(tpc(param))), None, int(1)))
    }

    test("term parameter alone, unquote, colon at line end, type on the next line") {
      val code =
        """|$x:
           |  Int""".stripMargin
      assertTree(
        parseRule(code, Parse.parseTermParam),
      )(Term.Param(Nil, Name.Quasi(0, tname("x")), Some(pname("Int")), None))
    }

    test("type parameter alone, unquote, colon at line end, context bound on the next line") {
      val code =
        """|$T:
           |  C""".stripMargin
      val bounds = Type.Bounds(None, None, List(pname("C")), Nil)
      assertTree(
        parseRule(code, Parse.parseTypeParam),
      )(Type.Param(Nil, Name.Quasi(0, tname("T")), Nil, bounds))
    }

    test("pattern alone, unquote, colon at line end, type on the next line") {
      val code =
        """|$x:
           |  T""".stripMargin
      assertTree(parseRule(code, Parse.parsePat))(Pat.Typed(Pat.Quasi(0, tname("x")), pname("T")))
    }

    test("self type alone, unquote, colon at line end, type on the next line") {
      val code =
        """|$x:
           |  T""".stripMargin
      assertTree(parseRule(code, Parse.parseSelf))(Self(Name.Quasi(0, tname("x")), Some(pname("T"))))
    }

    test("catch case on the same line, unquote, operator at line end") {
      val code =
        """|{
           |  try a catch case e => $x +
           |    b
           |}
           |""".stripMargin
      val body = tinfix(Term.Quasi(0, tname("x")), "+", tname("b"))
      assertTree(term(code))(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None)))
    }

    test("catch case on the same line, unquote as an operator at line end") {
      val code =
        """|{
           |  try a catch case e => x $op
           |    b
           |}
           |""".stripMargin
      val body = tinfix(tname("x"), Term.Name.Quasi(0, tname("op")), tname("b"))
      assertTree(term(code))(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None)))
    }

    test("catch case on the same line, unquote at line end") {
      val code =
        """|{
           |  try a catch case e => $x
           |    b
           |}
           |""".stripMargin
      val body = Term.Quasi(0, tname("x"))
      assertTree(
        term(code),
      )(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None), tname("b")))
    }

    test("nested if, unquote, operator at line end, else") {
      val code =
        """|if a then
           |  if b then $x &&
           |    y
           |  else c
           |else d
           |""".stripMargin
      val inner = Term
        .If(tname("b"), tinfix(Term.Quasi(0, tname("x")), "&&", tname("y")), tname("c"), Nil)
      assertTree(stat(code))(Term.If(tname("a"), inner, tname("d"), Nil))
    }

    test("if, unquote as an operator after the parentheses, then") {
      val code = "if (a) $op b then c"
      val cond = tinfix(tname("a"), Term.Name.Quasi(0, tname("op")), tname("b"))
      assertTree(stat(code))(Term.If(cond, tname("c"), lit(), Nil))
    }

    test("while, unquote as an operator after the parentheses, do") {
      val code = "while (a) $op b do c"
      val cond = tinfix(tname("a"), Term.Name.Quasi(0, tname("op")), tname("b"))
      assertTree(stat(code))(Term.While(cond, tname("c")))
    }

    test("if, unquote as the body after the parentheses, else")(assertTree(stat("if (a) $b else c"))(
      Term.If(tname("a"), Term.Quasi(0, tname("b")), tname("c"), Nil),
    ))

    test("term parameter alone, annotation, unquote, colon at line end, type on the next line") {
      val code =
        """|@a $x:
           |  Int""".stripMargin
      assertTree(
        parseRule(code, Parse.parseTermParam),
      )(Term.Param(List(Mod.Annot(init("a"))), Name.Quasi(0, tname("x")), Some(pname("Int")), None))
    }

    test("type parameter alone, upper bound, unquote, colon at line end, context bound") {
      val code =
        """|T <: $A:
           |  C""".stripMargin
      val bounds = Type.Bounds(None, Some(Type.Quasi(0, tname("A"))), List(pname("C")), Nil)
      assertTree(parseRule(code, Parse.parseTypeParam))(Type.Param(Nil, pname("T"), Nil, bounds))
    }

    test("pattern alone, extractor, unquote, colon at line end, type on the next line") {
      val code =
        """|A($x:
           |  T)""".stripMargin
      assertTree(
        parseRule(code, Parse.parsePat),
      )(Pat.Extract(tname("A"), List(Pat.Typed(Pat.Quasi(0, tname("x")), pname("T")))))
    }

    test("type member, unquote, colon at line end, context bound on the next line") {
      val code =
        """|type $T:
           |  C
           |""".stripMargin
      val bounds = Type.Bounds(None, None, List(pname("C")), Nil)
      assertTree(stat(code))(Decl.Type(Nil, Type.Name.Quasi(0, tname("T")), Nil, bounds))
    }

    test("nested extractor pattern, unquote, colon at line end, type on the next line") {
      val code =
        """|x match { case A(B($x:
           |  T)) => b }
           |""".stripMargin
      val typed = Pat.Typed(Pat.Quasi(0, tname("x")), pname("T"))
      val pat = Pat.Extract(tname("A"), List(Pat.Extract(tname("B"), List(typed))))
      assertTree(stat(code))(tmatch(tname("x"), Case(pat, None, tname("b"))))
    }

    test("nested pattern of a val, unquote, colon at line end, type on the next line") {
      val code =
        """|val (a, ($x:
           |  T)) = 1
           |""".stripMargin
      val typed = Pat.Typed(Pat.Quasi(0, tname("x")), pname("T"))
      val pat = Pat.Tuple(List(patvar("a"), typed))
      assertTree(stat(code))(Defn.Val(Nil, List(pat), None, int(1)))
    }

    test("generator pattern, unquote, colon at line end, type on the next line") {
      val code =
        """|for { case $x:
           |  T <- y } yield x
           |""".stripMargin
      val typed = Pat.Typed(Pat.Quasi(0, tname("x")), pname("T"))
      val enums = List(Enumerator.CaseGenerator(typed, tname("y")))
      assertTree(stat(code))(Term.ForYield(enums, tname("x")))
    }

    test("enum case parameter, unquote, colon at line end, type on the next line") {
      val code =
        """|enum E {
           |  case A($x:
           |    Int)
           |}
           |""".stripMargin
      val param = Term.Param(Nil, Name.Quasi(0, tname("x")), Some(pname("Int")), None)
      val enumCase = Defn.EnumCase(Nil, tname("A"), Nil, ctorp(param), Nil)
      assertTree(stat(code))(Defn.Enum(Nil, pname("E"), Nil, ctor, tpl(enumCase)))
    }

    test("lambda parameter, unquote, colon at line end, type on the next line") {
      val code =
        """|($x: Int, $y:
           |  Int) => b
           |""".stripMargin
      def param(name: String) = Term
        .Param(Nil, Term.Name.Quasi(0, tname(name)), Some(pname("Int")), None)
      assertTree(stat(code))(tfunc(param("x"), param("y"))(tname("b")))
    }

    test("given parameter in a case body, unquote, colon at line end, type on the next line") {
      val code =
        """|x match
           |  case 1 => given foo(using $y:
           |    Int): A = 1
           |""".stripMargin
      val param = Term.Param(List(Mod.Using()), Name.Quasi(0, tname("y")), Some(pname("Int")), None)
      val alias = Defn.GivenAlias(
        Nil,
        tname("foo"),
        List(pcg(Term.ParamClause(List(param), Some(Mod.Using())))),
        pname("A"),
        int(1),
      )
      assertTree(stat(code))(tmatch(tname("x"), Case(int(1), None, blk(alias))))
    }

    test("type member, unquote of statements after a colon at line end") {
      val code =
        """|type T = A:
           |  ..$stats
           |""".stripMargin
      val refine = Type
        .Refine(Some(pname("A")), Stat.Block.Quasi(0, Stat.Block.Quasi(0, tname("stats"))))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("type member, name, colon at line end, var on the next line") {
      val code =
        """|type T = A:
           |  var x: Int
           |""".stripMargin
      val decl = Decl.Var(Nil, List(patvar("x")), pname("Int"))
      val refine = Type.Refine(Some(pname("A")), List(decl))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("val parameter alone, default value, name, colon at line end, name on the next line") {
      val code =
        """|val x: Int = f:
           |  y""".stripMargin
      val default = tapply(tname("f"), blk(tname("y")))
      assertTree(
        parseRule(code, Parse.parseTermParam),
      )(Term.Param(List(Mod.ValParam()), tname("x"), Some(pname("Int")), Some(default)))
    }

    test("term parameter alone, unquote, refinement on the next line") {
      val code =
        """|$x: A:
           |  def f: Int""".stripMargin
      val decl = Decl.Def(Nil, tname("f"), Nil, pname("Int"))
      val tpe = Type.Refine(Some(pname("A")), List(decl))
      assertTree(
        parseRule(code, Parse.parseTermParam),
      )(Term.Param(Nil, Name.Quasi(0, tname("x")), Some(tpe), None))
    }

    test("template, unquote, colon at line end, type and arrow on the next line") {
      val code =
        """|class A:
           |  $s:
           |    T =>
           |  a
           |""".stripMargin
      val self = Self(Name.Quasi(0, tname("s")), Some(pname("T")))
      val body = Template.Body(Some(self), List(tname("a")))
      assertTree(stat(code))(Defn.Class(Nil, pname("A"), Nil, ctor, Template(None, Nil, body, Nil)))
    }

    test("catch case on the same line, for in braces on the next line, unquote at line end") {
      val code =
        """|{
           |  try a
           |  catch case e =>
           |    for { x <- xs } $body
           |  b
           |}
           |""".stripMargin
      val enums = List(Enumerator.Generator(patvar("x"), tname("xs")))
      val body = Term.For(enums, Term.Quasi(0, tname("body")))
      assertTree(
        term(code),
      )(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None), tname("b")))
    }

    test("catch case on the same line, for in braces, unquote at line end") {
      val code =
        """|{
           |  try a catch case e => for { x <- xs } $body
           |  b
           |}
           |""".stripMargin
      val enums = List(Enumerator.Generator(patvar("x"), tname("xs")))
      val body = Term.For(enums, Term.Quasi(0, tname("body")))
      assertTree(
        term(code),
      )(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None), tname("b")))
    }

    test("argument, unquote as a method, colon at line end, name on the next line") {
      val code =
        """|g(xs.$m:
           |  y)
           |""".stripMargin
      val fun = Term.Select(tname("xs"), Term.Name.Quasi(0, tname("m")))
      assertTree(stat(code))(tapply(tname("g"), tapply(fun, blk(tname("y")))))
    }

    test("argument, lambda body, unquote, colon at line end, name on the next line") {
      val code =
        """|g(x => $f:
           |  y)
           |""".stripMargin
      val body = tapply(Term.Quasi(0, tname("f")), blk(tname("y")))
      assertTree(stat(code))(tapply(tname("g"), tfunc(tparam("x"))(body)))
    }

    test("type member, unquote after equals, unquote of statements after a colon at line end") {
      val code =
        """|type T = $A:
           |  ..$stats
           |""".stripMargin
      val refine = Type.Refine(
        Some(Type.Quasi(0, tname("A"))),
        Stat.Block.Quasi(0, Stat.Block.Quasi(0, tname("stats"))),
      )
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("pattern bound to a name, unquote, colon at line end, type on the next line") {
      val code =
        """|for { case a @ $x:
           |  T <- y } yield a
           |""".stripMargin
      val typed = Pat.Typed(Pat.Bind(patvar("a"), Pat.Quasi(0, tname("x"))), pname("T"))
      val enums = List(Enumerator.CaseGenerator(typed, tname("y")))
      assertTree(stat(code))(Term.ForYield(enums, tname("a")))
    }

    test("unquote, colon at line end, lambda with an indented body, select at its column") {
      val code =
        """|$f:
           |  x =>
           |    y
           |  .b
           |""".stripMargin
      val fun = tapply(Term.Quasi(0, tname("f")), blk(tfunc(tparam("x"))(tname("y"))))
      assertTree(stat(code))(tselect(fun, "b"))
    }

    test("unquote, colon at line end, one-line lambda, select on the next line") {
      val code =
        """|xs.$m:
           |    x => x
           |  .b
           |""".stripMargin
      val fun = Term.Select(tname("xs"), Term.Name.Quasi(0, tname("m")))
      assertTree(stat(code))(tselect(tapply(fun, blk(tfunc(tparam("x"))(tname("x")))), "b"))
    }

    test("lambda block in parentheses, val, unquote, colon at line end, name on the next line") {
      val code =
        """|xs.foreach(x =>
           |  val a = $f:
           |    y
           |  g(a))
           |""".stripMargin
      val defn = Defn
        .Val(Nil, List(patvar("a")), None, tapply(Term.Quasi(0, tname("f")), blk(tname("y"))))
      val body = blk(defn, tapply(tname("g"), tname("a")))
      assertTree(stat(code))(tapply(tselect("xs", "foreach"), tfunc(tparam("x"))(body)))
    }

    test("generator, unquote after a leading dot, colon at line end, name on the next line") {
      val code =
        """|for {
           |  a <- xs
           |    .$m:
           |      y
           |} yield a
           |""".stripMargin
      val fun = Term.Select(tname("xs"), Term.Name.Quasi(0, tname("m")))
      val enums = List(Enumerator.Generator(patvar("a"), tapply(fun, blk(tname("y")))))
      assertTree(stat(code))(Term.ForYield(enums, tname("a")))
    }

    test("catch case on the same line, block, unquote as an operator at line end") {
      val code =
        """|{
           |  try a catch case e => { x } $op
           |    b
           |}
           |""".stripMargin
      val body = tinfix(blk(tname("x")), Term.Name.Quasi(0, tname("op")), tname("b"))
      assertTree(term(code))(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None)))
    }

    test("catch case on the same line, end marker with an unquote") {
      val code =
        """|{
           |  try a catch case e =>
           |    def $f = 1
           |    end $f
           |  b
           |}
           |""".stripMargin
      val defn = Defn.Def(Nil, Term.Name.Quasi(0, tname("f")), Nil, None, int(1))
      val body = blk(defn, Term.EndMarker(Term.Name.Quasi(0, tname("f"))))
      assertTree(
        term(code),
      )(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None), tname("b")))
    }

    test("argument as an infix operand, unquote, colon at line end, name on the next line") {
      val code =
        """|g(a + $f:
           |  y)
           |""".stripMargin
      val infix = tinfix(tname("a"), "+", tapply(Term.Quasi(0, tname("f")), blk(tname("y"))))
      assertTree(stat(code))(tapply(tname("g"), infix))
    }

    test("named argument, unquote, colon at line end, name on the next line") {
      val code =
        """|g(a = $f:
           |  y)
           |""".stripMargin
      val arg = Term.Assign(tname("a"), tapply(Term.Quasi(0, tname("f")), blk(tname("y"))))
      assertTree(stat(code))(tapply(tname("g"), arg))
    }

    test("argument in a default value, unquote, colon at line end, name on the next line") {
      val code =
        """|def f(x: Int = g($f:
           |  y)) = 1
           |""".stripMargin
      val default = tapply(tname("g"), tapply(Term.Quasi(0, tname("f")), blk(tname("y"))))
      val param = Term.Param(Nil, tname("x"), Some(pname("Int")), Some(default))
      assertTree(stat(code))(Defn.Def(Nil, tname("f"), List(pcg(tpc(param))), None, int(1)))
    }

    test("term parameter alone, default value, unquote, colon at line end, name on the next line") {
      val code =
        """|x: Int = $f:
           |  y""".stripMargin
      val default = tapply(Term.Quasi(0, tname("f")), blk(tname("y")))
      assertTree(
        parseRule(code, Parse.parseTermParam),
      )(Term.Param(Nil, tname("x"), Some(pname("Int")), Some(default)))
    }

    test("argument in a guard, unquote, colon at line end, name on the next line") {
      val code =
        """|x match { case a if g($f:
           |  y) => b }
           |""".stripMargin
      val guard = tapply(tname("g"), tapply(Term.Quasi(0, tname("f")), blk(tname("y"))))
      assertTree(stat(code))(tmatch(tname("x"), Case(patvar("a"), Some(guard), tname("b"))))
    }

    test("enum case, argument of a parent, unquote, colon at line end, name on the next line") {
      val code =
        """|enum E:
           |  case A extends E($f:
           |    y)
           |""".stripMargin
      val arg = tapply(Term.Quasi(0, tname("f")), blk(tname("y")))
      val enumCase = Defn.EnumCase(Nil, tname("A"), Nil, ctor, List(init("E", List(arg))))
      assertTree(stat(code))(Defn.Enum(Nil, pname("E"), Nil, ctor, tpl(enumCase)))
    }

    test("argument of an assigned call, unquote, colon at line end, name on the next line") {
      val code =
        """|a($f:
           |  y) = 3
           |""".stripMargin
      val fun = tapply(tname("a"), Term.Ascribe(Term.Quasi(0, tname("f")), pname("y")))
      assertTree(stat(code))(Term.Assign(fun, int(3)))
    }

    test("generator, tuple pattern, unquote, colon at line end, type on the next line") {
      val code =
        """|for { (a, $x:
           |  T) <- y } yield a
           |""".stripMargin
      val pat = Pat.Tuple(List(patvar("a"), Pat.Typed(Pat.Quasi(0, tname("x")), pname("T"))))
      assertTree(stat(code))(Term.ForYield(List(Enumerator.Generator(pat, tname("y"))), tname("a")))
    }

    test("generator, pattern bound to a name, unquote, colon at line end, type on the next line") {
      val code =
        """|for {
           |  a <- b
           |  c @ $x:
           |    T <- y
           |} yield a
           |""".stripMargin
      val typed = Pat.Typed(Pat.Bind(patvar("c"), Pat.Quasi(0, tname("x"))), pname("T"))
      val enums =
        List(Enumerator.Generator(patvar("a"), tname("b")), Enumerator.Generator(typed, tname("y")))
      assertTree(stat(code))(Term.ForYield(enums, tname("a")))
    }

    test("enumerator alone, pattern bound to a name, unquote, colon at line end") {
      val code =
        """|a @ $x:
           |  T <- y""".stripMargin
      val typed = Pat.Typed(Pat.Bind(patvar("a"), Pat.Quasi(0, tname("x"))), pname("T"))
      assertTree(parseRule(code, Parse.parseEnumerator))(Enumerator.Generator(typed, tname("y")))
    }

    test("given, parameters on their own line, unquote, colon at line end, type on the next line") {
      val code =
        """|given foo
           |  (using $x:
           |    Int): A = 1
           |""".stripMargin
      val param = Term.Param(List(Mod.Using()), Name.Quasi(0, tname("x")), Some(pname("Int")), None)
      val params = List(pcg(Term.ParamClause(List(param), Some(Mod.Using()))))
      assertTree(stat(code))(Defn.GivenAlias(Nil, tname("foo"), params, pname("A"), int(1)))
    }

    test("implicit lambda parameter, unquote, colon at line end, type on the next line") {
      val code =
        """|g(implicit $x:
           |  T => b)
           |""".stripMargin
      val param = Term
        .Param(List(Mod.Implicit()), Term.Name.Quasi(0, tname("x")), Some(pname("T")), None)
      assertTree(stat(code))(tapply(tname("g"), tfunc(param)(tname("b"))))
    }

    test("type member, upper bound, unquote, colon at line end, var on the next line") {
      val code =
        """|type T <: $A:
           |  var x: Int
           |""".stripMargin
      val decl = Decl.Var(Nil, List(patvar("x")), pname("Int"))
      val refine = Type.Refine(Some(Type.Quasi(0, tname("A"))), List(decl))
      assertTree(stat(code))(Decl.Type(Nil, pname("T"), Nil, hiBound(refine)))
    }

    test("template alone, unquote, colon at line end, type and arrow on the next line") {
      val code =
        """|{
           |  $s:
           |    T =>
           |  a
           |}""".stripMargin
      val self = Self(Name.Quasi(0, tname("s")), Some(pname("T")))
      val body = Template.Body(Some(self), List(tname("a")))
      assertTree(parseRule(code, Parse.parseTemplate))(Template(None, Nil, body, Nil))
    }

    test("generator in braces, unquote, colon at line end, type on the next line") {
      val code =
        """|for {
           |  $x:
           |    T <- y
           |} yield x
           |""".stripMargin
      assertTree(stat(code))(Term.ForYield(
        Term.EnumeratorsBlock(List(
          Enumerator.Generator(Pat.Typed(Pat.Quasi(0, tname("x")), pname("T")), tname("y")),
        )),
        tname("x"),
      ))
    }

    test("second generator in braces, unquote, colon at line end, type on the next line") {
      val code =
        """|for {
           |  a <- b
           |  $x:
           |    T <- y
           |} yield a
           |""".stripMargin
      assertTree(stat(code))(Term.ForYield(
        Term.EnumeratorsBlock(List(
          Enumerator.Generator(patvar("a"), tname("b")),
          Enumerator.Generator(Pat.Typed(Pat.Quasi(0, tname("x")), pname("T")), tname("y")),
        )),
        tname("a"),
      ))
    }

    test("indented generator, unquote, colon at line end, type on the next line") {
      val code =
        """|for
           |  $x:
           |    T <- y
           |yield x
           |""".stripMargin
      assertTree(stat(code))(Term.ForYield(
        Term.EnumeratorsBlock(List(
          Enumerator.Generator(Pat.Typed(Pat.Quasi(0, tname("x")), pname("T")), tname("y")),
        )),
        tname("x"),
      ))
    }

    test("enumerator alone, unquote, colon at line end, type on the next line") {
      val code =
        """|$x:
           |  T <- y""".stripMargin
      assertTree(
        parseRule(code, Parse.parseEnumerator),
      )(Enumerator.Generator(Pat.Typed(Pat.Quasi(0, tname("x")), pname("T")), tname("y")))
    }

    test("class parameter, unquote, colon at line end, type on the next line") {
      val code =
        """|class A($x:
           |  Int)
           |""".stripMargin
      val param = Term.Param(Nil, Name.Quasi(0, tname("x")), Some(pname("Int")), None)
      assertTree(stat(code))(Defn.Class(Nil, pname("A"), Nil, ctorp(param), tplNoBody()))
    }

    test("second class parameter, unquote, colon at line end, type on the next line") {
      val code =
        """|class A(a: Int, $x:
           |  Int)
           |""".stripMargin
      val param = Term.Param(Nil, Name.Quasi(0, tname("x")), Some(pname("Int")), None)
      val ctor = ctorp(tparam("a", pname("Int")), param)
      assertTree(stat(code))(Defn.Class(Nil, pname("A"), Nil, ctor, tplNoBody()))
    }

    test("using class parameter, unquote, colon at line end, type on the next line") {
      val code =
        """|class A(using $x:
           |  Int)
           |""".stripMargin
      val param = Term.Param(List(Mod.Using()), Name.Quasi(0, tname("x")), Some(pname("Int")), None)
      assertTree(stat(code))(Defn.Class(Nil, pname("A"), Nil, ctorp(Mod.Using(), param), tplNoBody()))
    }

    test("trait parameter, unquote, colon at line end, type on the next line") {
      val code =
        """|trait T($x:
           |  Int)
           |""".stripMargin
      val param = Term.Param(Nil, Name.Quasi(0, tname("x")), Some(pname("Int")), None)
      assertTree(stat(code))(Defn.Trait(Nil, pname("T"), Nil, ctorp(param), tplNoBody()))
    }

    test("extension parameter, unquote, colon at line end, type on the next line") {
      val code =
        """|extension ($x:
           |  Int) def f = x
           |""".stripMargin
      val param = Term.Param(Nil, Name.Quasi(0, tname("x")), Some(pname("Int")), None)
      val defn = Defn.Def(Nil, tname("f"), Nil, Nil, None, tname("x"))
      assertTree(stat(code))(Defn.ExtensionGroup(Nil, List(List(param)), defn))
    }

    test("class type parameter, unquote, colon at line end, context bound on the next line") {
      val code =
        """|class A[$T:
           |  Ordering]
           |""".stripMargin
      val bounds = Type.Bounds(None, None, List(pname("Ordering")), Nil)
      val tparams = List(Type.Param(Nil, Name.Quasi(0, tname("T")), Nil, bounds))
      assertTree(stat(code))(Defn.Class(Nil, pname("A"), tparams, ctor, tplNoBody()))
    }

    test("extension type parameter, unquote, colon at line end, context bound on the next line") {
      val code =
        """|extension [$T:
           |  Ordering](x: T) def f = x
           |""".stripMargin
      val bounds = Type.Bounds(None, None, List(pname("Ordering")), Nil)
      val tparams = List(Type.Param(Nil, Name.Quasi(0, tname("T")), Nil, bounds))
      val defn = Defn.Def(Nil, tname("f"), Nil, Nil, None, tname("x"))
      assertTree(stat(code))(Defn.ExtensionGroup(tparams, List(List(tparam("x", pname("T")))), defn))
    }

    test("colon lambda, unquote as its parameter") {
      val code = "xs.map: $x => x"
      assertTree(stat(code))(tapply(
        Term.Select(tname("xs"), tname("map")),
        blk(tfunc(Term.Param.Quasi(0, tname("x")))(tname("x"))),
      ))
    }

    test("colon lambda, unquote as its parameter, body on the next line") {
      val code =
        """|xs.map: $x =>
           |  x
           |""".stripMargin
      assertTree(stat(code))(tapply(
        Term.Select(tname("xs"), tname("map")),
        blk(tfunc(Term.Param.Quasi(0, tname("x")))(tname("x"))),
      ))
    }

    test("colon lambda of an infix, unquote as its parameter") {
      val code = "xs map: $x => x"
      assertTree(
        stat(code),
      )(tinfix(tname("xs"), tname("map"), blk(tfunc(Term.Param.Quasi(0, tname("x")))(tname("x")))))
    }

    test("colon lambda after an unquote, unquote as its parameter and its body") {
      val code = "$f: $t => $r"
      assertTree(stat(code))(tapply(
        Term.Quasi(0, tname("f")),
        blk(tfunc(Term.Param.Quasi(0, tname("t")))(Term.Quasi(0, tname("r")))),
      ))
    }

    test("colon context lambda, unquote as its parameter") {
      val code = "xs.map: $x ?=> x"
      assertTree(stat(code))(tapply(
        Term.Select(tname("xs"), tname("map")),
        blk(tctxfunc(Term.Param.Quasi(0, tname("x")))(tname("x"))),
      ))
    }

    test("curried colon lambda, unquotes as its parameters") {
      val code = "xs.map: $x => $y => x"
      assertTree(stat(code))(tapply(
        Term.Select(tname("xs"), tname("map")),
        blk(tfunc(Term.Param.Quasi(0, tname("x")))(tfunc(Term.Param.Quasi(0, tname("y")))(tname("x")))),
      ))
    }

    test("colon lambda in an argument, unquote as its parameter, body on the next line") {
      val code =
        """|g(xs.map: $x =>
           |  x)
           |""".stripMargin
      assertTree(stat(code))(tapply(
        tname("g"),
        tapply(
          Term.Select(tname("xs"), tname("map")),
          blk(tfunc(Term.Param.Quasi(0, tname("x")))(tname("x"))),
        ),
      ))
    }

    test("ascription in parentheses, function type of unquotes") {
      val code = "($f: $t => $r)"
      assertTree(stat(code))(Term.Ascribe(
        Term.Quasi(0, tname("f")),
        pfunc(Type.Quasi(0, tname("t")))(Type.Quasi(0, tname("r"))),
      ))
    }

    test("val with a function type of unquotes") {
      val code = "val a: $t => $r = b"
      assertTree(stat(code))(Defn.Val(
        Nil,
        List(patvar("a")),
        Some(pfunc(Type.Quasi(0, tname("t")))(Type.Quasi(0, tname("r")))),
        tname("b"),
      ))
    }

    test("colon lambda, unquote and name as its parameters") {
      val code =
        """|xs.map: ($x, y) =>
           |  x
           |""".stripMargin
      assertTree(stat(code))(tapply(
        Term.Select(tname("xs"), tname("map")),
        blk(tfunc(Term.Param.Quasi(0, tname("x")), tparam("y"))(tname("x"))),
      ))
    }

    test("colon lambda, unquote as its typed parameter in parentheses") {
      val code = "xs.map: ($x: T) => x"
      assertTree(stat(code))(tapply(
        Term.Select(tname("xs"), tname("map")),
        blk(tfunc(Term.Param(Nil, Term.Name.Quasi(0, tname("x")), Some(pname("T")), None))(tname("x"))),
      ))
    }

    test("colon lambda, unquote as its using parameter") {
      val code = "xs.map: (using $x) => x"
      assertTree(stat(code))(tapply(
        Term.Select(tname("xs"), tname("map")),
        blk(Term.Function(
          tpc(Mod.Using(), Term.Param(List(Mod.Using()), Term.Name.Quasi(0, tname("x")), None, None)),
          tname("x"),
        )),
      ))
    }

    test("colon lambda, unquote as its erased parameter") {
      val code = "xs.map: (erased $x: T) => x"
      assertTree(stat(code))(tapply(
        Term.Select(tname("xs"), tname("map")),
        blk(
          tfunc(
            Term.Param(List(Mod.Erased()), Term.Name.Quasi(0, tname("x")), Some(pname("T")), None),
          )(tname("x")),
        ),
      ))
    }

    test("lambda, unquote as its using erased parameter") {
      val code = "(using erased $x) => x"
      assertTree(stat(code))(Term.Function(
        tpc(
          Mod.Using(),
          Term.Param(List(Mod.Using(), Mod.Erased()), Term.Name.Quasi(0, tname("x")), None, None),
        ),
        tname("x"),
      ))
    }

    test("lambda, unquote as its typed using erased parameter") {
      val code = "(using erased $x: T) => x"
      assertTree(stat(code))(Term.Function(
        tpc(
          Mod.Using(),
          Term.Param(
            List(Mod.Using(), Mod.Erased()),
            Term.Name.Quasi(0, tname("x")),
            Some(pname("T")),
            None,
          ),
        ),
        tname("x"),
      ))
    }

    test("call of an unquote, lambda with an unquote on the next line, then a statement") {
      val code =
        """|$f:
           |  $x =>
           |    y
           |  z
           |""".stripMargin
      assertTree(stat(code))(blk(
        tapply(Term.Quasi(0, tname("f")), blk(tfunc(Term.Param.Quasi(0, tname("x")))(tname("y")))),
        tname("z"),
      ))
    }

    test("call of an unquote, lambda with an unquote on the next line, select at its column") {
      val code =
        """|$f:
           |  $x =>
           |    y
           |  .b
           |""".stripMargin
      assertTree(stat(code))(Term.Select(
        tapply(Term.Quasi(0, tname("f")), blk(tfunc(Term.Param.Quasi(0, tname("x")))(tname("y")))),
        tname("b"),
      ))
    }

    test("implicit lambda in a block, unquote as its parameter") {
      val code = "{ implicit $x => x }"
      assertTree(stat(code))(blk(Term.Function(
        tpc(
          Mod.Implicit(),
          Term.Param(List(Mod.Implicit()), Term.Name.Quasi(0, tname("x")), None, None),
        ),
        tname("x"),
      )))
    }

    test("implicit lambda in a block, unquote as its typed parameter") {
      val code = "{ implicit $x: Int => x }"
      assertTree(stat(code))(blk(Term.Function(
        tpc(
          Mod.Implicit(),
          Term.Param(List(Mod.Implicit()), Term.Name.Quasi(0, tname("x")), Some(pname("Int")), None),
        ),
        tname("x"),
      )))
    }

    test("implicit definition in a block, unquote of a modifier") {
      val code = "{ implicit $m def f = 1 }"
      assertTree(stat(code))(blk(
        Defn.Def(List(Mod.Implicit(), Mod.Quasi(0, tname("m"))), tname("f"), Nil, None, int(1)),
      ))
    }

    test("block, unquote as a modifier") {
      val code = "{ $m def f = 1 }"
      assertTree(stat(code))(blk(
        Defn.Def(List(Mod.Quasi(0, tname("m"))), tname("f"), Nil, None, int(1)),
      ))
    }

    test("block, unquote, definition on the next line") {
      val code =
        """|{
           |  $a
           |  def f = 1
           |}
           |""".stripMargin
      val tree = stat(code)
      assertTree(tree)(blk(Stat.Quasi(0, tname("a")), Defn.Def(Nil, tname("f"), Nil, None, int(1))))
    }

    test("block, ellipsis, definition on the next line") {
      val code =
        """|{
           |  ..$a
           |  def f = 1
           |}
           |""".stripMargin
      val tree = stat(code)
      assertTree(tree)(
        blk(Stat.Quasi(1, Stat.Quasi(0, tname("a"))), Defn.Def(Nil, tname("f"), Nil, None, int(1))),
      )
    }

    test("case body, unquote, definition on the next line") {
      val code =
        """|x match {
           |  case y => $b
           |  def h = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(tmatch(
        tname("x"),
        Case(
          patvar("y"),
          None,
          blk(Stat.Quasi(0, tname("b")), Defn.Def(Nil, tname("h"), Nil, None, int(1))),
        ),
      ))
    }

    test("unquote, definition on the next line") {
      val code =
        """|$a
           |def f = 1
           |""".stripMargin
      val tree = stat(code)
      assertTree(tree)(blk(Stat.Quasi(0, tname("a")), Defn.Def(Nil, tname("f"), Nil, None, int(1))))
    }

    test("ellipsis, definition on the next line") {
      val code =
        """|..$a
           |def f = 1
           |""".stripMargin
      assertTree(
        stat(code),
      )(blk(Stat.Quasi(1, Stat.Quasi(0, tname("a"))), Defn.Def(Nil, tname("f"), Nil, None, int(1))))
    }

    test("unquote, declaration on the next line") {
      val code =
        """|$a
           |def f: Int
           |""".stripMargin
      interceptMessage[ParseException](
        """|<input>:1: error: these statements can't be mixed together
           |$a
           |^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("annotation ellipsis, definition on the next line") {
      val code =
        """|..@$a
           |def f = 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Def(
        List(Mod.Annot.Quasi(1, Mod.Annot.Quasi(0, tname("a")))),
        tname("f"),
        Nil,
        None,
        int(1),
      ))
    }

    test("block, annotation ellipsis, definition on the next line") {
      val code =
        """|{
           |  ..@$a
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(blk(Defn.Def(
        List(Mod.Annot.Quasi(1, Mod.Annot.Quasi(0, tname("a")))),
        tname("f"),
        Nil,
        None,
        int(1),
      )))
    }

    test("template, annotation ellipsis, definition on the next line") {
      val code =
        """|class A {
           |  ..@$a
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Defn.Def(
          List(Mod.Annot.Quasi(1, Mod.Annot.Quasi(0, tname("a")))),
          tname("f"),
          Nil,
          None,
          int(1),
        )),
      ))
    }

    test("indented template, unquote, definition on the next line") {
      val code =
        """|class A:
           |  $a
           |  def f = 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Stat.Quasi(0, tname("a")), Defn.Def(Nil, tname("f"), Nil, None, int(1))),
      ))
    }

    test("indented template, unquote at its end, definition at the outer indent") {
      val code =
        """|object O {
           |  class A:
           |    $a
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Object(
        Nil,
        tname("O"),
        tpl(
          Defn.Class(Nil, pname("A"), Nil, ctor, tpl(Stat.Quasi(0, tname("a")))),
          Defn.Def(Nil, tname("f"), Nil, None, int(1)),
        ),
      ))
    }

    test("template, unquote and a comment, definition on the next line") {
      val code =
        """|class A {
           |  $a // c
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Stat.Quasi(0, tname("a")), Defn.Def(Nil, tname("f"), Nil, None, int(1))),
      ))
    }

    test("enum, unquote, case on the next line") {
      val code =
        """|enum E:
           |  $a
           |  case B
           |""".stripMargin
      assertTree(stat(code))(Defn.Enum(
        Nil,
        pname("E"),
        Nil,
        ctor,
        tpl(Stat.Quasi(0, tname("a")), Defn.EnumCase(Nil, tname("B"), Nil, ctor, Nil)),
      ))
    }

    test("end marker, unquote") {
      val code = "end $f"
      assertTree(stat(code))(Term.EndMarker(Term.Name.Quasi(0, tname("f"))))
    }

    test("end marker in a block, unquote, a statement after it") {
      val code =
        """|{
           |  def f = 1
           |  end $f
           |  g
           |}
           |""".stripMargin
      assertTree(stat(code))(blk(
        Defn.Def(Nil, tname("f"), Nil, None, int(1)),
        Term.EndMarker(Term.Name.Quasi(0, tname("f"))),
        tname("g"),
      ))
    }

    test("end marker in a template, unquote") {
      val code =
        """|class A:
           |  def f =
           |    1
           |  end $f
           |  def g = 2
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          Defn.Def(Nil, tname("f"), Nil, None, int(1)),
          Term.EndMarker(Term.Name.Quasi(0, tname("f"))),
          Defn.Def(Nil, tname("g"), Nil, None, int(2)),
        ),
      ))
    }

    test("end marker, unquote, name on the next line") {
      val code =
        """|end $f
           |b
           |""".stripMargin
      assertTree(stat(code))(blk(Term.EndMarker(Term.Name.Quasi(0, tname("f"))), tname("b")))
    }

    test("infix end, unquote") {
      val code = "a end $f"
      assertTree(stat(code))(tinfix(tname("a"), tname("end"), Term.Quasi(0, tname("f"))))
    }

    test("enum case, unquote") {
      val code = "enum A { case $X }"
      assertTree(stat(code))(Defn.Enum(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Defn.EnumCase(Nil, Term.Name.Quasi(0, tname("X")), Nil, ctor, Nil)),
      ))
    }

    test("enum case with parameters, unquote") {
      val code = "enum A { case $X(a: Int) }"
      assertTree(stat(code))(Defn.Enum(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Defn.EnumCase(
          Nil,
          Term.Name.Quasi(0, tname("X")),
          Nil,
          ctorp(tparam("a", pname("Int"))),
          Nil,
        )),
      ))
    }

    test("enum case with a type parameter, unquote") {
      val code = "enum A { case $X[T] }"
      assertTree(stat(code))(Defn.Enum(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Defn.EnumCase(Nil, Term.Name.Quasi(0, tname("X")), List(pparam("T")), ctor, Nil)),
      ))
    }

    test("enum case with a parent, unquote") {
      val code = "enum A { case $X extends B }"
      assertTree(stat(code))(Defn.Enum(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Defn.EnumCase(Nil, Term.Name.Quasi(0, tname("X")), Nil, ctor, List(init(pname("B"))))),
      ))
    }

    test("enum cases on one line, unquotes") {
      val code = "enum A { case $X, $Y }"
      assertTree(stat(code))(Defn.Enum(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          Defn
            .RepeatedEnumCase(Nil, List(Term.Name.Quasi(0, tname("X")), Term.Name.Quasi(0, tname("Y")))),
        ),
      ))
    }

    test("enum cases on one line, unquote after a name") {
      val code = "enum A { case X, $Y }"
      assertTree(stat(code))(Defn.Enum(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Defn.RepeatedEnumCase(Nil, List(tname("X"), Term.Name.Quasi(0, tname("Y"))))),
      ))
    }

    test("enum case with a modifier, unquote") {
      val code = "enum A { private case $X }"
      assertTree(stat(code))(Defn.Enum(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Defn.EnumCase(List(Mod.Private(anon)), Term.Name.Quasi(0, tname("X")), Nil, ctor, Nil)),
      ))
    }

    test("enum case with an annotation, unquote") {
      val code = "enum A { @a case $X }"
      assertTree(stat(code))(Defn.Enum(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Defn.EnumCase(
          List(Mod.Annot(init(pname("a")))),
          Term.Name.Quasi(0, tname("X")),
          Nil,
          ctor,
          Nil,
        )),
      ))
    }

    test("enum cases on two lines, unquotes") {
      val code =
        """|enum A:
           |  case $X
           |  case $Y
           |""".stripMargin
      assertTree(stat(code))(Defn.Enum(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          Defn.EnumCase(Nil, Term.Name.Quasi(0, tname("X")), Nil, ctor, Nil),
          Defn.EnumCase(Nil, Term.Name.Quasi(0, tname("Y")), Nil, ctor, Nil),
        ),
      ))
    }

    test("template, application of an unquote") {
      val code = "class A { $f(1) }"
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(tapply(Term.Quasi(0, tname("f")), int(1)))))
    }

    test("template, select from an unquote") {
      val code = "class A { $f.g }"
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(Term.Select(Term.Quasi(0, tname("f")), tname("g")))))
    }

    test("template, type application of an unquote") {
      val code = "class A { $f[Int] }"
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(tapplytype(Term.Quasi(0, tname("f")), pname("Int")))))
    }

    test("template, block argument of an unquote") {
      val code = "class A { $f { x } }"
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(tapply(Term.Quasi(0, tname("f")), blk(tname("x"))))))
    }

    test("template, infix with an unquote") {
      val code = "class A { $a + 1 }"
      assertTree(stat(code))(
        Defn
          .Class(Nil, pname("A"), Nil, ctor, tpl(tinfix(Term.Quasi(0, tname("a")), tname("+"), int(1)))),
      )
    }

    test("template, match on an unquote") {
      val code = "class A { $a match { case 1 => } }"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tmatch(Term.Quasi(0, tname("a")), Case(int(1), None, blk()))),
      ))
    }

    test("template, assignment to an unquote") {
      val code = "class A { $a = 1 }"
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(Term.Assign(Term.Quasi(0, tname("a")), int(1)))))
    }

    test("template, ascription of an unquote after a statement") {
      val code = "class A { b; $a: Int }"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tname("b"), Term.Ascribe(Term.Quasi(0, tname("a")), pname("Int"))),
      ))
    }

    test("template, applications of unquotes on two lines") {
      val code =
        """|class A:
           |  $f(1)
           |  $g(2)
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(Term.Quasi(0, tname("f")), int(1)), tapply(Term.Quasi(0, tname("g")), int(2))),
      ))
    }

    test("extension, application of an unquote") {
      val code = "extension (a: A) { def f = 1; $f(1) }"
      assertTree(stat(code))(Defn.ExtensionGroup(
        Some(pcg(tpc(tparam("a", pname("A"))))),
        blk(Defn.Def(Nil, tname("f"), Nil, None, int(1)), tapply(Term.Quasi(0, tname("f")), int(1))),
      ))
    }

    test("template, unquotes as statements") {
      val code = "class A { $s; $t }"
      assertTree(stat(code))(
        Defn
          .Class(Nil, pname("A"), Nil, ctor, tpl(Stat.Quasi(0, tname("s")), Stat.Quasi(0, tname("t")))),
      )
    }

    test("template, unquote, block on the next line") {
      val code =
        """|class A {
           |  $a
           |  { b }
           |}
           |""".stripMargin
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(Stat.Quasi(0, tname("a")), blk(tname("b")))))
    }

    test("template, unquote, block after a blank line") {
      val code =
        """|class A {
           |  $a
           |
           |  { b }
           |}
           |""".stripMargin
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(Stat.Quasi(0, tname("a")), blk(tname("b")))))
    }

    test("template, unquote, leading infix on the next line") {
      val code =
        """|class A {
           |  $a
           |  + b
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tinfix(Term.Quasi(0, tname("a")), tname("+"), tname("b"))),
      ))
    }

    test("template, unquote as a self type") {
      val code = "class A { $s => b }"
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(Self.Quasi(0, tname("s")), tname("b"))))
    }

    test("template, typed unquote as a self type") {
      val code = "class A { $s: B => b }"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Self(Name.Quasi(0, tname("s")), Some(pname("B"))), tname("b")),
      ))
    }

    test("template, unquote as a modifier") {
      val code = "class A { $a def f = 1 }"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Defn.Def(List(Mod.Quasi(0, tname("a"))), tname("f"), Nil, None, int(1))),
      ))
    }

    test("template, unquote, definition on the next line") {
      val code =
        """|class A {
           |  $a
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Stat.Quasi(0, tname("a")), Defn.Def(Nil, tname("f"), Nil, None, int(1))),
      ))
    }

    test("template, unquote, definition after a blank line") {
      val code =
        """|class A {
           |  $a
           |
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Stat.Quasi(0, tname("a")), Defn.Def(Nil, tname("f"), Nil, None, int(1))),
      ))
    }

    test("template, ellipsis, definition on the next line") {
      val code =
        """|class A {
           |  ..$a
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Stat.Quasi(1, Stat.Quasi(0, tname("a"))), Defn.Def(Nil, tname("f"), Nil, None, int(1))),
      ))
    }

    test("template, unquote, class on the next line") {
      val code =
        """|class A {
           |  $a
           |  class C
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Stat.Quasi(0, tname("a")), Defn.Class(Nil, pname("C"), Nil, ctor, tplNoBody())),
      ))
    }

    test("template, unquote, private definition on the next line") {
      val code =
        """|class A {
           |  $a
           |  private def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          Stat.Quasi(0, tname("a")),
          Defn.Def(List(Mod.Private(anon)), tname("f"), Nil, None, int(1)),
        ),
      ))
    }

    test("template, unquote, annotated definition on the next line") {
      val code =
        """|class A {
           |  $a
           |  @b def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          Stat.Quasi(0, tname("a")),
          Defn.Def(List(Mod.Annot(init(pname("b")))), tname("f"), Nil, None, int(1)),
        ),
      ))
    }

    test("template, unquotes on two lines, definition on the second") {
      val code =
        """|class A {
           |  $a
           |  $b def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          Stat.Quasi(0, tname("a")),
          Defn.Def(List(Mod.Quasi(0, tname("b"))), tname("f"), Nil, None, int(1)),
        ),
      ))
    }

    test("template, modifier, unquote, definition on the next line") {
      val code =
        """|class A {
           |  private $a
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Defn.Def(List(Mod.Private(anon), Mod.Quasi(0, tname("a"))), tname("f"), Nil, None, int(1))),
      ))
    }

    test("template, unquote, colon at line end, case on the next line") {
      val code =
        """|class A:
           |  $f:
           |    case x => x
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(
          Term.Quasi(0, tname("f")),
          Term.PartialFunction(List(Case(patvar("x"), None, tname("x")))),
        )),
      ))
    }

    test("template, unquote, colon at line end, one-line lambda in a call on the next line") {
      val code =
        """|class A:
           |  $f:
           |    xs.map: y => z
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(
          Term.Quasi(0, tname("f")),
          blk(tapply(Term.Select(tname("xs"), tname("map")), blk(tfunc(tparam("y"))(tname("z"))))),
        )),
      ))
    }

    test("template, unquote, colon at line end, value with a lambda on the next line") {
      val code =
        """|class A:
           |  $f:
           |    val g = x => y
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(
          Term.Quasi(0, tname("f")),
          blk(Defn.Val(Nil, List(patvar("g")), None, tfunc(tparam("x"))(tname("y")))),
        )),
      ))
    }

    test("template, unquote, colon at line end, if with a lambda on the next line") {
      val code =
        """|class A:
           |  $f:
           |    if a then x => y else z
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(
          Term.Quasi(0, tname("f")),
          blk(Term.If(tname("a"), tfunc(tparam("x"))(tname("y")), tname("z"), Nil)),
        )),
      ))
    }

    test("template, unquote, colon at line end, lambda on the second line") {
      val code =
        """|class A:
           |  $f:
           |    x
           |    y => z
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(Term.Quasi(0, tname("f")), blk(tname("x"), tfunc(tparam("y"))(tname("z"))))),
      ))
    }

    test("template, unquote, colon at line end, lambda without parameters on the next line") {
      val code =
        """|class A:
           |  $f:
           |    () => y
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(Term.Quasi(0, tname("f")), blk(tfunc()(tname("y"))))),
      ))
    }

    test("template, unquote, colon at line end, context lambda on the next line") {
      val code =
        """|class A:
           |  $f:
           |    x ?=> y
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(Term.Quasi(0, tname("f")), blk(tctxfunc(tparam("x"))(tname("y"))))),
      ))
    }

    test("template, unquote, colon at line end, polymorphic lambda on the next line") {
      val code =
        """|class A:
           |  $f:
           |    [T] => (x: T) => y
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(
          Term.Quasi(0, tname("f")),
          blk(Term.PolyFunction(List(pparam("T")), tfunc(tparam("x", pname("T")))(tname("y")))),
        )),
      ))
    }

    test("template, unquote, colon at line end, lambda in parentheses on the next line") {
      val code =
        """|class A:
           |  $f:
           |    (x => y)
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(Term.Quasi(0, tname("f")), blk(tfunc(tparam("x"))(tname("y"))))),
      ))
    }

    test("template, unquote, colon at line end, type on the next line, not indented") {
      val code =
        """|class A:
           |  $f:
           |  T
           |""".stripMargin
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(Term.Ascribe(Term.Quasi(0, tname("f")), pname("T")))))
    }

    test("template, unquote, colon at line end, name and one-line arrow on the next line") {
      val code =
        """|class A:
           |  $f:
           |    x => y
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Self(Name.Quasi(0, tname("f")), Some(pname("x"))), tname("y")),
      ))
    }

    test("template, unquote, colon at line end, self type on the next line") {
      val code =
        """|class A:
           |  $s:
           |    B with C[D] =>
           |  def f = 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          Self(Name.Quasi(0, tname("s")), Some(Type.With(pname("B"), papply(pname("C"), pname("D"))))),
          Defn.Def(Nil, tname("f"), Nil, None, int(1)),
        ),
      ))
    }

    test("template, unquote, colon at line end, refinement on the next line") {
      val code =
        """|class A:
           |  $s:
           |    B { def x: Int } =>
           |  def f = 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          Self(
            Name.Quasi(0, tname("s")),
            Some(
              Type
                .Refine(Some(pname("B")), Stat.Block(List(Decl.Def(Nil, tname("x"), Nil, pname("Int"))))),
            ),
          ),
          Defn.Def(Nil, tname("f"), Nil, None, int(1)),
        ),
      ))
    }

    test("template, unquote, colon at line end, singleton type on the next line") {
      val code =
        """|class A:
           |  $s:
           |    b.type =>
           |  def f = 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          Self(Name.Quasi(0, tname("s")), Some(Type.Singleton(tname("b")))),
          Defn.Def(Nil, tname("f"), Nil, None, int(1)),
        ),
      ))
    }

    test("template, unquote, colon at line end, compound type and arrow on the next lines") {
      val code =
        """|class A:
           |  $f:
           |    B with
           |    C =>
           |  a
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Self(Name.Quasi(0, tname("f")), Some(Type.With(pname("B"), pname("C")))), tname("a")),
      ))
    }

    test("template, unquote, colon at line end, self type on the next line, class with an indented body") {
      val code =
        """|class A:
           |  $s:
           |    B =>
           |  class C:
           |    def f = 1
           |""".stripMargin
      val defn = Defn.Def(Nil, tname("f"), Nil, None, int(1))
      val cls = Defn.Class(Nil, pname("C"), Nil, ctor, tpl(defn))
      val template = tpl(Self(Name.Quasi(0, tname("s")), Some(pname("B"))), cls)
      assertTree(stat(code))(Defn.Class(Nil, pname("A"), Nil, ctor, template))
    }

    test(
      "template, unquote, colon at line end, self type on the next line, enum with an indented body",
    ) {
      val code =
        """|class A:
           |  $s:
           |    B =>
           |  enum E:
           |    case D
           |""".stripMargin
      val enumCase = Defn.EnumCase(Nil, tname("D"), Nil, ctor, Nil)
      val defn = Defn.Enum(Nil, pname("E"), Nil, ctor, tpl(enumCase))
      val template = tpl(Self(Name.Quasi(0, tname("s")), Some(pname("B"))), defn)
      assertTree(stat(code))(Defn.Class(Nil, pname("A"), Nil, ctor, template))
    }

    test("template, unquote, colon at line end, self type on the next line, definition with an indented body") {
      val code =
        """|class A:
           |  $s:
           |    B =>
           |  def g =
           |    b
           |    c
           |""".stripMargin
      val defn = Defn.Def(Nil, tname("g"), Nil, None, blk(tname("b"), tname("c")))
      val template = tpl(Self(Name.Quasi(0, tname("s")), Some(pname("B"))), defn)
      assertTree(stat(code))(Defn.Class(Nil, pname("A"), Nil, ctor, template))
    }

    test("template in braces, unquote, colon at line end, self type on the next line, class with an indented body") {
      val code =
        """|class A {
           |  $s:
           |    B =>
           |  class C:
           |    def f = 1
           |}
           |""".stripMargin
      val defn = Defn.Def(Nil, tname("f"), Nil, None, int(1))
      val cls = Defn.Class(Nil, pname("C"), Nil, ctor, tpl(defn))
      val template = tpl(Self(Name.Quasi(0, tname("s")), Some(pname("B"))), cls)
      assertTree(stat(code))(Defn.Class(Nil, pname("A"), Nil, ctor, template))
    }

    test("template, unquote, self type on the same line, class with an indented body") {
      val code =
        """|class A:
           |  $s: B =>
           |  class C:
           |    def f = 1
           |""".stripMargin
      val defn = Defn.Def(Nil, tname("f"), Nil, None, int(1))
      val cls = Defn.Class(Nil, pname("C"), Nil, ctor, tpl(defn))
      val template = tpl(Self(Name.Quasi(0, tname("s")), Some(pname("B"))), cls)
      assertTree(stat(code))(Defn.Class(Nil, pname("A"), Nil, ctor, template))
    }

    test("template, unquote, colon at line end, infix type on lines that start with its operator") {
      val code =
        """|class A:
           |  $f:
           |    B
           |    & C =>
           |  a
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(Self(Name.Quasi(0, tname("f")), Some(pinfix(pname("B"), "&", pname("C")))), tname("a")),
      ))
    }

    test("template in braces, unquote, colon at line end, case on the next line") {
      val code =
        """|class A {
           |  $f:
           |    case x => x
           |}
           |""".stripMargin
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(tapply(
          Term.Quasi(0, tname("f")),
          Term.PartialFunction(List(Case(patvar("x"), None, tname("x")))),
        )),
      ))
    }

    test("template alone, unquote, colon at line end, case on the next line") {
      val code =
        """|{
           |  $f:
           |    case x => x
           |}
           |""".stripMargin
      assertTree(stat(code))(blk(tapply(
        Term.Quasi(0, tname("f")),
        Term.PartialFunction(List(Case(patvar("x"), None, tname("x")))),
      )))
    }

    test("refinement, unquote as a statement") {
      val code = "type T = A { $a }"
      val refine = Type.Refine(Some(pname("A")), stats(Stat.Quasi(0, tname("a"))))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("refinement, unquotes as statements") {
      val code = "type T = A { $a; $b }"
      val refine = Type
        .Refine(Some(pname("A")), stats(Stat.Quasi(0, tname("a")), Stat.Quasi(0, tname("b"))))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("refinement, unquote, declaration on the next line") {
      val code =
        """|type T = A {
           |  $a
           |  def f: Int
           |}
           |""".stripMargin
      val decl = Decl.Def(Nil, tname("f"), Nil, pname("Int"))
      val refine = Type.Refine(Some(pname("A")), stats(Stat.Quasi(0, tname("a")), decl))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("refinement, unquote after a declaration") {
      val code =
        """|type T = A {
           |  def f: Int
           |  $a
           |}
           |""".stripMargin
      val decl = Decl.Def(Nil, tname("f"), Nil, pname("Int"))
      val refine = Type.Refine(Some(pname("A")), stats(decl, Stat.Quasi(0, tname("a"))))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("refinement without a parent, unquote as a statement") {
      val code = "type T = { $a }"
      val refine = Type.Refine(None, stats(Stat.Quasi(0, tname("a"))))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("indented refinement, unquote, declaration on the next line") {
      val code =
        """|type T = A:
           |  $a
           |  def f: Int
           |""".stripMargin
      val decl = Decl.Def(Nil, tname("f"), Nil, pname("Int"))
      val refine = Type.Refine(Some(pname("A")), stats(Stat.Quasi(0, tname("a")), decl))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("indented refinement of an unquote, unquote, declaration on the next line") {
      val code =
        """|type T = $A:
           |  $a
           |  def f: Int
           |""".stripMargin
      val decl = Decl.Def(Nil, tname("f"), Nil, pname("Int"))
      val parent = Some(Type.Quasi(0, tname("A")))
      val refine = Type.Refine(parent, stats(Stat.Quasi(0, tname("a")), decl))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("indented refinement, unquote, definition after the type") {
      val code =
        """|{
           |  type T = A:
           |    $a
           |  def f = 1
           |}
           |""".stripMargin
      val refine = Type.Refine(Some(pname("A")), stats(Stat.Quasi(0, tname("a"))))
      val typeDefn = Defn.Type(Nil, pname("T"), Nil, refine, noBounds)
      val defn = Defn.Def(Nil, tname("f"), Nil, None, int(1))
      assertTree(stat(code))(blk(typeDefn, defn))
    }

    test("refinement of a declared type, unquote as a statement") {
      val code = "def f: A { $a }"
      val refine = Type.Refine(Some(pname("A")), stats(Stat.Quasi(0, tname("a"))))
      assertTree(stat(code))(Decl.Def(Nil, tname("f"), Nil, refine))
    }

    test("refinement in a context bound with a name, unquote as a statement") {
      val code = "def f[A: B { $a } as c]: Int"
      val refine = Type.Refine(Some(pname("B")), stats(Stat.Quasi(0, tname("a"))))
      val tparam = Type
        .Param(Nil, pname("A"), Nil, bounds(cb = List(Type.BoundsAlias(pname("c"), refine))))
      assertTree(stat(code))(Decl.Def(Nil, tname("f"), List(pcg(List(tparam))), pname("Int")))
    }

    test("refinement, ellipsis, declaration on the next line") {
      val code =
        """|type T = A {
           |  ..$a
           |  def f: Int
           |}
           |""".stripMargin
      val ellipsis = Stat.Quasi(1, Stat.Quasi(0, tname("a")))
      val decl = Decl.Def(Nil, tname("f"), Nil, pname("Int"))
      val refine = Type.Refine(Some(pname("A")), stats(ellipsis, decl))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("refinement, unquote before a declaration on the same line") {
      val code = "type T = A { $m def f: Int }"
      runTestError[Stat](code, "expected start of definition")
    }

    test("refinement, member of an unquote") {
      val code = "type T = A { $a.b }"
      runTestError[Stat](code, "illegal start of declaration")
    }

    test("refinement, ellipsis before a declaration on the same line") {
      val code = "type T = A { ..$m def f: Int }"
      runTestError[Stat](code, "`;` expected but `def` found")
    }

    test("given, unquote with a block as a using argument") {
      val code = "given Foo[T](using $a { $b })"
      val arg = tapply(Term.Quasi(0, tname("a")), blk(Stat.Quasi(0, tname("b"))))
      val inits = List(init(papply("Foo", "T"), Term.ArgClause(List(arg), Some(Mod.Using()))))
      assertTree(stat(code))(Defn.Given(Nil, anon, Nil, Template(None, inits, tplBody(), Nil)))
    }

    test("given, refinement of an unquote as a using parameter") {
      val code = "given Foo[T](using $a { $b }): B = 1"
      val refine = Type.Refine(Some(Type.Quasi(0, tname("a"))), stats(Stat.Quasi(0, tname("b"))))
      val params = pcg(ppc(pparam("T")), tpc(Mod.Using(), tparam(List(Mod.Using()), "", refine)))
      assertTree(stat(code))(Defn.GivenAlias(Nil, tname("Foo"), List(params), pname("B"), int(1)))
    }

    test("refinement after with, unquote, declaration on the next line") {
      val code =
        """|type T = A with
           |  $a
           |  def f: Int
           |""".stripMargin
      val decl = Decl.Def(Nil, tname("f"), Nil, pname("Int"))
      val refine = Type.Refine(Some(pname("A")), stats(Stat.Quasi(0, tname("a")), decl))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, refine, noBounds))
    }

    test("compound type, unquote on the next line, definition after the type") {
      val code =
        """|{
           |  type T = A with
           |    $b
           |  def f = 1
           |}
           |""".stripMargin
      val tpe = Type.With(pname("A"), Type.Quasi(0, tname("b")))
      val typeDefn = Defn.Type(Nil, pname("T"), Nil, tpe, noBounds)
      val defn = Defn.Def(Nil, tname("f"), Nil, None, int(1))
      assertTree(stat(code))(blk(typeDefn, defn))
    }

    test("compound type, unquotes on the next lines, definition after the type") {
      val code =
        """|{
           |  type T = A with
           |    $b with
           |    $c
           |  def f = 1
           |}
           |""".stripMargin
      val tpe = Type.With(Type.With(pname("A"), Type.Quasi(0, tname("b"))), Type.Quasi(0, tname("c")))
      val typeDefn = Defn.Type(Nil, pname("T"), Nil, tpe, noBounds)
      val defn = Defn.Def(Nil, tname("f"), Nil, None, int(1))
      assertTree(stat(code))(blk(typeDefn, defn))
    }

    test("compound type, two unquotes on the next lines, definition after the type") {
      val code =
        """|{
           |  type T = A with
           |    $a
           |    $b
           |  def f = 1
           |}
           |""".stripMargin
      runTestError[Stat](code, "`outdent` expected but `unquote` found")
    }

    test("compound type in a match type, unquote on the next line, case after the type") {
      val code =
        """|type T = X match
           |  case A => B with
           |    $c
           |  case D => E
           |""".stripMargin
      val tpe = Type.With(pname("B"), Type.Quasi(0, tname("c")))
      val cases = List(TypeCase(pname("A"), tpe), TypeCase(pname("D"), pname("E")))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, Type.Match(pname("X"), cases), noBounds))
    }

    test("refinement after with, ellipsis, definition after the type") {
      val code =
        """|{
           |  type T = A with
           |    ..$a
           |  def f = 1
           |}
           |""".stripMargin
      val refine = Type.Refine(Some(pname("A")), Stat.Block.Quasi(0, Stat.Block.Quasi(0, tname("a"))))
      val typeDefn = Defn.Type(Nil, pname("T"), Nil, refine, noBounds)
      val defn = Defn.Def(Nil, tname("f"), Nil, None, int(1))
      assertTree(stat(code))(blk(typeDefn, defn))
    }

    test("compound type, unquote on the next line") {
      val code =
        """|type T = A with
           |  $b
           |""".stripMargin
      val tpe = Type.With(pname("A"), Type.Quasi(0, tname("b")))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, tpe, noBounds))
    }

    test("given, unquote as its body, definition after it") {
      val code =
        """|{
           |  given A with
           |    $b
           |  def f = 1
           |}
           |""".stripMargin
      val template = tpl(List(init(pname("A"))), List(Stat.Quasi(0, tname("b"))))
      val givenDefn = Defn.Given(Nil, anon, Nil, template)
      val defn = Defn.Def(Nil, tname("f"), Nil, None, int(1))
      assertTree(stat(code))(blk(givenDefn, defn))
    }

    test("package, unquotes") {
      val code = "package p { $a; $b }"
      assertTree(
        stat(code),
      )(Pkg(tname("p"), Pkg.Body(List(Stat.Quasi(0, tname("a")), Stat.Quasi(0, tname("b"))))))
    }

    test("package, unquote as a modifier") {
      val code = "package p { $m class A }"
      assertTree(stat(code))(Pkg(
        tname("p"),
        Pkg.Body(List(Defn.Class(List(Mod.Quasi(0, tname("m"))), pname("A"), Nil, ctor, tplNoBody()))),
      ))
    }

    test("package, unquote, definition on the next line") {
      val code =
        """|package p {
           |  $a
           |  class A
           |}
           |""".stripMargin
      assertTree(stat(code))(Pkg(
        tname("p"),
        Pkg.Body(List(Stat.Quasi(0, tname("a")), Defn.Class(Nil, pname("A"), Nil, ctor, tplNoBody()))),
      ))
    }

    test("package, ellipsis as a modifier") {
      val code = "package p { ..$m class A }"
      val mods = List(Mod.Quasi(1, Mod.Quasi(0, tname("m"))))
      val tree = Pkg(tname("p"), Pkg.Body(List(Defn.Class(mods, pname("A"), Nil, ctor, tplNoBody()))))
      assertTree(stat(code))(tree)
    }

    test("package, ellipsis as a modifier of a definition") {
      val code = "package p { ..$m def f = 1 }"
      val mods = List(Mod.Quasi(1, Mod.Quasi(0, tname("m"))))
      val tree = Pkg(tname("p"), Pkg.Body(List(Defn.Def(mods, tname("f"), Nil, None, int(1)))))
      assertTree(stat(code))(tree)
    }

    test("package, ellipsis before a modifier of a definition") {
      val code = "package p { ..$m private def f = 1 }"
      val mods = List(Mod.Quasi(1, Mod.Quasi(0, tname("m"))), Mod.Private(anon))
      val tree = Pkg(tname("p"), Pkg.Body(List(Defn.Def(mods, tname("f"), Nil, None, int(1)))))
      assertTree(stat(code))(tree)
    }

    test("package, annotation ellipsis") {
      val code = "package p { ..@$a class A }"
      val mods = List(Mod.Annot.Quasi(1, Mod.Annot.Quasi(0, tname("a"))))
      val tree = Pkg(tname("p"), Pkg.Body(List(Defn.Class(mods, pname("A"), Nil, ctor, tplNoBody()))))
      assertTree(stat(code))(tree)
    }

    test("package, annotation ellipsis, definition on the next line") {
      val code =
        """|package p {
           |  ..@$a
           |  def f = 1
           |}
           |""".stripMargin
      val mods = List(Mod.Annot.Quasi(1, Mod.Annot.Quasi(0, tname("a"))))
      val tree = Pkg(tname("p"), Pkg.Body(List(Defn.Def(mods, tname("f"), Nil, None, int(1)))))
      assertTree(stat(code))(tree)
    }

    test("package, ellipsis") {
      val code = "package p { ..$a }"
      assertTree(stat(code))(Pkg(tname("p"), Pkg.Body.Quasi(0, Pkg.Body.Quasi(0, tname("a")))))
    }

    test("package, ellipsis, class on the next line") {
      val code =
        """|package p {
           |  ..$a
           |  class A
           |}
           |""".stripMargin
      val ellipsis = Stat.Quasi(1, Stat.Quasi(0, tname("a")))
      val defn = Defn.Class(Nil, pname("A"), Nil, ctor, tplNoBody())
      val tree = Pkg(tname("p"), Pkg.Body(List(ellipsis, defn)))
      assertTree(stat(code))(tree)
    }

    test("package, ellipsis, ellipsis as a modifier on the next line") {
      val code =
        """|package p {
           |  ..$a
           |  ..$m class A
           |}
           |""".stripMargin
      val ellipsis = Stat.Quasi(1, Stat.Quasi(0, tname("a")))
      val mods = List(Mod.Quasi(1, Mod.Quasi(0, tname("m"))))
      val defn = Defn.Class(mods, pname("A"), Nil, ctor, tplNoBody())
      val tree = Pkg(tname("p"), Pkg.Body(List(ellipsis, defn)))
      assertTree(stat(code))(tree)
    }

    test("package, ellipsis, definition on the next line") {
      val code =
        """|package p {
           |  ..$a
           |  def f = 1
           |}
           |""".stripMargin
      val ellipsis = Stat.Quasi(1, Stat.Quasi(0, tname("a")))
      val defn = Defn.Def(Nil, tname("f"), Nil, None, int(1))
      val tree = Pkg(tname("p"), Pkg.Body(List(ellipsis, defn)))
      assertTree(stat(code))(tree)
    }

    test("package without braces, ellipsis as a modifier") {
      val code =
        """|package p
           |..$m class A
           |""".stripMargin
      val mods = List(Mod.Quasi(1, Mod.Quasi(0, tname("m"))))
      val pkg = Pkg(tname("p"), Pkg.Body(List(Defn.Class(mods, pname("A"), Nil, ctor, tplNoBody()))))
      val tree = Source(List(pkg))
      assertTree(source(code))(tree)
    }

    test("source, ellipsis as a modifier") {
      val code = "..$m class A"
      val mods = List(Mod.Quasi(1, Mod.Quasi(0, tname("m"))))
      val tree = Source(List(Defn.Class(mods, pname("A"), Nil, ctor, tplNoBody())))
      assertTree(source(code))(tree)
    }

    test("given alias, unquote") {
      val code = "given $g: T = 1"
      assertTree(
        stat(code),
      )(Defn.GivenAlias(Nil, Term.Name.Quasi(0, tname("g")), Nil, pname("T"), int(1)))
    }

    test("given with a body, unquote") {
      val code = "given $g: T with { def a = 1 }"
      assertTree(stat(code))(Defn.Given(
        Nil,
        Term.Name.Quasi(0, tname("g")),
        Nil,
        tpl(List(init(pname("T"))), List(Defn.Def(Nil, tname("a"), Nil, None, int(1)))),
      ))
    }

    test("given with an indented body, unquote") {
      val code =
        """|given $g: T:
           |  def a = 1
           |""".stripMargin
      assertTree(stat(code))(Defn.Given(
        Nil,
        Term.Name.Quasi(0, tname("g")),
        Nil,
        tpl(List(init(pname("T"))), List(Defn.Def(Nil, tname("a"), Nil, None, int(1)))),
      ))
    }

    test("given with a type parameter, unquote") {
      val code = "given $g[T]: B[T] = 1"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        Term.Name.Quasi(0, tname("g")),
        List(pcg(List(pparam("T")))),
        papply(pname("B"), pname("T")),
        int(1),
      ))
    }

    test("given with a using clause, unquote") {
      val code = "given $g(using a: A): B = b"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        Term.Name.Quasi(0, tname("g")),
        List(pcg(tpc(Mod.Using(), tparam(List(Mod.Using()), "a", pname("A"))))),
        pname("B"),
        tname("b"),
      ))
    }

    test("given with a condition, unquote") {
      val code = "given $g: A => B = 1"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        Term.Name.Quasi(0, tname("g")),
        List(pcg(tpc(tparam("", pname("A"))))),
        pname("B"),
        int(1),
      ))
    }

    test("given without a body, unquote") {
      val code = "given $g: T"
      assertTree(stat(code))(Decl.Given(Nil, Term.Name.Quasi(0, tname("g")), Nil, pname("T")))
    }

    test("given, unquote as a condition") {
      val code = "given $a => B = 1"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        anon,
        List(pcg(tpc(tparam("", Type.Quasi(0, tname("a")))))),
        pname("B"),
        int(1),
      ))
    }

    test("given, unquote as a type") {
      val code = "given $t = 1"
      assertTree(stat(code))(Defn.GivenAlias(Nil, anon, Nil, Type.Quasi(0, tname("t")), int(1)))
    }

    test("given, unquote as a type, body") {
      val code = "given $t with { def a = 1 }"
      assertTree(stat(code))(Defn.Given(
        Nil,
        anon,
        Nil,
        tpl(List(init(Type.Quasi(0, tname("t")))), List(Defn.Def(Nil, tname("a"), Nil, None, int(1)))),
      ))
    }

    test("given, unquote as a type constructor") {
      val code = "given $t[Int] = 1"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        anon,
        Nil,
        Type.Apply(Type.Quasi(0, tname("t")), List(pname("Int"))),
        int(1),
      ))
    }

    test("given, unquote as a type constructor, wildcard argument") {
      val code = "given $t[?] = 1"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        anon,
        Nil,
        papply(Type.Quasi(0, tname("t")), Type.Wildcard(bounds(cb = Nil))),
        int(1),
      ))
    }

    test("given, unquote as a type constructor in an infix type") {
      val code = "given $a[T] & B = 1"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        anon,
        Nil,
        pinfix(papply(Type.Quasi(0, tname("a")), pname("T")), "&", pname("B")),
        int(1),
      ))
    }

    test("given with two conditions, unquotes") {
      val code = "given $a => $b => C = 1"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        anon,
        List(pcg(tpc(tparam("", Type.Quasi(0, tname("a")))), tpc(tparam("", Type.Quasi(0, tname("b")))))),
        pname("C"),
        int(1),
      ))
    }

    test("given with a name, unquote as a condition") {
      val code = "given g: $b => C = 1"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        tname("g"),
        List(pcg(tpc(tparam("", Type.Quasi(0, tname("b")))))),
        pname("C"),
        int(1),
      ))
    }

    test("given with a type parameter, unquote as a condition") {
      val code = "given [T] => $b => C = 1"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        anon,
        List(pcg(List(pparam("T")), tpc(tparam("", Type.Quasi(0, tname("b")))))),
        pname("C"),
        int(1),
      ))
    }

    test("given, function type from an unquote in parentheses as a condition") {
      val code = "given ($a => B) => C = 1"
      assertTree(stat(code))(Defn.GivenAlias(
        Nil,
        anon,
        List(pcg(tpc(tparam("", pfunc(Type.Quasi(0, tname("a")))(pname("B")))))),
        pname("C"),
        int(1),
      ))
    }

    test("given with a name, ellipsis as its parameter clauses") {
      val code = "given $n(...$pss): T = 1"
      val name = Term.Name.Quasi(0, tname("n"))
      val clause = Term.ParamClause.Quasi(1, Term.ParamClause.Quasi(0, tname("pss")))
      val tree = Defn.GivenAlias(Nil, name, List(pcg(clause)), pname("T"), int(1))
      interceptMessage[UnsupportedOperationException]("unsupported splicing position")(
        assertTree(stat(code))(tree),
      )
    }

    test("given with a name, ellipsis as its parameter clause") {
      val code = "given $n(..$ps): T = 1"
      val name = Term.Name.Quasi(0, tname("n"))
      val clause = Term.ParamClause.Quasi(0, Term.ParamClause.Quasi(0, tname("ps")))
      val tree = Defn.GivenAlias(Nil, name, List(pcg(clause)), pname("T"), int(1))
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    test("given, ellipsis in parentheses as a type") {
      val code = "given (..$ts) = 1"
      val tpe = Type.Tuple(List(Type.Quasi(1, Type.Quasi(0, tname("ts")))))
      assertTree(stat(code))(Defn.GivenAlias(Nil, anon, Nil, tpe, int(1)))
    }

    test("given, ellipsis in parentheses as a condition") {
      val code = "given (..$ps) => T = 1"
      val clause = Term.ParamClause.Quasi(0, Term.ParamClause.Quasi(0, tname("ps")))
      val tree = Defn.GivenAlias(Nil, anon, List(pcg(clause)), pname("T"), int(1))
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    test("given, unquote in parentheses as a parent with an argument") {
      val code = "given ($t)(a) with {}"
      val parent = init(Type.Quasi(0, tname("t")), List(tname("a")))
      assertTree(stat(code))(Defn.Given(Nil, anon, Nil, tplNoBody(parent)))
    }

    test("given with a name, unquote in parentheses as a parent with an argument") {
      val code = "given n: ($t)(a) with {}"
      val parent = init(Type.Quasi(0, tname("t")), List(tname("a")))
      assertTree(stat(code))(Defn.Given(Nil, tname("n"), Nil, tplNoBody(parent)))
    }

    test("given, unquote in parentheses before a colon") {
      val code = "given ($p): T = 1"
      val clause = tpc(Term.Param.Quasi(0, tname("p")))
      assertTree(stat(code))(Defn.GivenAlias(Nil, anon, List(pcg(clause)), pname("T"), int(1)))
    }

    test("given with a name, unquote in parentheses before a colon") {
      val code = "given $n($p): T = 1"
      val clause = tpc(Term.Param.Quasi(0, tname("p")))
      val name = Term.Name.Quasi(0, tname("n"))
      assertTree(stat(code))(Defn.GivenAlias(Nil, name, List(pcg(clause)), pname("T"), int(1)))
    }

    test("given, unquote in parentheses before a colon, Scala35") {
      implicit val dialect: Dialect = dialects.Scala35.unquoteTerm(multiline = true)
      val code = "given ($p): T = 1"
      val clause = tpc(Term.Param.Quasi(0, tname("p")))
      assertTree(stat(code))(Defn.GivenAlias(Nil, anon, List(pcg(clause)), pname("T"), int(1)))
    }

    test("given with a name, unquote in parentheses before a colon, Scala35") {
      implicit val dialect: Dialect = dialects.Scala35.unquoteTerm(multiline = true)
      val code = "given $n($p): T = 1"
      val clause = tpc(Term.Param.Quasi(0, tname("p")))
      val name = Term.Name.Quasi(0, tname("n"))
      assertTree(stat(code))(Defn.GivenAlias(Nil, name, List(pcg(clause)), pname("T"), int(1)))
    }

    test("given, unquote as the argument of a parent") {
      val code = "given C($a) with {}"
      val parent = init(pname("C"), List(Term.Quasi(0, tname("a"))))
      assertTree(stat(code))(Defn.Given(Nil, anon, Nil, tplNoBody(parent)))
    }

    test("given, unquotes as a parent and its argument") {
      val code = "given $t($a) with {}"
      val parent = init(Type.Quasi(0, tname("t")), List(Term.Quasi(0, tname("a"))))
      assertTree(stat(code))(Defn.Given(Nil, anon, Nil, tplNoBody(parent)))
    }

    test("given, unquote in parentheses as a condition") {
      val code = "given ($a) => C = 1"
      assertTree(stat(code))(
        Defn
          .GivenAlias(Nil, anon, List(pcg(tpc(Term.Param.Quasi(0, tname("a"))))), pname("C"), int(1)),
      )
    }

    test("case, unquote as a pattern") {
      val code = "x match { case $s => s }"
      assertTree(stat(code))(tmatch(tname("x"), Case(Pat.Quasi(0, tname("s")), None, tname("s"))))
    }

    test("case, unquote as a pattern, guard") {
      val code = "x match { case $s if a => s }"
      assertTree(
        stat(code),
      )(tmatch(tname("x"), Case(Pat.Quasi(0, tname("s")), Some(tname("a")), tname("s"))))
    }

    test("case, unquote as a typed pattern") {
      val code = "x match { case $s: T => s }"
      assertTree(
        stat(code),
      )(tmatch(tname("x"), Case(Pat.Typed(Pat.Quasi(0, tname("s")), pname("T")), None, tname("s"))))
    }

    test("case, unquote in an alternative") {
      val code = "x match { case $s | b => s }"
      assertTree(stat(code))(tmatch(
        tname("x"),
        Case(Pat.Alternative(Pat.Quasi(0, tname("s")), patvar("b")), None, tname("s")),
      ))
    }

    test("case, unquote bound to a pattern") {
      val code = "x match { case $s @ b => s }"
      assertTree(
        stat(code),
      )(tmatch(tname("x"), Case(Pat.Bind(Pat.Quasi(0, tname("s")), patvar("b")), None, tname("s"))))
    }

    test("case, unquote as an extractor") {
      val code = "x match { case $s(b) => s }"
      assertTree(stat(code))(tmatch(
        tname("x"),
        Case(Pat.Extract(Term.Quasi(0, tname("s")), List(patvar("b"))), None, tname("s")),
      ))
    }

    test("case, unquote in an infix pattern") {
      val code = "x match { case $s :: b => s }"
      assertTree(stat(code))(tmatch(
        tname("x"),
        Case(
          Pat.ExtractInfix(Pat.Quasi(0, tname("s")), tname("::"), List(patvar("b"))),
          None,
          tname("s"),
        ),
      ))
    }

    test("case, select from an unquote") {
      val code = "x match { case $s.b => s }"
      assertTree(
        stat(code),
      )(tmatch(tname("x"), Case(Term.Select(Term.Quasi(0, tname("s")), tname("b")), None, tname("s"))))
    }

    test("case, unquote as an infix operator") {
      val code = "x match { case $a $op $b => 1 }"
      assertTree(stat(code))(tmatch(
        tname("x"),
        Case(
          Pat.ExtractInfix(
            Pat.Quasi(0, tname("a")),
            Term.Name.Quasi(0, tname("op")),
            List(Pat.Quasi(0, tname("b"))),
          ),
          None,
          int(1),
        ),
      ))
    }

    test("partial function, unquote as a pattern") {
      val code = "{ case $s => s }"
      assertTree(
        stat(code),
      )(Term.PartialFunction(List(Case(Pat.Quasi(0, tname("s")), None, tname("s")))))
    }

    test("catch, unquote as a pattern") {
      val code = "try a catch { case $s => s }"
      assertTree(stat(code))(Term.Try(
        tname("a"),
        Some(Term.CasesBlock(List(Case(Pat.Quasi(0, tname("s")), None, tname("s"))))),
        None,
      ))
    }

    test("indented cases, unquote as a pattern") {
      val code =
        """|x match
           |  case $s => s
           |  case b => b
           |""".stripMargin
      assertTree(stat(code))(tmatch(
        tname("x"),
        Case(Pat.Quasi(0, tname("s")), None, tname("s")),
        Case(patvar("b"), None, tname("b")),
      ))
    }

    test("unquotes of cases") {
      val code = "x match { case $c; case $d }"
      assertTree(stat(code))(tmatch(tname("x"), Case.Quasi(0, tname("c")), Case.Quasi(0, tname("d"))))
    }

    test("unquotes of a case and of a list of cases") {
      val code = "x match { case $c ..case $d }"
      assertTree(
        stat(code),
      )(tmatch(tname("x"), Case.Quasi(0, tname("c")), Case.Quasi(1, Case.Quasi(0, tname("d")))))
    }

    test("extractor pattern, unquote as a sequence") {
      val code = "x match { case A($s*) => s }"
      assertTree(stat(code))(tmatch(
        tname("x"),
        Case(
          Pat.Extract(tname("A"), List(Pat.Repeated(Term.Name.Quasi(0, tname("s"))))),
          None,
          tname("s"),
        ),
      ))
    }

    test("extractor pattern, unquote as a sequence after a colon") {
      val code = "a match { case List($xs: _*) => }"
      assertTree(stat(code))(tmatch(
        tname("a"),
        Case(
          Pat.Extract(tname("List"), List(Pat.Bind(Pat.Quasi(0, tname("xs")), Pat.SeqWildcard()))),
          None,
          blk(),
        ),
      ))
    }

    test("generator, unquote as a pattern") {
      val code = "for ($x <- y) yield x"
      assertTree(
        stat(code),
      )(Term.ForYield(List(Enumerator.Generator(Pat.Quasi(0, tname("x")), tname("y"))), tname("x")))
    }

    test("generator, unquote as a typed pattern") {
      val code = "for ($x: T <- y) yield x"
      assertTree(stat(code))(Term.ForYield(
        Term.EnumeratorsBlock(List(
          Enumerator.Generator(Pat.Typed(Pat.Quasi(0, tname("x")), pname("T")), tname("y")),
        )),
        tname("x"),
      ))
    }

    test("generator, unquote as an extractor") {
      val code = "for ($x(a) <- y) yield x"
      assertTree(stat(code))(Term.ForYield(
        Term.EnumeratorsBlock(List(
          Enumerator.Generator(Pat.Extract(Term.Quasi(0, tname("x")), List(patvar("a"))), tname("y")),
        )),
        tname("x"),
      ))
    }

    test("generator, unquote bound to a pattern") {
      val code = "for ($x @ a <- y) yield x"
      assertTree(stat(code))(Term.ForYield(
        Term.EnumeratorsBlock(List(
          Enumerator.Generator(Pat.Bind(Pat.Quasi(0, tname("x")), patvar("a")), tname("y")),
        )),
        tname("x"),
      ))
    }

    test("generator, unquote in an infix pattern") {
      val code = "for ($x :: a <- y) yield x"
      assertTree(stat(code))(Term.ForYield(
        Term.EnumeratorsBlock(List(Enumerator.Generator(
          Pat.ExtractInfix(Pat.Quasi(0, tname("x")), tname("::"), List(patvar("a"))),
          tname("y"),
        ))),
        tname("x"),
      ))
    }

    test("generator, select from an unquote") {
      val code = "for ($x.a <- y) yield x"
      assertTree(stat(code))(Term.ForYield(
        Term.EnumeratorsBlock(List(
          Enumerator.Generator(Term.Select(Term.Quasi(0, tname("x")), tname("a")), tname("y")),
        )),
        tname("x"),
      ))
    }

    test("value in a for, unquote as a typed pattern") {
      val code = "for { a <- b; $x: T = y } yield x"
      assertTree(stat(code))(Term.ForYield(
        Term.EnumeratorsBlock(List(
          Enumerator.Generator(patvar("a"), tname("b")),
          Enumerator.Val(Pat.Typed(Pat.Quasi(0, tname("x")), pname("T")), tname("y")),
        )),
        tname("x"),
      ))
    }

    test("unquotes of enumerators") {
      val code = "for ($e; $d) yield x"
      assertTree(stat(code))(Term.ForYield(
        List(Enumerator.Quasi(0, tname("e")), Enumerator.Quasi(0, tname("d"))),
        tname("x"),
      ))
    }

    test("unquote of an enumerator, guard") {
      val code = "for ($e if a) yield x"
      assertTree(
        stat(code),
      )(Term.ForYield(List(Enumerator.Quasi(0, tname("e")), Enumerator.Guard(tname("a"))), tname("x")))
    }

    test("unquote of an enumerator without delimiters") {
      val code = "for $e yield x"
      assertTree(stat(code))(Term.ForYield(List(Enumerator.Quasi(0, tname("e"))), tname("x")))
    }

    test("inline match on an unquote") {
      val code = "inline $x match { case 1 => 2 }"
      assertTree(
        stat(code),
      )(tmatch(Mod.Inline())(Term.Quasi(0, tname("x")), Case(int(1), None, int(2))))
    }

    test("inline match on an application of an unquote") {
      val code = "inline $f(1) match { case 1 => 2 }"
      assertTree(
        stat(code),
      )(tmatch(Mod.Inline())(tapply(Term.Quasi(0, tname("f")), int(1)), Case(int(1), None, int(2))))
    }

    test("inline match on a select from an unquote") {
      val code = "inline $x.y match { case 1 => 2 }"
      assertTree(stat(code))(tmatch(Mod.Inline())(
        Term.Select(Term.Quasi(0, tname("x")), tname("y")),
        Case(int(1), None, int(2)),
      ))
    }

    test("inline match on an unquote as a body") {
      val code = "def f = inline $x match { case 1 => 2 }"
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        Nil,
        None,
        tmatch(Mod.Inline())(Term.Quasi(0, tname("x")), Case(int(1), None, int(2))),
      ))
    }

    test("inline without a match, unquote") {
      val code = "inline $x"
      interceptMessage[ParseException](
        """|<input>:1: error: `inline` must be followed by an `if` or a `match`
           |inline $x
           |       ^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("inline without a match, infix with an unquote") {
      val code = "inline $op b"
      interceptMessage[ParseException](
        """|<input>:1: error: `inline` must be followed by an `if` or a `match`
           |inline $op b
           |       ^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("inline, unquote, class on the next line") {
      val code =
        """|{
           |  inline $x
           |  class A
           |}
           |""".stripMargin
      assertTree(stat(code))(blk(
        Defn.Class(List(Mod.Inline(), Mod.Quasi(0, tname("x"))), pname("A"), Nil, ctor, tplNoBody()),
      ))
    }

    test("inline definition, unquote of a modifier") {
      val code = "inline $m def f = 1"
      assertTree(
        stat(code),
      )(Defn.Def(List(Mod.Inline(), Mod.Quasi(0, tname("m"))), tname("f"), Nil, None, int(1)))
    }

    test("infix inline, unquote") {
      val code = "a inline $x"
      assertTree(stat(code))(tinfix(tname("a"), tname("inline"), Term.Quasi(0, tname("x"))))
    }

    test("parameter with an unknown modifier, unquote") {
      val code = "def f(consume $x: T): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(Term.Param(
          List(Mod.SoftUnknown("consume")),
          Name.Quasi(0, tname("x")),
          Some(pname("T")),
          None,
        )))),
        pname("Int"),
      ))
    }

    test("class parameter with an unknown modifier, unquote") {
      val code = "class A(consume $x: T)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctorp(Term.Param(
          List(Mod.SoftUnknown("consume")),
          Name.Quasi(0, tname("x")),
          Some(pname("T")),
          None,
        )),
        tplNoBody(),
      ))
    }

    test("unknown modifier, unquote of a modifier") {
      val code = "update $m def f: Int"
      assertTree(stat(code))(Decl.Def(
        List(Mod.SoftUnknown("update"), Mod.Quasi(0, tname("m"))),
        tname("f"),
        Nil,
        pname("Int"),
      ))
    }

    test("transparent, unquote as a modifier of a trait") {
      val code = "transparent $m trait S"
      assertTree(stat(code))(
        Defn
          .Trait(List(Mod.Transparent(), Mod.Quasi(0, tname("m"))), pname("S"), Nil, ctor, tplNoBody()),
      )
    }

    test("transparent, unquote as a modifier of a function") {
      val code = "transparent $m def f = 1"
      assertTree(
        stat(code),
      )(Defn.Def(List(Mod.Transparent(), Mod.Quasi(0, tname("m"))), tname("f"), Nil, None, int(1)))
    }

    test("transparent, unquote before inline") {
      val code = "transparent $m inline def f = 1"
      assertTree(stat(code))(Defn.Def(
        List(Mod.Transparent(), Mod.Quasi(0, tname("m")), Mod.Inline()),
        tname("f"),
        Nil,
        None,
        int(1),
      ))
    }

    test("transparent, unquote alone") {
      val code = "transparent $x"
      assertTree(stat(code))(Term.SelectPostfix(tname("transparent"), Term.Name.Quasi(0, tname("x"))))
    }

    test("transparent, unquote, class on the next line") {
      val code =
        """|{
           |  transparent $x
           |  class A
           |}
           |""".stripMargin
      assertTree(stat(code))(blk(
        Term.SelectPostfix(tname("transparent"), Term.Name.Quasi(0, tname("x"))),
        Defn.Class(Nil, pname("A"), Nil, ctor, tplNoBody()),
      ))
    }

    test("into, unquote as a modifier of a class") {
      val code = "into $m class B"
      assertTree(
        stat(code),
      )(Defn.Class(List(Mod.Into(), Mod.Quasi(0, tname("m"))), pname("B"), Nil, ctor, tplNoBody()))
    }

    test("inline, sequence of modifiers") {
      val code = "inline ..$m def f = 1"
      assertTree(stat(code))(Defn.Def(
        List(Mod.Inline(), Mod.Quasi(1, Mod.Quasi(0, tname("m")))),
        tname("f"),
        Nil,
        None,
        int(1),
      ))
    }

    test("transparent, sequence of modifiers of a trait") {
      val code = "transparent ..$m trait S"
      assertTree(stat(code))(Defn.Trait(
        List(Mod.Transparent(), Mod.Quasi(1, Mod.Quasi(0, tname("m")))),
        pname("S"),
        Nil,
        ctor,
        tplNoBody(),
      ))
    }

    test("unknown modifier, sequence of modifiers") {
      val code = "update ..$m def f: Int"
      assertTree(stat(code))(Decl.Def(
        List(Mod.SoftUnknown("update"), Mod.Quasi(1, Mod.Quasi(0, tname("m")))),
        tname("f"),
        Nil,
        pname("Int"),
      ))
    }

    test("class parameter after an annotation, unquote as its modifier") {
      val code = "class A @a($m val c: C)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        Ctor.Primary(
          List(Mod.Annot(init(pname("a")))),
          anon,
          List(tpc(tparam(List(Mod.Quasi(0, tname("m")), Mod.ValParam()), "c", pname("C")))),
        ),
        tplNoBody(),
      ))
    }

    test("using parameter without a name, unquote as its type") {
      val code = "def f(using $t): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(Mod.Using(), tparam(List(Mod.Using()), "", Type.Quasi(0, tname("t")))))),
        pname("Int"),
      ))
    }

    test("using parameters without a name, unquote as a type") {
      val code = "def f(using $t, B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          tparam(List(Mod.Using()), "", Type.Quasi(0, tname("t"))),
          tparam(List(Mod.Using()), "", pname("B")),
        ))),
        pname("Int"),
      ))
    }

    test("using parameter without a name, unquote as a type constructor") {
      val code = "def f(using $t[A]): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(
          tpc(Mod.Using(), tparam(List(Mod.Using()), "", papply(Type.Quasi(0, tname("t")), pname("A")))),
        )),
        pname("Int"),
      ))
    }

    test("using parameter without a name, select from an unquote") {
      val code = "def f(using $t.B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          tparam(List(Mod.Using()), "", Type.Select(Term.Ref.Quasi(0, tname("t")), pname("B"))),
        ))),
        pname("Int"),
      ))
    }

    test("using parameter without a name, function type from an unquote") {
      val code = "def f(using $a => B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(
          tpc(Mod.Using(), tparam(List(Mod.Using()), "", pfunc(Type.Quasi(0, tname("a")))(pname("B")))),
        )),
        pname("Int"),
      ))
    }

    test("using parameter without a name, context function type from an unquote") {
      val code = "def f(using $a ?=> B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          tparam(List(Mod.Using()), "", pctxfunc(Type.Quasi(0, tname("a")))(pname("B"))),
        ))),
        pname("Int"),
      ))
    }

    test("using parameter without a name, unquote with a symbolic operator") {
      val code = "def f(using $a & B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          tparam(List(Mod.Using()), "", pinfix(Type.Quasi(0, tname("a")), "&", pname("B"))),
        ))),
        pname("Int"),
      ))
    }

    test("using parameter without a name, unquote with a name as an operator") {
      val code = "def f(using $a Or B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          tparam(List(Mod.Using()), "", pinfix(Type.Quasi(0, tname("a")), "Or", pname("B"))),
        ))),
        pname("Int"),
      ))
    }

    test("using parameter without a name, unquote with a compound type") {
      val code = "def f(using $a with B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          tparam(List(Mod.Using()), "", Type.With(Type.Quasi(0, tname("a")), pname("B"))),
        ))),
        pname("Int"),
      ))
    }

    test("using parameter without a name, refinement of an unquote") {
      val code = "def f(using $a { type T = B }): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          tparam(
            List(Mod.Using()),
            "",
            Type.Refine(
              Some(Type.Quasi(0, tname("a"))),
              Stat.Block(List(Defn.Type(Nil, pname("T"), Nil, pname("B"), bounds(cb = Nil)))),
            ),
          ),
        ))),
        pname("Int"),
      ))
    }

    test("using parameter without a name, annotation of an unquote") {
      val code = "def f(using $a @b): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          tparam(
            List(Mod.Using()),
            "",
            Type.Annotate(Type.Quasi(0, tname("a")), List(Mod.Annot(init(pname("b"))))),
          ),
        ))),
        pname("Int"),
      ))
    }

    test("using parameter without a name, unquote of a repeated type") {
      val code = "def f(using $a*): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(
          pcg(tpc(Mod.Using(), tparam(List(Mod.Using()), "", Type.Repeated(Type.Quasi(0, tname("a")))))),
        ),
        pname("Int"),
      ))
    }

    test("using parameter without a name, inline, function type from an unquote") {
      val code = "def f(using inline $a => B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          tparam(List(Mod.Using(), Mod.Inline()), "", pfunc(Type.Quasi(0, tname("a")))(pname("B"))),
        ))),
        pname("Int"),
      ))
    }

    test("using parameter without a name, unquote of a modifier, name") {
      val code = "def f(using $m B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(Mod.Using(), tparam(List(Mod.Using(), Mod.Quasi(0, tname("m"))), "", pname("B"))))),
        pname("Int"),
      ))
    }

    test("using parameter without a name, unquote of a modifier, function type") {
      val code = "def f(using $m B => C): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          tparam(List(Mod.Using(), Mod.Quasi(0, tname("m"))), "", pfunc(pname("B"))(pname("C"))),
        ))),
        pname("Int"),
      ))
    }

    test("using parameter, unquote of a modifier, name and type") {
      val code = "def f(using $m x: B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(Mod.Using(), tparam(List(Mod.Using(), Mod.Quasi(0, tname("m"))), "x", pname("B"))))),
        pname("Int"),
      ))
    }

    test("using parameter, unquote of a modifier, unquote and type") {
      val code = "def f(using $m $x: B): Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(
          Mod.Using(),
          Term.Param(
            List(Mod.Using(), Mod.Quasi(0, tname("m"))),
            Name.Quasi(0, tname("x")),
            Some(pname("B")),
            None,
          ),
        ))),
        pname("Int"),
      ))
    }

    test("implicit parameter without a name, unquote as its type") {
      val code = "def f(implicit $p) = 1"
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(Mod.Implicit(), tparam(List(Mod.Implicit()), "", Type.Quasi(0, tname("p")))))),
        None,
        int(1),
      ))
    }

    test("parameter without a name, unquote before a repeated type") {
      val code = "def f($m B*) = 1"
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(tparam(
          "",
          Type.AnonymousLambda(pinfix(Type.Quasi(0, tname("m")), "B", Type.AnonymousParam(None))),
        )))),
        None,
        int(1),
      ))
    }

    test("parameter without a name, unquote before a refined type") {
      val code = "def f($m B { type T = C }) = 1"
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(tparam(
          "",
          pinfix(
            Type.Quasi(0, tname("m")),
            "B",
            Type.Refine(
              None,
              Stat.Block(List(Defn.Type(Nil, pname("T"), Nil, pname("C"), bounds(cb = Nil)))),
            ),
          ),
        )))),
        None,
        int(1),
      ))
    }

    test("parameter without a name, two unquotes before a type") {
      val code = "def f($m $n B) = 1"
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(tparam(
          "",
          Type.ApplyInfix(Type.Quasi(0, tname("m")), Type.Name.Quasi(0, tname("n")), pname("B")),
        )))),
        None,
        int(1),
      ))
    }

    test("parameter, two unquotes") {
      val code = "def f($m $p) = 1"
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        List(pcg(tpc(tparam(List(Mod.Quasi(0, tname("m"))), "", Type.Quasi(0, tname("p")))))),
        None,
        int(1),
      ))
    }

    test("class parameter, val and an unquote") {
      val code = "class A(val $p)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctorp(tparam(List(Mod.ValParam()), "", Type.Quasi(0, tname("p")))),
        tplNoBody(),
      ))
    }

    test("class parameter, annotation, unquote") {
      val code = "class A(@$b $a)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctorp(tparam(List(Mod.Annot.Quasi(0, tname("b"))), "", Type.Quasi(0, tname("a")))),
        tplNoBody(),
      ))
    }

    test("class parameter without a name, function type from an unquote") {
      val code = "class A($a => B)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctorp(tparam("", pfunc(Type.Quasi(0, tname("a")))(pname("B")))),
        tplNoBody(),
      ))
    }

    test("class parameter, unquote of a modifier, private val") {
      val code = "class A($m private val x: B)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctorp(
          tparam(List(Mod.Quasi(0, tname("m")), Mod.Private(anon), Mod.ValParam()), "x", pname("B")),
        ),
        tplNoBody(),
      ))
    }

    test("type in parentheses, unquote, refinement in braces") {
      val code = "def f: ($a { type T = B }) = 1"
      assertTree(stat(code))(Defn.Def(
        Nil,
        tname("f"),
        Nil,
        Some(Type.Refine(
          Some(Type.Quasi(0, tname("a"))),
          Stat.Block(List(Defn.Type(Nil, pname("T"), Nil, pname("B"), bounds(cb = Nil)))),
        )),
        int(1),
      ))
    }

    test("type, select from an unquote") {
      val code = "a: $b.C"
      assertTree(
        stat(code),
      )(Term.Ascribe(tname("a"), Type.Select(Term.Ref.Quasi(0, tname("b")), pname("C"))))
    }

    test("type argument, select from an unquote") {
      val code = "a: A[$b.C]"
      assertTree(stat(code))(Term.Ascribe(
        tname("a"),
        papply(pname("A"), Type.Select(Term.Ref.Quasi(0, tname("b")), pname("C"))),
      ))
    }

    test("type, unquote selected from an unquote") {
      val code = "a: $b.$C"
      assertTree(stat(code))(Term.Ascribe(
        tname("a"),
        Type.Select(Term.Ref.Quasi(0, tname("b")), Type.Name.Quasi(0, tname("C"))),
      ))
    }

    test("type, unquote in the middle of a path") {
      val code = "a: b.$c.D"
      assertTree(stat(code))(Term.Ascribe(
        tname("a"),
        Type.Select(Term.Select(tname("b"), Term.Name.Quasi(0, tname("c"))), pname("D")),
      ))
    }

    test("parent, unquote as a type constructor") {
      val code = "class A extends $B[Int]"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(List(init(papply(Type.Quasi(0, tname("B")), pname("Int")))), Nil),
      ))
    }

    test("parent, unquote as a type constructor, arguments") {
      val code = "class A extends $B[Int](1)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(List(init(papply(Type.Quasi(0, tname("B")), pname("Int")), List(int(1)))), Nil),
      ))
    }

    test("parent, select from an unquote") {
      val code = "class A extends $B.C"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(List(init(Type.Select(Term.Ref.Quasi(0, tname("B")), pname("C")))), Nil),
      ))
    }

    test("parent, unquote, arguments") {
      val code = "class A extends $B(1)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(List(init(Type.Quasi(0, tname("B")), List(int(1)))), Nil),
      ))
    }

    test("parent, unquote with an annotation") {
      val code = "class A extends $b @a"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          List(init(Type.Annotate(Type.Quasi(0, tname("b")), List(Mod.Annot(init(pname("a"))))))),
          Nil,
        ),
      ))
    }

    test("annotation of a parent, unquote, arguments") {
      val code = "class A extends B @$a(1)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(
          List(
            init(Type.Annotate(pname("B"), List(Mod.Annot(init(Type.Quasi(0, tname("a")), List(int(1))))))),
          ),
          Nil,
        ),
      ))
    }

    test("second parent, unquote as a type constructor") {
      val code = "class A extends B with $C[Int]"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctor,
        tpl(List(init(pname("B")), init(papply(Type.Quasi(0, tname("C")), pname("Int")))), Nil),
      ))
    }

    test("new, unquote as a type constructor") {
      val code = "new $B[Int]"
      assertTree(stat(code))(Term.New(init(papply(Type.Quasi(0, tname("B")), pname("Int")))))
    }

    test("new, select from an unquote") {
      val code = "new $B.C"
      assertTree(stat(code))(Term.New(init(Type.Select(Term.Ref.Quasi(0, tname("B")), pname("C")))))
    }

    test("new, projection from an unquote") {
      val code = "new $B#C"
      assertTree(stat(code))(Term.New(init(Type.Project(Type.Quasi(0, tname("B")), pname("C")))))
    }

    test("new, unquote") {
      val code = "new $B"
      assertTree(stat(code))(Term.New(Init.Quasi(0, tname("B"))))
    }

    test("annotation of a definition, unquote, arguments") {
      val code = "@$a(1) def f = 1"
      assertTree(stat(code))(Defn.Def(
        List(Mod.Annot(init(Type.Quasi(0, tname("a")), List(int(1))))),
        tname("f"),
        Nil,
        None,
        int(1),
      ))
    }

    test("annotation of a definition, unquote as a type constructor") {
      val code = "@$a[T] def f = 1"
      assertTree(stat(code))(Defn.Def(
        List(Mod.Annot(init(papply(Type.Quasi(0, tname("a")), pname("T"))))),
        tname("f"),
        Nil,
        None,
        int(1),
      ))
    }

    test("annotation of a definition, select from an unquote") {
      val code = "@$a.b def f = 1"
      assertTree(stat(code))(Defn.Def(
        List(Mod.Annot(init(Type.Select(Term.Ref.Quasi(0, tname("a")), pname("b"))))),
        tname("f"),
        Nil,
        None,
        int(1),
      ))
    }

    test("annotation of a definition, unquote") {
      val code = "@$a def f = 1"
      assertTree(
        stat(code),
      )(Defn.Def(List(Mod.Annot.Quasi(0, tname("a"))), tname("f"), Nil, None, int(1)))
    }

    test("value, annotation without a type, unquote") {
      val code = "val x: @$a = 1"
      assertTree(stat(code))(Defn.Val(
        Nil,
        List(patvar("x")),
        Some(Type.Annotate(Type.AnonymousName(), List(Mod.Annot.Quasi(0, tname("a"))))),
        int(1),
      ))
    }

    test("value, annotation without a type, select from an unquote") {
      val code = "val x: @$a.b = 1"
      assertTree(stat(code))(Defn.Val(
        Nil,
        List(patvar("x")),
        Some(Type.Annotate(
          Type.AnonymousName(),
          List(Mod.Annot(init(Type.Select(Term.Ref.Quasi(0, tname("a")), pname("b"))))),
        )),
        int(1),
      ))
    }

    test("annotation of a constructor, unquote, parameters") {
      val code = "class A @$a (x: Int)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        Ctor.Primary(List(Mod.Annot.Quasi(0, tname("a"))), anon, List(tpc(tparam("x", pname("Int"))))),
        tplNoBody(),
      ))
    }

    test("annotation of a constructor, unquote, no arguments, parameters") {
      val code = "class A @$a() (x: Int)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        Ctor.Primary(
          List(Mod.Annot.Quasi(0, tname("a"))),
          anon,
          List(tpc(), tpc(tparam("x", pname("Int")))),
        ),
        tplNoBody(),
      ))
    }

    test("annotation of a constructor, unquote as a type constructor, parameters") {
      val code = "class A @$a[T] (x: Int)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        Ctor.Primary(
          List(Mod.Annot(init(papply(Type.Quasi(0, tname("a")), pname("T"))))),
          anon,
          List(tpc(tparam("x", pname("Int")))),
        ),
        tplNoBody(),
      ))
    }

    test("annotation of a type, unquote, arguments") {
      val code = "a: B @$c(d)"
      assertTree(stat(code))(Term.Ascribe(
        tname("a"),
        Type.Annotate(pname("B"), List(Mod.Annot(init(Type.Quasi(0, tname("c")), List(tname("d")))))),
      ))
    }

    test("annotation of a term, unquote, arguments") {
      val code = "a: @$b(c)"
      assertTree(
        stat(code),
      )(Term.Annotate(tname("a"), List(Mod.Annot(init(Type.Quasi(0, tname("b")), List(tname("c")))))))
    }

    test("annotations of a new type, ellipsis, arguments") {
      val code = "new B ..@$cs(d)"
      assertTree(stat(code))(Term.New(init(
        Type.Annotate(pname("B"), List(Mod.Annot.Quasi(1, Mod.Annot.Quasi(0, tname("cs"))))),
        List(tname("d")),
      )))
    }

    test("annotation as a modifier, unquote, arguments") {
      val code = "@$a(b)"
      assertTree(parseMod(code))(Mod.Annot(init(Type.Quasi(0, tname("a")), List(tname("b")))))
    }

    test("annotation of a type, unquote as a type constructor") {
      val code = "a: B @$c[T]"
      assertTree(stat(code))(Term.Ascribe(
        tname("a"),
        Type.Annotate(pname("B"), List(Mod.Annot(init(papply(Type.Quasi(0, tname("c")), pname("T")))))),
      ))
    }

    test("import, unquote") {
      val code = "import a.$b"
      assertTree(stat(code))(Import(List(Importer(tname("a"), Importee.Name(Name.Quasi(0, tname("b")))))))
    }

    test("import, unquote with a new name") {
      val code = "import a.$b as c"
      assertTree(stat(code))(Import(
        List(Importer(tname("a"), Importee.Rename(Name.Quasi(0, tname("b")), Name("c")))),
      ))
    }

    test("import without a qualifier, unquote with a new name") {
      val code = "import $a as c"
      assertTree(stat(code))(Import(
        List(Importer(Term.Anonymous(), Importee.Rename(Name.Quasi(0, tname("a")), Name("c")))),
      ))
    }

    test("import of a given, unquote as its type") {
      val code = "import a.given $T"
      assertTree(stat(code))(Import(List(Importer(tname("a"), Importee.Given(Type.Quasi(0, tname("T")))))))
    }

    test("import of a given in braces, unquote as its type") {
      val code = "import a.{given $T}"
      assertTree(stat(code))(Import(
        List(Importer(tname("a"), Importee.Clause(List(Importee.Given(Type.Quasi(0, tname("T"))))))),
      ))
    }

    test("type, unquote at the end of a path") {
      val code = "a: a.b.$C"
      assertTree(stat(code))(Term.Ascribe(
        tname("a"),
        Type.Select(Term.Select(tname("a"), tname("b")), Type.Name.Quasi(0, tname("C"))),
      ))
    }

    test("case, unquote at the end of a path") {
      val code = "a match { case a.b.$C => x }"
      assertTree(stat(code))(tmatch(
        tname("a"),
        Case(
          Term.Select(Term.Select(tname("a"), tname("b")), Term.Name.Quasi(0, tname("C"))),
          None,
          tname("x"),
        ),
      ))
    }

    test("package, unquote at the end of a path") {
      val code = "package a.b.$c { }"
      assertTree(stat(code))(Pkg(
        Term.Select(Term.Select(tname("a"), tname("b")), Term.Name.Quasi(0, tname("c"))),
        Pkg.Body(Nil),
      ))
    }

    test("import, select from an unquote") {
      val code = "import a.$b.c"
      assertTree(stat(code))(Import(List(
        Importer(Term.Select(tname("a"), Term.Name.Quasi(0, tname("b"))), Importee.Name(Name("c"))),
      )))
    }

    test("import, unquotes in the middle and at the end of a path") {
      val code = "import a.$b.$c"
      assertTree(stat(code))(Import(List(Importer(
        Term.Select(tname("a"), Term.Name.Quasi(0, tname("b"))),
        Importee.Name(Name.Quasi(0, tname("c"))),
      ))))
    }

    test("import, select from a select of an unquote") {
      val code = "import a.b.$c.{given}"
      assertTree(stat(code))(Import(List(Importer(
        Term.Select(Term.Select(tname("a"), tname("b")), Term.Name.Quasi(0, tname("c"))),
        Importee.Clause(List(Importee.GivenAll())),
      ))))
    }

    test("export, unquote") {
      val code = "export a.$b"
      assertTree(stat(code))(Export(List(Importer(tname("a"), Importee.Name(Name.Quasi(0, tname("b")))))))
    }

    test("named tuple type, unquote as a name") {
      val code = "a: ($x: Int, y: B)"
      assertTree(stat(code))(Term.Ascribe(
        tname("a"),
        Type.Tuple(List(
          Type.TypedParam(Type.Name.Quasi(0, tname("x")), pname("Int"), Nil),
          Type.TypedParam(pname("y"), pname("B"), Nil),
        )),
      ))
    }

    test("named type argument, unquote as a name") {
      val code = "a: F[$X = Int]"
      assertTree(stat(code))(Term.Ascribe(
        tname("a"),
        papply(pname("F"), Type.Assign(Type.Name.Quasi(0, tname("X")), pname("Int"))),
      ))
    }

    test("context bound with a name, unquote as its type") {
      val code = "def f[A: $B as c]: Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(List(Type.Param(
          Nil,
          pname("A"),
          Nil,
          bounds(cb = List(Type.BoundsAlias(pname("c"), Type.Quasi(0, tname("B"))))),
        )))),
        pname("Int"),
      ))
    }

    test("context bound with a name, unquote as its name") {
      val code = "def f[A: B as $c]: Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(List(Type.Param(
          Nil,
          pname("A"),
          Nil,
          bounds(cb = List(Type.BoundsAlias(Type.Name.Quasi(0, tname("c")), pname("B")))),
        )))),
        pname("Int"),
      ))
    }

    test("context bound with a name, unquotes as its type and its name") {
      val code = "def f[A: $B as $c]: Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(List(Type.Param(
          Nil,
          pname("A"),
          Nil,
          bounds(cb = List(Type.BoundsAlias(Type.Name.Quasi(0, tname("c")), Type.Quasi(0, tname("B"))))),
        )))),
        pname("Int"),
      ))
    }

    test("context bound with a name, unquotes as its type argument and its name") {
      val code = "def f[A: B[$C] as $c]: Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(List(Type.Param(
          Nil,
          pname("A"),
          Nil,
          bounds(cb =
            List(Type.BoundsAlias(
              Type.Name.Quasi(0, tname("c")),
              papply(pname("B"), Type.Quasi(0, tname("C"))),
            )),
          ),
        )))),
        pname("Int"),
      ))
    }

    test("context bound, unquote as an operator") {
      val code = "def f[A: B $op C]: Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(List(Type.Param(
          Nil,
          pname("A"),
          Nil,
          bounds(cb = List(Type.ApplyInfix(pname("B"), Type.Name.Quasi(0, tname("op")), pname("C")))),
        )))),
        pname("Int"),
      ))
    }

    test("context bound, unquotes as an operator and its arguments") {
      val code = "def f[A: $B $op $C]: Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(List(Type.Param(
          Nil,
          pname("A"),
          Nil,
          bounds(cb =
            List(Type.ApplyInfix(
              Type.Quasi(0, tname("B")),
              Type.Name.Quasi(0, tname("op")),
              Type.Quasi(0, tname("C")),
            )),
          ),
        )))),
        pname("Int"),
      ))
    }

    test("given, ellipsis as its parameter clauses") {
      val code = "given (...$pss): T = 1"
      val clause = Term.ParamClause.Quasi(1, Term.ParamClause.Quasi(0, tname("pss")))
      val tree = Defn.GivenAlias(Nil, anon, List(pcg(clause)), pname("T"), int(1))
      interceptMessage[UnsupportedOperationException]("unsupported splicing position")(
        assertTree(stat(code))(tree),
      )
    }

    test("def, ellipsis as its parameter clause groups") {
      val code = "def f(....$gs): T = 1"
      val group = Member.ParamClauseGroup.Quasi(1, Member.ParamClauseGroup.Quasi(0, tname("gs")))
      val tree = Defn.Def(Nil, tname("f"), List(group), Some(pname("T")), int(1))
      assertTree(stat(code))(tree)
    }

    test("def, ellipsis as its parameter clauses") {
      val code = "def f(...$pss): T = 1"
      val clause = Term.ParamClause.Quasi(1, Term.ParamClause.Quasi(0, tname("pss")))
      val tree = Defn.Def(Nil, tname("f"), List(pcg(clause)), Some(pname("T")), int(1))
      interceptMessage[UnsupportedOperationException]("unsupported splicing position")(
        assertTree(stat(code))(tree),
      )
    }

    test("def, ellipsis as its parameter clauses, reprint") {
      val tree = stat("def f(...$pss): T = 1")
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(tree.reprint)
    }

    test("def, ellipsis as its parameter clauses, comment before the paren") {
      val tree = stat("def f(...$pss /* c */)")
      val struct =
        """|Decl.Def(
           |  Nil,
           |  Term.Name("f"),
           |  List(
           |    Member.ParamClauseGroup(
           |      Type.ParamClause(Nil),
           |      List(
           |        Term.ParamClause.Quasi(
           |          1,
           |          Term.ParamClause.Quasi(
           |            0,
           |            Term.Name("pss")
           |          )
           |        ) /* c */
           |      )
           |    )
           |  ),
           |  Type.Name("Unit")
           |)
           |""".stripMargin
      interceptMessage[UnsupportedOperationException]("unsupported splicing position")(
        assertStruct(tree)(struct),
      )
    }

    test("def, ellipsis as its parameter clause") {
      val code = "def f(..$ps): T = 1"
      val clause = Term.ParamClause.Quasi(0, Term.ParamClause.Quasi(0, tname("ps")))
      val tree = Defn.Def(Nil, tname("f"), List(pcg(clause)), Some(pname("T")), int(1))
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    test("def, ellipsis as its type parameter clause") {
      val code = "def f[..$ts]: T = 1"
      val clause = Type.ParamClause.Quasi(0, Type.ParamClause.Quasi(0, tname("ts")))
      val tree = Defn.Def(Nil, tname("f"), List(pcg(clause)), Some(pname("T")), int(1))
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    test("class, ellipses as its parameter clauses and the arguments of its parent") {
      val code = "class C(...$pss) extends D(...$ass)"
      val params = Term.ParamClause.Quasi(1, Term.ParamClause.Quasi(0, tname("pss")))
      val args = Term.ArgClause.Quasi(1, Term.ArgClause.Quasi(0, tname("ass")))
      val ctor = Ctor.Primary(Nil, anon, List(params))
      val tree = Defn.Class(Nil, pname("C"), Nil, ctor, tplNoBody(init(pname("D"), args)))
      interceptMessage[UnsupportedOperationException]("unsupported splicing position")(
        assertTree(stat(code))(tree),
      )
    }

    test("apply, ellipsis as its argument clauses") {
      val code = "f(...$ass)"
      val args = Term.ArgClause.Quasi(1, Term.ArgClause.Quasi(0, tname("ass")))
      val tree = Term.Apply(tname("f"), args)
      interceptMessage[UnsupportedOperationException]("unsupported splicing position")(
        assertTree(stat(code))(tree),
      )
    }

    test("apply, ellipsis as its argument clause") {
      val code = "f(..$as)"
      val args = Term.ArgClause.Quasi(0, Term.ArgClause.Quasi(0, tname("as")))
      val tree = Term.Apply(tname("f"), args)
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    test("infix, ellipsis as its argument clause") {
      val code = "a op (..$as)"
      val args = Term.ArgClause.Quasi(0, Term.ArgClause.Quasi(0, tname("as")))
      val tree = Term.ApplyInfix(tname("a"), tname("op"), Type.ArgClause(Nil), args)
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    test("type application, ellipsis as its argument clause") {
      val code = "f[..$ts]"
      val args = Type.ArgClause.Quasi(0, Type.ArgClause.Quasi(0, tname("ts")))
      val tree = Term.ApplyType(tname("f"), args)
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    test("function, ellipsis as its parameter clause") {
      val code = "(..$ps) => 1"
      val clause = Term.ParamClause.Quasi(0, Term.ParamClause.Quasi(0, tname("ps")))
      val tree = Term.Function(clause, int(1))
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    test("function type, ellipsis as its parameter clause") {
      val code = "type F = (..$ts) => A"
      val clause = Type.FuncParamClause.Quasi(0, Type.FuncParamClause.Quasi(0, tname("ts")))
      val tree = Defn.Type(Nil, pname("F"), Nil, pfunc(clause, pname("A")), noBounds)
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    test("case, ellipsis as the argument clause of an extractor") {
      val code = "x match { case C(..$ps) => 1 }"
      val args = Pat.ArgClause.Quasi(0, Pat.ArgClause.Quasi(0, tname("ps")))
      val tree = tmatch(tname("x"), Case(Pat.Extract(tname("C"), args), None, int(1)))
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    test("case, ellipsis as the argument clause of an infix extractor") {
      val code = "x match { case a C (..$ps) => 1 }"
      val args = Pat.ArgClause.Quasi(0, Pat.ArgClause.Quasi(0, tname("ps")))
      val pat = Pat.ExtractInfix(patvar("a"), tname("C"), args)
      val tree = tmatch(tname("x"), Case(pat, None, int(1)))
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        assertTree(stat(code))(tree),
      )
    }

    checkWrongReprint("def f(....$gs): T = 1")("def f..$gs: T = 1")
    checkWrongReprint("def f(..$ps): T = 1")("unsupported unquoting position")
    checkWrongReprint("def f(..$ps)(a: A): T = 1")("unsupported unquoting position")
    checkWrongReprint("def f[..$ts](...$pss): T")("unsupported unquoting position")
    checkWrongReprint("def f($p): T = 1")("unsupported unquoting position")
    checkWrongReprint("def f(a: A, ..$ps): T = 1")("unsupported splicing position")
    checkWrongReprint("def f(${p.q}, ..${ps.qs}): T = 1")("unsupported unquoting position")
    checkReprint("def f(a: $t): T = 1")("def f(a: $t): T = 1")
    checkReprint("def f(using $p): T = 1")("def f(using $p): T = 1")
    checkWrongReprint("def f(/* c */ ...$pss): T = 1")("unsupported unquoting position")
    checkWrongReprint("def f(...$pss /* c */): T = 1")("unsupported unquoting position")
    checkWrongReprint("def f(..$ps) /* c */ (a: A): T = 1")("unsupported unquoting position")
    checkWrongReprint("def f[/* c */ ..$ts]: T = 1")("unsupported unquoting position")
    checkReprint("def f[$t]: T = 1")("def f[$t]: T = 1")
    checkReprint("def f[A, ..$ts]: T = 1")("def f[A, ..$ts]: T = 1")
    checkReprint("val ..$ps = 1")("val ..$ps = 1")

    checkWrongReprint("class C[..$ts](...$pss) extends D(...$ass)")("unsupported unquoting position")

    checkWrongReprint("class C extends D(...$ass) with E")("unsupported unquoting position")
    checkWrongReprint("class C extends ($t)")("class C extends $t")
    checkReprint("class C(val $q)")("class C(val $q)")

    checkWrongReprint("class C { def this(...$pss) = this(...$ass) }")(
      "unsupported unquoting position",
    )

    checkWrongReprint("class C { $s => def f = 1 }")("class C { $s def f = 1 }")
    checkWrongReprint("enum E { case A(...$pss) }")("unsupported unquoting position")
    checkWrongReprint("extension (..$ps) def f = 1")("unsupported unquoting position")

    checkWrongReprint(
      """|extension (a: A)
         |  $b""".stripMargin,
    )("extension (a: A) $b")

    checkWrongReprint(
      """|extension (a: A)
         |  ..$bs""".stripMargin,
    )("extension (a: A) ..$bs")

    checkReprint(
      """|extension (a: A) /* c */
         |  ..$bs""".stripMargin,
    )(
      """|extension (a: A) /* c */
         |  ..$bs""".stripMargin,
    )

    checkWrongReprint("@a(...$ass) def f = 1")("unsupported unquoting position")
    checkWrongReprint("@$a def f = 1")("$a def f = 1")
    checkWrongReprint("..@$as def f = 1")("..$as def f = 1")
    checkWrongReprint("@($t) def f = 1")("@$t def f = 1")

    checkWrongReprint("given (...$pss): T = 1")("unsupported splicing position")
    checkWrongReprint("given (..$ps) => T = 1")("unsupported unquoting position")
    checkWrongReprint("given ($p): T = 1")("unsupported unquoting position")
    checkWrongReprint("given $t => T = 1")("given ($t) => T = 1")
    checkWrongReprint("given ($p) => $t => T = 1")("unsupported unquoting position")
    checkWrongReprint("given [A] => ($p) => T = 1")("unsupported unquoting position")
    checkWrongReprint("given $n(...$pss): T = 1")("unsupported splicing position")
    checkWrongReprint("given n(....$gs): T = 1")("unsupported splicing position")
    checkWrongReprint("given n(using a: A)(..$ps): T = 1")("unsupported unquoting position")
    checkWrongReprint("given n[..$ts](...$pss): T = 1")("unsupported splicing position")
    checkWrongReprint("given [..$ts] => T = 1")("unsupported unquoting position")
    checkWrongReprint("given C(...$ass) with {}")("unsupported unquoting position")
    checkReprint("given $t with {}")("given $t with {}")
    checkWrongReprint("given A with ($t)")("given A with $t")
    checkWrongReprint("given A with $u { a }")("unsupported unquoting position")

    checkWrongReprint("type T[..$ts] = A")("unsupported unquoting position")
    checkWrongReprint("type T = [..$ts] =>> A")("unsupported unquoting position")
    checkWrongReprint("type T = M[..$ts]")("unsupported unquoting position")
    checkReprint("type T = M[$t]")("type T = M[$t]")
    checkWrongReprint("type T = M[$n = A]")("unsupported unquoting position")
    checkReprint("type T = (..$ts)")("type T = (..$ts)")
    checkWrongReprint("type T = (..$ts) => A")("unsupported unquoting position")
    checkWrongReprint("type T = A { ..$ss }")("type T = A ${$ss}")
    checkWrongReprint("type F = (..$ts) ?=> A")("unsupported unquoting position")
    checkWrongReprint("type F = [..$ts] => A => B")("unsupported unquoting position")
    checkReprint("type F = $a => A")("type F = $a => A")
    checkReprint("type F = (A, ..$ts) => A")("type F = (A, ..$ts) => A")

    checkWrongReprint("new C(...$ass)")("unsupported unquoting position")
    checkWrongReprint("new C(..$as)")("unsupported unquoting position")
    checkReprint("new $i")("new $i")
    checkWrongReprint("new ($t)")("new $t")
    checkReprint("new $t(a)")("new $t(a)")
    checkWrongReprint("(new $i).f")("unsupported unquoting position")

    checkWrongReprint("f(...$ass)")("unsupported splicing position")
    checkWrongReprint("f(..$as)")("unsupported unquoting position")
    checkWrongReprint("f(..$as)(...$ass)")("unsupported splicing position")
    checkWrongReprint("f(...$ass)(a)")("unsupported splicing position")
    checkReprint("f(a, ..$as)")("f(a, ..$as)")
    checkWrongReprint("f(..$as /* c */)")("unsupported unquoting position")
    checkWrongReprint("f(..$as).g")("unsupported unquoting position")
    checkWrongReprint("-f(..$as)")("unsupported unquoting position")
    checkWrongReprint("f((..$ps) => 1)")("unsupported unquoting position")

    checkWrongReprint("f { $p => 1 }")("unsupported unquoting position")

    checkWrongReprint("f { (..$ps) => 1 }")("unsupported unquoting position")

    checkWrongReprint("f { ..case $cs }")("unsupported unquoting position")

    checkWrongReprint("f[..$ts]")("unsupported unquoting position")
    checkReprint("f[A, ..$ts]")("f[A, ..$ts]")

    checkWrongReprint("a op (..$as)")("unsupported unquoting position")
    checkReprint("a op (b, ..$as)")("a op (b, ..$as)")
    checkReprint("a op $b")("a op ($b)")
    checkReprint("$a $op $b")("$a $op ($b)")
    checkWrongReprint("a op (..$as) op2 c")("unsupported unquoting position")
    checkWrongReprint("a op[..$ts] b")("unsupported unquoting position")
    checkWrongReprint("a + (..$q) * c")("a + ..$q * c")
    checkWrongReprint("a :: (..$q) :: d")("a :: ..$q :: d")
    checkReprint("(..$q) :: d")("(..$q) :: d")
    checkWrongReprint("??? $op")("unsupported unquoting position")

    checkWrongReprint("{ a op (..$as); (b) }")("unsupported unquoting position")

    checkWrongReprint("{ f(...$ass); { b } }")("unsupported splicing position")

    checkReprint("{ $a; { b } }")(
      """|{
         |  $a
         |  {
         |    b
         |  }
         |}""".stripMargin,
    )

    checkWrongReprint("{ class C $t; { a } }")("unsupported unquoting position")

    checkWrongReprint("{ class C { $s => def f = 1 }; { b } }")("unsupported unquoting position")

    checkWrongReprint("(..$ps) => 1")("unsupported unquoting position")
    checkWrongReprint("(..$ps) ?=> 1")("unsupported unquoting position")
    checkWrongReprint("($p) => 1")("unsupported unquoting position")
    checkWrongReprint("$p => 1")("unsupported unquoting position")
    checkWrongReprint("(a, $p) => 1")("unsupported unquoting position")
    checkWrongReprint("(a, ..$ps) => 1")("unsupported splicing position")
    checkWrongReprint("[..$ts] => (x: A) => 1")("unsupported unquoting position")
    checkReprint("(..$ts)")("(..$ts)")

    checkReprint("$a.$b")("$a.$b")

    checkWrongReprint("${a.b}")(
      """|${{
         |  a.b
         |}}""".stripMargin,
    )

    checkWrongReprint("end $n")("unsupported unquoting position")
    checkReprint("import a.{..$is}")("import a.{..$is}")

    checkWrongReprint("for { ..$es } yield 1")(
      """|for ${$es}
         |yield 1""".stripMargin,
    )

    checkWrongReprint("for { /* c */ ..$es } yield 1")(
      """|for /* c */ ${$es}
         |yield 1""".stripMargin,
    )

    checkWrongReprint("x match { case C(..$ps) => 1 }")("unsupported unquoting position")

    checkWrongReprint("x match { case a C (..$ps) => 1 }")("unsupported unquoting position")

    checkWrongReprint("x match { case a :: (..$q) :: d => 1 }")(
      """|x match {
         |  case a :: ..$q :: d => 1
         |}""".stripMargin,
    )

    checkWrongReprint("x match { case $c }")("unsupported unquoting position")

    checkWrongReprint("x match { case ${a; b}; case c => 1 }")("unsupported unquoting position")

    checkReprint("x match { case 1 => $s }")(
      """|x match {
         |  case 1 =>
         |    $s
         |}""".stripMargin,
    )

    checkReprint("x match { case 1 => ..$ss }")(
      """|x match {
         |  case 1 =>
         |    ..$ss
         |}""".stripMargin,
    )

    checkWrongReprint("x match { case 1 => { $s } }")(
      """|x match {
         |  case 1 =>
         |    $s
         |}""".stripMargin,
    )

    checkWrongReprint("x match { case 1 => 2; ..case $cs }")("unsupported splicing position")

    checkWrongReprint("x match { ..case $cs }")("x match ${$cs}")
    checkWrongReprint("x match { /* c */ ..case $cs }")("x match /* c */ ${$cs}")
    checkWrongReprint("x match { ..case $cs /* c */ }")("x match ${$cs} /* c */")

    checkWrongReprint("f(/* $c */ a)")("unsupported unquoting position")
    checkWrongReprint("f(/* a ${b.c} d */ a)")("unsupported unquoting position")

    checkWrongReprint(
      """|f(
         |  a // $c
         |)""".stripMargin,
    )("unsupported unquoting position")

    checkWrongReprint(
      """|{
         |  a
         |  /* $c
         |
         |   */
         |  b
         |}""".stripMargin,
    )("unsupported unquoting position")

    checkWrongReprint("(/* c */ ..$q)")("/* c */ (..$q)")

    checkWrongReprint("case $c; class B")(
      """|{
         |  case $c
         |  class B
         |}""".stripMargin,
    )

    checkWrongReprint("package a { ..$ss }", source(_))("unsupported unquoting position")
    checkWrongReprint("package a { /* c */ ..$ss }", source(_))("unsupported unquoting position")
    checkReprint("$s", parseRule(_, Parse.parseSelf))("$s")

    test("comment with an unquote, structure") {
      val tree = stat("f(/* $c */ a)")
      interceptMessage[UnsupportedOperationException]("unsupported unquoting position")(
        tree.structure,
      )
    }
  }

  locally {
    implicit val dialect = dialects.Scala31.unquoteTerm(multiline = true)

    test("no fewer braces: unquote, colon at line end, name on the next line") {
      val code =
        """|$f:
           |  y
           |""".stripMargin
      assertTree(stat(code))(Term.Ascribe(Term.Quasi(0, tname("f")), pname("y")))
    }
  }

  locally {
    implicit val dialect = dialects.Scala3.unquotePat(multiline = true)

    test("pattern: ellipsis, definition on the next line") {
      val code =
        """|..$m
           |def f = 1
           |""".stripMargin
      assertTree(
        stat(code),
      )(blk(Stat.Quasi(1, Stat.Quasi(0, patvar("m"))), Defn.Def(Nil, tname("f"), Nil, None, int(1))))
    }

    checkReprint("{ a; ${B(x)} }")(
      """|{
         |  a
         |
         |  ${B(x)}
         |}""".stripMargin,
    )

    checkWrongReprint("def f[..$ts](..$ps)(...$pss): T")("unsupported unquoting position")
    checkWrongReprint("def f($p, ..$qs): T")("unsupported unquoting position")
    checkWrongReprint("$p => 1")("unsupported unquoting position")
    checkWrongReprint("$_ => 1")("unsupported unquoting position")
    checkWrongReprint("f(..$as)")("unsupported unquoting position")

    checkWrongReprint("x match { case C(..$ps) => 1 }")("unsupported unquoting position")

    checkWrongReprint("x match { case a :: (..$q) :: d => 1 }")(
      """|x match {
         |  case a :: ..$q :: d => 1
         |}""".stripMargin,
    )

    checkWrongReprint("x match { case $c }")(
      """|x match {
         |  $c
         |}""".stripMargin,
    )

    checkWrongReprint("x match { ..case $cs }")("x match ${$cs}")
  }

  locally {
    implicit val dialect = dialects.Scala213.unquoteTerm(multiline = true)

    test("2.13: implicit lambda in a block, unquote as its parameter") {
      val code = "{ implicit $x => x }"
      assertTree(stat(code))(blk(Term.Function(
        tpc(
          Mod.Implicit(),
          Term.Param(List(Mod.Implicit()), Term.Name.Quasi(0, tname("x")), None, None),
        ),
        tname("x"),
      )))
    }

    test("2.13: template, application of an unquote") {
      val code = "class A { $f(1) }"
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(tapply(Term.Quasi(0, tname("f")), int(1)))))
    }

    test("2.13: case, unquote as a pattern") {
      val code = "x match { case $s => s }"
      assertTree(stat(code))(tmatch(tname("x"), Case(Pat.Quasi(0, tname("s")), None, tname("s"))))
    }

    test("2.13: generator, unquote as a typed pattern") {
      val code = "for ($x: T <- y) yield x"
      assertTree(stat(code))(Term.ForYield(
        Term.EnumeratorsBlock(List(
          Enumerator.Generator(Pat.Typed(Pat.Quasi(0, tname("x")), pname("T")), tname("y")),
        )),
        tname("x"),
      ))
    }

    test("2.13: new, unquote as a type constructor") {
      val code = "new $B[Int]"
      assertTree(stat(code))(Term.New(init(papply(Type.Quasi(0, tname("B")), pname("Int")))))
    }

    test("2.13: import, unquote") {
      val code = "import a.$b"
      assertTree(stat(code))(Import(List(Importer(tname("a"), Importee.Name(Name.Quasi(0, tname("b")))))))
    }

    test("2.13: view bound, unquote as an operator") {
      val code = "def f[A <% B $op C]: Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(List(Type.Param(
          Nil,
          pname("A"),
          Nil,
          bounds(vb = List(Type.ApplyInfix(pname("B"), Type.Name.Quasi(0, tname("op")), pname("C")))),
        )))),
        pname("Int"),
      ))
    }

    test("2.13: view bound, unquotes as an operator and its arguments") {
      val code = "def f[A <% $B $op $C]: Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(List(Type.Param(
          Nil,
          pname("A"),
          Nil,
          bounds(vb =
            List(Type.ApplyInfix(
              Type.Quasi(0, tname("B")),
              Type.Name.Quasi(0, tname("op")),
              Type.Quasi(0, tname("C")),
            )),
          ),
        )))),
        pname("Int"),
      ))
    }

    test("2.13: view bound, infix `as` between unquotes") {
      val code = "def f[A <% $B as $C]: Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(List(Type.Param(
          Nil,
          pname("A"),
          Nil,
          bounds(vb =
            List(Type.ApplyInfix(Type.Quasi(0, tname("B")), pname("as"), Type.Quasi(0, tname("C")))),
          ),
        )))),
        pname("Int"),
      ))
    }

    test("2.13: context bound, infix `as` between unquotes") {
      val code = "def f[A: $B as $C]: Int"
      assertTree(stat(code))(Decl.Def(
        Nil,
        tname("f"),
        List(pcg(List(Type.Param(
          Nil,
          pname("A"),
          Nil,
          bounds(cb =
            List(Type.ApplyInfix(Type.Quasi(0, tname("B")), pname("as"), Type.Quasi(0, tname("C")))),
          ),
        )))),
        pname("Int"),
      ))
    }

    test("2.13: end with an unquote") {
      val code = "end $f"
      assertTree(stat(code))(Term.SelectPostfix(tname("end"), Term.Name.Quasi(0, tname("f"))))
    }

    test("2.13: extractor pattern, unquote as a sequence after an at") {
      val code = "a match { case List($xs @ _*) => }"
      assertTree(stat(code))(tmatch(
        tname("a"),
        Case(
          Pat.Extract(tname("List"), List(Pat.Bind(Pat.Quasi(0, tname("xs")), Pat.SeqWildcard()))),
          None,
          blk(),
        ),
      ))
    }

    test("2.13: existential type, unquote as a statement") {
      val code = "type T = A forSome { $a }"
      val tpe = Type.Existential(pname("A"), stats(Stat.Quasi(0, tname("a"))))
      assertTree(stat(code))(Defn.Type(Nil, pname("T"), Nil, tpe, noBounds))
    }

    test("2.13: package, ellipsis as a modifier") {
      val code = "package p { ..$m class A }"
      val mods = List(Mod.Quasi(1, Mod.Quasi(0, tname("m"))))
      val tree = Pkg(tname("p"), Pkg.Body(List(Defn.Class(mods, pname("A"), Nil, ctor, tplNoBody()))))
      assertTree(stat(code))(tree)
    }

    test("2.13: package, ellipsis before a modifier") {
      val code = "package p { ..$m private class A }"
      val mods = List(Mod.Quasi(1, Mod.Quasi(0, tname("m"))), Mod.Private(anon))
      val tree = Pkg(tname("p"), Pkg.Body(List(Defn.Class(mods, pname("A"), Nil, ctor, tplNoBody()))))
      assertTree(stat(code))(tree)
    }

    test("2.13: package, annotation ellipsis, class on the next line") {
      val code =
        """|package p {
           |  ..@$a
           |  class A
           |}
           |""".stripMargin
      val mods = List(Mod.Annot.Quasi(1, Mod.Annot.Quasi(0, tname("a"))))
      val tree = Pkg(tname("p"), Pkg.Body(List(Defn.Class(mods, pname("A"), Nil, ctor, tplNoBody()))))
      assertTree(stat(code))(tree)
    }

    test("2.13: template, unquote, block on the next line") {
      val code =
        """|class A {
           |  $a
           |  { b }
           |}
           |""".stripMargin
      assertTree(
        stat(code),
      )(Defn.Class(Nil, pname("A"), Nil, ctor, tpl(tapply(Term.Quasi(0, tname("a")), blk(tname("b"))))))
    }

    test("2.13: block, unquote as a modifier") {
      val code = "{ $m def f = 1 }"
      assertTree(stat(code))(blk(
        Defn.Def(List(Mod.Quasi(0, tname("m"))), tname("f"), Nil, None, int(1)),
      ))
    }

    test("2.13: implicit definition in a block, unquote of a modifier") {
      val code = "{ implicit $m def f = 1 }"
      assertTree(stat(code))(blk(
        Defn.Def(List(Mod.Implicit(), Mod.Quasi(0, tname("m"))), tname("f"), Nil, None, int(1)),
      ))
    }

    test("2.13: block, unquote as a modifier of a class") {
      val code = "{ $m class C }"
      assertTree(stat(code))(blk(
        Defn.Class(List(Mod.Quasi(0, tname("m"))), pname("C"), Nil, ctor, tplNoBody()),
      ))
    }

    test("2.13: block, ellipsis as a modifier") {
      val code = "{ ..$m def f = 1 }"
      assertTree(stat(code))(blk(
        Defn.Def(List(Mod.Quasi(1, Mod.Quasi(0, tname("m")))), tname("f"), Nil, None, int(1)),
      ))
    }

    test("2.13: block, ellipsis, definition on the next line") {
      val code =
        """|{
           |  ..$a
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(
        stat(code),
      )(blk(Stat.Quasi(1, Stat.Quasi(0, tname("a"))), Defn.Def(Nil, tname("f"), Nil, None, int(1))))
    }

    test("2.13: block, unquote as a modifier of a value") {
      val code = "{ $m val x = 1 }"
      assertTree(stat(code))(blk(
        Defn.Val(List(Mod.Quasi(0, tname("m"))), List(patvar("x")), None, int(1)),
      ))
    }

    test("2.13: block, lazy, unquote, value on the next line") {
      val code =
        """|{
           |  lazy $a
           |  val x = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(blk(
        Defn.Val(List(Mod.Lazy(), Mod.Quasi(0, tname("a"))), List(patvar("x")), None, int(1)),
      ))
    }

    test("2.13: block, implicit, unquote, definition on the next line") {
      val code =
        """|{
           |  implicit $m
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(blk(
        Defn.Def(List(Mod.Implicit(), Mod.Quasi(0, tname("m"))), tname("f"), Nil, None, int(1)),
      ))
    }

    test("2.13: block, unquote, definition on the next line") {
      val code =
        """|{
           |  $a
           |  def f = 1
           |}
           |""".stripMargin
      assertTree(
        stat(code),
      )(blk(Stat.Quasi(0, tname("a")), Defn.Def(Nil, tname("f"), Nil, None, int(1))))
    }

    test("2.13: case body, unquote, definition on the next line") {
      val code =
        """|x match {
           |  case y => $b
           |  def h = 1
           |}
           |""".stripMargin
      assertTree(stat(code))(tmatch(
        tname("x"),
        Case(
          patvar("y"),
          None,
          blk(Stat.Quasi(0, tname("b")), Defn.Def(Nil, tname("h"), Nil, None, int(1))),
        ),
      ))
    }

    test("2.13: class parameter without a name, function type from an unquote") {
      val code = "class A($a => B)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        ctorp(tparam("", pfunc(Type.Quasi(0, tname("a")))(pname("B")))),
        tplNoBody(),
      ))
    }

    checkWrongReprint("{ $a; { b } }")(
      """|{
         |  $a
         |  {
         |    b
         |  }
         |}""".stripMargin,
    )

    checkReprint("{ $a; (b) }")(
      """|{
         |  $a
         |  b
         |}""".stripMargin,
    )

    checkReprint("{ $a; (b, c) }")(
      """|{
         |  $a
         |  (b, c)
         |}""".stripMargin,
    )

    checkReprint("{ ..$ss; { b } }")(
      """|{
         |  ..$ss
         |  {
         |    b
         |  }
         |}""".stripMargin,
    )

    checkWrongReprint("{ class C $t; { a } }")("unsupported unquoting position")

    checkWrongReprint("{ a op (..$as); { b } }")("unsupported unquoting position")

    checkReprint("{ implicit $p => 1 }")(
      """|{
         |  implicit $p => 1
         |}""".stripMargin,
    )

    checkWrongReprint("class C[..$ts](..$ps)(...$pss) extends D(..$as)")(
      "unsupported unquoting position",
    )

    checkWrongReprint("type T = A forSome { ..$ss }")("type T = A forSome ${$ss}")
    checkWrongReprint("(..$ps) => 1")("unsupported unquoting position")
    checkWrongReprint("$p => 1")("unsupported unquoting position")
    checkWrongReprint("f(...$ass)")("unsupported splicing position")
    checkWrongReprint("f(/* $c */ a)")("unsupported unquoting position")
    checkReprint("??? $op")("??? $op")

    checkWrongReprint("x match { case a :: (..$q) :: d => 1 }")(
      """|x match {
         |  case a :: ..$q :: d => 1
         |}""".stripMargin,
    )

    checkWrongReprint("x match { ..case $cs }")("x match ${$cs}")
  }

  locally {
    implicit val dialect = dialects.Scala213.unquotePat(multiline = true)

    checkReprint("{ a; ${B(x)} }")(
      """|{
         |  a
         |  ${B(x)}
         |}""".stripMargin,
    )

    checkWrongReprint("def f($p)(..$ps): T")("unsupported unquoting position")

    checkWrongReprint("class C[..$ts](...$pss) extends D(...$ass)")("unsupported unquoting position")

    checkWrongReprint("f(..$as)")("unsupported unquoting position")

    checkWrongReprint("x match { case C(..$ps) => 1 }")("unsupported unquoting position")
  }

  Seq("2.13" -> dialects.Scala213, "3" -> dialects.Scala3).foreach { case (version, base) =>
    implicit val dialect = base.unquoteTerm(multiline = true)

    test(s"$version: annotation of a constructor, unquote and type in parentheses") {
      val code = "class A @a($c: C)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        Ctor.Primary(
          List(Mod.Annot(init(pname("a")))),
          anon,
          List(tpc(Term.Param(Nil, Name.Quasi(0, tname("c")), Some(pname("C")), None))),
        ),
        tplNoBody(),
      ))
    }

    test(s"$version: annotation of a constructor, unquote and type in parentheses after a space") {
      val code = "class A @a ($c: C)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        Ctor.Primary(
          List(Mod.Annot(init(pname("a")))),
          anon,
          List(tpc(Term.Param(Nil, Name.Quasi(0, tname("c")), Some(pname("C")), None))),
        ),
        tplNoBody(),
      ))
    }

    test(s"$version: annotation of a constructor, unquote, type and default in parentheses") {
      val code = "class A @a($c: C = d)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        Ctor.Primary(
          List(Mod.Annot(init(pname("a")))),
          anon,
          List(tpc(Term.Param(Nil, Name.Quasi(0, tname("c")), Some(pname("C")), Some(tname("d"))))),
        ),
        tplNoBody(),
      ))
    }

    test(s"$version: annotation of a constructor with an argument, unquote and type in parentheses") {
      val code = "class A @a(b)($c: C)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        Ctor.Primary(
          List(Mod.Annot(init(pname("a"), List(tname("b"))))),
          anon,
          List(tpc(Term.Param(Nil, Name.Quasi(0, tname("c")), Some(pname("C")), None))),
        ),
        tplNoBody(),
      ))
    }

    test(s"$version: annotation of a constructor, unquote in parentheses") {
      val code = "class A @a($c)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        EmptyCtor(List(Mod.Annot(init(pname("a"), List(Term.Quasi(0, tname("c"))))))),
        tplNoBody(),
      ))
    }

    test(s"$version: annotation of a constructor, application of an unquote in parentheses") {
      val code = "class A @a($f(1))"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        EmptyCtor(List(Mod.Annot(init(pname("a"), List(tapply(Term.Quasi(0, tname("f")), int(1))))))),
        tplNoBody(),
      ))
    }

    test(s"$version: annotation of a constructor, infix with an unquote in parentheses") {
      val code = "class A @a($x op b)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        EmptyCtor(List(
          Mod.Annot(init(pname("a"), List(tinfix(Term.Quasi(0, tname("x")), tname("op"), tname("b"))))),
        )),
        tplNoBody(),
      ))
    }

    test(s"$version: annotation of a constructor, unquote, then unquote and type in parentheses") {
      val code = "class A @$a ($c: C)"
      assertTree(stat(code))(Defn.Class(
        Nil,
        pname("A"),
        Nil,
        Ctor.Primary(
          List(Mod.Annot.Quasi(0, tname("a"))),
          anon,
          List(tpc(Term.Param(Nil, Name.Quasi(0, tname("c")), Some(pname("C")), None))),
        ),
        tplNoBody(),
      ))
    }
  }

}
