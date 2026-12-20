package scala.meta.tests
package parsers

import scala.meta.*
import scala.meta.parsers.Parse

class QuasiquoteSuite extends ParseSuite {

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
      assertTree(stat(code))(Term.Ascribe(Term.Quasi(0, tname("f")), pname("y")))
    }

    test("unquote, colon at line end, unquote on the next line") {
      val code =
        """|$f:
           |  $y
           |""".stripMargin
      assertTree(stat(code))(Term.Ascribe(Term.Quasi(0, tname("f")), Type.Quasi(0, tname("y"))))
    }

    test("unquote, colon at line end, two statements") {
      val code =
        """|{
           |  $f:
           |    y
           |    z
           |}
           |""".stripMargin
      assertTree(term(code))(blk(Term.Ascribe(Term.Quasi(0, tname("f")), pname("y")), tname("z")))
    }

    test("unquote, colon at line end, select after the argument") {
      val code =
        """|$f:
           |  y
           |.g
           |""".stripMargin
      assertTree(
        stat(code),
      )(Term.Ascribe(Term.Quasi(0, tname("f")), Type.Select(tname("y"), pname("g"))))
    }

    test("unquote, colon at line end, case on the next line") {
      val code =
        """|$f:
           |  case 1 => 2
           |""".stripMargin
      interceptMessage[ParseException](
        """|<input>:2: error: `identifier` expected but `case` found
           |  case 1 => 2
           |  ^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("unquote as a method, colon at line end, name on the next line") {
      val code =
        """|xs.$m:
           |  y
           |""".stripMargin
      val fun = Term.Select(tname("xs"), Term.Name.Quasi(0, tname("m")))
      assertTree(stat(code))(Term.Ascribe(fun, pname("y")))
    }

    test("unquote as an infix operator, colon at line end, name on the next line") {
      val code =
        """|a $m:
           |  y
           |""".stripMargin
      val op = Term.Name.Quasi(0, tname("m"))
      assertTree(stat(code))(Term.Ascribe(Term.SelectPostfix(tname("a"), op), pname("y")))
    }

    test("unquote as an infix operand, colon at line end, name on the next line") {
      val code =
        """|a + $f:
           |  y
           |""".stripMargin
      val infix = tinfix(tname("a"), "+", Term.Quasi(0, tname("f")))
      assertTree(stat(code))(Term.Ascribe(infix, pname("y")))
    }

    test("unquote as a macro splice, colon at line end, name on the next line") {
      val code =
        """|'{
           |  $$$f:
           |    y
           |}
           |""".stripMargin
      val splice = Term.SplicedMacroExpr(Term.Name.Quasi(0, tname("f")))
      assertTree(stat(code))(Term.QuotedMacroExpr(blk(Term.Ascribe(splice, pname("y")))))
    }

    test("argument, unquote, colon at line end, name on the next line") {
      val code =
        """|g($f:
           |  y)
           |""".stripMargin
      assertTree(stat(code))(tapply(tname("g"), Term.Ascribe(Term.Quasi(0, tname("f")), pname("y"))))
    }

    test("if condition, unquote, colon at line end, name on the next line") {
      val code =
        """|if $f:
           |    y
           |  then 1 else 2
           |""".stripMargin
      val cond = Term.Ascribe(Term.Quasi(0, tname("f")), pname("y"))
      assertTree(stat(code))(Term.If(cond, int(1), int(2), Nil))
    }

    test("template, unquote, colon at line end, name on the next line") {
      val code =
        """|class A:
           |  $f:
           |    y
           |""".stripMargin
      interceptMessage[ParseException](
        """|<input>:2: error: `;` expected but `:` found
           |  $f:
           |    ^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("unquote, colon, case on the same line") {
      val code = "$f: case 1 => 2"
      interceptMessage[ParseException](
        """|<input>:1: error: `identifier` expected but `case` found
           |$f: case 1 => 2
           |    ^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("unquote as a method, colon, lambda on the same line, select on the next line") {
      val code =
        """|xs.$m: x => x
           |  .b
           |""".stripMargin
      val fun = Term.Select(tname("xs"), Term.Name.Quasi(0, tname("m")))
      assertTree(stat(code))(tapply(fun, blk(tfunc(tparam("x"))(tselect("x", "b")))))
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
      val body = tpostfix(Term.Quasi(0, tname("x")), "+")
      assertTree(
        term(code),
      )(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None), tname("b")))
    }

    test("catch case on the same line, unquote as an operator at line end") {
      val code =
        """|{
           |  try a catch case e => x $op
           |    b
           |}
           |""".stripMargin
      val body = Term.SelectPostfix(tname("x"), Term.Name.Quasi(0, tname("op")))
      assertTree(
        term(code),
      )(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None), tname("b")))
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
      interceptMessage[ParseException](
        """|<input>:5: error: `;` expected but `else` found
           |else d
           |^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("if, unquote as an operator after the parentheses, then") {
      val code = "if (a) $op b then c"
      interceptMessage[ParseException](
        """|<input>:1: error: `;` expected but `then` found
           |if (a) $op b then c
           |             ^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("while, unquote as an operator after the parentheses, do") {
      val code = "while (a) $op b do c"
      interceptMessage[ParseException](
        """|<input>:1: error: `;` expected but `do` found
           |while (a) $op b do c
           |                ^""".stripMargin.lf2nl,
      )(stat(code))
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
      assertTree(stat(code))(tapply(tname("g"), Term.Ascribe(fun, pname("y"))))
    }

    test("argument, lambda body, unquote, colon at line end, name on the next line") {
      val code =
        """|g(x => $f:
           |  y)
           |""".stripMargin
      val body = Term.Ascribe(Term.Quasi(0, tname("f")), pname("y"))
      assertTree(stat(code))(tapply(tname("g"), tfunc(tparam("x"))(body)))
    }

    test("type member, unquote after equals, unquote of statements after a colon at line end") {
      val code =
        """|type T = $A:
           |  ..$stats
           |""".stripMargin
      interceptMessage[ParseException](
        """|<input>:1: error: `;` expected but `:` found
           |type T = $A:
           |           ^""".stripMargin.lf2nl,
      )(stat(code))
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
      assertTree(stat(code))(tapply(fun, blk(tfunc(tparam("x"))(tselect("x", "b")))))
    }

    test("lambda block in parentheses, val, unquote, colon at line end, name on the next line") {
      val code =
        """|xs.foreach(x =>
           |  val a = $f:
           |    y
           |  g(a))
           |""".stripMargin
      val defn = Defn
        .Val(Nil, List(patvar("a")), None, Term.Ascribe(Term.Quasi(0, tname("f")), pname("y")))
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
      val enums = List(Enumerator.Generator(patvar("a"), Term.Ascribe(fun, pname("y"))))
      assertTree(stat(code))(Term.ForYield(enums, tname("a")))
    }

    test("catch case on the same line, block, unquote as an operator at line end") {
      val code =
        """|{
           |  try a catch case e => { x } $op
           |    b
           |}
           |""".stripMargin
      val body = Term.SelectPostfix(blk(tname("x")), Term.Name.Quasi(0, tname("op")))
      assertTree(
        term(code),
      )(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None), tname("b")))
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
      val body = blk(defn, Term.SelectPostfix(tname("end"), Term.Name.Quasi(0, tname("f"))))
      assertTree(
        term(code),
      )(blk(Term.Try(tname("a"), List(Case(patvar("e"), None, body)), None), tname("b")))
    }

    test("argument as an infix operand, unquote, colon at line end, name on the next line") {
      val code =
        """|g(a + $f:
           |  y)
           |""".stripMargin
      val infix = tinfix(tname("a"), "+", Term.Quasi(0, tname("f")))
      assertTree(stat(code))(tapply(tname("g"), Term.Ascribe(infix, pname("y"))))
    }

    test("named argument, unquote, colon at line end, name on the next line") {
      val code =
        """|g(a = $f:
           |  y)
           |""".stripMargin
      val arg = Term.Assign(tname("a"), Term.Ascribe(Term.Quasi(0, tname("f")), pname("y")))
      assertTree(stat(code))(tapply(tname("g"), arg))
    }

    test("argument in a default value, unquote, colon at line end, name on the next line") {
      val code =
        """|def f(x: Int = g($f:
           |  y)) = 1
           |""".stripMargin
      val default = tapply(tname("g"), Term.Ascribe(Term.Quasi(0, tname("f")), pname("y")))
      val param = Term.Param(Nil, tname("x"), Some(pname("Int")), Some(default))
      assertTree(stat(code))(Defn.Def(Nil, tname("f"), List(pcg(tpc(param))), None, int(1)))
    }

    test("term parameter alone, default value, unquote, colon at line end, name on the next line") {
      val code =
        """|x: Int = $f:
           |  y""".stripMargin
      val default = Term.Ascribe(Term.Quasi(0, tname("f")), pname("y"))
      assertTree(
        parseRule(code, Parse.parseTermParam),
      )(Term.Param(Nil, tname("x"), Some(pname("Int")), Some(default)))
    }

    test("argument in a guard, unquote, colon at line end, name on the next line") {
      val code =
        """|x match { case a if g($f:
           |  y) => b }
           |""".stripMargin
      val guard = tapply(tname("g"), Term.Ascribe(Term.Quasi(0, tname("f")), pname("y")))
      assertTree(stat(code))(tmatch(tname("x"), Case(patvar("a"), Some(guard), tname("b"))))
    }

    test("enum case, argument of a parent, unquote, colon at line end, name on the next line") {
      val code =
        """|enum E:
           |  case A extends E($f:
           |    y)
           |""".stripMargin
      val arg = Term.Ascribe(Term.Quasi(0, tname("f")), pname("y"))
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
      interceptMessage[ParseException](
        """|<input>:2: error: `identifier` expected but `var` found
           |  var x: Int
           |  ^""".stripMargin.lf2nl,
      )(stat(code))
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
      interceptMessage[ParseException](
        """|<input>:2: error: `}` expected but `:` found
           |  $x:
           |    ^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("second generator in braces, unquote, colon at line end, type on the next line") {
      val code =
        """|for {
           |  a <- b
           |  $x:
           |    T <- y
           |} yield a
           |""".stripMargin
      interceptMessage[ParseException](
        """|<input>:3: error: `}` expected but `:` found
           |  $x:
           |    ^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("indented generator, unquote, colon at line end, type on the next line") {
      val code =
        """|for
           |  $x:
           |    T <- y
           |yield x
           |""".stripMargin
      interceptMessage[ParseException](
        """|<input>:2: error: `outdent` expected but `:` found
           |  $x:
           |    ^""".stripMargin.lf2nl,
      )(stat(code))
    }

    test("enumerator alone, unquote, colon at line end, type on the next line") {
      val code =
        """|$x:
           |  T <- y""".stripMargin
      interceptMessage[ParseException](
        """|<input>:1: error: `end of file` expected but `:` found
           |$x:
           |  ^""".stripMargin.lf2nl,
      )(parseRule(code, Parse.parseEnumerator))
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

}
