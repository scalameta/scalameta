package scala.meta.tests
package parsers

import scala.meta.*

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
  }

}
