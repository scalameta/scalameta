package scala.meta.tests
package parsers

import scala.meta.*

class Scala213Suite extends ParseSuite {

  private def runAssert(code: String)(
      expected: Tree,
  )(implicit d: Dialect, loc: munit.Location): Unit = assertTree(templStat(code)(d))(expected)

  import dialects.Scala213

  checkOKs("def foo(implicit x: => Int) = 1", "def foo(implicit y: Int, x: => Int) = 1")

  test("literal-types") {
    // https://docs.scala-lang.org/sips/42.type.html
    runAssert("val a: 42 = 42")(Defn.Val(Nil, List(patvar("a")), Some(int(42)), int(42)))

    runAssert("val a: -2 = -2")(Defn.Val(Nil, List(patvar("a")), Some(int(-2)), int(-2)))

    runAssert("def foo(a: 3.14159f): .1d")(
      Decl.Def(Nil, tname("foo"), Nil, List(List(tparam("a", flt("3.14159f")))), dbl("0.1d")),
    )

    runAssert("def foo(x: 'a'): Option['z']")(
      Decl.Def(Nil, tname("foo"), Nil, List(List(tparam("x", lit('a')))), papply("Option", lit('z'))),
    )

    runAssert("def bar[T <: 1](t: T): T = t")(Defn.Def(
      Nil,
      tname("bar"),
      List(pparam("T", hiBound(int(1)))),
      List(List(tparam("t", "T"))),
      Some(pname("T")),
      tname("t"),
    ))
  }

  test("identifier-types") {
    // "x" is a class with def =>>(x: Int): Int, in dotty ==> is keyword and it will be error here
    runAssert("val c = x =>> 3")(
      Defn.Val(Nil, List(patvar("c")), None, tinfix(tname("x"), "=>>", int(3))),
    )

    runAssert("val given = 3")(Defn.Val(Nil, List(patvar("given")), None, int(3)))

    runAssert("val extension = 3")(Defn.Val(Nil, List(patvar("extension")), None, int(3)))

    runAssert("val enum = 3")(Defn.Val(Nil, List(patvar("enum")), None, int(3)))
  }

  test("try with any expr") {
    runAssert("try (1 + 2).toString")(
      Term.Try(tselect(tinfix(int(1), "+", int(2)), "toString"), Nil, None),
    )
    runAssert("try { 1 + 2 }.toString")(
      Term.Try(tselect(blk(tinfix(int(1), "+", int(2))), "toString"), Nil, None),
    )
    runAssert("try (1 :: Nil) map fn")(
      Term.Try(tinfix(tinfix(int(1), "::", tname("Nil")), "map", tname("fn")), Nil, None),
    )
    runAssert("try (true, false)")(Term.Try(Term.Tuple(List(bool(true), bool(false))), Nil, None))
    runAssert("try ()")(Term.Try(Lit.Unit(), Nil, None))
  }

  test("infix-at-line-start") {
    implicit val Scala213 = dialects.Scala213Source3
    runAssert(
      """|val x = "hello"
         |  ++ "world"
         |""".stripMargin,
    )(Defn.Val(Nil, List(patvar("x")), None, tinfix(str("hello"), "++", str("world"))))
  }

  test("issue-2880") {
    implicit val Scala213 = dialects.Scala213Source3
    runAssert(
      """|Flow {
         |    b.add()
         |
         |    input_< ~> filtering ~> removeItems.in0
         |}
         |""".stripMargin,
    )(tapply(
      "Flow",
      blk(
        tapply(tselect("b", "add")),
        tinfix(
          tinfix(tname("input_<"), "~>", tname("filtering")),
          "~>",
          tselect("removeItems", "in0"),
        ),
      ),
    ))
  }

  test("symbolic name on a new line after the arrow of a case") {
    implicit val Scala213 = dialects.Scala213Source3
    runAssert(
      """|x match {
         |  case 1 =>
         |    ???
         |    c()
         |}
         |""".stripMargin,
    )(tmatch(tname("x"), Case(int(1), None, blk(tname("???"), tapply("c")))))
  }

  test("symbolic name on a new line after an opening brace") {
    implicit val Scala213 = dialects.Scala213Source3
    runAssert(
      """|{
         |  ???
         |  c()
         |}
         |""".stripMargin,
    )(blk(tname("???"), tapply("c")))
  }

  test("backquoted name on a new line after the `=` of a definition") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  def f =
         |    `a`
         |  c()
         |}
         |""".stripMargin
    runAssert(code)(blk(Defn.Def(Nil, tname("f"), Nil, None, tname("a")), tapply("c")))
  }

  test("symbolic name on a new line after the `=` of a definition") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  def f =
         |    ???
         |  c()
         |}
         |""".stripMargin
    runAssert(code)(blk(Defn.Def(Nil, tname("f"), Nil, None, tname("???")), tapply("c")))
  }

  test("symbolic name on a new line after the arrow of a lambda") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  val f = (x: Int) =>
         |    ???
         |  c()
         |}
         |""".stripMargin
    val func = tfunc(tparam("x", "Int"))(tname("???"))
    runAssert(code)(blk(Defn.Val(Nil, List(patvar("f")), None, func), tapply("c")))
  }

  test("symbolic name on a new line after `else`") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  if (a) b
         |  else
         |    ???
         |  c()
         |}
         |""".stripMargin
    runAssert(code)(blk(tif(tname("a"), tname("b"), tname("???")), tapply("c")))
  }

  test("symbolic name on a new line after `yield`") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  for (x <- a) yield
         |    ???
         |  c()
         |}
         |""".stripMargin
    val enums = List(Enumerator.Generator(patvar("x"), tname("a")))
    runAssert(code)(blk(Term.ForYield(enums, tname("???")), tapply("c")))
  }

  test("symbolic name on a new line after `<-`") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|for {
         |  x <-
         |    ???
         |  y <- b
         |} yield x
         |""".stripMargin
    val enums = List(
      Enumerator.Generator(patvar("x"), tname("???")),
      Enumerator.Generator(patvar("y"), tname("b")),
    )
    runAssert(code)(Term.ForYield(enums, tname("x")))
  }

  test("symbolic name on a new line after `finally`") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  try a
         |  finally
         |    ???
         |  c()
         |}
         |""".stripMargin
    runAssert(code)(blk(Term.Try(tname("a"), Nil, Some(tname("???"))), tapply("c")))
  }

  test("symbolic name on a new line after `do`") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  do
         |    ???
         |  while (a)
         |}
         |""".stripMargin
    runAssert(code)(blk(Term.Do(tname("???"), tname("a"))))
  }

  test("symbolic name on a new line after `throw`") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  throw
         |    ???
         |  c()
         |}
         |""".stripMargin
    runAssert(code)(blk(Term.Throw(tname("???")), tapply("c")))
  }

  test("symbolic name on a new line after `new`") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  new
         |    ??? (b)
         |  c()
         |}
         |""".stripMargin
    runAssert(code)(blk(Term.New(init("???", List(tname("b")))), tapply("c")))
  }

  test("symbolic name on a new line after `extends`") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  class A extends
         |    ??? (b)
         |  c()
         |}
         |""".stripMargin
    val template = tplNoBody(init("???", List(tname("b"))))
    runAssert(code)(blk(Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), template), tapply("c")))
  }

  test("symbolic name on a new line after a dot") {
    implicit val Scala213 = dialects.Scala213Source3
    val code =
      """|{
         |  a.
         |    ??? (b)
         |  c()
         |}
         |""".stripMargin
    runAssert(code)(blk(tapply(tselect("a", "???"), "b"), tapply("c")))
  }

}
