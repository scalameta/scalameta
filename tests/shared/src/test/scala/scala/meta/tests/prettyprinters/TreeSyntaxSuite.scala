package scala.meta.tests.prettyprinters

import scala.meta.*
import scala.meta.internal.prettyprinters.TreeSyntax
import scala.meta.prettyprinters.Show

/**
 * This class, unlike similar SyntacticSuite, does not reset origins. Instead it uses runTestAssert
 * to force reprinting of syntax.
 */

class TreeSyntaxSuite extends scala.meta.tests.parsers.ParseSuite {

  implicit val dialect: Dialect = dialects.Scala211

  private def reprintTwice(
      code: String,
      d: Dialect = dialect,
      comments: Boolean = true,
  ): (String, String) = {
    def reprint(code: String) = TreeSyntax.reprint(source(code)(d), comments)(d).toString
    val first = reprint(code)
    val second =
      try reprint(first)
      catch { case e: ParseException => e.shortMessage }
    (first, second)
  }

  private def testBlock(statStr: String, needNL: Boolean, syntaxStr: String)(implicit
      loc: munit.Location,
  ): Unit = {
    val stat = statStr.trim // make sure no trailing newlines
    def testWithSuffix(suffix: String): Unit = test(s"${loc.line}: $stat [$suffix]") {
      val statSyntax = Option(syntaxStr).getOrElse(stat).replace("\n", "\n  ")

      val indentedSuffix = suffix.replace("\n", "\n  ")
      val expectedSyntax =
        s"""|{
            |  $statSyntax${if (needNL) "\n" else ""}
            |  $indentedSuffix
            |}""".stripMargin.lf2nl

      val treeWithSemi = templStat(s"{$stat;$suffix}")
      val treeWithSemiStructure = treeWithSemi.structure
      assertNoDiff(TreeSyntax.reprint(treeWithSemi).toString, expectedSyntax)

      def getTreeWithNL() = templStat(s"{$stat\n$suffix}")
      if (needNL) scala.util.Try(getTreeWithNL())
        .foreach(treeWithNL => assertNotEquals(treeWithNL.structure, treeWithSemiStructure))
      else {
        val treeWithNL = getTreeWithNL()
        assertNoDiff(treeWithNL.reprint, expectedSyntax)
        assertNoDiff(treeWithNL.structure, treeWithSemiStructure)
      }
    }
    testWithSuffix(
      """|{
         |  a
         |}""".stripMargin,
    )
    testWithSuffix(
      """|{
         |  a
         |} + {
         |  b
         |}""".stripMargin,
    )
    testWithSuffix(
      """|{
         |  a
         |}.b""".stripMargin,
    )
  }

  private def testBlockAddNL(t: String, expected: String = null)(implicit loc: munit.Location) =
    testBlock(t, true, expected)
  private def testBlockNoNL(t: String, expected: String = null)(implicit loc: munit.Location) =
    testBlock(t, false, expected)

  private def testBlockAfterDef(f: String => Unit): Unit = Seq("val", "var", "def").foreach(f)
  private def testBlockAfterClass(f: String => Unit): Unit = Seq("class", "object", "trait")
    .foreach(f)

  testBlockAfterDef(k => testBlockAddNL(s"$k foo: Int"))
  testBlockNoNL("class foo { self => }")
  testBlockNoNL("class foo { _: Int => }")
  testBlockNoNL("type foo")
  testBlockAfterDef(k => testBlockAddNL(s"$k foo: Int = 1"))
  testBlockAfterDef(k => testBlockNoNL(s"$k foo: Int = {1}", s"$k foo: Int = {\n  1\n}"))
  testBlockAddNL("def a = macro someMacro")
  testBlockNoNL("def a = macro return {\n  foo\n}")
  testBlockAddNL("type foo = Int")
  testBlockAfterClass(k => testBlockAddNL(s"$k Foo"))
  testBlockAfterClass(k => testBlockNoNL(s"$k Foo { val foo = 1 }"))
  testBlockAfterClass(k => testBlockAddNL(s"$k Foo extends Bar"))

  testBlockAfterClass(k =>
    testBlockAddNL(
      s"$k Foo extends { val foo = 1 } with Bar",
      s"""|$k Foo extends {
          |  val foo = 1
          |} with Bar""".stripMargin,
    ),
  )

  testBlockAfterClass(k =>
    testBlockNoNL(
      s"$k Foo extends { val foo = 1 } with Bar { val bar = 2 }",
      s"""|$k Foo extends {
          |  val foo = 1
          |} with Bar { val bar = 2 }""".stripMargin,
    ),
  )

  testBlockAddNL("this")
  testBlockAddNL("Foo")
  testBlockAddNL("Foo.bar")
  testBlockAddNL("Foo.bar")
  testBlockAddNL("10")
  testBlockAddNL("-10")
  testBlockAddNL("~10", "-11")
  testBlockAddNL("10.0d")
  testBlockAddNL("-10.0d")
  testBlockAddNL("true")
  testBlockAddNL("false")
  testBlockAddNL("!true", "false")
  testBlockAddNL("!false", "true")
  testBlockNoNL("-{10}", "-{\n  10\n}")
  testBlockAddNL("foo(bar)")
  testBlockAddNL("foo[Bar]")
  testBlockAddNL("foo {\n  bar\n}")
  testBlockAddNL("foo {\n  bar\n} {\n  baz\n}")
  testBlockAddNL("foo + ()")
  testBlockAddNL("foo + bar")
  testBlockNoNL("foo + {\n  bar\n}")
  testBlockAddNL("foo + (a, b)")
  testBlockAddNL("foo = bar")
  testBlockNoNL("foo = {bar}", "foo = {\n  bar\n}")
  testBlockAddNL("return foo")
  testBlockNoNL("return {foo}", "return {\n  foo\n}")
  testBlockAddNL("throw foo")
  testBlockNoNL("throw {foo}", "throw {\n  foo\n}")
  testBlockAddNL("foo: Int")
  testBlockNoNL("foo: @annotation")
  testBlockAddNL("(foo, bar)")
  testBlockNoNL("{foo}", "{\n  foo\n}")
  testBlockAddNL("if (cond) foo")
  testBlockNoNL("if (cond) {foo}", "if (cond) {\n  foo\n}")
  testBlockAddNL("if (cond) foo else bar", "if (cond) foo\nelse bar")
  testBlockNoNL("if (cond) foo else {bar}", "if (cond) foo\nelse {\n  bar\n}")
  testBlockNoNL("foo match { case _ => () }", "foo match {\n  case _ => ()\n}")
  testBlockAddNL("try foo finally bar", "try foo\nfinally bar")
  testBlockNoNL("try foo finally {bar}", "try foo\nfinally {\n  bar\n}")
  testBlockNoNL("try foo catch { case _ => () }", "try foo\ncatch {\n  case _ => ()\n}")
  testBlockAddNL("try foo")
  testBlockNoNL("try {foo}", "try {\n  foo\n}")
  testBlockAddNL("try foo catch bar finally baz", "try foo\ncatch bar\nfinally baz")
  testBlockNoNL("try foo catch bar finally {baz}", "try foo\ncatch bar\nfinally {\n  baz\n}")
  testBlockAddNL("try foo catch bar", "try foo\ncatch bar")
  testBlockNoNL("try foo catch {bar}", "try foo\ncatch {\n  bar\n}")
  testBlockAddNL("val func = foo => bar")
  testBlockNoNL("val func = { case foo => bar }", "val func = {\n  case foo => bar\n}")
  testBlockAddNL("while (foo) bar")
  testBlockNoNL("while (foo) {bar}", "while (foo) {\n  bar\n}")
  testBlockNoNL("do foo while (bar)", "do foo\nwhile (bar)")
  testBlockAddNL("for (foo <- bar) baz")
  testBlockNoNL("for (foo <- bar) {baz}", "for (foo <- bar) {\n  baz\n}")
  testBlockAddNL("for (foo <- bar) yield baz", "for (foo <- bar)\nyield baz")
  testBlockNoNL("for (foo <- bar) yield {baz}", "for (foo <- bar)\nyield {\n  baz\n}")
  testBlockAddNL("new Foo")
  testBlockNoNL("new Foo { val bar = 1 }")
  testBlockNoNL("foo _")
  // Term.Repeated can only be in a block by itself, otherwise is invalid syntax
  testBlockAddNL("foo { bar: _* }", "foo {\n  bar: _*\n}")
  testBlockAddNL("s\"foo\"")
  testBlockAddNL("<h1>{Foo}</h1>", "<h1>{\n  Foo\n}</h1>")
  testBlockNoNL("import foo.Bar")
  Seq("true", "'a'", "1.0d", "1.0f", "1", "1L", "null", "\"foo\"", "'foo", "()")
    .foreach(testBlockAddNL(_))

  test("interpolation: this in a part, printed twice") {
    val code = """object A { val s = s"($this)" }"""
    val printed = """object A { val s = s"(${this})" }"""
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("interpolation: braced name before a letter") {
    val code = """object A { val s = s"${a}b" }"""
    assertEquals(reprintTwice(code), (code, code))
  }

  test("ascription: context function type in parens") {
    val code = "object A { val x = true: (Int ?=> Boolean) }"
    assertEquals(reprintTwice(code, dialects.Scala3), (code, code))
  }

  test("ascription: context function type") {
    val code = "object A { val x = true: Int ?=> Boolean }"
    val printed = "object A { val x = true: (Int ?=> Boolean) }"
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, printed))
  }

  test("colon and context function type: name prefix") {
    val code = "object A { val x = tname: Int ?=> Boolean }"
    val printed =
      """|object A {
         |  val x = tname {
         |    Int ?=> Boolean
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, printed))
  }

  test("case body: a block with its own comment, printed without comments") {
    val body = Term.Block.newBuilder(List(tname("a"), tname("b"))).begComment(Seq("// c")).result()
    val tree = Term.Match(tname("x"), List(Case(int(1), None, body)), Nil)
    val printed =
      """|x match {
         |  case 1 =>
         |    a
         |    b
         |}""".stripMargin
    assertEquals(TreeSyntax.reprint(tree, comments = false).toString, printed.lf2nl)
  }

  test("case body: a block with its own comment") {
    val body = Term.Block.newBuilder(List(tname("a"), tname("b"))).begComment(Seq("// c")).result()
    val tree = Term.Match(tname("x"), List(Case(int(1), None, body)), Nil)
    val printed =
      """|x match {
         |  case 1 =>
         |    // c
         |    {
         |      a
         |      b
         |    }
         |}""".stripMargin
    assertEquals(TreeSyntax.reprint(tree).toString, printed.lf2nl)
  }

  test("interpolation: a braced arg with its own comment, printed without comments") {
    val arg = Term.Block.newBuilder(List(tname("a"))).begComment(Seq("/* c */")).result()
    val tree = Term.Interpolate(tname("s"), List(str(""), str("")), List(arg))
    assertEquals(TreeSyntax.reprint(tree, comments = false).toString, "s\"${a}\"")
  }

  test("unary: plus on a literal in parens") {
    val code = "object A { val x = +(6) }"
    assertEquals(reprintTwice(code), (code, code))
  }

  test("unary: minus on a literal in parens") {
    val code = "object A { val x = -(6) }"
    val (first, _) = reprintTwice(code)
    assertEquals((first, source(first).collect { case x: Lit.Int => x.value }), (code, List(6)))
  }

  test("unary: tilde on a double in parens") {
    val code = "object A { val x = ~(1.0) }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), (code, List("~")))
  }

  test("unary: bang on a boolean in parens") {
    val code = "object A { val x = !(true) }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), ("object A { val x = !(true) }", List("!")))
  }

  test("unary: minus on a string in parens") {
    val code = "object A { val x = -(\"a\") }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), ("object A { val x = -(\"a\") }", List("-")))
  }

  test("unary: minus on a select on a name in parens") {
    val code = "object A { val x = -(x).y }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), ("object A { val x = -x.y }", List("-")))
  }

  test("unary: minus on a select on a literal") {
    val code = "object A { val x = -(1).x }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), ("object A { val x = -(1.x) }", List("-")))
  }

  test("unary: minus on an apply on a literal") {
    val code = "object A { val x = -(1).max(2) }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), ("object A { val x = -(1.max(2)) }", List("-")))
  }

  test("unary: plus on a select on a literal") {
    val code = "object A { val x = +(1).x }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), ("object A { val x = +1.x }", List("+")))
  }

  test("unary: tilde on a select on a double") {
    val code = "object A { val x = ~(1.0).x }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), ("object A { val x = ~1.0.x }", List("~")))
  }

  test("unary: bang on a select on a literal") {
    val code = "object A { val x = !(1).x }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), ("object A { val x = !1.x }", List("!")))
  }

  test("unary: plus on a select on a negative literal") {
    val code = "object A { val x = +(-1).x }"
    val first = "object A { val x = +(-1.x) }"
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("unary: minus on an operator name") {
    val code = "object A { val x = -(+) }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), ("object A { val x = -(+) }", List("-")))
  }

  test("unary: bang on an operator name") {
    val code = "object A { val x = !(!) }"
    val (first, _) = reprintTwice(code)
    val ops = source(first).collect { case t: Term.ApplyUnary => t.op.value }
    assertEquals((first, ops), ("object A { val x = !(!) }", List("!")))
  }

  test("unary: minus on a built anonymous term") {
    val tree = Term.ApplyUnary(Term.Name("-"), Term.Anonymous())
    assertEquals(TreeSyntax.reprint(tree).toString, "-")
  }

  test("name: non-ASCII letters") {
    val names = List("café", "π", "café+").map(x => TreeSyntax.reprint(Term.Name(x)).toString)
    assertEquals(names, List("café", "π", "`café+`"))
  }

  test("postfix: select on a postfix in parens") {
    val code = "object A { val x = (a b).c }"
    assertEquals(reprintTwice(code), (code, code))
  }

  test("postfix: postfix on a postfix in parens") {
    val code = "object A { val x = (a b) c }"
    val printed = "object A { val x = (a b) c }"
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("postfix: a do body that is a postfix") {
    val code = "object A { do (xs toList) while (c) }"
    val printed =
      """|object A {
         |  do (xs toList)
         |  while (c)
         |}""".stripMargin.lf2nl
    val reprinted = printed
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a do body that assigns a postfix") {
    val code = "object A { do x = (xs toList) while (c) }"
    val printed =
      """|object A {
         |  do (x = xs toList)
         |  while (c)
         |}""".stripMargin.lf2nl
    val reprinted = printed
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a do body whose else branch is a postfix") {
    val code = "object A { do if (a) b else (xs toList) while (c) }"
    val printed =
      """|object A {
         |  do (if (a) b
         |    else xs toList)
         |  while (c)
         |}""".stripMargin.lf2nl
    val reprinted = printed
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a do body with a postfix operand in parens") {
    val code = "object A { do a + (xs toList) while (c) }"
    val printed =
      """|object A {
         |  do a + (xs toList)
         |  while (c)
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("postfix: a generator in braces, then another") {
    val code =
      """|object A {
         |  for {
         |    x <- (xs toList) // c
         |    y <- ys
         |  } yield x
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  for {
         |    x <- xs toList // c
         |
         |    y <- ys
         |  }
         |  yield x
         |}""".stripMargin.lf2nl
    val reprinted = printed
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a guard in braces, then a generator") {
    val code =
      """|object A {
         |  for {
         |    x <- xs
         |    if (x nonEmpty) // c
         |    y <- ys
         |  } yield x
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  for {
         |    x <- xs
         |    if x nonEmpty // c
         |
         |    y <- ys
         |  }
         |  yield x
         |}""".stripMargin.lf2nl
    val reprinted = printed
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a generator in braces, the last one") {
    val code =
      """|object A {
         |  for {
         |    x <- xs // c
         |    y <- (ys toList)
         |  } yield x
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  for {
         |    x <- xs // c
         |    y <- ys toList
         |  }
         |  yield x
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("postfix: a generator in braces, then a case generator") {
    val code =
      """|object A {
         |  for {
         |    x <- (xs toList) // c
         |    case (a, b) <- ys
         |  } yield a
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  for {
         |    x <- xs toList // c
         |      case (a, b) <- ys
         |  }
         |  yield a
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, printed))
  }

  test("postfix: a generator in braces, a comment under it, then another") {
    val code =
      """|object A {
         |  for {
         |    x <- (xs toList)
         |      // c
         |    y <- ys
         |  } yield x
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  for {
         |    x <- xs toList
         |      // c
         |
         |    y <- ys
         |  }
         |  yield x
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  for {
         |    x <- xs toList
         |      // c
         |
         |    y <- ys
         |  }
         |  yield x
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a guard in braces, a comment under it, then a generator") {
    val code =
      """|object A {
         |  for {
         |    x <- xs
         |    if (x nonEmpty)
         |      // c
         |    y <- ys
         |  } yield x
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  for {
         |    x <- xs
         |    if x nonEmpty
         |      // c
         |
         |    y <- ys
         |  }
         |  yield x
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  for {
         |    x <- xs
         |    if x nonEmpty
         |      // c
         |
         |    y <- ys
         |  }
         |  yield x
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a statement, a comment under it, then another") {
    val code =
      """|object A {
         |  (xs toList)
         |    // c
         |  b
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  xs toList
         |    // c
         |
         |  b
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  xs toList
         |    // c
         |
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a statement, a comment after it and one under it, then another") {
    val code =
      """|object A {
         |  (xs toList) // a
         |    // c
         |  b
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  xs toList // a
         |    // c
         |
         |  b
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  xs toList // a
         |    // c
         |
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a statement, a comment under it, a blank line, then another") {
    val code =
      """|object A {
         |  (xs toList)
         |    // c
         |
         |  b
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  xs toList
         |    // c
         |
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("postfix: a statement, a blank line, a comment under it, then another") {
    val code =
      """|object A {
         |  (xs toList)
         |
         |    // c
         |  b
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  xs toList
         |
         |    // c
         |  b
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  xs toList
         |
         |    // c
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a case body statement, a comment under it, then another") {
    val code =
      """|object A {
         |  x match {
         |    case 1 =>
         |      (xs toList)
         |        // c
         |      b
         |  }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  x match {
         |    case 1 =>
         |      xs toList
         |        // c
         |
         |      b
         |  }
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  x match {
         |    case 1 =>
         |      xs toList
         |        // c
         |
         |      b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("a statement, a comment under it, then a tuple") {
    val code =
      """|object A {
         |  f
         |    // c
         |  (a, b)
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f
         |  // c
         |
         |  (a, b)
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  f
         |  // c
         |
         |  (a, b)
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  locally {
    import scala.meta.prettyprinters.Show
    import scala.meta.prettyprinters.Show.{blank, newline as n, sequence as s}
    def checkBlankLine(name: String, res: Show.Result, expected: String)(implicit
        loc: munit.Location,
    ): Unit = test(s"blank line: $name")(assertEquals(res.toString.replace("\r\n", "\n"), expected))
    checkBlankLine("after text", s("foo", blank(), "bar"), "foo\n\nbar")
    checkBlankLine("after a newline", s("foo", n(), blank(), "bar"), "foo\n\nbar")
    checkBlankLine("after text that ends its line", s("foo\n", blank(), "bar"), "foo\n\nbar")
    checkBlankLine(
      "after text that ends in a blank line",
      s("foo\n\n", blank(), "bar"),
      "foo\n\nbar",
    )
    checkBlankLine("after a line of spaces", s("foo\n  \n", blank(), "bar"), "foo\n  \nbar")
    checkBlankLine("after a blank line", s("foo", blank(), blank(), "bar"), "foo\n\nbar")
    checkBlankLine("then a newline", s("foo", blank(), n("bar")), "foo\n\nbar")
    checkBlankLine("at the start", s(blank(), "bar"), "bar")
    checkBlankLine("at the end", s("foo", blank()), "foo\n")
    checkBlankLine("at the end, after a newline", s("foo", n(), blank()), "foo\n")
  }

  test("empty block with a comment, printed without comments") {
    val tree = Term.Block.newBuilder(Nil).endComment(Seq("/* c */")).result()
    assertNoDiff(tree.syntax, "{}")
  }

  test("case: one-stat block body, printed without comments") {
    val tree = templStat(
      """|x match {
         |  case 1 => { a }
         |}
         |""".stripMargin,
    )
    val printed = TreeSyntax.reprint(tree, false).toString
    assertNoDiff(
      printed,
      """|x match {
         |  case 1 => a
         |}
         |""".stripMargin,
    )
    assertNoDiff(TreeSyntax.reprint(templStat(printed), false).toString, printed)
  }

  test("case: block body with one definition, printed without comments") {
    val tree = templStat(
      """|x match {
         |  case 1 => { val a = 1 }
         |}
         |""".stripMargin,
    )
    val printed = TreeSyntax.reprint(tree, false).toString
    assertNoDiff(
      printed,
      """|x match {
         |  case 1 =>
         |    val a = 1
         |}
         |""".stripMargin,
    )
    assertEquals(
      templStat(printed).collect { case c: Case => c.body.productPrefix },
      List("Term.Block"),
    )
  }

  test("interpolation: spaces at the ends of the parts") {
    val parts = List(Lit.String(" a "), Lit.String("  "), Lit.String(" b "))
    val tree = Term.Interpolate(Term.Name("s"), parts, List(Term.Name("x"), Term.Name("y")))
    assertEquals(TreeSyntax.reprint(tree).toString, "s\" a $x  $y b \"")
  }

  test("xml: spaces at the ends of the parts") {
    val tree = Term.Xml(List(Lit.String("<a> "), Lit.String(" </a>")), List(Term.Name("x")))
    assertEquals(TreeSyntax.reprint(tree).toString, "<a> {x} </a>")
  }

  test("show: trailing space, then leading space")(
    assertEquals(Show.sequence("a ", " (", "b)").toString, "a (b)"),
  )

  test("show: trailing spaces, then leading spaces")(
    assertEquals(Show.sequence("a  ", "  (", "b)").toString, "a (b)"),
  )

  test("show: delayed separator, then leading space")(
    assertEquals(Show.repeat(", ")("a", " b").toString, "a, b"),
  )

  test("show: trailing space, then delayed separator")(
    assertEquals(Show.repeat(", ")("a ", "b").toString, "a, b"),
  )

  test("show: keyword after a letter")(
    assertEquals(Show.sequence("a", Show.keyword(":")).toString, "a:"),
  )

  test("show: keyword after an operator")(
    assertEquals(Show.sequence("+", Show.keyword(":")).toString, "+ :"),
  )

  test("show: keyword after a name that ends in an underscore")(
    assertEquals(Show.sequence("a_", Show.keyword(":")).toString, "a_ :"),
  )

  test("show: leading comments at the start of a line")(assertEquals(
    Show.sequence(Show.LeadingComments(Show.Comment("// c"), breakAtLineStart = true), "a").toString,
    "// c\na".lf2nl,
  ))

  test("show: leading comments within a line")(assertEquals(
    Show.sequence("x ", Show.LeadingComments(Show.Comment("/* c */"), breakAtLineStart = true), "a")
      .toString,
    "x /* c */ a",
  ))

  test("show: no blank line before")(
    assertEquals(Show.sequence("a", Show.blank(), Show.noBlankBefore("b")).toString, "a\nb".lf2nl),
  )

  test("show: no blank line before, after a newline")(
    assertEquals(Show.sequence("a", Show.newline(Show.noBlankBefore("b"))).toString, "a\nb".lf2nl),
  )

  test("show: indent without a newline")(assertEquals(
    Show.sequence(
      "a",
      Show.indentOnly(Show.sequence(" b", Show.newline("c")), cond = true),
      Show.newline("d"),
    ).toString,
    "a b\n  c\nd".lf2nl,
  ))

  test("show: a deferred result is built once") {
    var built = 0
    val res = new Show.Deferred {
      def render: Show.Result = {
        built += 1
        Show.Str("a")
      }
    }
    assertEquals(Show.sequence(res, res).toString, "aa")
    assertEquals(built, 1)
  }

  test("show: first syntax element, past a comment and a newline")(assertEquals(
    Show.firstSyntaxElem(Show.sequence(Show.Comment("// c"), Show.newline(Show.Str("(a)")))),
    "(a)",
  ))

  test("show: first syntax element of a keyword")(
    assertEquals(Show.firstSyntaxElem(Show.sequence(" ", Show.keyword("val"))), "val"),
  )

  test("show: first syntax element of nothing")(
    assertEquals(Show.firstSyntaxElem(Show.sequence(Show.Comment("// c"), " ")), null),
  )

  test("show: first syntax element of a list, and of a separator after a comment") {
    val xs = List[Show.Result](Show.Comment("// c"), Show.Str(" a "))
    assertEquals(Show.firstSyntaxElem(Show.Sequence(xs*)), "a")
    assertEquals(Show.firstSyntaxElem(Show.Repeat(xs, " , ")), ",")
    assertEquals(Show.firstSyntaxElem(Show.Repeat(xs, " ")), "a")
    assertEquals(Show.firstSyntaxElem(Show.Repeat(xs.toVector, " ")), "a")
  }

  test("show: leading space within a line")(
    assertEquals(Show.sequence("a", " = b").toString, "a = b"),
  )

  test("show: newline, then a leading space")(
    assertEquals(Show.sequence("a", Show.newline(" = b")).toString, "a\n  = b".lf2nl),
  )

  test("show: newline, then a space before a string")(assertEquals(
    Show.sequence("a", Show.newline(Show.sequence(" ", "= b"))).toString,
    "a\n  = b".lf2nl,
  ))

  test("show: leading and trailing space, then a newline")(
    assertEquals(Show.sequence("a", " = ", Show.newline("b")).toString, "a =\n  b".lf2nl),
  )

  test("show: newline on a condition") {
    assertEquals(Show.sequence("a", Show.newline("b", cond = false)).toString, "ab")
    assertEquals(Show.sequence("a", Show.newline("b", cond = true)).toString, "a\nb".lf2nl)
  }

  test("show: space, then a newline")(
    assertEquals(Show.sequence("a", " ", Show.newline("b")).toString, "a\n  b".lf2nl),
  )

  test("show: indent only, with a separator from outside that indents a line inside it") {
    val res = Show.indentOnly(Show.sequence(Show.newline("a"), Show.newline("b")), cond = true)
    assertEquals(Show.sequence("x ", res, Show.newline("y")).toString, "x\n    a\n    b\ny".lf2nl)
  }

  test("show: space, then an outer newline")(
    assertEquals(Show.sequence("a", " ", Show.outerNewline("b")).toString, "a\nb".lf2nl),
  )

  test(
    "show: hanging indent at the start of the output, of a line, after a comment, and within a line",
  ) {
    val res = Show.HangingIndent(Show.sequence("a", Show.newline("b")))
    assertEquals(res.toString, "a\nb".lf2nl)
    assertEquals(Show.sequence("x", Show.newline(res)).toString, "x\na\nb".lf2nl)
    assertEquals(
      Show.sequence("x", Show.newline(Show.Comment("/* c */")), " ", res).toString,
      "x\n/* c */ a\nb".lf2nl,
    )
    assertEquals(Show.sequence("x ", res, Show.newline("y")).toString, "x a\n  b\ny".lf2nl)
  }

  test("show: hanging indent, one inside another, with comments at the end") {
    def comment(text: String) = Show.newline(Show.Comment(text))
    val inner = Show
      .HangingIndent(Show.sequence("b", Show.newline("c"), comment("// 1"), comment("/*\n2 */")))
    val res = Show.HangingIndent(Show.sequence("a ", inner, comment("// 3")))
    assertEquals(Show.sequence("x ", res).toString, "x a b\n    c\n// 1\n/*\n2 */\n// 3".lf2nl)
    assertEquals(
      Show.sequence("x ", res, Show.newline("y")).toString,
      "x a b\n    c\n// 1\n/*\n2 */\n// 3\ny".lf2nl,
    )
  }

  test("show: hanging indent, with comments before its last code and after it") {
    def comment(text: String) = Show.newline(Show.Comment(text))
    val res = Show
      .HangingIndent(Show.sequence("a", comment("// 1"), Show.newline("b"), comment("// 2")))
    assertEquals(
      Show.sequence("x ", res, Show.newline("y")).toString,
      "x a\n  // 1\n  b\n// 2\ny".lf2nl,
    )
  }

  test("show: hanging indent, with a separator from outside that indents a line inside it") {
    val res = Show.HangingIndent(Show.sequence(Show.newline("a"), Show.newline("b")))
    assertEquals(Show.sequence("x ", res, Show.newline("y")).toString, "x\n    a\n    b\ny".lf2nl)
  }

  test("show: indent only inside a hanging indent, with a separator from outside both") {
    val inner = Show.indentOnly(Show.sequence(Show.newline("a"), Show.newline("b")), cond = true)
    val res = Show.HangingIndent(Show.sequence(inner, Show.newline("c")))
    assertEquals(
      Show.sequence("x ", res, Show.newline("y")).toString,
      "x\n      a\n      b\n  c\ny".lf2nl,
    )
  }

  test("show: hanging indent after a comment, with a separator from outside that indents a line") {
    val res = Show.HangingIndent(Show.sequence(Show.newline("a"), Show.newline("b")))
    assertEquals(
      Show.sequence("x", Show.newline(Show.Comment("/* c */")), " ", res, Show.newline("y"))
        .toString,
      "x\n/* c */\n  a\n  b\ny".lf2nl,
    )
  }

  test("show: first syntax element past an outer newline")(
    assertEquals(Show.firstSyntaxElem(Show.outerNewline(Show.Str("(a)"))), "(a)"),
  )

  test("interpolation: this in a part") {
    val code =
      """|object A {
         |  val s = s"($this)"
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { val s = s"(${this})" }
         |""".stripMargin,
    )()
  }

  test("self type: function type") {
    val code =
      """|class A {
         |  this: (Int => Unit) =>
         |}
         |""".stripMargin
    checkComments(
      code,
      """|class A { this: (Int => Unit) => }
         |""".stripMargin,
    )()
  }

  test("param: function type of no args") {
    val code =
      """|object A {
         |  def g(f: (() => a.R)) = 1
         |}
         |""".stripMargin
    checkComments(
      code,
      """|object A { def g(f: () => a.R) = 1 }
         |""".stripMargin,
    )()
  }

  test("existential type in a function parameter") {
    val code =
      """|object A {
         |  def f(g: ((S[X], X) forSome { type X }) => B): B = g
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  def f(g: ((S[X], X) forSome {
         |    type X
         |  }) => B): B = g
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("type lambda in a function parameter") {
    val code = "object A { def f(g: ([X] =>> F[X]) => B): B = g }"
    val printed = "object A { def f(g: ([X] =>> F[X]) => B): B = g }"
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, printed))
  }

  test("statement in parens after a case class, blank line between") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a, b).c(d)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a, b).c(d)
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: infix qualifier") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a + b).c
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a + b).c
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: infix callee") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a + b)(c)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a + b)(c)
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: unary qualifier") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (-a).b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (-a).b
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: new callee") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (new A)(b)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (new A)(b)
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("match type in a function parameter type") {
    val code = "type T = (X match { case Int => String }) => C"
    val first =
      """|type T = (X match {
         |  case Int => String
         |}) => C""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("statement in parens after a case class: block select-match") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  { a }.match { case _ => b }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  {
         |    a
         |  }.match {
         |    case _ => b
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3), (first, second))
  }

  test("statement in parens after a case class: infix select-match") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a + b).match { case _ => c }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a + b).match {
         |    case _ => c
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3), (first, second))
  }

  test("statement in parens after a case class: name select-match") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  x.match { case _ => c }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |  x.match {
         |    case _ => c
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3), (first, second))
  }

  test("select-match built with a modifier, then a select") {
    val cases = Term.CasesBlock(List(Case(Pat.Wildcard(), None, Lit.Int(1))))
    val tree = Term
      .Select(Term.SelectMatch(Term.Name("a"), cases, List(Mod.Inline())), Term.Name("b"))
    assertEquals(
      TreeSyntax.reprint(tree)(dialects.Scala3).toString,
      """|(inline a.match {
         |  case _ => 1
         |}).b""".stripMargin.lf2nl,
    )
  }

  test("statement in parens after a case class: negative literal qualifier") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (-1).abs
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |  -1.abs
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: if qualifier") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (if (a) b else c).d
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (if (a) b
         |    else c).d
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: match qualifier") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a match { case _ => b }).c
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a match {
         |    case _ => b
         |  }).c
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: lambda callee") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  ((x: Int) => x)(1)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  ((x: Int) => x)(1)
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: ascribed qualifier") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a: A).b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a: A).b
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: postfix qualifier") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a b).c
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a b).c
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: assignment qualifier") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a = b).c
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a = b).c
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: new qualifier") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (new A).b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (new A).b
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: if infix lhs") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (if (a) b else c) + d
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (if (a) b
         |    else c) + d
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: ascribed match selector") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a: A) match { case _ => b }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a: A) match {
         |    case _ => b
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: infix eta") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a + b) _
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (a + b) _
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("statement in parens after a case class: block qualifier") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  { a }.b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  {
         |    a
         |  }.b
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("typed pattern in parens with a declared type") {
    val code =
      """|object A {
         |  val (x: Int): Int = 1
         |}
         |""".stripMargin
    val first = "object A { val (x: Int): Int = 1 }"
    val second = "object A { val (x: Int): Int = 1 }"
    assertEquals(reprintTwice(code), (first, second))
  }

  test("alternative pattern in a tuple pattern") {
    val code = "object A { x match { case (a | b, c) => d } }"
    val printed =
      """|object A {
         |  x match {
         |    case (a | b, c) => d
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("typed pattern in an extractor pattern") {
    val code = "object A { x match { case Some(y: Int) => y } }"
    val printed =
      """|object A {
         |  x match {
         |    case Some(y: Int) => y
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("typed pattern in parens, no declared type") {
    val code = "object A { val (x: Int) = 1 }"
    val printed = "object A { val (x: Int) = 1 }"
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("typed var pattern in parens, no declared type") {
    val code = "object A { var (x: Int) = 1 }"
    val printed = "object A { var (x: Int) = 1 }"
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("two typed patterns in parens") {
    val code = "object A { val (x: Int), (y: Int) = 1 }"
    val first = "object A { val (x: Int), (y: Int) = 1 }"
    val second = "object A { val (x: Int), (y: Int) = 1 }"
    assertEquals(reprintTwice(code), (first, second))
  }

  test("block: built, a comment as the last statement") {
    val stat = Term.Anonymous.newBuilder().begComment(Seq("// c")).result()
    val tree = Term.Block(List(Term.Name("a"), stat))
    val printed =
      """|{
         |  a
         |  // c
         |}""".stripMargin.lf2nl
    assertEquals(TreeSyntax.reprint(tree).toString, printed)
  }

  test("two if-then statements in a block argument") {
    val code =
      """|object A:
         |  def g =
         |    xs foreach {
         |      if a then b += p
         |      if c then d += p
         |    }
         |""".stripMargin
    val first =
      """|object A {
         |  def g = xs foreach {
         |    if (a) b += p
         |    if (c) d += p
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3, comments = false), (first, second))
  }

  test("two if statements with conditions in parens in a block argument") {
    val code =
      """|object A {
         |  def g = xs foreach {
         |    if (a) b += p
         |    if (c) d += p
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  def g = xs foreach {
         |    if (a) b += p
         |    if (c) d += p
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3), (first, second))
  }

  test("backquoted operator name starts a statement, blank line before") {
    val code =
      """|object A {
         |  val b = f(c)
         |
         |  `(` + d
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val b = f(c)
         |
         |  `(` + d
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213Source3, comments = false), (first, second))
  }

  test("unit statement after a case class, blank line between") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  ().toString
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  ().toString
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("empty block statement after a case class, blank line between") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  {}
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  {}
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("lambda without params after a case class, blank line between") {
    val code =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  () => 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  case class Foo(a: Int)
         |
         |  (() => 1)
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code), (first, second))
  }

  test("backquoted operator name, then a word operator, blank line before") {
    val code =
      """|object A {
         |  val b = f(c)
         |
         |  `(` max d
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val b = f(c)
         |
         |  `(` max d
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213Source3, comments = false), (first, second))
  }

  test("backquoted operator name starts a statement in Scala 3, blank line before") {
    val code =
      """|object A:
         |  val b = f(c)
         |
         |  `(` + d
         |""".stripMargin
    val first =
      """|object A {
         |  val b = f(c)
         |
         |  `(` + d
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3, comments = false), (first, second))
  }

  test("symbolic name starts a statement, blank line before") {
    val code =
      """|object A {
         |  val b = f(c)
         |
         |  ++ max d
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val b = f(c)
         |
         |  ++ max d
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213Source3, comments = false), (first, second))
  }

  test("annotated symbolic name starts a statement") {
    val code =
      """|object A {
         |  val b = f(c)
         |
         |  ++ max d: @e
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val b = f(c)
         |
         |  ++ max d: @e
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213Source3, comments = false), (first, second))
  }

  test("annotated symbolic name starts a statement in Scala 3") {
    val code =
      """|object A {
         |  val b = f(c)
         |
         |  ++ max d: @e
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val b = f(c)
         |
         |  ++ max d: @e
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3, comments = false), (first, second))
  }

  private def reprintAfterA(stat: String, d: Dialect): String = {
    val quasiDialect = d.unquoteTerm(multiline = true)
    val block = term(s"{ a; $stat }")(quasiDialect).asInstanceOf[Term.Block]
    TreeSyntax.reprint(Term.Block(block.stats))(quasiDialect).toString
  }

  private def reprintQuasiOpAfterA(lhs: Term.Name, d: Dialect): String = {
    val quasiDialect = d.unquoteTerm(multiline = true)
    val infix = term("x $op b")(quasiDialect).asInstanceOf[Term.ApplyInfix]
    TreeSyntax.reprint(Term.Block(List(tname("a"), infix.copy(lhs = lhs))))(quasiDialect).toString
  }

  test("quasi operator after a symbolic name starts a statement") {
    def reprint() = reprintQuasiOpAfterA(tname("+"), dialects.Scala3)
    assertEquals(
      reprint(),
      """|{
         |  a
         |
         |  + $op b
         |}""".stripMargin.lf2nl,
    )
  }

  test("quasi operator after a backquoted name starts a statement") {
    def reprint() = reprintQuasiOpAfterA(tname("x y"), dialects.Scala3)
    assertEquals(
      reprint(),
      """|{
         |  a
         |
         |  `x y` $op b
         |}""".stripMargin.lf2nl,
    )
  }

  test("quasi operator after a symbolic name starts a statement in Scala 2.13") {
    def reprint() = reprintQuasiOpAfterA(tname("+"), dialects.Scala213)
    assertEquals(
      reprint(),
      """|{
         |  a
         |  + $op b
         |}""".stripMargin.lf2nl,
    )
  }

  test("quasi starts a statement") {
    def reprint() = reprintAfterA("$x + b", dialects.Scala3)
    assertEquals(
      reprint(),
      """|{
         |  a
         |
         |  $x + b
         |}""".stripMargin.lf2nl,
    )
  }

  test("quasi ellipsis starts a statement") {
    def reprint() = reprintAfterA("..$xs", dialects.Scala3)
    assertEquals(
      reprint(),
      """|{
         |  a
         |
         |  ..$xs
         |}""".stripMargin.lf2nl,
    )
  }

  test("args: a lambda with a braced body after another arg") {
    val code =
      """|object A {
         |  f(a, x => {
         |    b
         |    c
         |  })
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f(a, x => {
         |    b
         |    c
         |  })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("args: using, then a lambda with a braced body") {
    val code =
      """|object A {
         |  f(using x => {
         |    b
         |    c
         |  })
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f(using x => {
         |    b
         |    c
         |  })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, printed))
  }

  test("args: using, then a block") {
    val code =
      """|object A {
         |  f(using {
         |    b
         |    c
         |  })
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f(using {
         |    b
         |    c
         |  })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, printed))
  }

  test("args: using, then a partial function") {
    val code =
      """|object A {
         |  f(using {
         |    case 1 => b
         |    case 2 => c
         |  })
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f(using {
         |    case 1 => b
         |    case 2 => c
         |  })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, printed))
  }

  test("args: using, then a lambda with an implicit param in braces") {
    val code =
      """|object A {
         |  f(using { implicit x =>
         |    b
         |    c
         |  })
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f(using { implicit x =>
         |    b
         |    c
         |  })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, printed))
  }

  test("args: using, then a lambda with an implicit param") {
    val code =
      """|object A {
         |  f(using implicit x => b)
         |}
         |""".stripMargin
    val first = "object A { f(using implicit x => b) }"
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3), (first, second))
  }

  test("args: using, an infix argument built in code") {
    val args = Term.ArgClause(List(tname("b")), Some(Mod.Using()))
    val tree = Term.ApplyInfix(tname("a"), tname("op"), Type.ArgClause(Nil), args)
    assertEquals(TreeSyntax.reprint(tree)(dialects.Scala3).toString, "a op (using b)")
  }

  test("infix in parens: blank line and DSLC before the operator") {
    val code =
      """|object A {
         |  val y = (a
         |
         |      // c1
         |      && b)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = (a
         |    // c1
         |    && b)
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix in parens: DSLC before the operator") {
    val code =
      """|object A {
         |  val y = (a
         |      // c1
         |      && b)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = (a
         |    // c1
         |    && b)
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix in parens: blank line and DSLC before the operator in Scala 3") {
    val code =
      """|object A {
         |  val y = (a
         |
         |      // c1
         |      && b)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a
         |    // c1
         |    && b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("infix in parens: DSLC before the operator in Scala 3") {
    val code =
      """|object A {
         |  val y = (a
         |      // c1
         |      && b)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a
         |    // c1
         |    && b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("infix in parens: MLC before the operator") {
    val code = "object A { val y = (a /* c1 */ && b) }"
    val first = "object A { val y = a /* c1 */ && b }"
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix type in parens: blank line and DSLC before the operator in Scala 3") {
    val code =
      """|object A {
         |  type T = (A
         |
         |    // c1
         |    | B)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = A
         |    // c1
         |    | B
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("infix type in parens: blank line and DSLC before the operator") {
    val code =
      """|object A {
         |  type T = (A
         |
         |    // c1
         |    | B)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = (A
         |    // c1
         |    | B)
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix type in parens: DSLC before the operator") {
    val code =
      """|object A {
         |  type T = (A
         |    // c1
         |    | B)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = (A
         |    // c1
         |    | B)
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("with type in brackets: DSLC before `with`") {
    val code =
      """|object A {
         |  type T = F[
         |    A
         |      // c1
         |    with B
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    (A
         |      // c1
         |    ) with B
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("with type in brackets: DSLC and blank line before `with`") {
    val code =
      """|object A {
         |  type T = F[
         |    A
         |      // c1
         |
         |    with B
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    (A
         |      // c1
         |
         |    ) with B
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("with type in brackets: DSLC before `with` in Scala 3") {
    val code =
      """|object A {
         |  type T = F[
         |    A
         |      // c1
         |    with B
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    (A
         |      // c1
         |    ) with B
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3), (first, second))
  }

  test("with type in brackets: DSLC and blank line before `with` in Scala 3") {
    val code =
      """|object A {
         |  type T = F[
         |    A
         |      // c1
         |
         |    with B
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    (A
         |      // c1
         |
         |    ) with B
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3), (first, second))
  }

  test("with type in brackets: DSLC before the lhs and before `with`") {
    val code =
      """|object A {
         |  type T = F[
         |    // c0
         |    A
         |      // c1
         |    with B
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    // c0
         |    (A
         |      // c1
         |    ) with B
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("with type in brackets: ASLC after the lhs") {
    val code =
      """|object A {
         |  type T = F[
         |    A // c1
         |    with B
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    A // c1
         |      with B
         |  ]
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("with type in parens: DSLC before `with`") {
    val code =
      """|object A {
         |  type T = (A
         |    // c1
         |    with B)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = A with
         |    // c1
         |    B
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("with type: DSLC before `with`") {
    val code =
      """|object A {
         |  type T =
         |    A
         |      // c1
         |    with B
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = (A
         |    // c1
         |  ) with B
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("with type: DSLC before `with` in Scala 3") {
    val code =
      """|object A {
         |  type T =
         |    A
         |      // c1
         |    with B
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = (A
         |    // c1
         |  ) with B
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3), (first, second))
  }

  test("with type in brackets: DSLC before each `with`") {
    val code =
      """|object A {
         |  type T = F[
         |    A
         |      // c1
         |    with B
         |      // c2
         |    with C
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    ((A
         |      // c1
         |    ) with B
         |      // c2
         |    ) with C
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("with type in brackets: DSLC after `with`") {
    val code =
      """|object A {
         |  type T = F[
         |    A with
         |      // c1
         |      B
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    A with
         |      // c1
         |      B
         |  ]
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("refinement in brackets: DSLC before `with`") {
    val code =
      """|object A {
         |  type T = F[
         |    A
         |      // c1
         |    with B { def f: Int }
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    (A
         |      // c1
         |    ) with B {
         |      def f: Int
         |    }
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("refinement in brackets: DSLC before the body") {
    val code =
      """|object A {
         |  type T = F[
         |    A
         |      // c1
         |    { def f: Int }
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    A
         |      // c1
         |      {
         |        def f: Int
         |      }
         |  ]
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("with type in brackets: blank line and DSLC before `with`") {
    val code =
      """|object A {
         |  type T = F[
         |    A
         |
         |      // c1
         |    with B
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    (A
         |
         |      // c1
         |    ) with B
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("with type in brackets: ASLC and DSLC before `with`") {
    val code =
      """|object A {
         |  type T = F[
         |    A // c1
         |      // c2
         |    with B
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    (A // c1
         |      // c2
         |    ) with B
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("with type in brackets: a function type lhs, DSLC before `with`") {
    val code =
      """|object A {
         |  type T = F[
         |    (A => B)
         |      // c1
         |    with C
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    (A => B
         |      // c1
         |    ) with C
         |  ]
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("match type in brackets: DSLC before `match`") {
    val code =
      """|object A {
         |  type T = F[
         |    X
         |      // c1
         |    match {
         |      case Int => String
         |    }
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    (X
         |      // c1
         |    ) match {
         |      case Int => String
         |    }
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3), (first, second))
  }

  test("existential type in brackets: DSLC before `forSome`") {
    val code =
      """|object A {
         |  type T = F[
         |    A
         |      // c1
         |    forSome { type A }
         |  ]
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = F[
         |    (A
         |      // c1
         |    ) forSome {
         |      type A
         |    }
         |  ]
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("template: DSLC before `with`") {
    val code =
      """|class C extends A
         |    // c1
         |  with B
         |""".stripMargin
    val first =
      """|class C extends A
         |  // c1
         |  with B""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("template: DSLC before `extends`") {
    val code =
      """|class C
         |    // c1
         |  extends A
         |""".stripMargin
    val first =
      """|class C
         |  // c1
         |  extends A""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("template: DSLC before `derives`") {
    val code =
      """|class C
         |    // c1
         |  derives A
         |""".stripMargin
    val first =
      """|class C
         |  // c1
         |  derives A""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("match: DSLC before `match`") {
    val code =
      """|object A {
         |  val x =
         |    a
         |      // c1
         |    match {
         |      case 1 => 2
         |    }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val x = a
         |    // c1
         |  match {
         |    case 1 => 2
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("match: DSLC before `.match`") {
    val code =
      """|object A {
         |  val x =
         |    a
         |      // c1
         |    .match {
         |      case 1 => 2
         |    }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val x = a
         |    // c1
         |  .match {
         |    case 1 => 2
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("match: DSLC before `match` after a match") {
    val code =
      """|object A {
         |  val x =
         |    a match {
         |      case 1 => 2
         |    }
         |      // c1
         |    match {
         |      case _ => 3
         |    }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val x = (a match {
         |    case 1 => 2
         |  }
         |    // c1
         |  ) match {
         |    case _ => 3
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("try: DSLC before `catch`") {
    val code =
      """|object A {
         |  try
         |    a
         |      // c1
         |  catch {
         |    case e: E => b
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  try a
         |    // c1
         |  catch {
         |    case e: E => b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("try: DSLC before `finally`") {
    val code =
      """|object A {
         |  try a
         |  catch {
         |    case e: E => b
         |  }
         |    // c1
         |  finally c
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  try a
         |  catch {
         |    case e: E => b
         |  }
         |    // c1
         |  finally c
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("for: DSLC before `yield`") {
    val code =
      """|object A {
         |  for (x <- xs)
         |      // c1
         |    yield x
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  for (x <- xs)
         |    // c1
         |  yield x
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("if: DSLC before `else`") {
    val code =
      """|object A {
         |  if (a)
         |    b
         |      // c1
         |  else c
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  if (a) b
         |    // c1
         |  else c
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("if: DSLC before `then`") {
    val code =
      """|object A {
         |  if a
         |      // c1
         |  then b
         |  else c
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  if (a
         |    // c1
         |  ) b
         |  else c
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("do: DSLC before `while`") {
    val code =
      """|object A {
         |  do a
         |      // c1
         |  while (b)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  do a
         |    // c1
         |  while (b)
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("if: chains, with and without blocks") {
    val code =
      """|object A {
         |  if (a) b else if (c) d else e
         |  if (a) { b; c } else if (d) { e; f } else { g; h }
         |  if (a) { b; c } else if (d) { e; f } else g
         |  if (a) { b; c } else if (d) e else f
         |  if (a) b else if (c) d else { e; f }
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  if (a) b
         |  else if (c) d
         |  else e
         |  if (a) {
         |    b
         |    c
         |  }
         |  else if (d) {
         |    e
         |    f
         |  }
         |  else {
         |    g
         |    h
         |  }
         |  if (a) {
         |    b
         |    c
         |  }
         |  else if (d) {
         |    e
         |    f
         |  }
         |  else g
         |  if (a) {
         |    b
         |    c
         |  }
         |  else if (d) e
         |  else f
         |  if (a) b
         |  else if (c) d
         |  else {
         |    e
         |    f
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (layout, layout))
  }

  test("if: a branch with a string of two lines") {
    val quotes = "\"" * 3
    val code =
      s"""|object O {
          |  val x = if (a) b else ${quotes}c
          |d$quotes
          |  if (a) ${quotes}c
          |d$quotes else b
          |}
          |""".stripMargin
    val layout =
      s"""|object O {
          |  val x = if (a) b
          |    else ${quotes}c
          |d$quotes
          |  if (a) ${quotes}c
          |d$quotes
          |  else b
          |}
          |""".stripMargin
    assertNoDiff(code.parse[Source].get.reprint, layout)
    assertNoDiff(layout.parse[Source].get.reprint, layout)
  }

  test("if: a thenp that ends in a match, in a template, in a select on a template") {
    val code =
      """|object A {
         |  if (a) b match { case c => d } else e
         |  if (a) new B { c; d } else e
         |  if (a) new B { c; d }.e else f
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  if (a) b match {
         |    case c => d
         |  }
         |  else e
         |  if (a) new B {
         |    c
         |    d
         |  }
         |  else e
         |  if (a) new B {
         |    c
         |    d
         |  }.e
         |  else f
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (layout, layout))
  }

  test("if: inside a block of another, and as its thenp") {
    val code =
      """|object A {
         |  if (a) { if (b) c else d; e } else f
         |  if (a) { if (b) c else { d; e }; f } else g
         |  if (a) if (b) c else d else e
         |  if (a) if (b) c else d else { e; f }
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  if (a) {
         |    if (b) c
         |    else d
         |    e
         |  }
         |  else f
         |  if (a) {
         |    if (b) c
         |    else {
         |      d
         |      e
         |    }
         |    f
         |  }
         |  else g
         |  if (a) if (b) c
         |    else d
         |  else e
         |  if (a) if (b) c
         |    else d
         |  else {
         |    e
         |    f
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (layout, layout))
  }

  test("if: its branches, each printed on its own")(
    templStat("if (a) if (b) c else { d; e } else if (f) g else { h; k }") match {
      case t: Term.If =>
        def print(tree: Tree) = TreeSyntax.reprint(tree).toString
        assertEquals(print(t.thenp), "if (b) c\nelse {\n  d\n  e\n}".lf2nl)
        assertEquals(print(t.elsep), "if (f) g\nelse {\n  h\n  k\n}".lf2nl)
      case t => fail(s"expected an if: $t")
    },
  )

  test("if: in ammonite scripts") {
    implicit val dialect: Dialect = dialects.Scala213.withAllowToplevelTerms(true)
    val code =
      """|if (a) b else c
         |
         |@
         |
         |if (a) b else c
         |
         |@
         |
         |if (a) { b; c } else d
         |""".stripMargin
    val layout =
      """|if (a) b
         |else c
         |
         |@
         |
         |if (a) b
         |else c
         |
         |@
         |
         |if (a) {
         |  b
         |  c
         |}
         |else d""".stripMargin.lf2nl
    val printed = TreeSyntax.reprint(ammonite(code)).toString
    assertEquals(printed, layout)
    assertEquals(TreeSyntax.reprint(ammonite(printed)).toString, layout)
  }

  test("if: as a statement, a case body, a value, a lambda body; scala 2.13, scala 3 with and without braces") {
    val braceless =
      """|object A:
         |  if a then
         |    b
         |    c
         |  else
         |    d
         |    e
         |  x match
         |    case y =>
         |      if a then
         |        b
         |        c
         |      else
         |        d
         |        e
         |  val v =
         |    if a then
         |      b
         |      c
         |    else
         |      d
         |      e
         |  f(x =>
         |    if a then
         |      b
         |      c
         |    else
         |      d
         |      e
         |  )
         |""".stripMargin
    val braces =
      """|object A {
         |  if (a) { b; c } else { d; e }
         |  x match { case y => if (a) { b; c } else { d; e } }
         |  val v = if (a) { b; c } else { d; e }
         |  f(x => if (a) { b; c } else { d; e })
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  if (a) {
         |    b
         |    c
         |  }
         |  else {
         |    d
         |    e
         |  }
         |  x match {
         |    case y =>
         |      if (a) {
         |        b
         |        c
         |      }
         |      else {
         |        d
         |        e
         |      }
         |  }
         |  val v = if (a) {
         |      b
         |      c
         |    }
         |    else {
         |      d
         |      e
         |    }
         |  f(x => if (a) {
         |      b
         |      c
         |    }
         |    else {
         |      d
         |      e
         |    })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(braceless, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala213), (layout, layout))
  }

  test("try: as a statement, a case body, a value, a lambda body; scala 2.13, scala 3 with and without braces") {
    val braceless =
      """|object A:
         |  try
         |    a
         |    b
         |  catch
         |    case e => c
         |  finally
         |    d
         |    e
         |  x match
         |    case y =>
         |      try
         |        a
         |        b
         |      catch
         |        case e => c
         |      finally
         |        d
         |        e
         |  val v =
         |    try
         |      a
         |      b
         |    catch
         |      case e => c
         |    finally
         |      d
         |      e
         |  f(x =>
         |    try
         |      a
         |      b
         |    catch
         |      case e => c
         |    finally
         |      d
         |      e
         |  )
         |""".stripMargin
    val braces =
      """|object A {
         |  try { a; b } catch { case e => c } finally { d; e }
         |  x match { case y => try { a; b } catch { case e => c } finally { d; e } }
         |  val v = try { a; b } catch { case e => c } finally { d; e }
         |  f(x => try { a; b } catch { case e => c } finally { d; e })
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  try {
         |    a
         |    b
         |  }
         |  catch {
         |    case e => c
         |  }
         |  finally {
         |    d
         |    e
         |  }
         |  x match {
         |    case y =>
         |      try {
         |        a
         |        b
         |      }
         |      catch {
         |        case e => c
         |      }
         |      finally {
         |        d
         |        e
         |      }
         |  }
         |  val v = try {
         |      a
         |      b
         |    }
         |    catch {
         |      case e => c
         |    }
         |    finally {
         |      d
         |      e
         |    }
         |  f(x => try {
         |      a
         |      b
         |    }
         |    catch {
         |      case e => c
         |    }
         |    finally {
         |      d
         |      e
         |    })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(braceless, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala213), (layout, layout))
  }

  test("for with yield: as a statement, a case body, a value, a lambda body; scala 2.13, scala 3 with and without braces") {
    val braceless =
      """|object A:
         |  for a <- b yield
         |    c
         |    d
         |  x match
         |    case y =>
         |      for a <- b yield
         |        c
         |        d
         |  val v =
         |    for a <- b yield
         |      c
         |      d
         |  f(x =>
         |    for a <- b yield
         |      c
         |      d
         |  )
         |""".stripMargin
    val braces =
      """|object A {
         |  for (a <- b) yield { c; d }
         |  x match { case y => for (a <- b) yield { c; d } }
         |  val v = for (a <- b) yield { c; d }
         |  f(x => for (a <- b) yield { c; d })
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  for (a <- b)
         |  yield {
         |    c
         |    d
         |  }
         |  x match {
         |    case y =>
         |      for (a <- b)
         |      yield {
         |        c
         |        d
         |      }
         |  }
         |  val v = for (a <- b)
         |    yield {
         |      c
         |      d
         |    }
         |  f(x => for (a <- b)
         |    yield {
         |      c
         |      d
         |    })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(braceless, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala213), (layout, layout))
  }

  test("do: as a statement, a case body, a value, a lambda body; scala 2.13, scala 3") {
    val code =
      """|object A {
         |  do { a; b } while (c)
         |  x match { case y => do { a; b } while (c) }
         |  val v = do { a; b } while (c)
         |  f(x => do { a; b } while (c))
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  do {
         |    a
         |    b
         |  }
         |  while (c)
         |  x match {
         |    case y =>
         |      do {
         |        a
         |        b
         |      }
         |      while (c)
         |  }
         |  val v = do {
         |      a
         |      b
         |    }
         |    while (c)
         |  f(x => do {
         |      a
         |      b
         |    }
         |    while (c))
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(code, dialects.Scala213), (layout, layout))
  }

  test("try: with catch, with finally and with both, on one line and not; scala 2.13, scala 3 with and without braces") {
    val braceless =
      """|object A:
         |  try a catch h
         |  try a finally c
         |  try a catch h finally c
         |  try a
         |  catch
         |    case e => b
         |  try a
         |  finally
         |    c
         |    d
         |  try a
         |  catch
         |    case e => b
         |  finally c
         |  val v =
         |    try a
         |    catch
         |      case e => b
         |    finally c
         |""".stripMargin
    val braces =
      """|object A {
         |  try a catch h
         |  try a finally c
         |  try a catch h finally c
         |  try a catch { case e => b }
         |  try a finally { c; d }
         |  try a catch { case e => b } finally c
         |  val v = try a catch { case e => b } finally c
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  try a
         |  catch h
         |  try a
         |  finally c
         |  try a
         |  catch h
         |  finally c
         |  try a
         |  catch {
         |    case e => b
         |  }
         |  try a
         |  finally {
         |    c
         |    d
         |  }
         |  try a
         |  catch {
         |    case e => b
         |  }
         |  finally c
         |  val v = try a
         |    catch {
         |      case e => b
         |    }
         |    finally c
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(braceless, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala213), (layout, layout))
  }

  test("try: as a branch of an if, and with an if as its branch; scala 2.13, scala 3 with and without braces") {
    val braceless =
      """|object A:
         |  if x then
         |    try a
         |    catch
         |      case e => b
         |  else c
         |  if x then a
         |  else
         |    try b
         |    finally
         |      c
         |      d
         |  try
         |    if x then a
         |    else
         |      b
         |      c
         |  finally d
         |  try a
         |  catch h
         |  finally
         |    if x then b
         |    else
         |      c
         |      d
         |""".stripMargin
    val braces =
      """|object A {
         |  if (x) try a catch { case e => b } else c
         |  if (x) a else try b finally { c; d }
         |  try if (x) a else { b; c } finally d
         |  try a catch h finally if (x) b else { c; d }
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  if (x) try a
         |    catch {
         |      case e => b
         |    }
         |  else c
         |  if (x) a
         |  else try b
         |    finally {
         |      c
         |      d
         |    }
         |  try if (x) a
         |    else {
         |      b
         |      c
         |    }
         |  finally d
         |  try a
         |  catch h
         |  finally if (x) b
         |    else {
         |      c
         |      d
         |    }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(braceless, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala213), (layout, layout))
  }

  test("for with yield: on one line and not, as a branch of an if, and with an if as its branch; scala 2.13, scala 3 with and without braces") {
    val braceless =
      """|object A:
         |  for a <- b yield c
         |  val v = for a <- b yield c
         |  if x then
         |    for a <- b yield
         |      c
         |      d
         |  else e
         |  for a <- b yield
         |    if x then c
         |    else
         |      d
         |      e
         |  for a <- b yield
         |    try c
         |    catch
         |      case e => d
         |""".stripMargin
    val braces =
      """|object A {
         |  for (a <- b) yield c
         |  val v = for (a <- b) yield c
         |  if (x) for (a <- b) yield { c; d } else e
         |  for (a <- b) yield if (x) c else { d; e }
         |  for (a <- b) yield try c catch { case e => d }
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  for (a <- b)
         |  yield c
         |  val v = for (a <- b)
         |    yield c
         |  if (x) for (a <- b)
         |    yield {
         |      c
         |      d
         |    }
         |  else e
         |  for (a <- b)
         |  yield if (x) c
         |    else {
         |      d
         |      e
         |    }
         |  for (a <- b)
         |  yield try c
         |    catch {
         |      case e => d
         |    }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(braceless, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala213), (layout, layout))
  }

  test("do: on one line, with an if as its body, as a value, as a branch of an if; scala 2.13") {
    val code =
      """|object A {
         |  do a while (b)
         |  val v = do a while (b)
         |  do if (x) { a; b } else c while (d)
         |  do if (x) a else { b; c } while (d)
         |  val w = do if (x) a else { b; c } while (d)
         |  if (x) do { a; b } while (c) else d
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  do a
         |  while (b)
         |  val v = do a
         |    while (b)
         |  do if (x) {
         |      a
         |      b
         |    }
         |    else c
         |  while (d)
         |  do if (x) a
         |    else {
         |      b
         |      c
         |    }
         |  while (d)
         |  val w = do if (x) a
         |      else {
         |        b
         |        c
         |      }
         |    while (d)
         |  if (x) do {
         |      a
         |      b
         |    }
         |    while (c)
         |  else d
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (layout, layout))
  }

  test("match: as a value, a lambda body; scala 2.13, scala 3 with and without braces") {
    val braceless =
      """|object A:
         |  val v = a match
         |    case 1 =>
         |      b
         |      c
         |  f(x =>
         |    a match
         |      case 1 =>
         |        b
         |        c
         |  )
         |""".stripMargin
    val braces =
      """|object A {
         |  val v = a match { case 1 => b; c }
         |  f(x => a match { case 1 => b; c })
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  val v = a match {
         |    case 1 =>
         |      b
         |      c
         |  }
         |  f(x => a match {
         |    case 1 =>
         |      b
         |      c
         |  })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(braceless, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala3), (layout, layout))
    assertEquals(reprintTwice(braces, dialects.Scala213), (layout, layout))
  }

  test("if: an argument, an operand, a qualifier, a default, an interpolation, an enumerator, an alias given") {
    val code =
      """|object A {
         |  f(if (a) b else { c; d })
         |  x ++ (if (a) b else { c; d })
         |  (if (a) b else { c; d }).e
         |  def g(x: A = if (a) b else { c; d }) = e
         |  s"${if (a) b else { c; d }}"
         |  for (x <- y; z = if (a) b else { c; d }) e
         |  given A = if (a) b else { c; d }
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  f(if (a) b
         |    else {
         |      c
         |      d
         |    })
         |  x ++ (if (a) b
         |    else {
         |      c
         |      d
         |    })
         |  (if (a) b
         |    else {
         |      c
         |      d
         |    }).e
         |  def g(x: A = if (a) b
         |    else {
         |      c
         |      d
         |    }) = e
         |  s"${if (a) b
         |    else {
         |      c
         |      d
         |    }}"
         |  for (x <- y; z = if (a) b
         |    else {
         |      c
         |      d
         |    }) e
         |  given A = if (a) b
         |    else {
         |      c
         |      d
         |    }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (layout, layout))
  }

  test("if: as a thenp with an else-if, and two levels deep") {
    val code =
      """|object A {
         |  if (a) if (b) { c; d } else if (e) f else g else h
         |  if (a) if (b) if (c) d else e else f else { g; h }
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  if (a) if (b) {
         |      c
         |      d
         |    }
         |    else if (e) f
         |    else g
         |  else h
         |  if (a) if (b) if (c) d
         |      else e
         |    else f
         |  else {
         |    g
         |    h
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (layout, layout))
  }

  test("values: a call with a block, a new, an if without else, a for without yield, a try alone") {
    val code =
      """|object A {
         |  val v1 = f { a; b }
         |  val v2 = new A { b; c }
         |  val v3 = if (a) { b; c }
         |  val v4 = for (a <- b) { c; d }
         |  val v5 = try { a; b }
         |}
         |""".stripMargin
    val layout =
      """|object A {
         |  val v1 = f {
         |    a
         |    b
         |  }
         |  val v2 = new A {
         |    b
         |    c
         |  }
         |  val v3 = if (a) {
         |    b
         |    c
         |  }
         |  val v4 = for (a <- b) {
         |    c
         |    d
         |  }
         |  val v5 = try {
         |    a
         |    b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (layout, layout))
  }

  /**
   * Compares the reprint of `code` with `layout`.
   *
   * @param same
   *   whether the reprint parses to the same tree and prints the same again
   */
  private def testKeywordAfterBody(
      title: String,
      ds: Dialect*,
  )(code: String, layout: String, same: Boolean = true)(implicit loc: munit.Location): Unit = test(
    s"keyword after a body: $title",
  )(ds.foreach { implicit dialect =>
    val tree = templStat(code)
    val reprinted = TreeSyntax.reprint(tree).toString
    assertEquals(reprinted, layout.lf2nl)
    val again = templStat(reprinted)
    val stable = TreeSyntax.reprint(again).toString == reprinted
    assertEquals((again.structure == tree.structure, stable), (same, same))
  })

  testKeywordAfterBody("if: while", dialects.Scala213, dialects.Scala3)(
    "if (a) (while (b) if (c) d) else e",
    """|if (a) while (b) if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: for", dialects.Scala213, dialects.Scala3)(
    "if (a) (for (b <- x) if (c) d) else e",
    """|if (a) for (b <- x) if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: for with yield", dialects.Scala213, dialects.Scala3)(
    "if (a) (for (b <- x) yield if (c) d) else e",
    """|if (a) for (b <- x)
       |  yield if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: lambda", dialects.Scala213, dialects.Scala3)(
    "if (a) (b => if (c) d) else e",
    """|if (a) b => if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: assignment", dialects.Scala213)(
    "if (a) (b = if (c) d) else e",
    """|if (a) b = if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: return", dialects.Scala213, dialects.Scala3)(
    "if (a) (return if (c) d) else e",
    """|if (a) return if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: throw", dialects.Scala213, dialects.Scala3)(
    "if (a) (throw if (c) d) else e",
    """|if (a) throw if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: try", dialects.Scala213, dialects.Scala3)(
    "if (a) (try if (c) d) else e",
    """|if (a) try if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: catch handler", dialects.Scala213, dialects.Scala3)(
    "if (a) (try b catch (if (c) d)) else e",
    """|if (a) try b
       |  catch if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: finally", dialects.Scala213, dialects.Scala3)(
    "if (a) (try b finally if (c) d) else e",
    """|if (a) try b
       |  finally if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: else if", dialects.Scala213, dialects.Scala3)(
    "if (a) (if (b) c else if (d) x) else e",
    """|if (a) if (b) c
       |  else if (d) x
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: two levels", dialects.Scala213, dialects.Scala3)(
    "if (a) (while (b) for (x <- y) if (c) d) else e",
    """|if (a) while (b) for (x <- y) if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: while, then else if", dialects.Scala213, dialects.Scala3)(
    "if (a) (while (b) if (c) d) else if (x) y",
    """|if (a) while (b) if (c) d
       |else if (x) y""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: placeholder condition", dialects.Scala213, dialects.Scala3)(
    "if (a) (if (_) c) else e",
    """|if (a) if (_) c
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: else if, indented", dialects.Scala3)(
    """|if a then
       |  if b then c
       |  else if d then x
       |else e""".stripMargin,
    """|if (a) if (b) c
       |  else if (d) x
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: while, indented", dialects.Scala3)(
    """|if a then
       |  while b do
       |    if c then d
       |else e""".stripMargin,
    """|if (a) while (b) if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: if", dialects.Scala213, dialects.Scala3)(
    "if (a) (if (c) d) else e",
    """|if (a) (if (c) d)
       |else e""".stripMargin,
  )

  testKeywordAfterBody("if: if with else", dialects.Scala213, dialects.Scala3)(
    "if (a) (while (b) if (c) d else x) else e",
    """|if (a) while (b) if (c) d
       |  else x
       |else e""".stripMargin,
  )

  testKeywordAfterBody("if: no else", dialects.Scala213, dialects.Scala3)(
    "if (a) (while (b) if (c) d)",
    "if (a) while (b) if (c) d",
  )

  testKeywordAfterBody("if: unit else", dialects.Scala213, dialects.Scala3)(
    "if (a) (while (b) if (c) d) else ()",
    "if (a) while (b) if (c) d",
  )

  testKeywordAfterBody("if: block", dialects.Scala213, dialects.Scala3)(
    "if (a) { while (b) if (c) d } else e",
    """|if (a) {
       |  while (b) if (c) d
       |}
       |else e""".stripMargin,
  )

  testKeywordAfterBody("if: do", dialects.Scala213, dialects.Scala3)(
    "if (a) (do if (c) d while (b)) else e",
    """|if (a) do if (c) d
       |  while (b)
       |else e""".stripMargin,
  )

  testKeywordAfterBody("if: infix argument", dialects.Scala213, dialects.Scala3)(
    "if (a) (b + (if (c) d)) else e",
    """|if (a) b + (if (c) d)
       |else e""".stripMargin,
  )

  testKeywordAfterBody("if: unary operand", dialects.Scala213, dialects.Scala3)(
    "if (a) !(if (c) d) else e",
    """|if (a) !(if (c) d)
       |else e""".stripMargin,
  )

  testKeywordAfterBody("if: match", dialects.Scala213, dialects.Scala3)(
    "if (a) (b match { case x => if (c) d }) else e",
    """|if (a) b match {
       |  case x =>
       |    if (c) d
       |}
       |else e""".stripMargin,
  )

  testKeywordAfterBody("if: assignment in scala 3", dialects.Scala3)(
    "if (a) (b = if (c) d) else e",
    """|if (a) (b = if (c) d)
       |else e""".stripMargin,
  )

  testKeywordAfterBody("try: while, catch", dialects.Scala213, dialects.Scala3)(
    "try (while (a) try b) catch { case x => y }",
    """|try while (a) try b
       |catch {
       |  case x => y
       |}""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("try: while, finally", dialects.Scala213, dialects.Scala3)(
    "try (while (a) try b) finally c",
    """|try while (a) try b
       |finally c""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("try: while, catch, finally", dialects.Scala213, dialects.Scala3)(
    "try (while (a) try b) catch h finally c",
    """|try while (a) try b
       |catch h
       |finally c""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("try: while with catch, finally", dialects.Scala213, dialects.Scala3)(
    "try (while (a) try b catch h) finally c",
    """|try while (a) try b
       |  catch h
       |finally c""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("try: lambda, finally", dialects.Scala213, dialects.Scala3)(
    "try (x => try b) finally c",
    """|try x => try b
       |finally c""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("try: else, finally", dialects.Scala213, dialects.Scala3)(
    "try (if (a) b else try d) finally c",
    """|try if (a) b
       |  else try d
       |finally c""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("try: finally, finally", dialects.Scala213, dialects.Scala3)(
    "try (try b finally try d) finally c",
    """|try try b
       |  finally try d
       |finally c""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("try: while, indented, finally", dialects.Scala3)(
    """|try
       |  while a do
       |    try b
       |finally c""".stripMargin,
    """|try while (a) try b
       |finally c""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("try: try, finally", dialects.Scala213, dialects.Scala3)(
    "try (try b) finally c",
    """|try (
       |  try b
       |)
       |finally c""".stripMargin,
  )

  testKeywordAfterBody("try: while with finally, finally", dialects.Scala213, dialects.Scala3)(
    "try (while (a) try b finally d) finally c",
    """|try while (a) try b
       |  finally d
       |finally c""".stripMargin,
  )

  testKeywordAfterBody("try: while with catch, catch", dialects.Scala213, dialects.Scala3)(
    "try (while (a) try b catch h) catch i",
    """|try while (a) try b
       |  catch h
       |catch i""".stripMargin,
  )

  testKeywordAfterBody("try: infix argument, finally", dialects.Scala213, dialects.Scala3)(
    "try (b + (try d)) finally c",
    """|try b + (try d)
       |finally c""".stripMargin,
  )

  testKeywordAfterBody("try: no handler", dialects.Scala213, dialects.Scala3)(
    "try (while (a) try b)",
    "try while (a) try b",
  )

  testKeywordAfterBody("if: if between two whiles", dialects.Scala213, dialects.Scala3)(
    "if (a) (while (b) if (c) while (d) x) else e",
    """|if (a) while (b) if (c) while (d) x
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: context lambda", dialects.Scala3)(
    "if (a) (b ?=> if (c) d) else e",
    """|if (a) b ?=> if (c) d
       |else e""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("if: catch cases", dialects.Scala213, dialects.Scala3)(
    "if (a) (try b catch { case x => if (c) d }) else e",
    """|if (a) try b
       |  catch {
       |    case x =>
       |      if (c) d
       |  }
       |else e""".stripMargin,
  )

  testKeywordAfterBody("try: if, finally", dialects.Scala213, dialects.Scala3)(
    "try (if (a) try b) finally c",
    """|try if (a) try b
       |finally c""".stripMargin,
    same = false,
  )

  testKeywordAfterBody("try: catch handler, finally", dialects.Scala213, dialects.Scala3)(
    "try a catch (x => try b) finally c",
    """|try a
       |catch x => try b
       |finally c""".stripMargin,
    same = false,
  )

  testKeywordAfterBody(
    "try: catch handler with finally, finally",
    dialects.Scala213,
    dialects.Scala3,
  )(
    "try a catch (x => try b finally d) finally c",
    """|try a
       |catch x => try b
       |  finally d
       |finally c""".stripMargin,
  )

  testKeywordAfterBody("try: catch cases, finally", dialects.Scala213, dialects.Scala3)(
    "try a catch { case x => try b } finally c",
    """|try a
       |catch {
       |  case x =>
       |    try b
       |}
       |finally c""".stripMargin,
  )

  test("keyword after a body: if: while, built in code") {
    val inner = Term.If(tname("c"), tname("d"), Lit.Unit())
    val tree = Term.If(tname("a"), Term.While(tname("b"), inner), tname("e"))
    val layout =
      """|if (a) while (b) if (c) d
         |else e""".stripMargin.lf2nl
    assertEquals(TreeSyntax.reprint(tree).toString, layout)
  }

  test("keyword after a body: assignment, indented") {
    val code =
      """|object A:
         |  if a then
         |    b = if c then d
         |  else e
         |  try
         |    b = x => try y
         |  finally c
         |""".stripMargin
    val printed =
      """|object A {
         |  if (a) b = if (c) d
         |  else e
         |  try b = x => try y
         |  finally c
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  if (a) b = if (c) d
         |    else e
         |  try b = x => try y
         |    finally c
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, reprinted))
  }

  test("keyword after a body: assignment, indented, without named tuples") {
    val code =
      """|object A:
         |  if a then
         |    b = if c then d
         |  else e
         |""".stripMargin
    val printed =
      """|object A {
         |  if (a) b = if (c) d
         |  else e
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  if (a) b = if (c) d
         |    else e
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala33), (printed, reprinted))
  }

  test("postfix: a do body that is a placeholder function") {
    val code = "object A { do (_ op) while (c) }"
    val printed =
      """|object A {
         |  do _ op
         |  while (c)
         |}""".stripMargin.lf2nl
    val reprinted = "illegal start of simple expression"
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: a placeholder function, then a name") {
    val code = "object A { val f = (_ op); x }"
    val printed =
      """|object A {
         |  val f = _ op
         |  x
         |}""".stripMargin.lf2nl
    val reprinted = "object A { val f = _ op x }"
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("postfix: an infix with a placeholder function, then a name") {
    val code = "object A { xs foreach (_ op); x }"
    val printed =
      """|object A {
         |  xs foreach (_ op)
         |  x
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("a placeholder function that ends in a name, then a block") {
    val code = "object A { val f = _ + x; { y } }"
    val printed =
      """|object A {
         |  val f = _ + x
         |  {
         |    y
         |  }
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  val f = _ + x {
         |    y
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("a placeholder function that ends in a placeholder, then a block") {
    val code = "object A { val f = _ + _; { y } }"
    val printed =
      """|object A {
         |  val f = _ + _
         |  {
         |    y
         |  }
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  val f = _ + _ {
         |    y
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("a variable without an initial value, then a block") {
    val code = "object A { var x: Int = _; { y } }"
    val printed =
      """|object A {
         |  var x: Int = _
         |  {
         |    y
         |  }
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  var x: Int = _ {
         |    y
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("an infix with a placeholder function, then a block") {
    val code = "object A { xs foreach (_ + x); { y } }"
    val printed =
      """|object A {
         |  xs foreach (_ + x)
         |  {
         |    y
         |  }
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  xs foreach (_ + x) {
         |    y
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("a call with a placeholder, then a block") {
    val code = "object A { val f = g(_); { y } }"
    val printed =
      """|object A {
         |  val f = g(_)
         |  {
         |    y
         |  }
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  val f = g(_) {
         |    y
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, reprinted))
  }

  test("keyword after a body: assignment to a select, indented") {
    val code =
      """|object A:
         |  if a then
         |    x.y = if c then d
         |  else e
         |""".stripMargin
    val printed =
      """|object A {
         |  if (a) x.y = if (c) d
         |  else e
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  if (a) x.y = if (c) d
         |    else e
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, reprinted))
  }

  test("keyword after a body: polymorphic function") {
    val code =
      """|object A:
         |  if a then
         |    [T] => (x: T) => if c then d
         |  else e
         |""".stripMargin
    val printed =
      """|object A {
         |  if (a) [T] => (x: T) => if (c) d
         |  else e
         |}""".stripMargin.lf2nl
    val reprinted =
      """|object A {
         |  if (a) [T] => (x: T) => if (c) d
         |    else e
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (printed, reprinted))
  }

  private def testReprintTree(title: String, ds: Dialect*)(code: String, layout: String)(implicit
      loc: munit.Location,
  ): Unit = test(title)(ds.foreach { d =>
    assertEquals(reprintTwice(code, d), (layout.lf2nl, layout.lf2nl))
    assertEquals(source(layout)(d).structure, source(code)(d).structure)
  })

  testReprintTree("if, do: a do before the keyword", dialects.Scala213)(
    """|object A {
       |  val v = if (a) do b while (c) else { d; e }
       |  val w = do do { a; b } while (c) while (d)
       |}
       |""".stripMargin,
    """|object A {
       |  val v = if (a) do b
       |      while (c)
       |    else {
       |      d
       |      e
       |    }
       |  val w = do do {
       |        a
       |        b
       |      }
       |      while (c)
       |    while (d)
       |}""".stripMargin,
  )

  test("try: an assignment body after a comment, with named tuples") {
    val code =
      """|object O {
         |  try /* c */
         |    b = c
         |  finally z
         |}
         |""".stripMargin
    val layout =
      """|object O {
         |  try /* c */
         |    b = c
         |  finally z
         |}""".stripMargin
    val d = dialects.Scala37
    assertEquals(reprintTwice(code, d), (layout.lf2nl, layout.lf2nl))
    assertEquals(source(layout)(d).structure, source(code)(d).structure)
  }

  testReprintTree(
    "try: a comment before the body, another after it",
    dialects.Scala3,
    dialects.Scala213,
  )(
    """|object O {
       |  try // c1
       |    a // c2
       |  catch { case _ => b }
       |}
       |""".stripMargin,
    """|object O {
       |  try // c1
       |    a // c2
       |  catch {
       |    case _ => b
       |  }
       |}""".stripMargin,
  )

  testReprintTree(
    "try: a comment before the body, a detached one after it",
    dialects.Scala3,
    dialects.Scala213,
  )(
    """|object O {
       |  try (
       |    // c1
       |    a
       |    // c2
       |  ) catch { case _ => b }
       |}
       |""".stripMargin,
    """|object O {
       |  try (
       |    // c1
       |    a
       |      // c2
       |  )
       |  catch {
       |    case _ => b
       |  }
       |}""".stripMargin,
  )

  testReprintTree(
    "try: a comment ending the try line, a detached one after the body",
    dialects.Scala213,
  )(
    """|object O {
       |  try // c1
       |    a
       |    // c2
       |  catch { case _ => b }
       |}
       |""".stripMargin,
    """|object O {
       |  try (
       |    // c1
       |    a
       |      // c2
       |  )
       |  catch {
       |    case _ => b
       |  }
       |}""".stripMargin,
  )

  testReprintTree(
    "try: a comment ending the try line, a detached one after the body, finally",
    dialects.Scala213,
  )(
    """|object O {
       |  try // c1
       |    a
       |    // c2
       |  finally z
       |}
       |""".stripMargin,
    """|object O {
       |  try (
       |    // c1
       |    a
       |      // c2
       |  )
       |  finally z
       |}""".stripMargin,
  )

  testReprintTree(
    "try: a comment before the body, an attached and a detached one after it",
    dialects.Scala3,
    dialects.Scala213,
  )(
    """|object O {
       |  try (
       |    // c1
       |    a // c2
       |    // c3
       |  ) catch { case _ => b }
       |}
       |""".stripMargin,
    """|object O {
       |  try (
       |    // c1
       |    a // c2
       |      // c3
       |  )
       |  catch {
       |    case _ => b
       |  }
       |}""".stripMargin,
  )

  test("try: a nested try between comments") {
    val code =
      """|object O {
         |  try (
         |    // c1
         |    try a catch { case _ => b }
         |    // c2
         |  ) catch { case _ => c }
         |}
         |""".stripMargin
    val layout =
      """|object O {
         |  try (
         |    // c1
         |    try a
         |    catch {
         |      case _ => b
         |    }
         |      // c2
         |  )
         |  catch {
         |    case _ => c
         |  }
         |}""".stripMargin
    def tree(text: String, d: Dialect) = source(text)(d).structure
    assertEquals(reprintTwice(code, dialects.Scala3), (layout.lf2nl, layout.lf2nl))
    assertEquals(tree(layout, dialects.Scala3), tree(code, dialects.Scala3))
    assertEquals(reprintTwice(code, dialects.Scala213), (layout.lf2nl, layout.lf2nl))
    assertEquals(tree(layout, dialects.Scala213), tree(code, dialects.Scala213))
  }

  test("case: DSLC before the guard") {
    val code =
      """|object A {
         |  x match {
         |    case a
         |        // c1
         |      if b => c
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case a
         |      // c1
         |    if b => c
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("case: DSLC before `|`") {
    val code =
      """|object A {
         |  x match {
         |    case a
         |        // c1
         |      | b => c
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case a
         |      // c1
         |      | b => c
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("select: DSLC before the dot") {
    val code =
      """|object A {
         |  xs
         |      // c1
         |    .map(f)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  xs
         |    // c1
         |  .map(f)
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix: DSLC under nested operands, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    a :: // c1
         |    b :: // c2
         |    Nil
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under three nested operands, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    a :: // c1
         |    b :: // c2
         |    c :: // c3
         |    Nil
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      c :: // c3
         |        Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      c :: // c3
         |        Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under operands nested by precedence, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    a || // c1
         |    b && // c2
         |    c
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a || // c1
         |    b && // c2
         |      c
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = a || // c1
         |    b && // c2
         |      c
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under nested operands with DSLCs, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    a ::
         |    // c1
         |    b ::
         |    // c2
         |    Nil
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a ::
         |    // c1
         |    b ::
         |      // c2
         |      Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = a ::
         |    // c1
         |    b ::
         |      // c2
         |      Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under nested operands, before `else`") {
    val code =
      """|object A {
         |  if (x)
         |    a :: // c1
         |    b :: // c2
         |    Nil
         |    // c
         |  else Nil
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  if (x) a :: // c1
         |    b :: // c2
         |      Nil
         |    // c
         |  else Nil
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  if (x) a :: // c1
         |    b :: // c2
         |      Nil
         |    // c
         |  else Nil
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under nested operands, before `match`") {
    val code =
      """|object A {
         |  val y =
         |    a :: // c1
         |    b :: // c2
         |    Nil
         |    // c
         |  match {
         |    case _ => 1
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      Nil
         |    // c
         |  match {
         |    case _ => 1
         |  }
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      Nil
         |    // c
         |  match {
         |    case _ => 1
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix type: DSLC under nested operands, before a statement") {
    val code =
      """|object A {
         |  type T =
         |    A :+: // c1
         |    B :+: // c2
         |    CNil
         |    // c
         |  type U = Int
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = A :+: // c1
         |    B :+: // c2
         |      CNil
         |    // c
         |  type U = Int
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  type T = A :+: // c1
         |    B :+: // c2
         |      CNil
         |    // c
         |  type U = Int
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("lambda: DSLC under a nested lambda, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    (x: Int) => // c1
         |    (y: Int) => // c2
         |    x + y
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = (x: Int) => // c1
         |    (y: Int) => // c2
         |      x + y
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = (x: Int) => // c1
         |    (y: Int) => // c2
         |      x + y
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("if: DSLC under a nested if, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    if (a) // c1
         |    if (b) // c2
         |    c
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = if (a) // c1
         |    if (b) // c2
         |      c
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = if (a) // c1
         |    if (b) // c2
         |      c
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under nested operands that end in a left-associative infix") {
    val code =
      """|object A {
         |  val y =
         |    a :: // c1
         |    b :: // c2
         |    x + // c3
         |    y + z
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      (x + // c3
         |        y + z)
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      (x + // c3
         |        y + z)
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under nested operands that end in a block") {
    val code =
      """|object A {
         |  val y =
         |    a :: // c1
         |    b :: // c2
         |    xs.map { x =>
         |      x
         |    }
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      xs.map {
         |        x => x
         |      }
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      xs.map {
         |        x => x
         |      }
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under nested operands in parens, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    x ++ (a :: // c1
         |    b :: // c2
         |    Nil)
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = x ++ (a :: // c1
         |    b :: // c2
         |      Nil)
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix type: DSLC under nested operands, before `=`") {
    val code =
      """|object A {
         |  def f: A :+: // c1
         |    B :+: // c2
         |    CNil
         |    // c
         |    = x
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  def f: A :+: // c1
         |    B :+: // c2
         |      CNil
         |    // c
         |    = x
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix: DSLC under an operand after a line comment, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    // c0
         |    a :: // c1
         |    Nil
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y =
         |    // c0
         |    a :: // c1
         |      Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y =
         |    // c0
         |    a :: // c1
         |      Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under an operand after `else` and a line comment, before a statement") {
    val code =
      """|object A {
         |  if (x) a
         |  else // c1
         |    b :: // c2
         |    Nil
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  if (x) a
         |  else // c1
         |    b :: // c2
         |      Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  if (x) a
         |  else // c1
         |    b :: // c2
         |      Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under nested operands that end in a braced argument") {
    val code =
      """|object A {
         |  val y =
         |    a || // c1
         |    b && // c2
         |    c && xs.exists { x =>
         |      x
         |    }
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a || // c1
         |    b && // c2
         |      c && xs.exists {
         |      x => x
         |    }
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = a || // c1
         |    b && // c2
         |      c && xs.exists {
         |      x => x
         |    }
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under nested operands that end in a match") {
    val code =
      """|object A {
         |  val y =
         |    a :: // c1
         |    b :: // c2
         |    Nil match {
         |      case _ => 1
         |    }
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      Nil match {
         |    case _ => 1
         |  }
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      Nil match {
         |    case _ => 1
         |  }
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under an operand after a line comment, ending in a braced argument") {
    val code =
      """|object A {
         |  val y =
         |    // c0
         |    a + // c1
         |    b + xs.map { x =>
         |      x
         |    }
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y =
         |    // c0
         |    a + // c1
         |      b + xs.map {
         |      x => x
         |    }
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  val y =
         |    // c0
         |    a + // c1
         |      b + xs.map {
         |      x => x
         |    }
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("infix: DSLC under left-associative operands, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    a + // c1
         |    b + // c2
         |    c
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a + // c1
         |    b + // c2
         |    c
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix: DSLC under one nested operand, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    a :: // c1
         |    b :: Nil
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a :: // c1
         |    b :: Nil
         |    // c
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix: DSLC and blank line under nested operands, before a statement") {
    val code =
      """|object A {
         |  val y =
         |    a :: // c1
         |    b :: // c2
         |    Nil
         |    // c
         |
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = a :: // c1
         |    b :: // c2
         |      Nil
         |    // c
         |
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("if: DSLC and blank line under the then branch, before `else`") {
    val code =
      """|object A {
         |  if (a)
         |    b
         |    // c
         |
         |  else d
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  if (a) b
         |    // c
         |
         |  else d
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix: DSLC and blank line under nested operands, before `else`") {
    val code =
      """|object A {
         |  if (x)
         |    a :: // c1
         |    b :: // c2
         |    Nil
         |    // c
         |
         |  else Nil
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  if (x) a :: // c1
         |    b :: // c2
         |      Nil
         |    // c
         |
         |  else Nil
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("block: DSLC and blank line under a statement, before the next") {
    val code =
      """|object A {
         |  def f = {
         |    a
         |      // c
         |
         |    b
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  def f = {
         |    a
         |    // c
         |
         |    b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("template: DSLC and blank line at the statements' column, before the next") {
    val code =
      """|object A {
         |  a
         |  // c
         |
         |  b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  a
         |  // c
         |
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("template: DSLC two levels under a statement and a blank line, before the next") {
    val code =
      """|object A {
         |  a
         |      // c
         |
         |  b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  a
         |  // c
         |
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("template: two DSLCs and a blank line under a statement, before the next") {
    val code =
      """|object A {
         |  a
         |    // c1
         |    // c2
         |
         |  b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  a
         |  // c1
         |  // c2
         |
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("template: ASLC, then a DSLC and a blank line under a statement, before the next") {
    val code =
      """|object A {
         |  a // c1
         |    // c2
         |
         |  b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  a // c1
         |  // c2
         |
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("template: DSLC and blank line under a statement, before the next in Scala 3") {
    val code =
      """|object A:
         |  a
         |    // c
         |
         |  b
         |""".stripMargin
    val first =
      """|object A {
         |  a
         |  // c
         |
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("if: DSLC and blank line under the then branch, before `else` in Scala 3") {
    val code =
      """|object A:
         |  if a then
         |    b
         |    // c
         |
         |  else d
         |""".stripMargin
    val first =
      """|object A {
         |  if (a) {
         |    b
         |    // c
         |
         |  }
         |  else d
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("try: DSLC and blank line under the body, before `catch`") {
    val code =
      """|object A {
         |  try
         |    a
         |      // c
         |
         |  catch {
         |    case e: E => b
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  try a
         |    // c
         |
         |  catch {
         |    case e: E => b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("try: DSLC and blank line under the cases block, before `finally`") {
    val code =
      """|object A {
         |  try a
         |  catch {
         |    case e: E => b
         |  }
         |    // c
         |
         |  finally d
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  try a
         |  catch {
         |    case e: E => b
         |  }
         |    // c
         |
         |  finally d
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("match: DSLC and blank line under the selector, before `match`") {
    val code =
      """|object A {
         |  val x =
         |    a
         |      // c
         |
         |    match {
         |      case 1 => 2
         |    }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val x = a
         |    // c
         |
         |  match {
         |    case 1 => 2
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("try: DSLC and blank line under the body, before `finally`") {
    val code =
      """|object A {
         |  try
         |    a
         |      // c
         |
         |  finally b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  try a
         |    // c
         |
         |  finally b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("match: empty case body, DSLC and blank line under it, before the next case") {
    val code =
      """|object A {
         |  x match {
         |    case 1 =>
         |      // c
         |
         |    case 2 => b
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case 1 =>
         |      // c
         |
         |    case 2 => b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("select: DSLC and blank line under the qualifier, before the dot") {
    val code =
      """|object A {
         |  xs
         |      // c
         |
         |    .map(f)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  xs
         |    // c
         |
         |  .map(f)
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("template: DSLC and blank line under an init, before `with`") {
    val code =
      """|object A {
         |  class B extends P
         |      // c
         |
         |    with Q
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  class B extends P
         |    // c
         |
         |    with Q
         |}""".stripMargin.lf2nl
    val second =
      """|object A {
         |  class B extends P
         |    // c
         |
         |    with Q
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, second))
  }

  test("template: a statement built with a DSLC and a blank line after it, before the next") {
    val comment = Tree.Comment.newBuilder(List(Lit.String("// c"))).newlinesAfter(2).result()
    val comments = Tree.Comments.newBuilder(List(comment)).newlinesBefore(1).result()
    val stat = tname("a").toBuilder.endComment(Some(comments)).result()
    val tree = Defn.Object(Nil, tname("A"), tpl(stat, tname("b")))
    val printed =
      """|object A {
         |  a
         |  // c
         |
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(TreeSyntax.reprint(tree)(dialects.Scala213).toString, printed)
  }

  private def builtVal(blankAfter: Boolean, childHoldsToo: Boolean): String = {
    val comment = Tree.Comment.newBuilder(List(Lit.String("// c")))
      .newlinesAfter(if (blankAfter) 2 else 1).result()
    val comments = Some(Tree.Comments.newBuilder(List(comment)).newlinesBefore(1).result())
    val rhs = if (childHoldsToo) tname("x").toBuilder.endComment(comments).result() else tname("x")
    val stat = Defn.Val(Nil, List(Pat.Var(tname("a"))), None, rhs).toBuilder.endComment(comments)
      .result()
    TreeSyntax.reprint(Defn.Object(Nil, tname("A"), tpl(stat, tname("z"))))(dialects.Scala213)
      .toString
  }

  test("built val: the val and its rhs hold a DSLC, blank line, statement") {
    val printed =
      """|object A {
         |  val a = x
         |    // c
         |
         |  z
         |}""".stripMargin.lf2nl
    assertEquals(builtVal(blankAfter = true, childHoldsToo = true), printed)
  }

  test("built val: only the val holds a DSLC, blank line, statement") {
    val printed =
      """|object A {
         |  val a = x
         |  // c
         |
         |  z
         |}""".stripMargin.lf2nl
    assertEquals(builtVal(blankAfter = true, childHoldsToo = false), printed)
  }

  test("built val: the val and its rhs hold a DSLC, no blank line, statement") {
    val printed =
      """|object A {
         |  val a = x
         |    // c
         |  z
         |}""".stripMargin.lf2nl
    assertEquals(builtVal(blankAfter = false, childHoldsToo = true), printed)
  }

  test("built val: only the val holds a DSLC, no blank line, statement") {
    val printed =
      """|object A {
         |  val a = x
         |    // c
         |  z
         |}""".stripMargin.lf2nl
    assertEquals(builtVal(blankAfter = false, childHoldsToo = false), printed)
  }

  private def reprintVal(indented: Boolean)(f: Defn.Val => Stat): String = {
    val code =
      s"""|object A {
          |  val a = foo(x)
          |  ${if (indented) "  " else ""}// c
          |
          |  z
          |}
          |""".stripMargin
    val stat = source(code)(dialects.Scala213).collect { case t: Defn.Val => t }.head
    TreeSyntax.reprint(Defn.Object(Nil, tname("A"), tpl(f(stat), tname("z"))))(dialects.Scala213)
      .toString
  }

  test("copied val: an indented DSLC, blank line, statement") {
    val printed =
      """|object A {
         |  val b = foo(x)
         |    // c
         |
         |  z
         |}""".stripMargin.lf2nl
    assertEquals(reprintVal(indented = true)(_.copy(pats = List(Pat.Var(tname("b"))))), printed)
  }

  test("copied val: DSLC, blank line, statement") {
    val printed =
      """|object A {
         |  val b = foo(x)
         |  // c
         |
         |  z
         |}""".stripMargin.lf2nl
    assertEquals(reprintVal(indented = false)(_.copy(pats = List(Pat.Var(tname("b"))))), printed)
  }

  test("parsed val: DSLC, blank line, DSLC built after it, blank line, statement") {
    def append(stat: Defn.Val): Stat = {
      val c = stat.endComment.get
      val comment = Tree.Comment.newBuilder(List(Lit.String("// new"))).newlinesAfter(2).result()
      val comments = Tree.Comments.newBuilder(c.values :+ comment).newlinesBefore(c.newlinesBefore)
        .result()
      stat.toBuilder.endComment(Some(comments)).result()
    }
    val printed =
      """|object A {
         |  val a = foo(x)
         |    // c
         |
         |    // new
         |
         |  z
         |}""".stripMargin.lf2nl
    assertEquals(reprintVal(indented = false)(append), printed)
  }

  test("infix: DSLC under nested operands, before a statement in Scala 3") {
    val code =
      """|object A {
         |  val y =
         |    a :: // c1
         |    b :: // c2
         |    Nil
         |    // c
         |  val z = 1
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val y = {
         |    a :: // c1
         |      b :: // c2
         |        Nil
         |    // c
         |  }
         |  val z = 1
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("infix in parens: DSLC under nested operands") {
    val code =
      """|object A {
         |  f(
         |    a :: // c1
         |    b :: // c2
         |    Nil
         |    // c
         |  )
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  f(
         |    a :: // c1
         |      b :: // c2
         |        Nil
         |    // c
         |  )
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix pattern in parens: blank line and DSLC before the operator") {
    val code =
      """|object A {
         |  x match {
         |    case (a
         |
         |      // c1
         |      :: b) => c
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case (a
         |      // c1
         |      :: b) => c
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix pattern: DSLC and blank line after the operator") {
    val code =
      """|object A {
         |  x match {
         |    case a ::
         |
         |      // c1
         |      b => c
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case a ::
         |      // c1
         |      b => c
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix pattern: DSLC after the operator") {
    val code =
      """|object A {
         |  x match {
         |    case a ::
         |      // c1
         |      b => c
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case a ::
         |      // c1
         |      b => c
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix with type args: blank line and DSLC before them in Scala 3") {
    val code =
      """|object A {
         |  a op
         |
         |    // c1
         |    [T] b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  a op
         |  // c1
         |    [T] b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("infix type in parens: ASLC after the lhs") {
    val code =
      """|object A {
         |  type T = (A // c1
         |    | B)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = (A // c1
         |  ) | B
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix pattern in parens: ASLC after the lhs") {
    val code =
      """|object A {
         |  val (a // c1
         |    :: b) = x
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val (a // c1
         |  ) :: b = x
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("infix pattern in a val, in parens: DSLC before the operator") {
    val code =
      """|object A {
         |  val (a
         |    // c1
         |    :: b) = x
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val (a
         |    // c1
         |    :: b) = x
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("try: DSLC above, body on the next line") {
    val code =
      """|object A:
         |  // c1
         |  try
         |    a
         |  finally c
         |""".stripMargin
    val first =
      """|object A {
         |  // c1
         |  try a
         |  finally c
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("while: DSLC above, condition on the next line") {
    val code =
      """|object A:
         |  // c1
         |  while
         |    a
         |  do b
         |""".stripMargin
    val first =
      """|object A {
         |  // c1
         |  while (a) b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("return: DSLC above, expression on the next line") {
    val code =
      """|object A:
         |  def f: Int =
         |    // c1
         |    return
         |      a
         |""".stripMargin
    val first =
      """|object A {
         |  def f: Int =
         |    // c1
         |    return a
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("args: MLC before a lambda param in a braced arg") {
    val code =
      """|object A {
         |  f(a, xs.map { /* c1 */ x => g(x) })
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  f(a, xs.map {
         |    /* c1 */ x => g(x)
         |  })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("args: MLC in a braced block arg") {
    val code =
      """|object A {
         |  f(a, { /* c1 */ b })
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  f(a, {
         |    /* c1 */ b
         |  })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("tuple: MLC before a lambda param in a braced element") {
    val code =
      """|object A {
         |  (a, xs.map { /* c1 */ x => g(x) })
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  (a, xs.map {
         |    /* c1 */ x => g(x)
         |  })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("args: MLC before a lambda param after a colon") {
    val code =
      """|object A:
         |  f(a, xs.map: /* c1 */ x =>
         |    g(x))
         |""".stripMargin
    val first =
      """|object A {
         |  f(a, xs.map {
         |    /* c1 */ x => g(x)
         |  })
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("match: DSLC after the last case, printed without comments") {
    val code =
      """|object A {
         |  x match {
         |    case 1 => b
         |    // c3
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case 1 => b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213, comments = false), (first, first))
  }

  test("catch: DSLC after the last case, printed without comments") {
    val code =
      """|object A {
         |  try a
         |  catch {
         |    case 1 => b
         |    // c3
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  try a
         |  catch {
         |    case 1 => b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213, comments = false), (first, first))
  }

  test("partial function: DSLC after the last case, printed without comments") {
    val code =
      """|object A {
         |  xs.map {
         |    case 1 => b
         |    // c3
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  xs.map {
         |    case 1 => b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213, comments = false), (first, first))
  }

  test("package with braces: DSLC in the body, printed without comments") {
    val code =
      """|package a {
         |  // c1
         |}
         |""".stripMargin
    val first = "package a"
    assertEquals(reprintTwice(code, dialects.Scala213, comments = false), (first, first))
  }

  test("tuple: leading comma with ASLC") {
    val code =
      """|object A {
         |  (
         |    a
         |    , // c1
         |    b
         |  )
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  (
         |    a, // c1
         |    b
         |  )
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("case: MLC between two statements on one line") {
    val code =
      """|object A {
         |  x match {
         |    case 1 => a /* c1 */; b
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case 1 =>
         |      a /* c1 */
         |      b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("case: MLC between two statements in braces") {
    val code =
      """|object A {
         |  x match {
         |    case 1 => { a /* c1 */; b }
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case 1 =>
         |      a /* c1 */
         |      b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("lambda in braces: two statements, DSLC at the brace column") {
    val code =
      """|object A {
         |  xs.map { x =>
         |    val y = x
         |    y
         |  // c1
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  xs.map { x =>
         |    val y = x
         |    y
         |  // c1
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("lambda in braces: MLC before the param, two statements") {
    val code =
      """|object A {
         |  xs.map { /* c1 */ x =>
         |    val y = x
         |    y
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  xs.map { /* c1 */ x =>
         |    val y = x
         |    y
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("lambda after a colon: MLC before the param, two statements") {
    val code =
      """|object A:
         |  xs.map: /* c1 */ x =>
         |    val y = x
         |    y
         |""".stripMargin
    val first =
      """|object A {
         |  xs.map { /* c1 */ x =>
         |    val y = x
         |    y
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("if-then: DSLC and blank line before else") {
    val code =
      """|object A:
         |  if a then
         |    b
         |  // c1
         |
         |  else
         |    c
         |""".stripMargin
    val first =
      """|object A {
         |  if (a) b
         |  // c1
         |
         |  else {
         |    c
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("if with condition in parens: DSLC and blank line before the body") {
    val code =
      """|object A:
         |  if (a)
         |  // c1
         |
         |  b
         |""".stripMargin
    val first =
      """|object A {
         |  if (a)
         |    // c1
         |
         |    b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("if-then: DSLC and blank line before the body") {
    val code =
      """|object A:
         |  if a then
         |  // c1
         |
         |  b
         |""".stripMargin
    val first =
      """|object A {
         |  if (a)
         |    // c1
         |
         |    b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("infix in parens: DSLC, then a blank line before the operator") {
    val code =
      """|object A {
         |  (a
         |    // c1
         |
         |    && b)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  (a
         |    // c1
         |
         |    && b)
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("import: MLC before the importees") {
    val code =
      """|import c. /* c1 */{d, e}
         |""".stripMargin
    val first = "import c. /* c1 */ {d, e}"
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("export: MLC before the importees") {
    val code =
      """|export c. /* c1 */{d, e}
         |""".stripMargin
    val first = "export c. /* c1 */ {d, e}"
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("args: MLC inside a sequence wildcard") {
    val code =
      """|object A {
         |  f(b: _ /* c1 */*)
         |}
         |""".stripMargin
    val first = "object A { f(b: _* /* c1 */ ) }"
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("singleton type: MLC before type") {
    val code =
      """|object A {
         |  type T = x. /* c1 */type
         |}
         |""".stripMargin
    val first = "object A { type T = x.type /* c1 */ }"
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("singleton type of Nil: MLC before type") {
    val code =
      """|object A {
         |  type T = Nil. /* c1 */type
         |}
         |""".stripMargin
    val first = "object A { type T = Nil.type /* c1 */ }"
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("secondary ctor: MLC before the args of this") {
    val code =
      """|class A {
         |  def this() = this /* c1 */(1, null)
         |}
         |""".stripMargin
    val first = "class A { def this() = this /* c1 */ (1, null) }"
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("pattern: MLC in empty args") {
    val code =
      """|object A {
         |  x match {
         |    case List( /* c1 */) =>
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case List( /* c1 */ ) =>
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("quote: MLC before the braces") {
    val code =
      """|val x = ' /* c1 */{ x }
         |""".stripMargin
    val first = "val x = /* c1 */ '{ x }"
    assertEquals(reprintTwice(code, dialects.Scala3), (first, first))
  }

  test("case: MLC after a body, DSLC on the next line, another case") {
    val code =
      """|object A {
         |  x match {
         |    case 1 => b /* c1 */
         |    // c2
         |    case 2 => d
         |  }
         |}
         |""".stripMargin
    val first = code.stripSuffix("\n").lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("case: body on its own line with DSLC, then a one-line case") {
    val code =
      """|object A {
         |  x match {
         |    case 1 =>
         |      b
         |      // c1
         |    case 2 => d
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  x match {
         |    case 1 =>
         |      b
         |      // c1
         |    case 2 =>
         |      d
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("try: DSLC before the expression on its own line, catch") {
    val code =
      """|object A {
         |  try
         |    // c1
         |    a
         |  catch { case _ => b }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  try
         |    // c1
         |    a
         |  catch {
         |    case _ => b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("args: MLC after an arg, DSLC, leading comma") {
    val code =
      """|object A {
         |  f(a /* c1 */
         |    // c2
         |    , b)
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  f(
         |    a, /* c1 */
         |    // c2
         |    b
         |  )
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("lambda in braces: implicit param, two statements") {
    val code =
      """|object A {
         |  f { implicit x =>
         |    a
         |    b
         |  }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f { implicit x =>
         |    a
         |    b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("lambda in braces: typed implicit param, two statements") {
    val code =
      """|object A {
         |  f { implicit x: Int =>
         |    a
         |    b
         |  }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f { implicit x: Int =>
         |    a
         |    b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("lambda in braces: param, two statements") {
    val code =
      """|object A {
         |  f { x =>
         |    a
         |    b
         |  }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f { x =>
         |    a
         |    b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("lambda in braces: placeholder param, two statements") {
    val code =
      """|object A {
         |  f { _ =>
         |    a
         |    b
         |  }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f { _ =>
         |    a
         |    b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("lambda in braces: typed param, two statements") {
    val code =
      """|object A {
         |  f { (x: Int) =>
         |    a
         |    b
         |  }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f { (x: Int) =>
         |    a
         |    b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("lambda in braces: two params, two statements") {
    val code =
      """|object A {
         |  f { (x, y) =>
         |    a
         |    b
         |  }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f { (x, y) =>
         |    a
         |    b
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("lambda in braces: param, empty body") {
    val code =
      """|object A {
         |  f { x => }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f { x =>
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code), (printed, printed))
  }

  test("lambda with a braced body in a block argument") {
    val code =
      """|object A {
         |  f {
         |    (i: Int) => {
         |      g(i)
         |    }
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  f {
         |    (i: Int) => {
         |      g(i)
         |    }
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213Source3, comments = false), (first, second))
  }

  test("lambda with a braced body of two statements in a block argument") {
    val code =
      """|object A {
         |  f {
         |    (i: Int) => {
         |      g(i)
         |      h(i)
         |    }
         |  }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  f { (i: Int) =>
         |    g(i)
         |    h(i)
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213Source3, comments = false), (printed, printed))
  }

  test("lambda with a braced body in a block argument, with comments") {
    val code =
      """|object A {
         |  f {
         |    (i: Int) => {
         |      g(i)
         |    }
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  f {
         |    (i: Int) => {
         |      g(i)
         |    }
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala213Source3), (first, second))
  }

  test("procedure syntax, brace on the next line") {
    val code =
      """|object A {
         |  def main(args: Array[String])
         |  {
         |    f()
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  def main(args: Array[String]): Unit
         |
         |  {
         |    f()
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3, comments = false), (first, second))
  }

  test("val declaration, then a block, blank line between") {
    val code =
      """|object A {
         |  val x: Int
         |
         |  {
         |    f()
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val x: Int
         |
         |  {
         |    f()
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3, comments = false), (first, second))
  }

  test("var declaration, then a block, blank line between") {
    val code =
      """|object A {
         |  var x: Int
         |
         |  {
         |    f()
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  var x: Int
         |
         |  {
         |    f()
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3, comments = false), (first, second))
  }

  test("type alias, then a block, blank line between") {
    val code =
      """|object A {
         |  type T = Int
         |
         |  {
         |    f()
         |  }
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  type T = Int
         |
         |  {
         |    f()
         |  }
         |}""".stripMargin.lf2nl
    val second = first
    assertEquals(reprintTwice(code, dialects.Scala3, comments = false), (first, second))
  }

  test("postfix select, then a statement, blank line between") {
    val code =
      """|object A {
         |  a toString
         |
         |  b
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  a toString
         |
         |  b
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  test("postfix operator in a val, then a statement, blank line between") {
    val code =
      """|object A {
         |  val x = a +
         |
         |  b * c
         |}
         |""".stripMargin
    val first =
      """|object A {
         |  val x = a +
         |
         |  b * c
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (first, first))
  }

  private val newlineComment = "/* foo\nbar */"
  private def withNewline(name: String) = tname(name).toBuilder.endComment(Seq(newlineComment))
    .result()
  private def withLineComment(name: String) = tname(name).toBuilder.endComment(Seq("// foo")).result()

  private def printAndParse(tree: Tree)(implicit d: Dialect): (String, Either[String, Stat]) = {
    val printed = TreeSyntax.reprint(tree)(d).toString
    val parsed = s"{\n$printed\n}".parseWith[Term](d) match {
      case Parsed.Success(Term.Block(stat :: Nil)) => Right(stat)
      case Parsed.Success(other) => Right(other)
      case e: Parsed.Error => Left(e.message)
    }
    (printed, parsed)
  }

  test("comment with a newline: a function and its arguments") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.Apply(withNewline("f"), Term.ArgClause(List(tname("x"))))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(f /* foo
         |bar */ )(x)""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a qualifier and a name") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.Select(withNewline("a"), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|a /* foo
         |bar */ .b""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: an infix operand and its operator") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = tinfix(withNewline("a"), tname("+"), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|a /* foo
         |bar */ + b""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: an infix operand and its operator, scala 2.13") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = tinfix(withNewline("a"), tname("+"), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(a /* foo
         |bar */ ) + b""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: an infix operator and its operand") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = tinfix(tname("a"), withNewline("+"), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|a + /* foo
         |bar */ b""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a function and its type arguments") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.ApplyType(withNewline("f"), Type.ArgClause(List(pname("T"))))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(f /* foo
         |bar */ )[T]""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: an assignment") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.Assign(withNewline("a"), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|a /* foo
         |bar */ = b""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: an ascription") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.Ascribe(withNewline("a"), pname("T"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|a /* foo
         |bar */ : T""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a match") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.Match(withNewline("a"), List(Case(int(1), None, tname("b"))), Nil)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|a /* foo
         |bar */ match {
         |  case 1 => b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a postfix operator") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.SelectPostfix(withNewline("a"), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|a /* foo
         |bar */ b""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(blk(withNewline("a"), tname("b")).structure))
  }

  test("comment with a newline: a class and its arguments after new") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.New(Init(
      pname("A").toBuilder.endComment(Seq(newlineComment)).result(),
      Name.Anonymous(),
      List(Term.ArgClause(List(tname("x")))),
    ))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|new A /* foo
         |bar */ (x)""".stripMargin,
    )
    assertEquals(
      parsed.map(_.structure),
      Right(
        blk(
          Term.New(Init(pname("A"), Name.Anonymous(), List.empty[Term.ArgClause])).toBuilder
            .endComment(Seq(newlineComment)).result(),
          tname("x"),
        ).structure,
      ),
    )
  }

  test("comment with a newline: a method name and its body") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Defn.Def(Nil, withNewline("f"), Nil, None, int(1))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|def f /* foo
         |bar */ = 1""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a value name and its type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Defn.Val(Nil, List(Pat.Var(withNewline("v"))), Some(pname("T")), int(1))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|val v /* foo
         |bar */ : T = 1""".stripMargin,
    )
    assertEquals(
      parsed.map(_.structure),
      Right(
        Defn.Val(
          Nil,
          List(Pat.Var(tname("v")).toBuilder.endComment(Seq(newlineComment)).result()),
          Some(pname("T")),
          int(1),
        ).structure,
      ),
    )
  }

  test("comment with a newline: a condition in parentheses") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.If(withNewline("c"), tname("a"), tname("b"), Nil)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|if (c /* foo
         |bar */ ) a
         |else b""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a function and its block argument") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.Apply(withNewline("f"), Term.ArgClause(List(blk(tname("x")))))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(f /* foo
         |bar */ ) {
         |  x
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a function and its block argument, scala 2.13") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = Term.Apply(withNewline("f"), Term.ArgClause(List(blk(tname("x")))))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(f /* foo
         |bar */ ) {
         |  x
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a statement and the next one") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(withNewline("a"), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  a /* foo
         |bar */
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a lambda parameter and its body") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term
      .Function(Term.ParamClause(List(Term.Param(Nil, withNewline("p"), None, None))), tname("x"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|p /* foo
         |bar */ => x""".stripMargin,
    )
    assertEquals(
      parsed.map(_.structure),
      Right(
        Term.Function(
          Term.ParamClause(List(Term.Param(Nil, tname("p"), None, None))).toBuilder
            .endComment(Seq(newlineComment)).result(),
          tname("x"),
        ).structure,
      ),
    )
  }

  test("comment with a newline: a tuple element and the next one") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.Tuple(List(withNewline("a"), tname("b")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(a /* foo
         |bar */ , b)""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  private def placeholderArg = {
    val fun = Term.Select(Term.Placeholder(), tname("f")).toBuilder.endComment(Seq(newlineComment))
      .result()
    val arg = Term.AnonymousFunction(Term.Apply(fun, Term.ArgClause(List(tname("x")))))
    Term.Apply(Term.Select(tname("xs"), tname("map")), Term.ArgClause(List(arg)))
  }

  private def extractorCase = {
    val fun = Term.ApplyType(withNewline("B"), Type.ArgClause(List(pname("T"))))
    val pat = Pat.Extract(fun, Pat.ArgClause(List(Pat.Var(tname("y")))))
    Term.Match(tname("x"), List(Case(pat, None, tname("y"))))
  }

  test("comment with a newline: a placeholder function and its arguments, inside arguments") {
    implicit val dialect: Dialect = dialects.Scala3
    val (printed, parsed) = printAndParse(placeholderArg)
    assertNoDiff(
      printed,
      """|xs.map(_.f /* foo
         |bar */ (x))""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(placeholderArg.structure))
  }

  test(
    "comment with a newline: a placeholder function and its arguments, inside arguments, scala 2.13",
  ) {
    implicit val dialect: Dialect = dialects.Scala213
    val (printed, parsed) = printAndParse(placeholderArg)
    assertNoDiff(
      printed,
      """|xs.map(_.f /* foo
         |bar */ (x))""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(placeholderArg.structure))
  }

  test("comment with a newline: an extractor and its type arguments in a case") {
    implicit val dialect: Dialect = dialects.Scala3
    val (printed, parsed) = printAndParse(extractorCase)
    assertNoDiff(
      printed,
      """|x match {
         |  case B /* foo
         |bar */ [T](y) => y
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(extractorCase.structure))
  }

  test("comment with a newline: an extractor and its type arguments in a case, scala 2.13") {
    implicit val dialect: Dialect = dialects.Scala213
    val (printed, parsed) = printAndParse(extractorCase)
    assertNoDiff(
      printed,
      """|x match {
         |  case B /* foo
         |bar */ [T](y) => y
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(extractorCase.structure))
  }

  private def curriedPlaceholderArg = {
    val fun = Term.Apply(Term.Select(tname("a"), tname("f")), Term.ArgClause(List(Term.Placeholder())))
      .toBuilder.endComment(Seq(newlineComment)).result()
    val arg = Term.AnonymousFunction(Term.Apply(fun, Term.ArgClause(List(tname("x")))))
    Term.Apply(Term.Select(tname("xs"), tname("map")), Term.ArgClause(List(arg)))
  }

  private def placeholderOperandArg = {
    val lhs = Term.Apply(tname("f"), Term.ArgClause(List(Term.Placeholder()))).toBuilder
      .endComment(Seq(newlineComment)).result()
    val arg = Term.AnonymousFunction(tinfix(lhs, tname("+"), lit(1)))
    Term.Apply(Term.Select(tname("xs"), tname("map")), Term.ArgClause(List(arg)))
  }

  test("comment with a newline: a curried function of a placeholder, inside arguments") {
    implicit val dialect: Dialect = dialects.Scala3
    val (printed, parsed) = printAndParse(curriedPlaceholderArg)
    assertNoDiff(
      printed,
      """|xs.map(a.f(_) /* foo
         |bar */ (x))""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(curriedPlaceholderArg.structure))
  }

  test(
    "comment with a newline: a curried function of a placeholder, inside arguments, scala 2.13",
  ) {
    implicit val dialect: Dialect = dialects.Scala213
    val (printed, parsed) = printAndParse(curriedPlaceholderArg)
    assertNoDiff(
      printed,
      """|xs.map(a.f(_) /* foo
         |bar */ (x))""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(curriedPlaceholderArg.structure))
  }

  test(
    "comment with a newline: an infix operand with a placeholder, inside arguments, scala 2.13",
  ) {
    implicit val dialect: Dialect = dialects.Scala213
    val (printed, parsed) = printAndParse(placeholderOperandArg)
    assertNoDiff(
      printed,
      """|xs.map(f(_) /* foo
         |bar */ + 1)""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(placeholderOperandArg.structure))
  }

  private def placeholderOperandApply(rhs: Term => Term) = {
    val apply = Term.Apply(withNewline("g"), Term.ArgClause(List(tname("x"))))
    val arg = Term.AnonymousFunction(tinfix(Term.Placeholder(), tname("+"), rhs(apply)))
    Term.Apply(Term.Select(tname("xs"), tname("map")), Term.ArgClause(List(arg)))
  }

  test("comment with a newline: a function and its arguments in a placeholder function") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = placeholderOperandApply(identity)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|xs.map(_ + (g /* foo
         |bar */ )(x))""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test(
    "comment with a newline: a function and its arguments in a block in a placeholder function",
  ) {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = placeholderOperandApply(blk(_))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|xs.map(_ + {
         |  (g /* foo
         |bar */ )(x)
         |})""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a function and its placeholder argument") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term
      .AnonymousFunction(Term.Apply(withNewline("f"), Term.ArgClause(List(Term.Placeholder()))))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(f /* foo
         |bar */ )(_)""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: an infix operand and its alphanumeric operator") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = tinfix(withNewline("a"), tname("foreach"), tname("f"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(a /* foo
         |bar */ ) foreach f""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("line comment: an infix operand and its alphanumeric operator") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = tinfix(withLineComment("a"), tname("foreach"), tname("f"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(a // foo
         |) foreach f""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a typed pattern and its type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = pname("E").toBuilder.begComment(Seq(newlineComment)).result()
    val tree = Term.Match(tname("x"), List(Case(Pat.Typed(Pat.Var(tname("e")), tpe), None, tname("e"))))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|x match {
         |  case e: ( /* foo
         |bar */ E) => e
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: an ascription and its type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = pname("T").toBuilder.begComment(Seq(newlineComment)).result()
    val tree = Term.Ascribe(tname("x"), tpe)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|x: ( /* foo
         |bar */ T)""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("a typed pattern and its literal type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.Match(tname("x"), List(Case(Pat.Typed(patvar("y"), lit(1)), None, tname("y"))))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|x match {
         |  case y: 1 => y
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a val and its type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = pname("T").toBuilder.begComment(Seq(newlineComment)).result()
    val tree = Defn.Val(Nil, List(patvar("x")), Some(tpe), tname("???"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|val x: /* foo
         |bar */ T = ???""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a def and its result type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = pname("T").toBuilder.begComment(Seq(newlineComment)).result()
    val tree = Defn.Def(Nil, tname("f"), Nil, Nil, Some(tpe), tname("???"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|def f: /* foo
         |bar */ T = ???""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a parameter and its type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = pname("T").toBuilder.begComment(Seq(newlineComment)).result()
    val tree = Defn.Def(Nil, tname("f"), Nil, List(List(tparam("x", tpe))), None, tname("???"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|def f(x: /* foo
         |bar */ T) = ???""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a lambda parameter and its type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = pname("T").toBuilder.begComment(Seq(newlineComment)).result()
    val tree = tfunc(tparam("x", tpe))(tname("x"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(x: ( /* foo
         |bar */ T)) => x""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a context lambda parameter and its type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = pname("T").toBuilder.begComment(Seq(newlineComment)).result()
    val tree = tctxfunc(tparam("x", tpe))(tname("x"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|(x: ( /* foo
         |bar */ T)) ?=> x""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a dependent function parameter and its by-name type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = Type.ByName(pname("Int")).toBuilder.begComment(Seq(newlineComment)).result()
    val tree = Defn
      .Type(Nil, pname("F"), Nil, pfunc(Type.TypedParam(pname("x"), tpe))("Int"), noBounds)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|type F = (x: /* foo
         |bar */ => Int) => Int""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Left("`identifier` expected but `\\n` found"))
  }

  test("comment with a newline: a parameter and its by-name type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = Type.ByName(pname("T")).toBuilder.begComment(Seq(newlineComment)).result()
    val tree = Defn.Def(Nil, tname("f"), Nil, List(List(tparam("x", tpe))), None, tname("???"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|def f(x: /* foo
         |bar */ => T) = ???""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a parameter and its repeated type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = Type.Repeated(pname("T")).toBuilder.begComment(Seq(newlineComment)).result()
    val tree = Defn.Def(Nil, tname("f"), Nil, List(List(tparam("xs", tpe))), None, tname("???"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|def f(xs: /* foo
         |bar */ T*) = ???""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: an abstract def and its result type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = pname("T").toBuilder.begComment(Seq(newlineComment)).result()
    val tree = Defn
      .Trait(Nil, pname("A"), Nil, EmptyCtor(), tpl(Decl.Def(Nil, tname("f"), Nil, Nil, tpe)))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|trait A {
         |  def f: /* foo
         |bar */ T
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a self name and its type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = pname("T").toBuilder.begComment(Seq(newlineComment)).result()
    val tree = Defn.Trait(Nil, pname("A"), Nil, EmptyCtor(), tpl(self("s", tpe)))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|trait A { s: ( /* foo
         |bar */ T) => }""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("comment with a newline: a named tuple element and its type") {
    implicit val dialect: Dialect = dialects.Scala3
    val tpe = pname("T").toBuilder.begComment(Seq(newlineComment)).result()
    val tuple = Type
      .Tuple(List(Type.TypedParam(pname("a"), tpe), Type.TypedParam(pname("b"), pname("U"))))
    val tree = Defn.Type(Nil, pname("A"), Nil, tuple, noBounds)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|type A = (a: ( /* foo
         |bar */ T), b: U)""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("line comment: a placeholder function and its alphanumeric operator, inside arguments") {
    implicit val dialect: Dialect = dialects.Scala3
    val lhs = Term.Select(Term.Placeholder(), tname("name")).toBuilder.endComment(Seq("// foo"))
      .result()
    val arg = Term.AnonymousFunction(tinfix(lhs, tname("dropRight"), lit(1)))
    val tree = Term.Apply(Term.Select(tname("xs"), tname("map")), Term.ArgClause(List(arg)))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|xs.map(
         |  _.name // foo
         |    dropRight 1
         |)""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("line comment: a placeholder function and its arguments, inside arguments, scala 2.13") {
    implicit val dialect: Dialect = dialects.Scala213
    val fun = Term.Select(Term.Placeholder(), tname("f")).toBuilder.endComment(Seq("// foo")).result()
    val arg = Term.AnonymousFunction(Term.Apply(fun, Term.ArgClause(List(tname("x")))))
    val tree = Term.Apply(Term.Select(tname("xs"), tname("map")), Term.ArgClause(List(arg)))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|xs.map(
         |  _.f // foo
         |    (x)
         |)""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("line comment before an alphanumeric operator in a placeholder function") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree =
      """|xs.map(_.value
         |  // c
         |  min 10 max 0)""".stripMargin.parse[Term].get
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|xs.map(
         |  _.value
         |    // c
         |    min 10 max 0
         |)""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("line comment: a postfix operator") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.SelectPostfix(withLineComment("a"), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|a // foo
         |  b""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(blk(withLineComment("a"), tname("b")).structure))
  }

  test("line comment: a class and its arguments after new") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.New(Init(
      pname("A").toBuilder.endComment(Seq("// foo")).result(),
      Name.Anonymous(),
      List(Term.ArgClause(List(tname("x")))),
    ))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|new A // foo
         |  (x)""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("line comment: a class and its arguments after new, scala 2.13") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = Term.New(Init(
      pname("A").toBuilder.endComment(Seq("// foo")).result(),
      Name.Anonymous(),
      List(Term.ArgClause(List(tname("x")))),
    ))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|new A // foo
         |  (x)""".stripMargin,
    )
    assertEquals(
      parsed.map(_.structure),
      Right(
        blk(
          Term.New(Init(pname("A"), Name.Anonymous(), List.empty[Term.ArgClause])).toBuilder
            .endComment(Seq("// foo")).result(),
          tname("x"),
        ).structure,
      ),
    )
  }

  private val lambdaStat = tfunc(tparam("x", pname("Int")))(tname("a"))

  private def ctorClass(stats: Stat*) = Defn.Class(
    Nil,
    pname("F"),
    Nil,
    ctorp(tparam("i", pname("Int"))),
    tpl(Ctor.Secondary(
      Nil,
      Name.This(),
      List(Nil),
      init(Type.Singleton(Term.This(anon)), List(int(1))),
      stats.toList,
    )),
  )

  test("lambda statement: a block, a lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(lambdaStat, tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  ((x: Int) => a)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a block, a lambda then a statement, scala 2.13") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = blk(lambdaStat, tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  ((x: Int) => a)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a block argument, a lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = tapply(tname("g"), blk(lambdaStat, tname("b")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|g {
         |  ((x: Int) => a)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a block, a statement, a lambda, a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(tname("c"), lambdaStat, tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  c
         |  ((x: Int) => a)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a block, a context lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(tctxfunc(tparam("x", pname("Int")))(tname("a")), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  ((x: Int) ?=> a)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a case body, a lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Term.Match(tname("y"), List(Case(int(1), None, blk(lambdaStat, tname("b")))), Nil)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|y match {
         |  case 1 =>
         |    ((x: Int) => a)
         |    b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a block, a polymorphic lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(tpolyfunc(pparam("T"))(tfunc(tparam("x", pname("T")))(tname("x"))), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  ([T] => (x: T) => x)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a lambda body, a lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(tfunc(tparam("y", pname("Int")))(blk(lambdaStat, tname("b"))))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{ (y: Int) =>
         |  ((x: Int) => a)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a constructor body, a lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = ctorClass(lambdaStat, tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|class F(i: Int) {
         |  def this() = {
         |    this(1)
         |    ((x: Int) => a)
         |    b
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a constructor body, a statement then a lambda") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = ctorClass(tname("b"), lambdaStat)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|class F(i: Int) {
         |  def this() = {
         |    this(1)
         |    b
         |    ((x: Int) => a)
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a block, a lambda with a line comment, then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(lambdaStat.toBuilder.endComment(Seq("// foo")).result(), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  ((x: Int) => a) // foo
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a block, a lambda whose body has a line comment, then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(tfunc(tparam("x", pname("Int")))(withLineComment("a")), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  ((x: Int) => a // foo
         |  )
         |  b
         |}""".stripMargin,
    )
    assertEquals(
      parsed.map(_.structure),
      Right(blk(lambdaStat.toBuilder.endComment(Seq("// foo")).result(), tname("b")).structure),
    )
  }

  test("lambda statement: a block, a comment, a lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(lambdaStat.toBuilder.begComment(Seq("// foo")).result(), tname("b"))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  // foo
         |  ((x: Int) => a)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a block, a statement then a lambda") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(tname("b"), lambdaStat)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  b
         |  (x: Int) => a
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a template, a lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(tname("c"), lambdaStat, tname("b")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|class A {
         |  c
         |  ((x: Int) => a)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a template, a lambda then a statement, scala 2.13") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(tname("c"), lambdaStat, tname("b")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|class A {
         |  c
         |
         |  ((x: Int) => a)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a template, a context lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val lambda = tctxfunc(tparam("x", pname("Int")))(tname("a"))
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(tname("c"), lambda, tname("b")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|class A {
         |  c
         |  ((x: Int) ?=> a)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a template, a polymorphic lambda then a statement") {
    implicit val dialect: Dialect = dialects.Scala3
    val lambda = tpolyfunc(pparam("T"))(tfunc(tparam("x", pname("T")))(tname("x")))
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(tname("c"), lambda, tname("b")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|class A {
         |  c
         |  ([T] => (x: T) => x)
         |  b
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a template, a statement then a lambda") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(tname("c"), lambdaStat))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|class A {
         |  c
         |  ((x: Int) => a)
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a template with a lambda only") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(lambdaStat))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(printed, "class A { ((x: Int) => a) }")
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a template with a self type and a lambda only") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(self("s", pname("B")), lambdaStat))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(printed, "class A { s: B => ((x: Int) => a) }")
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("lambda statement: a template with a lambda only, with a line comment") {
    implicit val dialect: Dialect = dialects.Scala3
    val lambda = lambdaStat.toBuilder.endComment(Seq("// foo")).result()
    val tree = Defn.Class(Nil, pname("A"), Nil, EmptyCtor(), tpl(lambda))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|class A {
         |  ((x: Int) => a) // foo
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  private val newA = Term.New(init("A"))

  private def anonA(stats: Stat*) = Term.NewAnonymous(tpl(List(init("A")), stats.toList))

  test("new statement: new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(newA, blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: new with arguments, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val newA1 = Term.New(init(pname("A"), List(int(1))))
    val tree = blk(newA1, blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  new A(1)
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: a val with new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    def valX(rhs: Term) = Defn.Val(Nil, List(patvar("x")), None, rhs)
    val tree = blk(valX(newA), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  val x = new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: a val with a line comment before new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val rhs = newA.toBuilder.begComment(Seq("// c")).result()
    val tree = blk(Defn.Val(Nil, List(patvar("x")), None, rhs), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  val x = // c
         |    new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: an if with a line comment before new in else, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val elsep = newA.toBuilder.begComment(Seq("// c")).result()
    val tree = blk(Term.If(tname("x"), tname("y"), elsep), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  if (x) y
         |  else // c
         |    new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: a val with new and a line comment before it, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    def valX(rhs: Term) = Defn.Val(Nil, List(patvar("x")), None, rhs).toBuilder
      .begComment(Seq("// c")).result()
    val tree = blk(valX(newA), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  // c
         |  val x = new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: an if without else, a line comment before new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val thenp = newA.toBuilder.begComment(Seq("// c")).result()
    val tree = blk(Term.If(tname("x"), thenp, Lit.Unit()), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  if (x) // c
         |    new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: an if with a detached comment before new in else, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    def ifX(elsep: Term) = Term.If(tname("x"), tname("y"), elsep)
    val comment = detachedComments("// c")
    val tree = blk(ifX(newA.toBuilder.begComment(comment).result()), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  if (x) y
         |  // c
         |  else new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: a for with a block comment before new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val body = newA.toBuilder.begComment(Seq("/* c */")).result()
    val loop = Term.For(List(Enumerator.Generator(patvar("y"), tname("ys"))), body)
    val tree = blk(loop, blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  for (y <- ys)
         |    /* c */ new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: a throw with new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(Term.Throw(newA), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  throw new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: an infix with new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(tinfix(tname("b"), tname("+"), newA), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  b + (new A)
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: new with a line comment, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(newA.toBuilder.endComment(Seq("// foo")).result(), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  new A // foo
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: a template, new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    def classC(stats: Stat*) = Defn.Class(Nil, pname("C"), Nil, EmptyCtor(), tpl(stats*))
    val tree = classC(newA, blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|class C {
         |  new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: new, then a block with a line comment before it") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(newA, Term.Block.newBuilder(List(tname("c"))).begComment(Seq("// x")).result())
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  new A
         |
         |  // x
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: new, then a block with a block comment holding a blank line") {
    implicit val dialect: Dialect = dialects.Scala3
    val comment = Tree.Comment.newBuilder(List(Lit.String("/* x\n\ny */"))).newlinesAfter(1).result()
    val block = Term.Block.newBuilder(List(tname("c"))).begComment(comment).result()
    val tree = blk(newA, block)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  new A
         |  /* x
         |
         |y */
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: new, then a block with a block comment holding a blank line, scala 2.13") {
    implicit val dialect: Dialect = dialects.Scala213
    val comment = Tree.Comment.newBuilder(List(Lit.String("/* x\n\ny */"))).newlinesAfter(1).result()
    val block = Term.Block.newBuilder(List(tname("c"))).begComment(comment).result()
    val tree = blk(newA, block)
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  new A
         |  /* x
         |
         |y */
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("blank comment: a comment line, a blank line, then a block, scala 2.13") {
    val code =
      """|object A {
         |  foo
         |  // c
         |
         |  { z }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  foo
         |  // c
         |
         |  {
         |    z
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (printed, printed))
  }

  test("blank comment: trailing comments around a blank line, then a block, scala 2.13") {
    val code =
      """|object A {
         |  foo // a
         |
         |    // b
         |  { z }
         |}
         |""".stripMargin
    val printed =
      """|object A {
         |  foo // a
         |
         |    // b
         |  {
         |    z
         |  }
         |}""".stripMargin.lf2nl
    assertEquals(reprintTwice(code, dialects.Scala213), (printed, printed))
  }

  test("new statement: new, then a tuple") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(newA, Term.Tuple(List(tname("c"), tname("d"))))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  new A
         |  (c, d)
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: an ascription, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(Term.Ascribe(tname("x"), pname("A")), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  x: A
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Left("illegal start of declaration"))
  }

  test("new statement: new with a template body, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(anonA(tname("d")), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  new A { d }
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: an infix with a lambda ending in new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val lambda = tfunc(tparam("y", None))(newA)
    val tree = blk(tinfix(tname("xs"), tname("map"), lambda), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  xs map (y => new A)
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: an infix with an if ending in new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val cond = Term.If(tname("x"), tname("y"), newA)
    val tree = blk(tinfix(tname("b"), tname("+"), cond), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  b + (if (x) y
         |    else new A)
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: a unary with new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(Term.ApplyUnary(tname("!"), newA), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  !new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: an infix with a unary with new, then a block") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = blk(tinfix(tname("b"), tname("&&"), Term.ApplyUnary(tname("!"), newA)), blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  b && !new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new statement: new, then a block, scala 2.13") {
    implicit val dialect: Dialect = dialects.Scala213
    val tree = blk(newA, blk(tname("c")))
    val (printed, parsed) = printAndParse(tree)
    assertNoDiff(
      printed,
      """|{
         |  new A
         |
         |  {
         |    c
         |  }
         |}""".stripMargin,
    )
    assertEquals(parsed.map(_.structure), Right(tree.structure))
  }

  test("new, annotated type in parentheses, arguments") {
    val tree = templStat("new (A @foo)(a)")
    assertNoDiff(tree.reprint, "new (A @foo)(a)")
  }

  test("new, annotated type with arguments in parentheses, no arguments") {
    val tree = templStat("new (A @foo(a))()")
    assertNoDiff(tree.reprint, "new (A @foo(a))()")
  }

  test("new, annotated type in parentheses, without arguments") {
    val tree = templStat("new (A @foo)")
    assertNoDiff(tree.reprint, "new A @foo")
  }

  test("parent, annotated type in parentheses, arguments") {
    val tree = templStat("class A extends (B @foo)(a)")
    assertNoDiff(tree.reprint, "class A extends (B @foo)(a)")
  }

  test("given, annotated type in parentheses, arguments") {
    implicit val dialect: Dialect = dialects.Scala3
    val tree = templStat("given x: (A @foo)(a)")
    assertNoDiff(tree.reprint, "given x: (A @foo)(a)")
  }

}
