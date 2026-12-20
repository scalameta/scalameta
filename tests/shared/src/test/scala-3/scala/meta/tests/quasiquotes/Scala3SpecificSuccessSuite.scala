package scala.meta.tests

package quasiquotes

import scala.meta.*
import scala.meta.dialects.Scala3

class Scala3SpecificSuccessSuite extends TreeSuiteBase {

  test("multiline - parse when not inlined") {
    def foo(name: Type.Name) =
      q"""
        class $name:
          val a: Int = 1
      """
    assertPositions(
      foo(Type.Name("AAA")),
      """|<?>Defn.Class class AAA { val a: Int = 1 }</?> [0:...class `{$}name`:...:57)
         |<tparamClause>Type.ParamClause         class `{$}name`@@:</tparamClause> [24::24)
         |<ctor>Ctor.Primary         class `{$}name`@@:</ctor> [24::24)
         |<templ>Template { val a: Int = 1 }</templ> [24<:...>50)
         |<body>Template.Body { val a: Int = 1 }</body> [24<:...>50)
         |<stats0>Defn.Val val a: Int = 1</stats0> [36:val a: Int = 1:50)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
      skipFullTree = false,
    )
  }

  test("multiline - parse when inlined") {
    inline def foo(name: Type.Name) =
      q"""
        class $name:
          val a: Int = 1
      """
    assertPositions(
      foo(Type.Name("AAA")),
      """|<?>Defn.Class class AAA { val a: Int = 1 }</?> [0:...class `{$}name`:...:57)
         |<tparamClause>Type.ParamClause         class `{$}name`@@:</tparamClause> [24::24)
         |<ctor>Ctor.Primary         class `{$}name`@@:</ctor> [24::24)
         |<templ>Template { val a: Int = 1 }</templ> [24<:...>50)
         |<body>Template.Body { val a: Int = 1 }</body> [24<:...>50)
         |<stats0>Defn.Val val a: Int = 1</stats0> [36:val a: Int = 1:50)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
      skipFullTree = false,
    )
  }

  test("single-line - parse when not inlined") {
    def foo() = q"val aaa: Int = 1"
    assertPositions(
      foo(),
      """|<?>Defn.Val val aaa: Int = 1</?> [0:val aaa: Int = 1:16)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
      skipFullTree = false,
    )
  }

  test("single-line - parse when inlined") {
    inline def foo() = q"val aaa: Int = 1"
    assertPositions(
      foo(),
      """|<?>Defn.Val val aaa: Int = 1</?> [0:val aaa: Int = 1:16)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
      skipFullTree = false,
    )
  }

  test("comments: single-line: a literal in braces and an escaped dollar") {
    def lit(s: String) = Lit.String(s)
    val tree = q"0 // ${lit("one")}$$y"
    assertNoDiff(tree.reprint, "0 // one$y")
  }

  test("an interpolation with an escaped dollar before a brace") {
    val tree = q"""s"$${foo}bar""""
    assertNoDiff(tree.syntax, """s"${foo}bar"""")
    assertNoDiff(tree.reprint, """s"${foo}bar"""")
  }

  test("#4434 quasiquote in braces") {
    val fooTypes = Seq(q"Foo", q"Bar")
    val quoted: Tree = q"""${fooTypes(0)}; "any message""""

    assertTokensAsStructureLines(
      quoted.tokens,
      """|BOF [0..0)
         |Ident({$}{fooTypes(0)}) [0..18)
         |Semicolon [18..19)
         |Space [19..20)
         |Constant.String(any message) [20..33)
         |EOF [33..33)
         |""".stripMargin,
    )
    val pos = quoted.pos
    assertNoDiff(pos.toString, """[0,33) in str(`{$}{fooTypes(0)}`; "any message")""")
    assertNoDiff(pos.text, """`{$}{fooTypes(0)}`; "any message"""")
    assertPositions(
      quoted,
      """|<stats1>Lit.String "any message"</stats1> [20:"any message":33)
         |""".stripMargin,
      showPosition = true,
      showFieldName = true,
    )

    val syntax =
      """|{
         |  Foo
         |  "any message"
         |}
         |""".stripMargin
    assertNoDiff(quoted.text, syntax)
    assertNoDiff(quoted.syntax, syntax)
    assertNoDiff(quoted.reprint, syntax)
    assertTree(quoted)(blk(tname("Foo"), lit("any message")))
  }

  test("a given: tokens") {
    assertTokensAsStructureLines(
      q"given x: Int = 1".tokens,
      """|BOF [0..0)
         |KwGiven [0..5)
         |Space [5..6)
         |Ident(x) [6..7)
         |Colon [7..8)
         |Space [8..9)
         |Ident(Int) [9..12)
         |Space [12..13)
         |Equals [13..14)
         |Space [14..15)
         |Constant.Int(1) [15..16)
         |EOF [16..16)
         |""".stripMargin,
    )
  }

  test("a given: dialect") {
    val tree = q"given x: Int = 1"
    assertEquals(tree.origin.dialectOpt, Some(dialects.Scala3))
  }

  test("an import with a spliced ref, a rename and a wildcard: text") {
    val ref = q"a"
    assertNoDiff(q"import $ref.{b as c, *}".text, "import a.{b as c, *}")
  }

  test("a macro quote: tokens") {
    val tree = q"'{ x }"
    assertTokensAsStructureLines(
      tree.tokens,
      """|BOF [0..0)
         |MacroQuote [0..1)
         |LeftBrace [1..2)
         |Space [2..3)
         |Ident(x) [3..4)
         |Space [4..5)
         |RightBrace [5..6)
         |EOF [6..6)
         |""".stripMargin,
    )
  }

  test("a type pattern for a term") {
    val tree: Tree = q"y"
    def load() = tree match {
      case t"$x" => x.structure
      case _ => "no match"
    }
    intercept[ClassCastException](load())
  }

  test("a pattern for the annotations of a method") {
    val res = q"@a @b def f = x" match {
      case q"..@$annots def f = $body" => (body +: annots).map(_.syntax)
      case _ => Nil
    }
    assertEquals(res, List("x", "@a", "@b"))
  }

  test("a pattern for the argument clauses of an init in a vector") {
    val tree: Tree = Init(t"A", Name.Anonymous(), Vector(Term.ArgClause(List(q"a"))))
    def load() = tree match {
      case init"A(...$argss)" => argss.map(_.syntax)
      case _ => Nil
    }
    intercept[ClassCastException](load())
  }

}
