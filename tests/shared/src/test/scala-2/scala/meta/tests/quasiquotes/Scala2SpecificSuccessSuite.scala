package scala.meta.tests

package quasiquotes

import scala.meta.*
import scala.meta.dialects.Scala3

class Scala2SpecificSuccessSuite extends TreeSuiteBase {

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

  test("comments: an escaped dollar in a line comment") {
    val tree = q"0 // a $$ b"
    assertNoDiff(tree.reprint, "0 // a $$ b")
  }

  test("comments: an escaped dollar in a block comment") {
    val tree = q"0 /* a $$ b */"
    assertNoDiff(tree.reprint, "0 /* a $$ b */")
  }

  test("comments: an unquote and an escaped dollar in a block comment") {
    val content = q""""real content""""
    val tree = q"0 /* $content $$ b */"
    assertNoDiff(tree.reprint, "0 /* real content $$ b */")
  }

  test("comments: positions after a line comment with an escaped dollar after an unquote") {
    val x = q"x"
    val tree =
      q"""{
  $x
  a // b $$ c
  d
}"""
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Block [{\n  `{$}x`\n  a // b $$ c\n  d\n}]
         |1 Term.Name [x]
         |2 Term.Name [a]
         |3 Term.Name [d]
         |""".stripMargin,
    )
  }

  test("an escaped dollar in an identifier") {
    val tree = q"f(a$$b, c)"
    assertNoDiff(tree.reprint, "f(a$b, c)")
    assertNoDiff(tree.syntax, "f(a$$b, c)")
    assertNoDiff(
      tree.structure,
      """|Term.Apply(
         |  Term.Name("f"),
         |  Term.ArgClause(List(
         |    Term.Name("a$b"),
         |    Term.Name("c")
         |  ))
         |)
         |""".stripMargin,
    )
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Apply [f(a$$b, c)]
         |1 Term.Name [f]
         |2 Term.ArgClause [(a$$b, c)]
         |3 Term.Name [a$$b]
         |4 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("an escaped dollar as an identifier") {
    val tree = q"f($$, c)"
    assertNoDiff(tree.reprint, "f($, c)")
    assertNoDiff(
      tree.structure,
      """|Term.Apply(
         |  Term.Name("f"),
         |  Term.ArgClause(List(
         |    Term.Name("$"),
         |    Term.Name("c")
         |  ))
         |)
         |""".stripMargin,
    )
    assertNoDiff(
      positionsOrErrors(tree),
      """|0 Term.Apply [f($$, c)]
         |1 Term.Name [f]
         |2 Term.ArgClause [($$, c)]
         |3 Term.Name [$$]
         |4 Term.Name [c]
         |""".stripMargin,
    )
  }

  test("an escaped dollar before an unquote in a pattern") {
    val res = q"f(a$$b, c)" match {
      case q"f(a$$b, $x)" => x.structure
      case _ => "no match"
    }
    assertNoDiff(res, """Term.Name("c")""")
  }

  test("an escaped dollar in a string literal") {
    val tree = q"""f("a$$b")"""
    assertNoDiff(tree.reprint, """f("a$$b")""")
    assertNoDiff(tree.syntax, """f("a$$b")""")
    assertNoDiff(
      tree.structure,
      """|Term.Apply(
         |  Term.Name("f"),
         |  Term.ArgClause(List(
         |    Lit.String("a$b")
         |  ))
         |)
         |""".stripMargin,
    )
  }

  test("an escaped dollar in a type") {
    val tree = t"F[a$$b]"
    assertNoDiff(tree.reprint, "F[a$b]")
    assertNoDiff(
      tree.structure,
      """|Type.Apply(
         |  Type.Name("F"),
         |  Type.ArgClause(List(
         |    Type.Name("a$b")
         |  ))
         |)
         |""".stripMargin,
    )
  }

  test("an escaped dollar after an unquote in a pattern") {
    val res = q"f(c, a$$b)" match {
      case q"f($x, a$$b)" => x.structure
      case _ => "no match"
    }
    assertNoDiff(res, """Term.Name("c")""")
  }

  test("comments: two escaped dollars in a line comment") {
    val tree = q"0 // a $$$$ b"
    assertNoDiff(tree.reprint, "0 // a $$$$ b")
  }

  test("a macro splice with an escaped dollar") {
    val tree = q"def f = $${ impl }"
    assertNoDiff(
      tree.structure,
      """|Defn.Def(
         |  Nil,
         |  Term.Name("f"),
         |  Nil,
         |  None,
         |  Term.Apply(
         |    Term.Name("$"),
         |    Term.ArgClause(List(
         |      Term.Block(List(
         |        Term.Name("impl")
         |      ))
         |    ))
         |  )
         |)
         |""".stripMargin,
    )
  }

  test("a macro splice of an identifier with an escaped dollar in a quote") {
    val tree = q"'{ $$x }"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.SplicedMacroExpr(Term.Name("$x"))
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of this with an escaped dollar in a quote") {
    val tree = q"'{ $$this }"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.SplicedMacroExpr(Term.Name("$this"))
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of a block with an escaped dollar in a quote") {
    val tree = q"'{ $${ x } }"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.Apply(
         |    Term.SplicedMacroExpr(Term.Name("$")),
         |    Term.ArgClause(List(
         |      Term.Block(List(
         |        Term.Name("x")
         |      ))
         |    ))
         |  )
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of an unquote with an escaped dollar in a quote") {
    val x = q"x"
    val tree = q"'{ $${ $x } }"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.Apply(
         |    Term.SplicedMacroExpr(Term.Name("$")),
         |    Term.ArgClause(List(
         |      Term.Block(List(
         |        Term.Name("x")
         |      ))
         |    ))
         |  )
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice with an escaped dollar in a quoted pattern") {
    val tree = p"'{ $${ x } }"
    assertNoDiff(
      tree.structure,
      """|Pat.Macro(Term.QuotedMacroExpr(Term.Block(List(
         |  Term.Apply(
         |    Term.SplicedMacroExpr(Term.Name("$")),
         |    Term.ArgClause(List(
         |      Term.Block(List(
         |        Term.Name("x")
         |      ))
         |    ))
         |  )
         |))))
         |""".stripMargin,
    )
  }

  test("a backquoted identifier with an escaped dollar in a quote") {
    val tree = q"'{ `$$x` }"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroExpr(Term.Block(List(
         |  Term.Name("$x")
         |)))
         |""".stripMargin,
    )
  }

  test("a macro splice of an identifier with an escaped dollar in a quoted type") {
    val tree = q"'[ List[$$t] ]"
    assertNoDiff(
      tree.structure,
      """|Term.QuotedMacroType(Type.Apply(
         |  Type.Name("List"),
         |  Type.ArgClause(List(
         |    Type.Macro(Term.SplicedMacroExpr(Term.Name("$t")))
         |  ))
         |))
         |""".stripMargin,
    )
  }

  test("an interpolation with an escaped dollar before a quote") {
    val tree = q"""s"a $$" b""""
    assertNoDiff(tree.syntax, """s"a $$" """)
    assertNoDiff(
      tree.structure,
      """|Term.Interpolate(
         |  Term.Name("s"),
         |  List(
         |    Lit.String("a \" b")
         |  ),
         |  Nil
         |)
         |""".stripMargin,
    )
  }

}
